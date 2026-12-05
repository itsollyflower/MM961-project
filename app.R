# ------------- Packages and configuration --------------
library(shiny)
library(shinydashboard)
library(tidyverse)
library(ggiraph)
library(shinycssloaders)
library(DT)
source("functions.R")
library(nortest)
library(shinya11y)

# Configure loading spinners
options(
  spinner.type = 7,
  spinner.color = "#2F7F7B",
  spinner.caption = "Calculating, please wait..."
)


# ------------ User interface ------------

ui <- dashboardPage(
  title = "Residue Explorer - ThinTin Toy Traders",
  dashboardHeader(title = h1("Residue Explorer")),
  
  dashboardSidebar(
    div(class = "sidebar-content",
      #shared input options
      tags$h2("Analysis Options"),
      tags$br(),
      tags$h3("Data Selection"),
      selectInput("dataset", "Dataset:",
                  choices = c(
                    "Site A" = "site_a",
                    "Site B" = "site_b",
                    "Upload new dataset" = "upload"
                  )),
      
      conditionalPanel(
        condition = "input.dataset == 'upload'",
        fileInput("file", "Upload CSV file:", accept = ".csv")
      ),
      
      tags$br(),
      
      conditionalPanel(
        condition = "output.data_ready",
      selectInput("product", "Select a product:",
                  choices = NULL),
      tags$br(),
      tags$h3("Investigation Thresholds"),
      numericInput("single_threshold", "Single Result Threshold (µg):",
                   value = 140, min = 0, step = 1),
      
      numericInput("run_length", "Run Length:",
                   value = 3, min = 1, step = 1),
      
      numericInput("run_threshold", "Run Threshold (µg):",
                   value = 70, min = 0, step = 1),
      tags$br(),
      tags$h3("Date Range"),
      dateRangeInput("date_range", "Select Date Range:")
      )
  )),
  
  dashboardBody(
    tags$script(HTML("document.documentElement.lang = 'en';")),
    includeCSS("www/stylesheet.css"),
                use_tota11y(),
                fluidRow(
    tabBox(
      width = 12,
      
      tabPanel("Residue Investigation",
               h2("Residue Investigation"),
               uiOutput("tabA_content")),
      
      tabPanel("Statistical Analysis",
               h2("Statistical Analysis"),
               uiOutput("tabB_content"))
               
      )
    )
  ),
)


# ---------------- Server ----------------
server <- function(input, output, session) {
  
  # ---------------- Dataset selection and preparation ----------------
  # Store excluded row numbers
  excluded_rows <- reactiveVal(integer(0))
  
  # Reset exclusions when dataset or product changes
  observeEvent(list(dataset(), input$product), {
    excluded_rows(integer(0))
  })
  
  # Load built-in or uploaded dataset
  dataset <- reactive({
    if (input$dataset == "site_a") {
      read.csv("data/thintin_site_A.csv", colClasses = c(date = "Date"))
    } else if (input$dataset == "site_b") {
      read.csv("data/thintin_site_B.csv", colClasses = c(date = "Date"))
    } else {
      req(input$file)
      read.csv(input$file$datapath, colClasses = c(date = "Date"))
    }
  })
  
  # Update date range and product choices when dataset changes
  observeEvent(dataset(), {
    date_min <- min(dataset()$date, na.rm = TRUE)
    date_max <- max(dataset()$date, na.rm = TRUE)
    
    updateDateRangeInput(
      session, "date_range",
      start = date_min,
      end = date_max,
      min = date_min,
      max = date_max
    )
    updateSelectInput(
      session, "product",
      choices = setdiff(names(dataset()), "date")
    )
  })
  
  # Extract selected product
  product_data <- reactive({
    req(dataset(), input$product)
    req(input$product %in% names(dataset()))
    
    data.frame(
      # Preserve original row numbers before removing missing observations
      row_number = seq_len(nrow(dataset())),
      date = dataset()$date,
      residue = dataset()[[input$product]]
    ) |>
      filter(!is.na(residue))
  })
  
  # ---------------- Threshold validation and flagging -----------------  
  # Validate investigation thresholds
  valid_thresholds <- reactive({
    validate(
      need(isTRUE(input$single_threshold >= 0),
           "Enter a valid single threshold."),
      need(isTRUE(input$run_threshold >= 0),
           "Enter a valid run threshold."),
      need(isTRUE(input$run_length >= 1 &&
                    input$run_length %% 1 == 0),
           "Run length must be a positive whole number.")
    )
    TRUE
  })
  
  
  # Flag observations before date filtering to preserve consecutive
  # runs that extend beyond the selected date range
  flagged_data <- reactive({
    valid_thresholds()
    
    product_data() |>
      arrange(date) |>
      mutate(
        flagged = flag_points(
          residue,
          run_threshold = input$run_threshold,
          run_length = input$run_length,
          single_threshold = input$single_threshold
        )
      )
  })
  
  # ----------------- Date filtering and observation selection -----------------
  # Filter dataset by selected date range
  filtered_data <- reactive({
    req(flagged_data(), input$date_range)
    
    subset(flagged_data(),
           date >= input$date_range[1] &
             date <= input$date_range[2])
  })
  
  # Retain observations for statistical analysis
  # Exclusions affect statistical analysis only, allowing all
  # observations to remain visible on the investigation plot
  cleaned_data <- reactive({
    filtered_data() |>
      filter(!row_number %in% excluded_rows())
  })
  
  # Extract selected observations and assign investigation status
  selected_data <- reactive({
    filtered_data() |>
      filter(row_number %in% input$tabA_scatter_selected) |>
      mutate(
        flagged = ifelse(flagged, "Yes", "No"),
        status = ifelse(row_number %in% excluded_rows(),
                        "Excluded", "Retained")
      )
  })
  
  # Count retained observations with zero residue
  zeroes <- reactive(sum(cleaned_data()$residue==0))
  
  # to hide the other options if data set is not selected
  output$data_ready <- reactive({
    !is.null(dataset())
  })
  outputOptions(output, "data_ready", suspendWhenHidden = FALSE)
  
  
  # ---------------- Tab A: Residue Investigation ----------------
  
  # Display investigation content (only when thresholds are valid)
  output$tabA_content <- renderUI({
    valid_thresholds()
    
    tagList(
      h3("Residue over Time"),
      uiOutput("tabA_summary"),
      p("Select one or more points on the plot to view
       their details in the investigation table below."),
      girafeOutput("tabA_scatter") |> withSpinner(),
      
      h3("Investigation Table"),
      p("This table displays the observations selected on the plot.
       Select individual rows or use the selection buttons below."),
      DTOutput("tabA_table") |> withSpinner(),
      actionButton("select_all", "Select all rows"),
      actionButton("deselect_all", "Deselect all rows"),
      tags$br(),
      
      p("Use the buttons below to exclude selected observations
       from the statistical analysis or restore previously
       excluded observations."),
      actionButton("exclude", "Exclude selected results"),
      actionButton("restore", "Restore selected results"),
      
      p("Excluded observations remain visible on the plot but are
       omitted from the statistical analysis.
       The original dataset is unchanged."),
      textOutput("tabA_exclusion_summary")
    )
  })
  
  # Summarise current investigation thresholds
  output$tabA_summary <- renderUI({
      p("Flagged values: Any single residue value over ",
      tags$b(input$single_threshold),
      ", or any ",
      tags$b(input$run_length),
      " or more consecutive residue values over ",
      tags$b(input$run_threshold), ".")
  })
  
  #interactive scatter plot with colours from Okabe–Ito palette 
  output$tabA_scatter <- renderGirafe({
    validate(
      need(nrow(filtered_data()) > 0,
           "No residue observations are available for this product within the selected date range.")
    )
    p <- filtered_data() |> 
      ggplot(aes(x = date, y = residue)) +
      geom_hline(
        yintercept = input$single_threshold,
        linetype = "dashed",
        colour = "#E8A0B4"
      ) +
      geom_hline(
        yintercept = input$run_threshold,
        linetype = "dashed",
        colour = "#E8A0B4"
      ) +
      geom_point_interactive(
        aes(colour = flagged, shape = flagged,
            tooltip = paste("Date: ", date,
                            "\n Residue: ",residue),
            data_id = row_number),
        size = 2.5
      ) +
      scale_colour_manual(
        name = "Investigation status",
        values = c("FALSE" = "#008A63", "TRUE" = "#D55E00"),
        labels = c("FALSE" = "Not flagged", "TRUE" = "Flagged")
      ) +
      scale_shape_manual(
        name = "Investigation status",
        values = c("FALSE" = 16, "TRUE" = 17),
        labels = c("FALSE" = "Not flagged", "TRUE" = "Flagged")
      ) +
      labs(title = paste("Residue over time:", input$product),
           y = "Residue (µg per part)",
           x = "Date") +
      theme(
        text = element_text(colour = "#2F7F7B"),
        axis.text = element_text(colour = "#2F7F7B"),
        plot.background = element_rect(fill = "#FFFAF2", colour = NA),
        legend.background = element_rect(fill = "#FFFAF2", colour = NA),
        legend.key = element_rect(fill = "#FFFAF2", colour = NA)
      )
    
    girafe(
      ggobj = p,
      title = paste("Residue over time for", input$product),
      desc = paste(
        "Scatter plot of residue in micrograms per part over time.",
        "There are", nrow(filtered_data()), "observations,",
        "of which", sum(filtered_data()$flagged),
        "are flagged for investigation.",
        "Flagged observations are represented by triangles",
        "and unflagged observations by circles."
      ),
      options = list(
        opts_zoom(
          min = 1,
          max = 5
        ),
        opts_selection(
          type = "multiple",
          css = "fill: #0072B2; stroke: #0072B2;"),
        opts_selection_inv(css = "opacity:0.25;"),
        opts_hover(css = "stroke:#0072B2;stroke-width:2px;"),
        opts_hover_inv(css = "opacity:0.6;"),
        opts_tooltip(css = "background-color:#FFF8EE;
                     color: #286F6B;
                     padding:8px;
                     border:1px solid #c14f76;
                     border-radius:4px;
                     font-family: Nunito, Arial, sans-serif;"),
        opts_toolbar(
          saveaspng = TRUE,
          fixed = TRUE,
          position = "topright",
          bg_color = "#FFF8EE",
          icon_color = "#286F6B",
          icon_hover_color = "#c14f76",
          icon_active_color = "#c14f76"
        )
      )
    )
  })
  
  # Display selected observations in the investigation table
  output$tabA_table <- renderDT({
    datatable(
      selected_data(),
      selection = "multiple",
      rownames = FALSE,
      colnames = c("Row number", "Date", "Residue (µg)",
                   "Flagged", "Status"),
      options = list(
        dom = "t",
        paging = FALSE,
        ordering = FALSE
      )
    )
  })
  
  # ---------------- Observation exclusion and restoration ----------------
  # letting user select all from data table
  table_proxy <- dataTableProxy("tabA_table")
  
  observeEvent(input$select_all, {
    selectRows(table_proxy, seq_len(nrow(selected_data())))
  })
  
  observeEvent(input$deselect_all, {
    selectRows(table_proxy, NULL)
  })
  
  # exclude and restore buttons
  
  observeEvent(input$exclude, {
    req(input$tabA_table_rows_selected)
    
    rows <- selected_data()$row_number[
      input$tabA_table_rows_selected
    ]
    
    excluded_rows(union(excluded_rows(), rows))
  })
  
  observeEvent(input$restore, {
    req(input$tabA_table_rows_selected)
    
    rows <- selected_data()$row_number[
      input$tabA_table_rows_selected
    ]
    
    excluded_rows(setdiff(excluded_rows(), rows))
  })
  
# shared output, summary of excluded data
  exclusion_summary <- reactive({
    paste(
      nrow(filtered_data()) - nrow(cleaned_data()),
      "observations excluded from the current date range."
    )
  })
  
  output$tabA_exclusion_summary <- renderText({
    exclusion_summary()
  })
  
  output$tabB_exclusion_summary <- renderText({
    exclusion_summary()
  })
  
  # ----------------- Tab B: Statistical Analysis -----------------
  
  # Display statistical content (only when thresholds are valid)
  output$tabB_content <- renderUI({
    valid_thresholds()
    
    tagList(
      textOutput("tabB_exclusion_summary"),
      h3("Zero Residue Count"),
      uiOutput("tabB_summary1"),
      br(),
      h3("Positive Residue Density Plot"),
      girafeOutput("tabB_plot") |> withSpinner(),
      br(),
      h3("Anderson-Darling Normality Test"),
      uiOutput("tabB_summary2")
    )
  })
  
  # Extract retained observations with positive residue
  positive_data <- reactive({
    cleaned_data() |>
      filter(residue > 0)
  })
  
  # Display zero residue count
  output$tabB_summary1 <- renderUI({
    p("In the selected data, there are ", tags$b(zeroes())," results with exactly zero residue.")})
  
  # Plot density of retained positive residue observations
  output$tabB_plot <- renderGirafe({
    validate(
      need(nrow(positive_data()) >= 2,
           "At least two positive residue observations are required to produce a density plot.")
    )
    
    q <- positive_data() |>
      ggplot(aes(x=residue)) +
      geom_density(
        fill = "#2F7F7B",
        colour = "#c14f76",
        alpha = 0.5
      ) +
      labs(title = paste("Positive residue:", input$product),
           x = "Residue (µg per part)",
           y = "Density") +
      theme(
        text = element_text(colour = "#2F7F7B"),
        axis.text = element_text(colour = "#2F7F7B"),
        plot.background = element_rect(fill = "#FFFAF2", colour = NA),
        legend.background = element_rect(fill = "#FFFAF2", colour = NA),
        legend.key = element_rect(fill = "#FFFAF2", colour = NA)
      )
    
    girafe(
      ggobj = q,
      title = paste("Positive residue density plot for", input$product),
      desc = paste(
        "Density plot showing the distribution of",
        nrow(positive_data()), "positive residue observations",
        "measured in micrograms per part.",
        "Excluded observations and zero values are omitted."
      ),
      options = list(
        opts_toolbar(
          saveaspng = TRUE,
          fixed = TRUE,
          position = "topright",
          bg_color = "#FFF8EE",
          icon_color = "#286F6B",
          icon_hover_color = "#c14f76",
          icon_active_color = "#c14f76"
        )))
  })
  
  # Calculate and display Anderson-Darling test p-value
  output$tabB_summary2 <- renderUI({
    values <- positive_data()$residue
    
    validate(
      need(length(values) >= 8,
           "At least eight positive residue observations are required for the Anderson-Darling test."),
      need(length(unique(values)) > 1,
           "The Anderson-Darling test requires variation in the residue values.")
    )
    
    pvalue <- ad_pvalue(values)
    
    p("An Anderson-Darling test on the positive residue results gives a p-value of: ",
      tags$b(format.pval(pvalue, digits = 3, eps = 0.001)))
  })
  
}

shinyApp(ui, server)