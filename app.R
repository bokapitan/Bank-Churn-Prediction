# ==============================================================================
# File: app.R
# Purpose: Main entry point for the Shiny Web Application.
#          Defines the User Interface (UI) and Server Logic.
# ==============================================================================

library(shiny)
library(tidyverse)
library(caret)
library(randomForest)
library(bslib)  # For modern UI themes
library(DT)     # For interactive, scrollable tables

# Increase file upload limit to 30MB to prevent crashes with large CSVs
options(shiny.maxRequestSize = 30 * 1024^2)

# --- 1. Load Helper Scripts ---------------------------------------------------
source("scripts/all_about_that_bank_2.R")
source("scripts/around_the_churn.R")
source("scripts/americas_next_top_model.R")


# --- 2. User Interface (UI) ---------------------------------------------------
ui <- fluidPage(
  
  # A. Theme & Header
  theme = bs_theme(version = 4, bootswatch = "flatly"),
  div(style = "padding-top: 10px;", titlePanel("Bank Churn Prediction Tool")),
  
  # B. Main Layout structure
  sidebarLayout(
    
    # --- Sidebar Panel (Inputs) ---
    sidebarPanel(
      width = 3,
      
      # 1. File Upload
      fileInput("file1", "Upload Bank Data (CSV)", accept = c(".csv")),
      
      # 2. Live Data Preview (Scrollable)
      div(style = "font-size: 80%; overflow-x: auto; white-space: nowrap;", 
          uiOutput("validation_feedback")
      ),
      
      hr(),
      
      # 3. Execution Button
      actionButton("run_models", "Train Models & Predict", class = "btn-primary", width = "100%"),
      
      br(), br(),
      helpText("Tip: Review the 'Instructions' tab for formatting rules.")
    ),
    
    # --- Main Panel (Outputs) ---
    mainPanel(
      width = 9,
      
      # --- CRITICAL CHANGE: Added 'id' here so we can control tabs from the server ---
      tabsetPanel(id = "main_tabs",
                  
                  # Tab 1: Instructions (Default Landing Page)
                  tabPanel("Instructions & Data Guide", icon = icon("info-circle"),
                           br(),
                           div(class = "jumbotron", style = "padding: 2rem; background-color: #ecf0f1;",
                               h2("Welcome to the Churn Prediction Tool"),
                               p("This tool uses advanced AI (Random Forest & Logistic Regression) to predict which customers are at risk of leaving the bank."),
                               p("To get started, upload your CSV file in the sidebar and click 'Train Models'.")
                           ),
                           
                           hr(),
                           
                           h3("📋 Data Dictionary & Requirements"),
                           p("Your CSV file must contain the following columns. The format should match the examples below."),
                           
                           fluidRow(
                             column(4,
                                    h4("1. Categorical Fields"),
                                    tags$ul(
                                      tags$li(tags$b("Surname:"), " Customer's last name (Text)."),
                                      tags$li(tags$b("Geography:"), " Country of residence (e.g., France, Spain, Germany, etc.)."),
                                      tags$li(tags$b("Gender:"), " 'Male' or 'Female'.")
                                    )
                             ),
                             column(4,
                                    h4("2. Numeric Fields"),
                                    tags$ul(
                                      tags$li(tags$b("CreditScore:"), " Integer (Range: 350 - 850)."),
                                      tags$li(tags$b("Age:"), " Customer age (Range: 18+)."),
                                      tags$li(tags$b("Tenure:"), " Years with the bank (Range: 0+)."),
                                      tags$li(tags$b("Balance:"), " Account balance (Numeric, e.g., 12500.50)."),
                                      tags$li(tags$b("EstimatedSalary:"), " Annual salary (Numeric).")
                                    )
                             ),
                             column(4,
                                    h4("3. Indicator Fields (0 or 1)"),
                                    tags$ul(
                                      tags$li(tags$b("NumOfProduct:"), " Number of products held (1, 2, 3, or 4)."),
                                      tags$li(tags$b("HasCrCard:"), " 1 = Yes, 0 = No."),
                                      tags$li(tags$b("IsActiveMember:"), " 1 = Active, 0 = Inactive."),
                                      tags$li(tags$b("Exited:"), " Target Variable (1 = Churned, 0 = Stayed).")
                                    )
                             )
                           ),
                           br(),
                           div(class = "alert alert-info", role = "alert",
                               icon("lightbulb"), " Note: Column names are case-insensitive. Extra columns in your CSV will be ignored."
                           )
                  ),
                  
                  # Tab 2: Managerial Summary
                  tabPanel("Managerial Summary", icon = icon("chart-pie"), 
                           br(),
                           div(class = "well", 
                               h4("Model Performance Metrics"),
                               tableOutput("summary_table")
                           )
                  ),
                  
                  # Tab 3: Feature Importance
                  tabPanel("Feature Importance", icon = icon("chart-bar"),
                           br(),
                           fluidRow(
                             column(6, 
                                    h4("Random Forest"), 
                                    p("Top non-linear drivers of churn."),
                                    plotOutput("rf_plot", height = "400px")
                             ),
                             column(6, 
                                    h4("Logistic Regression"), 
                                    p("Statistically significant factors."),
                                    plotOutput("lr_plot", height = "400px")
                             )
                           )
                  ),
                  
                  # Tab 4: Likely Churners
                  tabPanel("Likely Churners", icon = icon("users"),
                           br(),
                           DT::dataTableOutput("churn_list")
                  ), 
                  
                  # Tab 5: Full Data
                  tabPanel("Full Data", icon = icon("database"),
                           br(),
                           tabsetPanel(
                             tabPanel("Test Data (Predictions)", br(), DT::dataTableOutput("full_test_data")),
                             tabPanel("Training Data (History)", br(), DT::dataTableOutput("full_train_data"))
                           )
                  )
      )
    )
  )
)


# --- 3. Server Logic ----------------------------------------------------------
# CRITICAL: Added 'session' to the function arguments to allow tab switching
server <- function(input, output, session) {
  
  # --- A. Validation & Preview Logic ---
  
  raw_upload <- reactive({
    req(input$file1)
    read.csv(input$file1$datapath, stringsAsFactors = FALSE)
  })
  
  output$validation_feedback <- renderUI({
    req(raw_upload())
    data <- raw_upload()
    
    # Check if uploaded columns match the mandatory list (Case Insensitive)
    uploaded_cols <- tolower(names(data))
    required_cols <- tolower(MANDATORY_COLUMNS)
    missing_cols  <- setdiff(required_cols, uploaded_cols)
    
    if (length(missing_cols) > 0) {
      # FAILURE: Show Red Error
      tagList(
        div(style = "color: #e74c3c; font-weight: bold;", icon("times-circle"), " Error: Missing Columns!"),
        div(style = "color: #e74c3c;", paste(missing_cols, collapse = ", ")),
        br(), h5("Preview:"), tableOutput("preview_head")
      )
    } else {
      # SUCCESS: Show Green Check
      tagList(
        div(style = "color: #18bc9c; font-weight: bold;", icon("check-circle"), " Data looks good!"),
        div(paste(nrow(data), "rows detected.")),
        br(), h5("Preview:"), tableOutput("preview_head")
      )
    }
  })
  
  output$preview_head <- renderTable({
    req(raw_upload())
    head(raw_upload(), 5)
  }, colnames = TRUE, bordered = TRUE, spacing = 'xs')
  
  
  # --- B. Core Modeling Execution ---
  # CRITICAL CHANGE: Switching from eventReactive to reactiveValues + observeEvent
  # This forces the code to run immediately when clicked, even if on the Instructions tab.
  
  values <- reactiveValues(results = NULL)
  
  observeEvent(input$run_models, {
    req(input$file1)
    
    withProgress(message = 'Running Analysis...', value = 0, {
      
      incProgress(0.1, detail = "Reading Data...")
      raw_data <- read.csv(input$file1$datapath, stringsAsFactors = TRUE)
      
      # Basic Cleaning: Remove NAs
      clean_data <- na.omit(raw_data)
      if (nrow(clean_data) == 0) stop("Error: Dataset empty.")
      
      incProgress(0.5, detail = "Training Models...")
      # Call function from 'around_the_churn.R'
      modeling_output <- perform_churn_modeling(clean_data)
      
      incProgress(0.9, detail = "Compiling Results...")
      # Call function from 'americas_next_top_model.R'
      final_output <- output_model_results(modeling_output)
      
      # Store results in the reactive container
      values$results <- final_output
    })
    
    # CRITICAL CHANGE: Automatically switch tabs to the Summary page
    updateTabsetPanel(session, "main_tabs", selected = "Managerial Summary")
  })
  
  
  # --- C. Render Outputs ---
  # Now reading from values$results instead of a reactive function
  
  # 1. Summary Table
  output$summary_table <- renderTable({ 
    req(values$results)
    values$results$summary_table 
  }, striped = TRUE, hover = TRUE, width = "100%")
  
  # 2. Feature Importance Plots
  output$rf_plot <- renderPlot({
    req(values$results)
    data <- values$results
    ggplot(data$rf_importance, aes(x = reorder(Feature, Importance), y = Importance, fill = Highlight)) +
      geom_col() + coord_flip() +
      scale_fill_manual(values = c("Normal" = "#95a5a6", "Top Driver" = "#d35400")) +
      theme_minimal() + theme(legend.position = "none")
  })
  
  output$lr_plot <- renderPlot({
    req(values$results)
    data <- values$results
    ggplot(data$lr_importance, aes(x = reorder(Feature, Importance), y = Importance, fill = Highlight)) +
      geom_col() + coord_flip() +
      scale_fill_manual(values = c("Not Significant" = "#95a5a6", "Significant" = "#2980b9")) +
      theme_minimal() + theme(legend.position = "bottom")
  })
  
  # 3. Interactive Tables (with Horizontal Scrolling)
  dt_options <- list(
    scrollX = TRUE,         # Enable horizontal scrolling
    scrollY = "500px",      # Enable vertical scrolling
    paging = TRUE,          # Keep pagination
    pageLength = 15,        # Show 15 rows at a time
    fixedColumns = list(leftColumns = 2) # Freeze ID columns on the left
  )
  
  output$churn_list <- DT::renderDataTable({ 
    req(values$results)
    values$results$likely_churners 
  }, options = dt_options, extensions = 'FixedColumns')
  
  output$full_test_data <- DT::renderDataTable({ 
    req(values$results)
    values$results$all_test_data 
  }, options = dt_options, extensions = 'FixedColumns')
  
  output$full_train_data <- DT::renderDataTable({ 
    req(values$results)
    values$results$all_train_data 
  }, options = dt_options, extensions = 'FixedColumns')
}

# Run the Application
shinyApp(ui = ui, server = server)