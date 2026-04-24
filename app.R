# ==============================
# Clinical Data Cleaning Dashboard
# ==============================

library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(DT)

# -----------------------------
# 1. Simulate Clinical Data
# -----------------------------
set.seed(101)

n <- 200

raw_data <- data.frame(
  patient_id = paste0("P", 1:n),
  age = sample(c(18:80, NA, -5, 150), n, replace = TRUE),
  gender = sample(c("Male", "Female", "Unknown", NA), n, replace = TRUE),
  visit_date = sample(seq(as.Date("2023-01-01"), as.Date("2023-12-31"), by="day"), n),
  dose_mg = sample(c(50, 100, 200, NA, -10), n, replace = TRUE),
  adverse_event = sample(c("Yes", "No", NA), n, replace = TRUE),
  lab_value = rnorm(n, 100, 20)
)

# -----------------------------
# 2. Cleaning Function
# -----------------------------
clean_data <- function(df) {
  df %>%
    mutate(
      age = ifelse(age < 0 | age > 120, NA, age),
      gender = ifelse(gender %in% c("Male", "Female"), gender, NA),
      dose_mg = ifelse(dose_mg <= 0, NA, dose_mg)
    )
}

# -----------------------------
# 3. Validation Function
# -----------------------------
validate_data <- function(df) {
  
  issues <- data.frame()
  
  add_issue <- function(data, type) {
    if(nrow(data) > 0){
      data$query_type <- type
      return(data)
    }
    return(NULL)
  }
  
  issues <- bind_rows(
    add_issue(df %>% filter(is.na(patient_id)), "missing_id"),
    add_issue(df %>% filter(is.na(age)), "missing_age"),
    add_issue(df %>% filter(is.na(gender)), "invalid_gender"),
    add_issue(df %>% filter(is.na(dose_mg)), "missing_dose")
  )
  
  issues
}

# -----------------------------
# 4. Apply Pipeline
# -----------------------------
clean_df <- clean_data(raw_data)
query_log <- validate_data(clean_df)

# -----------------------------
# UI
# -----------------------------
ui <- dashboardPage(
  
  dashboardHeader(title = "Clinical Data Dashboard"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Dashboard", tabName = "dashboard", icon = icon("dashboard")),
      menuItem("Clean Data", tabName = "clean", icon = icon("table")),
      menuItem("Query Log", tabName = "queries", icon = icon("exclamation-circle"))
    ),
    
    hr(),
    
    selectInput("gender", "Gender:",
                choices = c("All", "Male", "Female"),
                selected = "All"),
    
    sliderInput("age", "Age Range:",
                min = 18, max = 80, value = c(18, 80)),
    
    checkboxGroupInput("query_type", "Query Type:",
                       choices = c("missing_age", "missing_dose", "invalid_gender"),
                       selected = c("missing_age", "missing_dose"))
  ),
  
  dashboardBody(
    
    tabItems(
      
      # -----------------------------
      # Dashboard Tab
      # -----------------------------
      tabItem(tabName = "dashboard",
              
              fluidRow(
                valueBoxOutput("total_patients"),
                valueBoxOutput("missing_values"),
                valueBoxOutput("total_queries")
              ),
              
              fluidRow(
                box(plotOutput("missing_plot"), width = 6),
                box(plotOutput("ae_plot"), width = 6)
              )
      ),
      
      # -----------------------------
      # Clean Data Tab
      # -----------------------------
      tabItem(tabName = "clean",
              box(DTOutput("clean_table"), width = 12)
      ),
      
      # -----------------------------
      # Query Log Tab
      # -----------------------------
      tabItem(tabName = "queries",
              box(DTOutput("query_table"), width = 12)
      )
    )
  )
)

# -----------------------------
# Server
# -----------------------------
server <- function(input, output) {
  
  # -----------------------------
  # Filtered Data
  # -----------------------------
  filtered_data <- reactive({
    df <- clean_df
    
    if(input$gender != "All"){
      df <- df %>% filter(gender == input$gender)
    }
    
    df %>% filter(age >= input$age[1], age <= input$age[2])
  })
  
  # -----------------------------
  # Value Boxes (FIXED)
  # -----------------------------
  output$total_patients <- renderValueBox({
    valueBox(
      value = nrow(filtered_data()),
      subtitle = "Total Patients",
      icon = icon("users"),
      color = "blue"
    )
  })
  
  output$missing_values <- renderValueBox({
    valueBox(
      value = sum(is.na(filtered_data())),
      subtitle = "Missing Values",
      icon = icon("exclamation-triangle"),
      color = "yellow"
    )
  })
  
  output$total_queries <- renderValueBox({
    valueBox(
      value = nrow(query_log),
      subtitle = "Total Queries",
      icon = icon("list"),
      color = "red"
    )
  })
  
  # -----------------------------
  # Missing Plot
  # -----------------------------
  output$missing_plot <- renderPlot({
    df <- filtered_data()
    missing_counts <- colSums(is.na(df))
    
    barplot(missing_counts,
            main = "Missing Data Summary",
            las = 2)
  })
  
  # -----------------------------
  # AE Plot
  # -----------------------------
  output$ae_plot <- renderPlot({
    df <- filtered_data()
    
    ggplot(df, aes(x = adverse_event)) +
      geom_bar() +
      ggtitle("Adverse Event Distribution")
  })
  
  # -----------------------------
  # Tables
  # -----------------------------
  output$clean_table <- renderDT({
    datatable(filtered_data(), options = list(pageLength = 10))
  })
  
  output$query_table <- renderDT({
    df <- query_log
    
    if(!is.null(input$query_type)){
      df <- df %>% filter(query_type %in% input$query_type)
    }
    
    datatable(df, options = list(pageLength = 10))
  })
}

# -----------------------------
# Run App
# -----------------------------
shinyApp(ui, server)