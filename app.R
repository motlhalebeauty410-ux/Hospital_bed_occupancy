library(shiny)
library(ggplot2)
library(plotly)
library(prophet)
library(dplyr)
library(lubridate)

# Simulate department-wise hospital data

set.seed(123)
date <- seq.Date(from = as.Date("2024-01-01"), by = "day", length.out = 365)
departments <- c("ICU", "General", "Maternity")

hospital_data <- expand.grid(date = date, department = departments) %>%
  mutate(beds_occupied = case_when(
    department == "ICU" ~ round(runif(n(), 5, 20)),
    department == "General" ~ round(runif(n(), 30, 60)),
    department == "Maternity" ~ round(runif(n(), 10, 25))
  ))


#  UI

ui <- fluidPage(
  titlePanel("Hospital Bed Occupancy Dashboard - Multi-Department"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Hospital Dashboard"),
      img(src = "hospital.jpg", height = 200),
      hr(),
      h4("Filters"),
      selectInput("departments", "Select Departments:",
                  choices = unique(hospital_data$department),
                  selected = unique(hospital_data$department),
                  multiple = TRUE),
      dateRangeInput("date_range",
                     "Select Date Range:",
                     start = min(hospital_data$date),
                     end = max(hospital_data$date)),
      numericInput("forecast_days",
                   "Forecast Horizon (days):",
                   value = 30, min = 1, max = 90)
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Actual Occupancy", plotlyOutput("actualPlot")),
        tabPanel("Forecast", plotlyOutput("forecastPlot")),
        tabPanel("Forecast Table", tableOutput("forecastTable"))
      )
    )
  )
)

# Shiny Server

server <- function(input, output) {
  
  # Filter data by selected departments and date range
  filtered_data <- reactive({
    hospital_data %>%
      filter(department %in% input$departments,
             date >= input$date_range[1],
             date <= input$date_range[2])
  })
  
  # Actual occupancy plot (multiple departments)
  output$actualPlot <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x = date, y = beds_occupied, color = department)) +
      geom_line(size = 1) +
      labs(title = "Actual Bed Occupancy by Department",
           x = "Date", y = "Beds Occupied", color = "Department") +
      theme_minimal()
    ggplotly(p, tooltip = c("x", "y", "color"))
  })
  
  # Forecast plot (multiple departments)
  output$forecastPlot <- renderPlotly({
    req(input$departments)
    
    # Forecast for each selected department
    forecast_all <- lapply(input$departments, function(dep){
      data <- hospital_data %>%
        filter(department == dep,
               date >= input$date_range[1],
               date <= input$date_range[2]) %>%
        rename(ds = date, y = beds_occupied)
      m <- prophet(data)
      future <- make_future_dataframe(m, periods = input$forecast_days)
      forecast <- predict(m, future)
      forecast$department <- dep
      forecast
    })
    
    forecast_all <- bind_rows(forecast_all)
    
    p <- ggplot(forecast_all, aes(x = ds, y = yhat, color = department, fill = department)) +
      geom_line(size = 1) +
      geom_ribbon(aes(ymin = yhat_lower, ymax = yhat_upper), alpha = 0.2) +
      labs(title = "Forecasted Bed Occupancy by Department",
           x = "Date", y = "Beds Occupied", color = "Department", fill = "Department") +
      theme_minimal()
    
    ggplotly(p, tooltip = c("x", "y", "ymin", "ymax", "color"))
  })
  
  # Forecast table (combined departments)
  output$forecastTable <- renderTable({
    req(input$departments)
    
    forecast_all <- lapply(input$departments, function(dep){
      data <- hospital_data %>%
        filter(department == dep,
               date >= input$date_range[1],
               date <= input$date_range[2]) %>%
        rename(ds = date, y = beds_occupied)
      m <- prophet(data)
      future <- make_future_dataframe(m, periods = input$forecast_days)
      forecast <- predict(m, future)
      forecast$department <- dep
      forecast
    })
    
    forecast_all <- bind_rows(forecast_all)
    forecast_all %>% select(department, ds, yhat, yhat_lower, yhat_upper)
  })
}


shinyApp(ui = ui, server = server)
