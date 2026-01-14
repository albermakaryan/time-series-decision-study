library(shiny)
library(plotly)
library(ggplot2)
library(httr)
library(jsonlite)

# --- Your module files ---
source("experiments/8-middleAndNeutralAI.R") # make sure middleAI_ui/server are loaded

# Minimal Shiny app
ui <- fluidPage(
  titlePanel("MiddleAI Module Test"),
  middleAI_ui("testAI")
)

server <- function(input, output, session) {
  # reactiveValues to collect user choices
  main_data <- reactiveValues(action = NULL, timestamp = NULL)
  
  # call your module
  middleAI_server("testAI", main_data)
  
  # observe actions for testing
  observe({
    cat("Current action:", main_data$action, "\n")
    cat("Timestamp:", main_data$timestamp, "\n")
  })
}

shinyApp(ui, server)
