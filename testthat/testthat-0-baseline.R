library(shiny)

# source the module file
source("experiments/baseline.R")

ui <- fluidPage(
  h2("Baseline experiment – test"),
  taskExperiment_ui("task1"),
  verbatimTextOutput("debug")
)

server <- function(input, output, session) {
  
  # simple reactiveValues to store result
  main_data <- reactiveValues(
    action = NA,
    timestamp = NA
  )
  
  # call module
  taskExperiment_server("task1", main_data)
  
  # show what is recorded
  output$debug <- renderPrint({
    list(
      action = main_data$action,
      timestamp = main_data$timestamp
    )
  })
}

shinyApp(ui, server)
