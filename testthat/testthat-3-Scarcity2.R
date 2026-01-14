library(shiny)

# source the module file
source("experiments/3-Scarcity2.R")

ui <- fluidPage(
  h2("Baseline experiment – test"),
  scarce2_ui("task1"),
  verbatimTextOutput("debug")
)

server <- function(input, output, session) {
  
  # simple reactiveValues to store result
  main_data <- reactiveValues(
    action = NA,
    timestamp = NA
  )
  
  # call module
  scarce2_server("task1", main_data)
  
  # show what is recorded
  output$debug <- renderPrint({
    list(
      action = main_data$action,
      timestamp = main_data$timestamp
    )
  })
}

shinyApp(ui, server)
