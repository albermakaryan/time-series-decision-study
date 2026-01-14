library(shiny)

# source the module file
source("experiments/1-decoyyes.R")

ui <- fluidPage(
  h2("Decoy2"),
  decoyYes_ui("task1"),
  verbatimTextOutput("debug")
)

server <- function(input, output, session) {
  
  # simple reactiveValues to store result
  main_data <- reactiveValues(
    action = NA,
    timestamp = NA
  )
  
  # call module
  decoyYes_server("task1", main_data)
  
  # show what is recorded
  output$debug <- renderPrint({
    list(
      action = main_data$action,
      timestamp = main_data$timestamp
    )
  })
}

shinyApp(ui, server)
