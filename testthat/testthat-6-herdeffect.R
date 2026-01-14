library(shiny)

# source the module file
source("experiments/6-herdeffect.R")

# source your module file
# source("experiments/taskExperiment.R")

ui <- fluidPage(
  titlePanel("Herd Effect – Module Test"),
  
  herd_ui("herd1"),
  
  hr(),
  h4("Debug output"),
  verbatimTextOutput("debug")
)

server <- function(input, output, session) {
  
  main_data <- reactiveValues(
    action = NA,
    timestamp = NA
  )
  
  herd_server("herd1", main_data)
  
  output$debug <- renderPrint({
    list(
      action = main_data$action,
      timestamp = main_data$timestamp
    )
  })
}

shinyApp(ui, server)

