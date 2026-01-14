library(shiny)
library(shinyjs)


# --- Your module files ---
source("experiments/3-Scarcity1.R") # make sure middleAI_ui/server are loaded


# --- MAIN APP ---
ui <- fluidPage(
  useShinyjs(),  # required for shinyjs
  titlePanel("Scarcity Test Module"),
  
  uiOutput("page_ui"),
  br(),
  actionButton("next1", "Next", width = "100%")
)

server <- function(input, output, session) {
  
  scarcity1_data <- reactiveValues(
    answered = FALSE,
    action = NA,
    timestamp = NA,
    reaction_time = NA,
    auto_next = FALSE
  )
  
  start_scarcity <- reactiveVal(FALSE)
  
  output$page_ui <- renderUI({
    Scarcity1_ui("scar1")
  })
  
  
  
  # ---- CLICK NEXT TO START EXPERIMENT ----
  observeEvent(T, {
    Scarcity1_server("scar1", scarcity1_data, start_signal = T)
    #scarcity1_data$answered <- FALSE
    scarcity1_data$auto_next <- FALSE
    start_scarcity(TRUE)
  })
  
  observeEvent(scarcity1_data$auto_next, {
    if (isTRUE(scarcity1_data$auto_next)) {
      showNotification("Auto-advancing to next step", type = "message")
      shinyjs::click("next1")
    }
  }, ignoreInit = TRUE)
  
  # ---- DEBUG ----
  observe({
    print(scarcity1_data$action)
    print(scarcity1_data$reaction_time)
  })
}

shinyApp(ui, server)
