post_ui <- function(id) {
  ns <- NS(id)
  column(
    width = 6, offset = 3,
    tagList(
      # h3("Post-Experiment Questions"),
      prettyRadioButtons(
        ns("time_pressure"),
        "Did you feel time pressure in some rounds?",
        choices = c("Yes", "No"),
        inline = TRUE
      ),
      checkboxGroupInput(
        ns("justification"),
        "What influenced you decisions most?",
        choices = c(
          "Past trend in the chart" = "trend",
          "My intuition / gut feeling" = "intuition",
          "Prediction about future movement" = "prediction",
          "Random / guessing" = "random"
        )
      ),
      p(
        strong("Please indicate how much you agree with the following statements about the AI system used during the task.")
      ),
      helpText("1 = Strongly disagree, 7 = Strongly agree"),
      sliderInput(
        ns("ai_trust"),
        "I trusted the AI recommendations during the task.",
        min = 1, max = 7, value = 4, step = 1,
        ticks = FALSE
      ),
      sliderInput(
        ns("ai_predictable"),
        "The AI behaved in a predictable and consistent way.",
        min = 1, max = 7, value = 4, step = 1,
        ticks = FALSE
      ),
      sliderInput(
        ns("ai_comfort"),
        "I felt comfortable relying on the AI while making decisions.",
        min = 1, max = 7, value = 4, step = 1,
        ticks = FALSE
      )
    )
  )
}

post_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    reactive({
      list(
        time_pressure = input$time_pressure,
        justification = paste(input$justification, collapse = ";"),
        ai_trust = input$ai_trust,
        ai_predictable = input$ai_predictable,
        ai_comfort = input$ai_comfort
      )
    })
  })
}
