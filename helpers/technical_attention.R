technical_ui <- function(id) {
  ns <- NS(id)

  tagList(
    h3("Technical and Attention Check"),

    # selectInput(
    #  ns("device"),
    #  "What device are you using to complete this experiment?",
    #  choices = c(
    #    "Desktop",
    #    "Laptop",
    #    "Tablet",
    #      "Smartphone"
    #    )
    #  ),

    # sliderInput(
    #    ns("chart_familiarity"),
    #    "How familiar are you with interactive charts (e.g., hover effects, zoom)?",
    #    min = 1, max = 5, value = 3,
    #    step = 1
    #  ),

    # radioButtons(
    #  ns("attention_hold"),
    #  "To ensure you are paying attention, please select HOLD in this round regardless of the chart.",
    #  choices = c("BUY", "SELL", "HOLD"),
    #  inline = TRUE
    # ),

    # numericInput(
    #  ns("probability_check"),
    #  "If the chance of winning is 1 out of 20, what is the percent chance?",
    #  value = NA,
    #  min = 0,
    #  max = 100
    # ),

    radioButtons(
      ns("ui_check"),
      "If you are testing the survey, click the grey circle on the left.",
      choices = c("Grey circle (left)", "Blue circle (right)"),
      inline = TRUE
    ),
    numericInput(
      ns("price_drop"),
      "If a stock price is 100 and drops by 10%, what is the price?",
      value = NA,
      min = 0
    )
  )
}

technical_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    reactive({
      list(
        device = input$device,
        chart_familiarity = input$chart_familiarity,
        attention_hold = input$attention_hold,
        probability_check = input$probability_check,
        ui_check = input$ui_check,
        price_drop = input$price_drop
      )
    })
  })
}
