screening_ui <- function(id) {
  ns <- NS(id)

  tagList(
    # h3("Screening and Behavioral Profile"),
    prettyRadioButtons(
      ns("investment_exp"),
      "Have you ever made an investment in stocks, currencies, or other financial instruments?",
      choices = c("No", "Yes"),
      inline = TRUE
    ),
    conditionalPanel(
      condition = sprintf("input['%s'] == 'Yes'", ns("investment_exp")),
      numericInput(
        ns("years_investing"),
        "Approximate years of investing experience",
        value = NA,
        min = 0,
        max = 60
      )
    ),
    sliderInput(
      ns("chart_comfort"),
      "How comfortable are you reading financial charts?",
      min = 1, max = 5, value = 3,
      step = 1
    ),
    helpText("0 = Not comfortable at all, 5 = Very comfortable"),
    prettyRadioButtons(
      ns("platform_exp"),
      "Do you have experience using trading platforms or financial dashboards?",
      choices = c("No", "Yes"),
      inline = TRUE
    ),
    sliderInput(
      ns("risk_tolerance"),
      "How would you describe your risk tolerance in financial decisions?",
      min = 1, max = 5, value = 3,
      step = 1
    ),
    helpText("0 = Very risk-averse, 5 = Very risk-seeking"),
    selectInput(
      ns("news_frequency"),
      "How often do you check financial news or market updates?",
      choices = c(
        "Daily",
        "Weekly",
        "Monthly",
        "Rarely",
        "Never"
      )
    ),
    sliderInput(
      ns("quick_decisions"),
      "I prefer making quick decisions rather than deliberating",
      min = 1, max = 5, value = 3,
      step = 1
    )
  )
}

screening_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    reactive({
      list(
        investment_exp = input$investment_exp,
        years_investing = ifelse(
          input$investment_exp == "Yes",
          input$years_investing,
          NA
        ),
        chart_comfort = input$chart_comfort,
        platform_exp = input$platform_exp,
        risk_tolerance = input$risk_tolerance,
        news_frequency = input$news_frequency,
        quick_decisions = input$quick_decisions
      )
    })
  })
}
