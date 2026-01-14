demographics_ui <- function(id) {
  ns <- NS(id)

  tagList(
    h3("Please tell us a bit about yourself"),
    helpText("Answer the following questions honestly. Your responses are anonymous. Please note that you cannot go back to previous questions once you proceed."),
    selectInput(
      ns("age"),
      "Age",
      choices = c(
        "18-24",
        "25-34",
        "35-44",
        "45-54",
        "55-64",
        "65+"
      ),
      selected = NULL
    ),
    selectInput(
      ns("gender"),
      "Gender",
      choices = c(
        "Prefer not to say",
        "Female",
        "Male"
      )
    ),
    selectInput(
      ns("education"),
      "Highest level of education",
      choices = c(
        "High school",
        "Bachelor’s",
        "Master’s",
        "PhD",
        "Other"
      )
    ),
    selectInput(
      ns("field"),
      "Field of study / major",
      choices = c(
        "STEM",
        "Business / Economics",
        "Social Sciences",
        "Arts / Humanities",
        "Other"
      )
    ),
    selectInput(
      ns("employment"),
      "Current employment status",
      choices = c(
        "Employed full-time",
        "Part-time",
        "Student",
        "Unemployed",
        "Retired"
      )
    )
  )
}

demographics_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    reactive({
      list(
        age = input$age,
        gender = input$gender,
        education = input$education,
        field = input$field,
        employment = input$employment
      )
    })
  })
}
