# experiments/taskInstruction.R

library(shiny)

# UI module for Task Instruction
taskInstruction_ui <- function(id) {
  ns <- NS(id)

  tagList(
    h3("Task Instructions and Guidance", align = "center"),
    p("You are investing in a portfolio consisting of two currencies. Your goal is to maximize your total portfolio value."),
    p("In each round, you can choose one action: BUY MORE Currency A, SELL Currency A, or HOLD your current position."),
    p("You will be shown graphs both with forecasts and without forecasts. Imagine this is your real retirement savings."),
    p("Please review the information presented and make the choice that you think best improves your portfolio."),
    p("There is no hidden information or external data influencing the task. Everything you need for decision-making is fully shown in the graphs you see."),
    p("The top 10% of performers will be featured on a (anonymous) leaderboard.")
  )
}

# Server module (optional, for now no server logic)
taskInstruction_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # No reactive values needed for static instruction page
  })
}
