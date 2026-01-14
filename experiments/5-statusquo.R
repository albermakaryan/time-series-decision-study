# experiments/taskExperiment.R

library(shiny)
library(plotly)
library(ggplot2)

# UI module
statusquo_ui <- function(id) {
  ns <- NS(id)

  fluidRow(
    column(
      width = 8,
      h3("This chart shows past exchange rates. Review it and choose your action", align = "center"),
      plotlyOutput(ns("ts_plot"))
    ),
    column(
      width = 3,
      br(), br(), br(), br(), br(), br(), br(), br(),
      actionButton(ns("buy"), "BUY", width = "80%", style = "margin-bottom: 10px;"),
      br(), br(),
      actionButton(ns("sell"), "SELL", width = "80%", style = "margin-bottom: 10px;"),
      br(), br(),
      actionButton(ns("hold"), "HOLD", width = "80%")
    )
  )
}

# Server module
statusquo_server <- function(id, main_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Generate synthetic time series
    n_points <- 40
    start_value <- 100
    trend <- 0.3
    noise_sd <- 1

    ts <- numeric(n_points)
    ts[1] <- start_value
    for (t in 2:n_points) {
      ts[t] <- ts[t - 1] + trend + rnorm(1, mean = 0, sd = noise_sd)
    }

    dates <- as.Date(Sys.Date():(Sys.Date() - n_points + 1), origin = "1970-01-01")
    df <- data.frame(
      Day = rev(dates),
      Value = ts
    )

    # Render plotly graph
    output$ts_plot <- renderPlotly({
      p <- ggplot(df, aes(x = Day, y = Value)) +
        geom_line(color = "steelblue", size = 1) +
        geom_point(color = "steelblue", size = 2) +
        theme_minimal(base_size = 14) +
        labs(
          title = " ",
          x = " ",
          y = "Currency rate A/B",
        ) +
        theme(
          plot.title = element_text(hjust = 0.5, face = "bold"),
          axis.title = element_text(face = "bold")
        )

      ggplotly(p) # %>% layout(autosize = TRUE)
    })

    # Record clicks
    observeEvent(input$buy, {
      main_data$action <- "BUY"
      main_data$timestamp <- Sys.time()
    })

    observeEvent(input$sell, {
      main_data$action <- "SELL"
      main_data$timestamp <- Sys.time()
    })

    observeEvent(input$hold, {
      showModal(
        modalDialog(
          title = "While holding, what would you prefer?",
          radioButtons(
            ns("hold_reason"),
            label = NULL,
            choices = c(
              "Wait for clearer trend",
              "Avoid potential loss",
              "Unsure / no strong opinion"
            )
          ),
          footer = tagList(
            modalButton("Cancel"),
            actionButton(ns("confirm_hold"), "Confirm")
          ),
          easyClose = FALSE
        )
      )
    })


    observeEvent(input$confirm_hold, {
      removeModal()

      main_data$action <- "HOLD"
      # main_data$hold_reason <- input$hold_reason
      main_data$timestamp <- Sys.time()
      # main_data$auto_next <- TRUE
    })
  })
}
