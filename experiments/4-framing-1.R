# experiments/taskExperiment.R

library(shiny)
library(plotly)
library(ggplot2)
# source("ConfidenceModal.R")

framing_box <- function(title, message, color = "#1AAA55") {
  div(
    style = "
      border: 2px solid #000;
      border-radius: 18px;
      padding: 20px;
      text-align: center;
      margin-bottom: 15px;
      background-color: #fff;
    ",
    div(
      style = "font-size: 20px; color: #9E9E9E; margin-bottom: 10px;",
      title
    ),
    div(
      style = paste0(
        "font-size: 26px; font-weight: bold; color:", color, ";"
      ),
      message
    )
  )
}


# UI module
framing_ui_1 <- function(id) {
  ns <- NS(id)

  fluidRow(
    column(
      width = 8,
      h3("This chart shows past exchange rates. Review it and choose your action", align = "center"),
      framing_box(
        title = "7-Day Prediction",
        message = "70% chance of growth",
        color = "#00A651"
      ),
      plotlyOutput(ns("ts_plot"))
    ),
    column(
      width = 3,
      br(), br(), br(), br(), br(), br(), br(), br(), br(), br(), br(), br(), br(),
      actionButton(ns("buy"), "BUY", width = "80%", style = "margin-bottom: 10px;", style = "background-color:#00A651; color:white; font-weight:bold;border:none;margin-bottom:10px;"),
      br(), br(),
      actionButton(ns("sell"), "SELL", width = "80%", style = "margin-bottom: 10px;", style = "background-color:#D9534F;color:white;font-weight:bold;"),
      br(), br(),
      actionButton(ns("hold"), "HOLD", width = "80%")
    )
  )
}

# Server module
framing_server_1 <- function(id, rv) {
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


    # rv <- reactiveValues(
    #  action = NULL,
    #  timestamp = NULL,
    #  confidence = NA,
    #  confidence_time = NA,
    #  answered = FALSE
    # )


    # Record clicks
    observeEvent(input$buy, {
      rv$action <- "BUY"
      rv$timestamp <- Sys.time()
      show_confidence_modal(ns)
    })

    observeEvent(input$hold, {
      rv$action <- "HOLD"
      rv$timestamp <- Sys.time()
      show_confidence_modal(ns)
    })

    observeEvent(input$sell, {
      rv$action <- "SELL"
      rv$timestamp <- Sys.time()
      show_confidence_modal(ns)
    })

    observeEvent(input$confirm_confidence, {
      rv$confidence <- input$confidence
      removeModal()

      # optional: trigger auto-next or continue trial
      #  rv$answered <- TRUE
    })
  })
}
