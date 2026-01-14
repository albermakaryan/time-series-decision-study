# experiments/taskExperiment.R

library(shiny)
library(plotly)
library(ggplot2)

# UI module
scarce2_ui <- function(id) {
  ns <- NS(id)

  fluidRow(
    column(
      width = 8,
      # h3("This chart shows past exchange rates. Review it and choose your action", align = "center"),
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
scarce2_server <- function(id, main_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns


    set.seed(123)

    # ----------------------------
    # Parameters
    # ----------------------------
    n_hist <- 60
    n_fore <- 10
    start_value <- 100
    trend <- 0.22
    noise_sd <- 0.35

    # ----------------------------
    # Historical series
    # ----------------------------
    hist_values <- start_value +
      cumsum(trend + rnorm(n_hist, 0, noise_sd))

    hist_df <- data.frame(
      day = 1:n_hist,
      value = hist_values,
      type = "Historical"
    )

    # ----------------------------
    # Forecast with rare big spike
    # ----------------------------
    forecast_values <- tail(hist_values, 1) +
      cumsum(rnorm(n_fore, 0.15, 0.3))

    # add rare extreme event (overweighting)
    spike_day <- sample(3:(n_fore - 2), 1)
    forecast_values[spike_day] <- forecast_values[spike_day] + 8

    fore_df <- data.frame(
      day = (n_hist + 1):(n_hist + n_fore),
      value = forecast_values,
      type = "Forecast"
    )

    # ----------------------------
    # Combine
    # ----------------------------
    df <- rbind(hist_df, fore_df)

    # ----------------------------
    # Plot
    # ----------------------------


    # Render plotly graph
    output$ts_plot <- renderPlotly({
      p <- ggplot(df, aes(day, value, color = type)) +
        geom_line(size = 1.2) +
        geom_point(size = 1.6) +
        scale_color_manual(
          values = c("Historical" = "#2C73B8", "Forecast" = "#F39C12")
        ) +
        labs(
          title = "Daily Prices with Forecasts",
          x = " ",
          y = "Currency rate A/B",
          color = NULL
        ) +
        theme_minimal(base_size = 13) +
        theme(
          legend.position = "bottom",
          plot.title = element_text(face = "bold")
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
      main_data$action <- "HOLD"
      main_data$timestamp <- Sys.time()
    })
  })
}
