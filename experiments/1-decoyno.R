# experiments/taskExperiment.R
library(ggplot2)
library(dplyr)
library(tidyr)
# UI module
decoyNo_ui <- function(id) {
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
decoyNo_server <- function(id, main_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # Set seed for reproducibility
    set.seed(1234)
    # -------------------------
    # Main synthetic series
    # -------------------------
    n_points <- 30 # length of time series
    start_value <- 100 # starting value
    trend <- 0.3 # small upward trend per step
    noise_sd <- 1 # standard deviation of random noise

    # Generate main time series
    ts <- numeric(n_points)
    ts[1] <- start_value
    for (t in 2:n_points) {
      ts[t] <- ts[t - 1] + trend + rnorm(1, mean = 0, sd = noise_sd)
    }

    # Dates
    b <- as.Date(Sys.Date():(Sys.Date() - n_points + 1), origin = "1970-01-01")

    # Main series data frame
    df_main <- data.frame(
      Day = rev(b),
      Series = "Main",
      Value = ts
    )

    # -------------------------
    # Predictions (forecast)
    # -------------------------
    n_forecast <- 10 # number of future days
    last_value <- ts[n_points]

    # Model 1: strong increase (BUY-favorable)
    set.seed(123)
    model1 <- last_value + cumsum(rep(0.5, n_forecast) + rnorm(n_forecast, 0, 0.5))

    # Model 2: slight decrease (Decoy)
    set.seed(456)
    model3 <- last_value + cumsum(rep(-0.3, n_forecast) + rnorm(n_forecast, 0, 0.5))

    set.seed(789)
    model2 <- last_value - 0.5 + cumsum(rep(0.4, n_forecast) + rnorm(n_forecast, 0, 0.5))

    # Forecast dates
    forecast_days <- seq(from = max(df_main$Day) + 1, by = "day", length.out = n_forecast)

    # Forecast data frames
    # Connect last historical point with first forecast
    df_model1 <- bind_rows(
      data.frame(Day = max(df_main$Day), Series = "Model 1", Value = ts[n_points]),
      data.frame(Day = forecast_days, Series = "Model 1", Value = model1)
    )

    df_model2 <- bind_rows(
      data.frame(Day = max(df_main$Day), Series = "Model 2", Value = ts[n_points]),
      data.frame(Day = forecast_days, Series = "Model 2", Value = model2)
    )

    df_model3 <- bind_rows(
      data.frame(Day = max(df_main$Day), Series = "Model 3", Value = ts[n_points]),
      data.frame(Day = forecast_days, Series = "Model 3", Value = model3)
    )

    # -------------------------
    # Combine all for plotting
    # -------------------------

    df_all <- bind_rows(df_main, df_model1, df_model2, df_model3)



    # Render plotly graph
    output$ts_plot <- renderPlotly({
      p <- ggplot() +
        # Historical series
        geom_line(data = df_all, aes(x = Day, y = Value, color = Series), size = 1.2) +
        geom_point(data = df_all, aes(x = Day, y = Value, color = Series), size = 2) +

        # Forecast series with confidence bands
        # geom_line(data = df_model1, aes(x = Day, y = Value, color = Series), size = 1.2) +

        geom_line(data = df_model2, aes(x = Day, y = Value, color = Series), size = 1.2) +
        geom_line(data = df_model3, aes(x = Day, y = Value, color = Series), size = 1.2) +
        scale_color_manual(values = c(
          "Main" = "steelblue",
          # "Model 1" = "grey",
          "Model 2" = "gray50",
          "Model 3" = "gray30"
        )) +
        labs(
          title = "Daily Prices with Forecasts of two different models",
          x = " ",
          y = "Currency rate A/B",
          color = "Series"
        ) +
        theme_minimal(base_size = 14) +
        theme(
          plot.title = element_text(hjust = 0.5, face = "bold"),
          axis.title = element_text(face = "bold"),
          legend.position = "none"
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
