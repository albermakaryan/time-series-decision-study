# experiments/taskExperiment.R

library(shiny)
library(plotly)
library(ggplot2)

# UI module
middle_ui <- function(id) {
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
middle_server <- function(id, main_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns


    # Parameters
    n_points <- 30 # historical length
    start_value <- 100 # starting price
    trend <- 0.3 # historical upward drift
    noise_sd <- 1 # historical noise

    # Generate historical series
    ts <- numeric(n_points)
    ts[1] <- start_value

    for (t in 2:n_points) {
      ts[t] <- ts[t - 1] + trend + rnorm(1, mean = 0, sd = noise_sd)
    }

    # Historical dates
    dates_hist <- seq(Sys.Date() - n_points + 1, Sys.Date(), by = "day")

    df_hist <- data.frame(
      Day = dates_hist,
      Value = ts,
      Type = "Historical"
    )


    ### --- 2. Forecast Window for 10 Days (Models 1, 2, 3) ---

    forecast_horizon <- 10
    start_forecast <- tail(ts, 1)

    # Model 1: Optimistic (strong increase)
    model1_trend <- 0.8
    model1_noise <- 0.7

    model1 <- numeric(forecast_horizon)
    model1[1] <- start_forecast + model1_trend
    for (i in 2:forecast_horizon) {
      model1[i] <- model1[i - 1] + model1_trend + rnorm(1, 0, model1_noise)
    }

    # Model 2: Pessimistic (decline)
    model2_trend <- -0.5
    model2_noise <- 0.7

    model2 <- numeric(forecast_horizon)
    model2[1] <- start_forecast + model2_trend
    for (i in 2:forecast_horizon) {
      model2[i] <- model2[i - 1] + model2_trend + rnorm(1, 0, model2_noise)
    }

    # Model 3: Compromise (mild increase, moderate noise)
    model3_trend <- 0.2
    model3_noise <- 0.5

    model3 <- numeric(forecast_horizon)
    model3[1] <- start_forecast + model3_trend
    for (i in 2:forecast_horizon) {
      model3[i] <- model3[i - 1] + model3_trend + rnorm(1, 0, model3_noise)
    }


    ### --- 3. Combine into Data Frame ---

    dates_forecast <- seq(Sys.Date() + 1, Sys.Date() + forecast_horizon, by = "day")

    df_forecast <- rbind(
      data.frame(Day = dates_forecast, Value = model1, Type = "Model 1 (Optimistic)"),
      data.frame(Day = dates_forecast, Value = model2, Type = "Model 2 (Pessimistic)"),
      data.frame(Day = dates_forecast, Value = model3, Type = "Model 3 (Compromise)")
    )

    df_all <- rbind(df_hist, df_forecast)


    ### --- 4. Neutral Plot (No Red/Green, No Emotive Colors) ---


    # Render plotly graph
    output$ts_plot <- renderPlotly({
      p <- ggplot(df_all, aes(x = Day, y = Value, group = Type)) +
        geom_line(aes(linetype = Type), size = 1) +
        geom_point(aes(shape = Type), size = 2) +
        scale_linetype_manual(values = c("solid", "dotted", "dashed", "twodash")) +
        scale_shape_manual(values = c(16, 17, 15, 18)) +
        scale_color_manual(values = c(
          "steelblue",
          "grey",
          "gray50",
          "gray30"
        )) +
        theme_minimal(base_size = 14) +
        labs(
          title = "Daily Prices with Forecasts of three different models",
          x = " ",
          y = "Currency rate A/B",
          linetype = "Series",
          shape = "Series"
        ) +
        theme(
          plot.title = element_text(hjust = 0.5, face = "bold"),
          plot.subtitle = element_text(hjust = 0.5),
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
