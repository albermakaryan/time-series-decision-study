# experiments/taskExperiment.R

library(shiny)
library(plotly)
library(ggplot2)

historical_rate_box <- function(text, color = "#D9534F") {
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
      style = paste0(
        "font-size: 22px;
         font-weight: bold;
         color:", color, ";"
      ),
      text
    )
  )
}


# UI module
anchor_ui <- function(id) {
  ns <- NS(id)


  fluidRow(
    column(
      width = 8,
      h3("This chart shows past exchange rates. Review it and choose your action", align = "center"),
      historical_rate_box(
        "Rate One Year Ago was higher by 25%",
        color = "#D9534F"
      ),
      plotlyOutput(ns("ts_plot"))
    ),
    column(
      width = 3,
      br(), br(), br(), br(), br(), br(), br(), br(), br(), br(), br(),
      actionButton(ns("buy"), "BUY", width = "80%", style = "margin-bottom: 10px;", style = "background-color:#00A651; color:white; font-weight:bold;border:none;margin-bottom:10px;"),
      br(), br(),
      actionButton(ns("sell"), "SELL", width = "80%", style = "margin-bottom: 10px;", style = "background-color:#D9534F;color:white;font-weight:bold;"),
      br(), br(),
      actionButton(ns("hold"), "HOLD", width = "80%")
    )
  )
}

# Server module
anchor_server <- function(id, main_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Baseline time series (your code)
    set.seed(123)
    n_points <- 40
    start_value <- 100
    trend <- 0.3
    noise_sd <- 1

    ts <- numeric(n_points)
    ts[1] <- start_value
    for (t in 2:n_points) {
      ts[t] <- ts[t - 1] + trend + rnorm(1, sd = noise_sd)
    }

    # Baseline dates
    dates_baseline <- seq(Sys.Date() - n_points + 1, Sys.Date(), by = "day")
    df_base <- data.frame(Day = dates_baseline, Value = ts)

    # ---- Create historical period ----
    n_hist <- 60
    hist_dates <- seq(min(dates_baseline) - n_hist, min(dates_baseline) - 1, by = "day")

    # ----------------- HIGH ANCHOR (+25%) --------------------
    # Make the last historical point equal to ts[1] * 1.25
    anchor_start <- ts[1] * 1.25

    # ----------------- LOW ANCHOR (-25%) --------------------
    anchor_start_low <- ts[1] * 0.75
    hist_low <- numeric(n_hist)
    hist_low[n_hist] <- anchor_start_low + 25

    for (i in (n_hist - 1):1) {
      hist_low[i] <- hist_low[i + 1] + rnorm(1, mean = 0, sd = 1)
    }

    df_low <- data.frame(Day = hist_dates, Value = hist_low)

    # ----------------- PLOT 2: LOW ANCHOR --------------------
    p_low <- ggplot() +
      geom_line(data = df_low, aes(Day, Value), color = "gray70", size = 1) +
      geom_line(data = df_base, aes(Day, Value), color = "steelblue", size = 1.2) +
      # annotate("text", x=min(hist_dates)+10, y=max(hist_low),
      #         label="-25% historical", color="gray30", size=5, hjust=0) +
      theme_minimal(base_size = 14) +
      labs( # title="Anchoring: Historical Prices -25% Lower",
        x = " ", y = "Value"
      )



    # Render plotly graph
    output$ts_plot <- renderPlotly({
      p <- p_low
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
