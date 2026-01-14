# experiments/taskExperiment.R

library(shiny)
library(plotly)
library(ggplot2)

forecast_boxes <- function(values) {
  fluidRow(
    lapply(values, function(v) {
      column(
        width = 4,
        div(
          style = "
            border: 2px solid #D9534F;
            border-radius: 14px;
            padding: 12px;
            text-align: center;
            font-size: 18px;
            font-weight: bold;
            color: #D9534F;
            margin-bottom: 10px;
          ",
          v
        )
      )
    })
  )
}


# UI module
framing_ui_2 <- function(id) {
  ns <- NS(id)

  fluidRow(
    column(
      width = 8,
      h3("This chart shows past exchange rates. Review it and choose your action", align = "center"),
      forecast_boxes(c(
        "-2% (7 days)",
        "-3% (8 days)",
        "-4% (2 days)"
      )),
      plotlyOutput(ns("ts_plot"))
    ),
    column(
      width = 3,
      br(), br(), br(), br(), br(), br(), br(), br(), br(), br(), br(),
      actionButton(ns("buy"), "BUY", width = "80%", style = "margin-bottom: 10px;", style = "background-color:#D9534F; color:white; font-weight:bold;border:none;margin-bottom:10px;"),
      br(), br(),
      actionButton(ns("sell"), "SELL", width = "80%", style = "margin-bottom: 10px;", style = "background-color:#00A651;color:white;font-weight:bold;"),
      br(), br(),
      actionButton(ns("hold"), "HOLD", width = "80%")
    )
  )
}

# Server module
framing_server_2 <- function(id, main_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns


    # Set seed for reproducibility
    set.seed(123)

    # Parameters
    n_points <- 40 # length of time series
    start_value <- 100 # starting value
    trend <- 0.3 # small upward trend per step
    noise_sd <- 1 # standard deviation of random noise

    # Generate synthetic time series
    ts <- numeric(n_points)
    ts[1] <- start_value

    for (t in 2:n_points) {
      ts[t] <- ts[t - 1] + trend + rnorm(1, mean = 0, sd = noise_sd)
    }

    # # Add optional spike for bias (anchoring, etc.)
    # ts[spike_index] <- ts[spike_index] + spike_value
    b <- as.Date(Sys.Date():(Sys.Date() - n_points + 1), origin = "1970-01-01")
    # Create data frame for ggplot
    df <- data.frame(
      Day = b,
      Value = rev(ts)
    )

    # -----------------------------
    # Detect rises/drops (window = 3 days)
    # -----------------------------
    window <- 5
    segments <- data.frame()

    for (i in 1:(n_points - window)) {
      start_val <- ts[i]
      end_val <- ts[i + window]
      pct_change <- (end_val - start_val) / start_val * 100

      segments <- rbind(
        segments,
        data.frame(
          idx_start = i,
          idx_end   = i + window,
          pct       = pct_change
        )
      )
    }

    # Top segments
    top_rises <- segments %>%
      arrange(desc(pct)) %>%
      slice(c(1, 2))
    # top_drops  <- segments %>% arrange(pct) %>% slice(1:3)

    top_drops <- data.frame(
      idx_start = length(ts) - c(8, 18, 29) + 1,
      idx_end = length(ts) - c(12, 27, 30) + 1, pct = c(2, 4, 1)
    )



    # Combine segments to plot
    highlights <- bind_rows(
      # top_rises %>% mutate(type = "rise"),
      top_drops %>% mutate(type = "drop")
    )

    # -----------------------------
    # Prepare highlight rectangles
    # -----------------------------
    rectangles <- highlights %>%
      mutate(
        xmin = df$Day[idx_start],
        xmax = df$Day[idx_end],
        ymin = pmin(df$Value[idx_start], df$Value[idx_end]) - 10,
        ymax = pmax(df$Value[idx_start], df$Value[idx_end]) + 10,
        fill = ifelse(type == "rise", "green", "red")
      )

    # -----------------------------
    # Prepare percentage boxes
    # -----------------------------
    # boxes <- highlights %>%
    #   mutate(
    #     label = sprintf("%.1f%%", pct),
    #     xpos  = min(df$Day) + (row_number() - 1) * 4,  # spread boxes horizontally
    #     ypos  = max(df$Value) + 3,
    #     color = ifelse(type == "rise", "darkgreen", "darkred")
    #   )

    # -----------------------------
    # Final Plot
    # -----------------------------
    # Render plotly graph
    output$ts_plot <- renderPlotly({
      p <- ggplot(df, aes(x = Day, y = Value)) +
        geom_rect(
          data = rectangles,
          aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill),
          alpha = 0.25, inherit.aes = FALSE
        ) +
        geom_line(color = "steelblue", size = 1.2) +
        geom_point(color = "steelblue", size = 2) +
        #
        # geom_label(data = boxes,
        #            aes(x = xpos, y = ypos, label = label, color = color),
        #            size = 5, label.size = 0.3, fill = "white") +
        #
        scale_fill_identity() +
        scale_color_identity() +
        theme_minimal(base_size = 14) +
        labs(
          title = " ",
          x = " ",
          y = "Currency rate A/B",
        ) +
        theme(
          plot.title = element_text(hjust = 0.5, face = "bold"),
          axis.title = element_text(face = "bold"), legend.position = "none"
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
