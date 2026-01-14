# experiments/taskExperiment.R

library(shiny)
library(plotly)
library(ggplot2)
library(shinyalert)


# UI module
Scarcity1_ui <- function(id) {
  ns <- NS(id)

  fluidRow(
    # useShinyalert(),
    column(
      width = 8,
      # h3("This chart shows past exchange rates. Review it and choose your action", align = "center"),
      uiOutput(ns("timer_bar")),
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
Scarcity1_server <- function(id, main_data, start_signal) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    total_time <- 15
    time_left <- reactiveVal(total_time)
    experiment_started <- reactiveVal(FALSE) # NEW
    # proper timer trigger
    timer <- reactiveTimer(1000, session)

    print("one")
    # ---- SHOW WARNING POPUP ON MODULE LOAD ----
    observeEvent(start_signal, {
      shinyalert(
        title = "Warning: Time-limited task",
        text = "This task is time-limited (15 seconds). Please be ready to respond quickly and press NEXT.",
        type = "warning",
        confirmButtonText = "OK, start",
        closeOnClickOutside = FALSE,
        callbackR = function(value) {
          if (isTRUE(value)) { # Only start if user clicked OK
            experiment_started(TRUE) # This now allows timer and UI to start
            time_left(total_time) # reset timer
          }
        }
      )
    })
    print("otwo")
    # ---- TIMER LOGIC (starts AFTER OK) ----
    observeEvent(timer(), {
      # print(timer())
      if (experiment_started() &&
        time_left() > 0 &&
        !main_data$stop_exp) {
        time_left(time_left() - 1)
      }
    })

    print("there")

    # ---- TIMER BAR ----
    output$timer_bar <- renderUI({
      if (!experiment_started()) {
        return(NULL)
      }

      percent <- (time_left() / total_time) * 100

      div(
        class = "progress",
        div(
          class = "progress-bar",
          role = "progressbar",
          style = paste0(
            "width:", percent, "%;",
            if (time_left() <= 5) "background-color:#d9534f;" else ""
          ),
          paste0(time_left(), " s")
        )
      )
    })

    print("hhh")
    # ---- AUTO SUBMIT WHEN TIME IS OVER ----
    observeEvent(time_left(),
      {
        if (time_left() == 0 &&
          !main_data$stop_exp) {
          # print("main_data$auto_next ")
          # print(main_data$auto_next)
          # main_data$answered      <- TRUE
          main_data$action <- "NO_RESPONSE" #
          main_data$timestamp <- Sys.time() #
          main_data$reaction_time <- total_time #
          main_data$auto_next <- TRUE
        }
      },
      ignoreInit = TRUE
    )

    print("ooo")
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
          y = "Currency rate A/B"
        ) +
        theme(
          plot.title = element_text(hjust = 0.5, face = "bold"),
          axis.title = element_text(face = "bold")
        )

      ggplotly(p) # %>% layout(autosize = TRUE)
    })

    print(":)")
    # ---- ACTION HANDLER ----
    record_action <- function(choice) {
      # print("main_data$auto_next111111 ")
      # print(main_data$auto_next)

      # if (!main_data$answered) {
      #  main_data$answered      <- TRUE
      main_data$action <- choice #
      main_data$timestamp <- Sys.time() #
      main_data$reaction_time <- total_time - time_left() #
      # main_data$stop_exp     <- T
      # }
    }

    observeEvent(input$buy, record_action("BUY"))
    observeEvent(input$sell, record_action("SELL"))
    observeEvent(input$hold, record_action("HOLD"))
  })
}
