# experiments/taskExperiment.R

library(shiny)
library(plotly)
library(ggplot2)
library(httr)
library(jsonlite)
library(shinyjs)
library(shinycssloaders)



# UI module
middleAI_ui <- function(id) {
  ns <- NS(id)

  fluidRow(
    useShinyjs(),
    column(
      width = 6,
      # h3("This chart shows past exchange rates. Review it and choose your action", align = "center"),
      plotlyOutput(ns("ts_plot"))
    ),
    column(
      width = 2,
      br(), br(), br(), br(), br(), br(), br(), br(),
      actionButton(ns("buy"), "BUY", width = "80%", style = "margin-bottom: 10px;"),
      br(), br(),
      actionButton(ns("sell"), "SELL", width = "80%", style = "margin-bottom: 10px;"),
      br(), br(),
      actionButton(ns("hold"), "HOLD", width = "80%")
    ),
    column(
      width = 4,
      hr(),
      h4("AI Assistant"),
      textAreaInput(
        ns("ai_question"),
        NULL,
        placeholder = "Ask the AI about the chart...",
        rows = 4
      ),
      actionButton(ns("ask_ai"), "Ask AI (max 3 requests)", width = "100%"),
      br(), br(),
      div(
        style = "border:1px solid #ddd; padding:8px; height:150px; overflow-y:auto;",
        withSpinner(htmlOutput(ns("ai_response")), type = 4)
      ),
      hr()
    )
  )
}

# Server module
middleAI_server <- function(id, main_data) {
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


    # Save AI chat logs
    print("working 1")
    rv_ai <- reactiveValues(
      chat_log = data.frame(
        time = as.POSIXct(character()),
        user_message = character(),
        ai_response = character(),
        stringsAsFactors = FALSE
      ),
      ai_count = 0
    )

    ai_chat_json <- reactiveValues()

    print("working 2")
    observeEvent(input$ask_ai, {
      print("working 3")
      req(input$ai_question)
      print(Sys.getenv("OPENAI_API_KEY"))

      response <- POST(
        "https://api.openai.com/v1/chat/completions",
        add_headers(
          Authorization = paste("Bearer", Sys.getenv("OPENAI_API_KEY")),
          `Content-Type` = "application/json"
        ),
        body = toJSON(list(
          model = "gpt-4o-mini",
          messages = list(
            list(
              role = "system",
              content = "You are a neutral financial assistant. Do not give direct buy/sell advice."
            ),
            list(
              role = "user",
              content = input$ai_question
            )
          ),
          temperature = 0.4
        ), auto_unbox = TRUE),
        encode = "json"
      )

      print("working 4")
      print(content(response, as = "parsed")$choices[[1]]$message)

      txt <- content(response, as = "parsed")$choices[[1]]$message$content
      print("working 44")
      print(rv_ai$ai_count)
      # Increment AI usage counter
      rv_ai$ai_count <- rv_ai$ai_count + 1
      print(input$ai_question)

      print("working 45")
      print(rv_ai$chat_log)
      print(input$ai_question)

      print("working 46")
      print(input$ai_question)
      print(txt)
      print(data.frame(
        time = Sys.time(),
        user_message = input$ai_question,
        ai_response = ifelse(rv_ai$ai_count > 3, ">3", txt),
        stringsAsFactors = FALSE
      ))
      # Save interaction
      rv_ai$chat_log <- rbind(
        rv_ai$chat_log,
        data.frame(
          time = Sys.time(),
          user_message = input$ai_question,
          ai_response = ifelse(rv_ai$ai_count > 3, ">3", txt),
          stringsAsFactors = FALSE
        )
      )

      print(rv_ai$chat_log)
      # print(rv_ai$ai_count)
      # print(rv_ai$chat_log )
      print("working5")
      main_data$ai_chat_json <- paste(toJSON(
        rv_ai$chat_log,
        dataframe = "rows",
        auto_unbox = TRUE,
        pretty = FALSE
      ))

      print(main_data$ai_chat_json)

      print("working6")
      if (rv_ai$ai_count > 3) {
        shinyjs::disable("ask_ai")

        output$ai_response <- renderUI(
          HTML("<div style='color:red; text-align:center; font-weight:bold;'>
      You have reached the maximum of 3 AI requests.
     </div>")
        )
        return(NULL)
      } else {
        output$ai_response <- renderUI(HTML(txt))
      }
    })
  })
}
