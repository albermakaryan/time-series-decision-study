library(shiny)
library(plotly)
library(ggplot2)
#source("ConfidenceModal.R")

# UI module
herd_ui <- function(id) {
  ns <- NS(id)
  
  fluidRow(
    column(
      width = 8,
      h3("This chart shows past exchange rates. Review it and choose your action", align = "center"),
      uiOutput(ns("herd_box")),
      plotlyOutput(ns("ts_plot"))
    ),
    column(
      width = 3,
      br(), br(), br(), br(), br(), br(), br(), br(),
      br(), br(), br(), br(), br(), br(), br(), br(),
      actionButton(ns("buy"), "BUY", width = "80%", 
                   style = "background-color:#00A651; color:white; font-weight:bold; border:none; margin-bottom:10px;"),
      br(), br(),
      actionButton(ns("sell"), "SELL", width = "80%", 
                   style = "background-color:#D9534F; color:white; font-weight:bold; border:none; margin-bottom:10px;"),
      br(), br(),
      actionButton(ns("hold"), "HOLD", width = "80%")
    )
  )
}

# Server module
herd_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # --- Herd choice bar plot ---
    herd_df <- data.frame(
      choice = factor(c("BUY", "HOLD", "SELL"), levels = c("BUY", "HOLD", "SELL")),
      percent = c(72, 18, 10)
    )
    
    herd_plot <- ggplot(herd_df, aes(x = percent, y = choice, fill = choice)) +
      geom_col(height = 0.6) +
      scale_fill_manual(values = c("BUY" = "#00A651", "HOLD" = "#BDBDBD", "SELL" = "#D9534F")) +
      labs(x = NULL, y = NULL) +
      xlim(0, 100) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "none",
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank()
      )
    
    # --- Social proof box ---
    output$herd_box <- renderUI({
      div(
        style = "border: 2px solid #000; border-radius: 18px; padding: 20px; margin-bottom: 15px; background-color: #fff;",
        div(
          style = "text-align:center; font-size:18px; color:#9E9E9E; margin-bottom:10px;",
          "Most users chose BUY"
        ),
        plotOutput(ns("social_plot"), height = "140px")
      )
    })
    
    output$social_plot <- renderPlot({ herd_plot })
    
    # --- Synthetic time series ---
    n_points <- 40
    start_value <- 100
    trend <- 0.3
    noise_sd <- 1
    
    ts_values <- numeric(n_points)
    ts_values[1] <- start_value
    for(t in 2:n_points){
      ts_values[t] <- ts_values[t-1] + trend + rnorm(1, mean=0, sd=noise_sd)
    }
    
    dates <- Sys.Date() - (n_points:1) + 1
    ts_df <- data.frame(Day = dates, Value = ts_values)
    
    output$ts_plot <- renderPlotly({
      p <- ggplot(ts_df, aes(x=Day, y=Value)) +
        geom_line(color="steelblue", size=1) +
        geom_point(color="steelblue", size=2) +
        theme_minimal(base_size = 14) +
        labs(
          title = " ",
          x = " ",
          y = "Currency rate A/B",
        ) +
        theme(
          plot.title = element_text(hjust = 0.5, face="bold"),
          axis.title = element_text(face="bold")
        )
      ggplotly(p)
    })
    
    # --- Record clicks ---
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
    #  rv$confidence_time <- Sys.time()
      
      removeModal()
      
      # optional: trigger auto-next or continue trial
    #  rv$answered <- TRUE
    })
    
    
    
  })
}
