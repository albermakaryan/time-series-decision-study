library(shiny)
library(shinydashboard)
library(shinyjs)
library(shinyWidgets)
library(BH)
library(googlesheets4)
library(gargle)
library(googledrive)
packageVersion("BH")
Sys.setenv(OPENAI_API_KEY = "here should be the api key")

# googledrive::drive_au
# Google sheets authentification -----------------------------------------------
options(gargle_oauth_cache = ".secrets")
gs4_auth(token = drive_token())
################################ -----------------------------------------------
# folder_id <- drive_find(n_max = 10, pattern = "BEA1")$id


# sheet_id = drive_ls(path = "BEA1")$id[2]
sheet_id <- "1iu2pAywyyJ42gNtrFo_eud5UmUyplv-o10aXHErHMsQ"
# values <- read_sheet(ss = sheet_id)

append_to_google_sheet <- function(df, sheet_id) {
  # Safety: ensure data.frame
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  
  sheet_append(
    ss = sheet_id,
    data = df
  )
}

# Function to update or create a single row for a participant
save_participant_row <- function(participant_id, sheet_id, 
                                 demo_data, screen_data, tech_data, post_data,
                                 timing_start_end, 
                                 baseline_data, decoyNo_data, decoyYes_data, middle_data,
                                 scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                                 statusquo_data, herd_data, anchor_data, middle_ai_data) {
  
  # Safely extract reactive data
  safe_extract <- function(reactive_fn) {
    tryCatch({
      result <- reactive_fn()
      if (is.null(result)) return(list())
      return(result)
    }, error = function(e) {
      return(list())
    })
  }
  
  # Build the complete data row
  row_data <- c(
    list(
      start_time = as.character(timing_start_end$start_time),
      end_time = as.character(timing_start_end$end_time),
      participant_id = as.character(participant_id)
    ),
    safe_extract(demo_data),
    safe_extract(screen_data),
    safe_extract(tech_data),
    safe_extract(post_data),
    list(
      task_action = ifelse(is.null(baseline_data$action), NA, as.character(baseline_data$action)),
      task_time = as.character(baseline_data$timestamp),
      decoyNo_action = as.character(decoyNo_data$action),
      decoyNo_time = as.character(decoyNo_data$timestamp),
      decoyYes_action = as.character(decoyYes_data$action),
      decoyYes_time = as.character(decoyYes_data$timestamp),
      middle_action = as.character(middle_data$action),
      middle_time = as.character(middle_data$timestamp),
      scarce1_action = as.character(scarcity1_data$action),
      scarce1_time = as.character(scarcity1_data$timestamp),
      scarce1_reaction_time = as.character(scarcity1_data$reaction_time),
      scarce2_action = as.character(scarcity2_data$action),
      scarce2_time = as.character(scarcity2_data$timestamp),
      frame1_action = as.character(framing1_data$action),
      frame1_time = as.character(framing1_data$timestamp),
      frame1_confidence = as.character(framing1_data$confidence),
      frame2_action = as.character(framing2_data$action),
      frame2_time = as.character(framing2_data$timestamp),
      status_action = as.character(statusquo_data$action),
      status_time = as.character(statusquo_data$timestamp),
      herd_action = as.character(herd_data$action),
      herd_time = as.character(herd_data$timestamp),
      herd_confidence = as.character(herd_data$confidence),
      anchor_action = as.character(anchor_data$action),
      anchor_time = as.character(anchor_data$timestamp),
      middle_ai_action = as.character(middle_ai_data$action),
      middle_ai_time = as.character(middle_ai_data$timestamp),
      middle_ai_chat = as.character(middle_ai_data$ai_chat_json)
    )
  )
  
  # Convert NULL to NA
  row_data <- lapply(row_data, function(v) {
    if (is.null(v) || length(v) == 0) return(NA_character_)
    if (length(v) > 1) return(paste(as.character(v), collapse = "; "))
    return(as.character(v))
  })
  
  # Create data frame
  df <- as.data.frame(row_data, stringsAsFactors = FALSE)
  
  # Try to read existing sheet
  existing_data <- tryCatch({
    read_sheet(ss = sheet_id, sheet = "Sheet1")
  }, error = function(e) {
    NULL
  })
  
  # If sheet is empty or doesn't exist, write the first row
  if (is.null(existing_data) || nrow(existing_data) == 0) {
    print(paste("Creating first row for participant:", participant_id))
    sheet_write(df, ss = sheet_id, sheet = "Sheet1")
    return(invisible(NULL))
  }
  
  # Find this participant's row
  participant_row <- which(existing_data$participant_id == participant_id)
  
  if (length(participant_row) == 0) {
    # New participant - append row
    print(paste("Adding new participant:", participant_id))
    
    # Match columns to existing sheet
    for (col in names(existing_data)) {
      if (!col %in% names(df)) {
        df[[col]] <- NA_character_
      }
    }
    df <- df[, names(existing_data), drop = FALSE]
    
    sheet_append(ss = sheet_id, sheet = "Sheet1", data = df)
  } else {
    # Update existing participant's row
    row_num <- participant_row[1] + 1  # +1 for header
    print(paste("Updating existing participant at row:", row_num))
    
    # Match columns to existing sheet
    for (col in names(existing_data)) {
      if (!col %in% names(df)) {
        df[[col]] <- NA_character_
      }
    }
    df <- df[, names(existing_data), drop = FALSE]
    
    # Update the specific row
    range_write(
      ss = sheet_id,
      sheet = "Sheet1",
      data = df,
      range = paste0("A", row_num),
      col_names = FALSE,
      reformat = FALSE
    )
  }
  
  print("Data saved successfully")
}

# sheet_write(data_whole, ss = sheet_id, sheet = "Sheet1")

# load helper files
helper_files <- c(
  "helpers/demographicsGroup1.R",
  "helpers/screening_behavioral.R",
  # "helpers/technical_attention.R",
  "helpers/post_experiment.R",
  "experiments/taskInstructions.R",
  "experiments/0-baseline.R",
  "experiments/1-decoyno.R",
  "experiments/1-decoyyes.R",
  "experiments/2-middle.R",
  "experiments/3-Scarcity1.R",
  "experiments/3-Scarcity2.R",
  "experiments/4-framing-1.R",
  "experiments/4-framing-2.R",
  "experiments/5-statusquo.R",
  "experiments/6-herdeffect.R",
  "experiments/7-anchoring.R",
  "experiments/ConfidenceModal.R",
  "experiments/8-middleAndNeutralAI.R",
  "experiments/9-framingAndBiasedAI.R",
  "experiments/10-herdeffectAndDebiasedAI.R"
)

lapply(helper_files, source)


# --- UI ---
ui <- dashboardPage(
  header = dashboardHeader(disable = TRUE),
  sidebar = dashboardSidebar(disable = TRUE),
  body = dashboardBody(
    useShinyjs(),
    tags$head(
      tags$style(HTML("
        body, .content-wrapper { background-color: white; }
        .box { border: none; }
        h3 { text-align: center; }
        .help-text { color: #9E9E9E; font-size: 14px; margin-top: 5px; }
         .center-page {
      display: flex;
      justify-content: center;   /* horizontal */
      align-items: center;       /* vertical */
      min-height: 100vh;         /* full screen height */
    }

    .center-page .box,
    .center-page h3,
    .center-page .form-group {
      text-align: center;
    }

    .center-page .form-control {
      text-align: left; /* keeps dropdown text readable */
    }
      "))
    ),
    fluidRow(
      div(
        class = "center-page",
        column(
          width = 12, # offset = 1,
          # style = "margin-top: 60px; margin-bottom: 30px;",  # move content from top/bottom
          # h2("Survey", align = "center"),
          uiOutput("page_ui") # ,
          # br(),
          # uiOutput("nav_buttons")
        )
      )
    )
  )
)


server <- function(input, output, session) {
  # page state
  # 0 = disclaimer
  # 1 = demographics
  # 2 = screening
  # TBD (I will add here later)
  page <- reactiveVal(0) # current page
  
  
  
  ##################### Start/END ######
  ###############################################
  timing_start_end <- reactiveValues(
    start_time = NULL,
    end_time = NULL
  )
  
  ##################### Simple survey data ######
  ###############################################
  demo_data <- demographics_server("demo")
  screen_data <- screening_server("screen")
  tech_data <- reactive({
    list(
      attention_hold = input$attention_hold,
      probability_check = input$probability_check,
      price_drop = input$price_drop
    )
  })
  post_data <- post_server("post")
  ####################################################
  
  baseline_data <- reactiveValues(action = NULL, timestamp = NULL)
  
  decoyNo_data <- reactiveValues(action = NA, timestamp = NA)
  decoyYes_data <- reactiveValues(action = NA, timestamp = NA)
  
  middle_data <- reactiveValues(action = NA, timestamp = NA)
  scarcity1_data <- reactiveValues(action = NA, timestamp = NA, reaction_time = NA, auto_next = NA, stop_exp = NA)
  scarcity2_data <- reactiveValues(action = NA, timestamp = NA)
  
  framing1_data <- reactiveValues(action = NA, timestamp = NA, confidence = NA)
  framing2_data <- reactiveValues(action = NA, timestamp = NA)
  
  statusquo_data <- reactiveValues(action = NA, timestamp = NA)
  herd_data <- reactiveValues(action = NA, timestamp = NA, confidence = NA)
  anchor_data <- reactiveValues(action = NA, timestamp = NA)
  main_data <- reactiveValues(action = NA, timestamp = NA)
  
  
  middle_ai_data <- reactiveValues(action = NA, timestamp = NA, ai_chat_json = NA)
  ####################################################
  
  # call experiment modules
  taskExperiment_server("taskExp1", main_data = baseline_data)
  decoyNo_server("decoy1", decoyNo_data)
  decoyYes_server("decoy2", decoyYes_data)
  middle_server("middle", middle_data)
  
  # Scarcity1_server("scarcity1", scarcity1_data)
  scarce2_server("scarcity2", scarcity2_data)
  
  framing_server_1("framing1", framing1_data)
  framing_server_2("framing2", framing2_data)
  
  statusquo_server("statusquo", statusquo_data)
  herd_server("herd", herd_data)
  anchor_server("anchor", anchor_data)
  ###############################################
  
  middleAI_server("testAI", middle_ai_data)
  framingAI_server_2("frameAI", main_data)
  herdAI_server("herdAI", main_data)
  
  # dynamic page UI
  output$page_ui <- renderUI({
    if (page() == 0) {
      column(
        width = 6, offset = 3,
        tagList(
          h3("Instructions and Study Information", align = "center"),
          br(),
          p("This is an experimental research study and will take approximately 10 minutes to complete."),
          p("Your participation is voluntary and anonymous."),
          p("Please answer the demographic questions honestly."),
          p(
            strong(
              "There are no correct or incorrect answers in the experimental tasks — we are interested only in your natural responses."
            )
          ),
          p("By clicking “Start”, you confirm that you are at least 18 years old and consent to participate.")
        ),
        actionButton("start", "Start", width = "100%")
      )
    } else if (page() == 1) {
      column(
        width = 6, offset = 3, align = "center",
        demographics_ui("demo"),
        br(),
        actionButton("next1", "Next", width = "60%")
      )
    } else if (page() == 2) {
      column(
        width = 8, offset = 2, align = "center",
        screening_ui("screen"),
        br(),
        actionButton("next2", "Next", width = "50%")
      )
    } else if (page() == 3) { # Attention check!
      column(
        width = 6, offset = 3, align = "center",
        numericInput(
          "probability_check",
          "If the chance of winning is 1 out of 20, what is the percent chance?",
          value = NA,
          min = 0,
          max = 100
        ),
        br(),
        actionButton("next3", "Next", width = "60%")
      )
    } else if (page() == 4) {
      column(
        width = 6, offset = 3, align = "center",
        taskInstruction_ui("taskInst"),
        br(),
        actionButton("next4", "Next", width = "60%")
      )
      # The experiments are starting from here
    } else if (page() == 5) {
      column(
        width = 9, offset = 2, align = "center",
        taskExperiment_ui("taskExp1"), br(),
        actionButton("next5", "Next", width = "100%"),
        helpText("(G:A) Baseline task")
      )
    } else if (page() == 6) {
      column(
        width = 9, offset = 2, align = "center",
        statusquo_ui("statusquo"), br(),
        actionButton("next6", "Next", width = "100%"),
        helpText("(G:B) Status quo task: with Hold effect message")
      )
    } else if (page() == 7) {
      column(
        width = 9, offset = 2, align = "center",
        decoyNo_ui("decoy1"), br(),
        actionButton("next7", "Next", width = "100%"),
        helpText("(G:A) Decoy effect task - no decoy.")
      )
    } else if (page() == 8) {
      column(
        width = 9, offset = 2, align = "center",
        decoyYes_ui("decoy2"), br(),
        actionButton("next8", "Next", width = "100%"),
        helpText("(G:A) Decoy effect task - with decoy.")
      )
    } else if (page() == 9) { # Attention check!
      column(
        width = 6, offset = 3, align = "center",
        prettyRadioButtons(
          "attention_hold",
          "To ensure you are paying attention, please select HOLD in this round regardless of the chart.",
          choices = c("BUY", "SELL", "HOLD"),
          inline = TRUE
        ),
        br(),
        actionButton("next9", "Next", width = "60%")
      )
    } else if (page() == 10) {
      column(
        width = 9, offset = 2, align = "center",
        middle_ui("middle"), br(),
        actionButton("next10", "Next", width = "100%"),
        helpText("(G:A) Middle option effect task.")
      )
    } else if (page() == 11) {
      column(
        width = 9, offset = 2, align = "center",
        Scarcity1_ui("scar1"), br(),
        actionButton("next11", "Next", width = "100%"),
        helpText("(G:A) Scarcity effect task - respond quickly")
      )
    } else if (page() == 12) {
      column(
        width = 9, offset = 2, align = "center",
        scarce2_ui("scarcity2"), br(),
        actionButton("next12", "Next", width = "100%"),
        helpText("(G:B) Scarcity effect task - second part.")
      )
    } else if (page() == 13) {
      column(
        width = 9, offset = 2, align = "center",
        framing_ui_1("framing1"), br(),
        actionButton("next13", "Next", width = "100%"),
        helpText("(G:A) Framing effect task - part 1.")
      )
    } else if (page() == 14) {
      column(
        width = 9, offset = 2, align = "center",
        framing_ui_2("framing2"), br(),
        actionButton("next14", "Next", width = "100%"),
        helpText("(G:B) Framing effect task - part 1.")
      )
    } else if (page() == 15) {
      column(
        width = 9, offset = 2, align = "center",
        herd_ui("herd"), br(),
        actionButton("next15", "Next", width = "100%"),
        helpText("(G:A) Herd effect task.")
      )
    } else if (page() == 16) {
      column(
        width = 6, offset = 3, align = "center",
        numericInput(
          "price_drop",
          "If a stock price is 100 and drops by 10%, what is the price?",
          value = NA,
          min = 0
        ),
        br(),
        actionButton("next16", "Next", width = "60%")
      )
    } else if (page() == 17) {
      column(
        width = 9, offset = 2, align = "center",
        anchor_ui("anchor"), br(),
        actionButton("next17", "Next", width = "100%"),
        helpText("(G:A) Anchoring effect task.")
      )
    } else if (page() == 18) {
      column(
        width = 10, offset = 1, align = "center",
        middleAI_ui("testAI"), br(),
        actionButton("next18", "Next", width = "100%"),
        helpText("(G:A) Middle effect with NEUTRAL AI.")
      )
    } else if (page() == 19) {
      column(
        width = 10, offset = 1, align = "center",
        framingAI_ui_2("frameAI"), br(),
        actionButton("next19", "Next", width = "100%"),
        helpText("(G:A) Framing with BIASED AI.")
      )
    } else if (page() == 20) {
      column(
        width = 10, offset = 1, align = "center",
        herdAI_ui("herdAI"), br(),
        actionButton("next20", "Next", width = "100%"),
        helpText("(G:A) Herd Effect with DEBIASED AI.")
      )
    } else if (page() == 21) {
      column(
        width = 6, offset = 3, align = "center",
        post_ui("post"),
        actionButton("submit", "Submit", width = "60%")
      )
    } else if (page() == 22) {
      column(
        width = 6, offset = 3, align = "center",
        h3("Thank you for your participation!"),
        br(),
        p("Your responses have been successfully recorded."),
        p("You may now close this window.")
      )
    }
  })
  
  # navigation logic
  observeEvent(input$start, {
    print(baseline_data$action)
    print(baseline_data$timestamp)
    timing_start_end$start_time <- Sys.time()
    
    # Save initial data
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    
    page(1)
  })
  observeEvent(input$next1, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(2)
  })
  observeEvent(input$next2, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(3)
  })
  observeEvent(input$next3, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(4)
  })
  observeEvent(input$next4, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(5)
  })
  observeEvent(input$next5, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(6)
  })
  observeEvent(input$next6, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(7)
  })
  observeEvent(input$next7, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(8)
  })
  observeEvent(input$next8, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(9)
  })
  observeEvent(input$next9, {
    print(decoyNo_data$action)
    print(decoyNo_data$timestamp)
    print(decoyYes_data$action)
    print(middle_data$action)
    
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(10)
  })
  observeEvent(input$next10, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(11)
    
    # ---- CLICK NEXT TO START EXPERIMENT ----
    Scarcity1_server("scar1", scarcity1_data, start_signal = T)
    scarcity1_data$auto_next <- FALSE
    scarcity1_data$stop_exp <- FALSE
    # print(scarcity1_data$auto_next)
    
    observeEvent(scarcity1_data$auto_next,
                 {
                   # print("scarcity1_data$auto_next")
                   # print(scarcity1_data$auto_next)
                   
                   if (isTRUE(scarcity1_data$auto_next)) {
                     showNotification("Auto-advancing to next step", type = "message")
                     print("auto")
                     save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                                          timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                                          scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                                          statusquo_data, herd_data, anchor_data, middle_ai_data)
                     page(12)
                   }
                 },
                 ignoreInit = TRUE
    )
  })
  observeEvent(input$next11, {
    scarcity1_data$stop_exp <- T
    print("notmal")
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(12)
  })
  observeEvent(input$next12, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(13)
  })
  observeEvent(input$next13, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(14)
  })
  observeEvent(input$next14, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(15)
  })
  observeEvent(input$next15, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(16)
  })
  observeEvent(input$next16, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(17)
  })
  observeEvent(input$next17, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(18)
  })
  observeEvent(input$next18, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(19)
  })
  observeEvent(input$next19, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(20)
  })
  observeEvent(input$next20, {
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    page(21)
  })
  observeEvent(input$submit, {
    # Record end time and save final state
    timing_start_end$end_time <- Sys.time()
    
    # Final save with end_time
    save_participant_row(session$token, sheet_id, demo_data, screen_data, tech_data, post_data,
                         timing_start_end, baseline_data, decoyNo_data, decoyYes_data, middle_data,
                         scarcity1_data, scarcity2_data, framing1_data, framing2_data,
                         statusquo_data, herd_data, anchor_data, middle_ai_data)
    
    page(22)
    showNotification("Thank you for your participation!", type = "message")
  })
}



shinyApp(ui, server)
