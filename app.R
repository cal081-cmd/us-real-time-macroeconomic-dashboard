# ============================================================
# app.R
# U.S. Real-Time Macroeconomic Dashboard
# First releases (real-time) vs. revised data
#
# Deployment version for shinyapps.io. Reads prebuilt local cache
# files from data/. Optional live features (Gemini AI explainer,
# BLS API) degrade gracefully and never block the core app.
#
# Files required alongside this one when deploying:
#   - ai_jobs_module.R     (the isolated "AI & Jobs" tab)
#   - data/*.rds           (the prebuilt caches)
# Optional environment variables (set in the shinyapps.io app
# Settings, or locally via usethis::edit_r_environ()):
#   - GOOGLE_API_KEY       (enables the Gemini AI explainer)
#   - BLS_API_KEY          (uses BLS API v2; otherwise v1 keyless)
# ============================================================

library(shiny)
library(dplyr)
library(ggplot2)
library(lubridate)
library(DT)
library(tibble)
library(plotly)

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# ---- Consistent meaning-to-color mapping (used everywhere) ----
# Same color always means the same thing across all tabs:
COL_FIRST   <- "#C77400"  # First release (real-time)
COL_REVISED <- "#0F6E78"  # Latest revised

# ------------------------------------------------------------
# Cache loading (defensive: a missing file shows a banner instead
# of crashing the whole app on shinyapps.io)
# ------------------------------------------------------------
latest_cache_path    <- "data/latest_series_cache.rds"
revision_panel_path  <- "data/revision_panel_cache.rds"
revision_obs_path    <- "data/revision_observation_cache.rds"
revision_annual_path <- "data/revision_annual_cache.rds"
diagnostics_path     <- "data/pipeline_diagnostics.rds"

safe_readRDS <- function(path, empty) {
  tryCatch({
    if (!file.exists(path)) return(empty)
    readRDS(path)
  }, error = function(e) empty)
}

empty_latest  <- tibble(theme = character(), series = character(), label = character(),
                        freq_group = character(), date = as.Date(character()), value = numeric())
empty_panel   <- tibble(series = character(), label = character(), theme = character(),
                        freq_group = character(), observation_date = as.Date(character()),
                        vintage_date = as.Date(character()), value = numeric())
empty_obs     <- tibble(series = character(), label = character(), theme = character(),
                        freq_group = character(), observation_date = as.Date(character()),
                        year = integer(), first_vintage_date = as.Date(character()),
                        latest_vintage_date = as.Date(character()), first_value = numeric(),
                        latest_value = numeric(), revision_gap = numeric(),
                        abs_revision_gap = numeric(), n_vintages = integer(),
                        cumulative_signed_gap = numeric(), cumulative_abs_gap = numeric())
empty_annual  <- tibble(series = character(), label = character(), theme = character(),
                        freq_group = character(), year = integer(), n_obs = integer(),
                        annual_avg_first = numeric(), annual_avg_latest = numeric(),
                        annual_avg_gap = numeric(), annual_sum_signed_gap = numeric(),
                        annual_sum_abs_gap = numeric(), max_abs_gap = numeric(),
                        cumulative_annual_signed_gap = numeric(), cumulative_annual_abs_gap = numeric())
empty_diag    <- tibble(series = character(), label = character(), theme = character(),
                        source_used = character(), rtdsm_status = character(),
                        latest_available = logical(), revision_available = logical(),
                        annual_available = logical(), missing_what = character())

load_caches <- function() {
  list(
    latest          = safe_readRDS(latest_cache_path,    empty_latest),
    revision_panel  = safe_readRDS(revision_panel_path,  empty_panel),
    revision_obs    = safe_readRDS(revision_obs_path,    empty_obs),
    revision_annual = safe_readRDS(revision_annual_path, empty_annual),
    diagnostics     = safe_readRDS(diagnostics_path,     empty_diag)
  )
}

caches <- load_caches()
latest_data          <- caches$latest
revision_panel_data  <- caches$revision_panel
revision_obs_data    <- caches$revision_obs
revision_annual_data <- caches$revision_annual
diagnostics_data     <- caches$diagnostics

data_load_ok <- nrow(latest_data) > 0

# ---- Context caches for the "Revisions in Context" module (D + C + A) ----
context_episode_summary_path <- "data/context_episode_summary.rds"
context_taylor_path          <- "data/context_taylor.rds"
context_recessions_path      <- "data/context_recessions.rds"
context_meta_path            <- "data/context_meta.rds"

empty_ctx_episode <- tibble(episode_id = character(), episode_label = character(),
                            start_date = as.Date(character()), end_date = as.Date(character()),
                            series = character(), label = character(), metric_type = character(),
                            mean_signed_rev = numeric(), mean_abs_rev = numeric(),
                            max_abs_rev = numeric(), n_obs = integer())
empty_ctx_taylor  <- tibble(date = as.Date(character()), pi_rt = numeric(), pi_rev = numeric(),
                            u_rt = numeric(), u_rev = numeric(), nairu = numeric(), fedfunds = numeric(),
                            taylor_rt = numeric(), taylor_rev = numeric(), taylor_gap = numeric(),
                            rt_infl_proxy = logical())
empty_ctx_recess  <- tibble(label = character(), start = as.Date(character()), end = as.Date(character()))

context_episode_summary <- safe_readRDS(context_episode_summary_path, empty_ctx_episode)
context_taylor          <- safe_readRDS(context_taylor_path,          empty_ctx_taylor)
context_recessions      <- safe_readRDS(context_recessions_path,      empty_ctx_recess)
context_meta            <- safe_readRDS(context_meta_path,            list())

# ------------------------------------------------------------
# Source the isolated AI & Jobs module. If it fails for ANY
# reason, the rest of the app still runs (the tab is simply
# hidden and a note is shown on the Data & Sources tab).
# ------------------------------------------------------------
ai_jobs_loaded <- FALSE
ai_jobs_load_msg <- "AI & Jobs module loaded."
tryCatch({
  source("ai_jobs_module.R")
  ai_jobs_loaded <- exists("ai_jobs_ui") && exists("ai_jobs_server")
  if (!ai_jobs_loaded) ai_jobs_load_msg <- "AI & Jobs module file sourced but functions not found."
}, error = function(e) {
  ai_jobs_loaded <<- FALSE
  ai_jobs_load_msg <<- paste0("AI & Jobs module failed to load: ", conditionMessage(e))
})

# ---- Source the isolated "Revisions in Context" module (D + C + A) ----
context_loaded <- FALSE
context_load_msg <- "Revisions-in-Context module loaded."
tryCatch({
  source("context_module.R")
  context_loaded <- exists("context_ui") && exists("context_server")
  if (!context_loaded) context_load_msg <- "Context module file sourced but functions not found."
}, error = function(e) {
  context_loaded <<- FALSE
  context_load_msg <<- paste0("Context module failed to load: ", conditionMessage(e))
})

# ------------------------------------------------------------
# Window metadata for the crisis-window comparison
# ------------------------------------------------------------
window_meta <- tibble::tribble(
  ~window_id,        ~window_label,                   ~start_date,           ~end_date,
  "great_recession", "Great Recession (2008-2010)",   as.Date("2008-01-01"), as.Date("2010-12-31"),
  "pandemic",        "Pandemic Shock (2020-2021)",    as.Date("2020-01-01"), as.Date("2021-12-31"),
  "inflation_surge", "Inflation Surge (2021-2023)",   as.Date("2021-01-01"), as.Date("2023-12-31")
)

# ------------------------------------------------------------
# Transform helper
# ------------------------------------------------------------
apply_transform <- function(df, transform_type, date_var = "date", value_var = "value", group_var = "series") {
  df <- df %>% arrange(.data[[group_var]], .data[[date_var]])
  
  if (transform_type == "Level (original units)") {
    return(df %>% mutate(plot_value = .data[[value_var]]))
  }
  if (transform_type == "Year-over-year % change") {
    return(
      df %>%
        group_by(.data[[group_var]]) %>%
        mutate(plot_value = 100 * (.data[[value_var]] / lag(.data[[value_var]], 12) - 1)) %>%
        ungroup()
    )
  }
  if (transform_type == "Index (start = 100)") {
    return(
      df %>%
        group_by(.data[[group_var]]) %>%
        mutate(
          first_non_missing = first(.data[[value_var]][!is.na(.data[[value_var]])]),
          plot_value = 100 * .data[[value_var]] / first_non_missing
        ) %>%
        ungroup() %>%
        select(-first_non_missing)
    )
  }
  df %>% mutate(plot_value = .data[[value_var]])
}

# ------------------------------------------------------------
# Window summary stats.
# Professor's note: round summary statistics to 2-3 decimals.
# Statistics are formatted to 3 decimals; the observation count
# stays a clean integer.
# ------------------------------------------------------------
summarize_window_gaps <- function(gap_df) {
  if (nrow(gap_df) == 0) {
    return(tibble(Metric = character(), Value = character()))
  }
  stat_vals <- c(
    mean(gap_df$revision_gap, na.rm = TRUE),
    mean(gap_df$abs_revision_gap, na.rm = TRUE),
    median(gap_df$abs_revision_gap, na.rm = TRUE),
    max(gap_df$abs_revision_gap, na.rm = TRUE)
  )
  tibble(
    Metric = c(
      "Mean signed revision (latest - first)",
      "Mean absolute revision",
      "Median absolute revision",
      "Largest single absolute revision",
      "Number of observations used"
    ),
    Value = c(
      formatC(stat_vals, format = "f", digits = 3),
      as.character(nrow(gap_df))
    )
  )
}

# ------------------------------------------------------------
# Gemini AI explainer (free tier via ellmer). Detects the local
# environment; if no key/package, returns a friendly setup guide
# instead of erroring. Used as an optional "explain in plain
# English" helper, never required for the core dashboard.
# ------------------------------------------------------------
ai_available   <- function() requireNamespace("ellmer", quietly = TRUE)
get_gemini_key <- function() {
  key <- Sys.getenv("GOOGLE_API_KEY", unset = "")
  if (!nzchar(key)) {
    key <- Sys.getenv("GEMINI_API_KEY", unset = "")
  }
  key
}

ai_key_present <- function() {
  nzchar(get_gemini_key())
}

ai_setup_message <- function() {
  paste0(
    "AI explanation is not configured yet. To turn it on with the free Gemini tier:\n",
    "1. Sign in at https://aistudio.google.com and create an API key (free tier if you add no billing).\n",
    "2. In R, run: usethis::edit_r_environ()\n",
    "3. Add a line:  GOOGLE_API_KEY=your_key_here\n",
    "4. Restart R.\n",
    "5. Test:  ellmer::chat_google_gemini()$chat(\"Tell me a joke\")\n\n",
    "Deploying on shinyapps.io? Add GOOGLE_API_KEY as an environment variable in the app's Settings instead."
  )
}

ai_explain <- function(prompt) {
  if (!ai_available()) {
    return(paste0(
      "The 'ellmer' package is not installed in this environment.\n",
      "Install it where you run the app (install.packages(\"ellmer\")), then configure a key.\n\n",
      ai_setup_message()
    ))
  }
  if (!ai_key_present()) return(ai_setup_message())
  tryCatch({
    chat <- ellmer::chat_google_gemini()
    out  <- chat$chat(prompt)
    if (is.null(out) || !nzchar(out)) return("The AI returned an empty response. Please try again.")
    as.character(out)
  }, error = function(e) {
    paste0(
      "AI explanation could not be completed right now.\n",
      "Details: ", conditionMessage(e), "\n\n",
      "This is usually a missing/invalid GOOGLE_API_KEY or a free-tier rate limit."
    )
  })
}

# ============================================================
# UI
# ============================================================
ui <- fluidPage(
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(
      rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Source+Sans+3:wght@400;600;700&family=Source+Serif+4:opsz,wght@8..60,500;8..60,700&display=swap"
    ),
    tags$style(HTML(sprintf("
      body { font-family: 'Source Sans 3', system-ui, -apple-system, Segoe UI, Roboto, sans-serif; color: #1f2933; }
      h1, h2, h3, h4 { font-family: 'Source Serif 4', Georgia, 'Times New Roman', serif; color: #102a30; }
      .title-panel { border-bottom: 3px solid %1$s; padding-bottom: 8px; margin-bottom: 4px; }
      .lede {
        background: #f6fbfb; border-left: 4px solid %2$s; border-radius: 4px;
        padding: 12px 16px; margin: 10px 0 18px 0; font-size: 15px; line-height: 1.5;
      }
      .help-box {
        background: #f8f9fa; border: 1px solid #dee2e6; border-radius: 6px;
        padding: 10px 12px; margin-bottom: 12px; font-size: 14px;
      }
      .warning-box {
        background: #fff3cd; border: 1px solid #ffe69c; border-radius: 6px;
        padding: 10px 12px; margin-bottom: 12px; color: #664d03; white-space: pre-wrap;
      }
      .info-box {
        background: #e9f5ff; border: 1px solid #b6e0fe; border-radius: 6px;
        padding: 10px 12px; margin-bottom: 12px; color: #084298; white-space: pre-wrap;
      }
      .ai-box {
        background: #f3f0ff; border: 1px solid #d6ccff; border-radius: 6px;
        padding: 12px 14px; margin-bottom: 12px; color: #2c2150; white-space: pre-wrap; font-size: 14px;
      }
      .tab-header-box { margin-bottom: 12px; }
      .legend-chip {
        display: inline-block; padding: 2px 10px; border-radius: 12px;
        color: white; font-weight: 600; font-size: 13px; margin-right: 6px;
      }
      .glossary dt { font-weight: 700; margin-top: 8px; }
      .glossary dd { margin-left: 0; color: #3b4a52; }
      .btn { border-radius: 6px; }
    ", COL_FIRST, COL_REVISED)))
  ),
  
  div(class = "title-panel",
      titlePanel("U.S. Real-Time Macroeconomic Dashboard")
  ),
  div(class = "lede",
      HTML(sprintf(paste0(
        "Every U.S. economic statistic is published twice: a fast <strong>first release</strong> ",
        "(what we knew in real time), and a later <strong>revised</strong> figure (after BLS/BEA get more data). ",
        "This dashboard compares the two so you can see <em>how much, when, and in which direction</em> ",
        "the early numbers were later corrected. ",
        "<span class='legend-chip' style='background:%1$s'>First release</span> ",
        "<span class='legend-chip' style='background:%2$s'>Latest revised</span> ",
        "carry the same meaning on every chart."
      ), COL_FIRST, COL_REVISED))
  ),
  
  if (!data_load_ok) {
    div(class = "warning-box",
        "Data caches were not found in the data/ folder. Charts will be empty until the .rds cache files are deployed alongside this app. See the deployment README.")
  },
  
  sidebarLayout(
    sidebarPanel(
      div(class = "help-box",
          strong("How the controls work"),
          tags$p(style = "margin:6px 0 0 0;",
                 "Pick an indicator and a view, then choose a date. The Indicator Explorer, Crisis-Window Comparison, Annual Revision Impact and Revision Replay tabs respond to these inputs. Revisions in Context uses its own crisis-episode selector inside that tab.")
      ),
      selectInput(
        "theme_select", "1. Topic:",
        choices = unique(latest_data$theme),
        selected = (unique(latest_data$theme) %||% "")[1]
      ),
      uiOutput("series_ui"),
      selectInput(
        "data_mode", "3. What do you want to see?",
        choices = c(
          "Just the latest revised series"          = "latest",
          "Revision history of one date (vintages)"  = "vintage",
          "First release vs latest, one date"        = "revision",
          "First release vs latest, over time"       = "comparison"
        ),
        selected = "comparison"
      ),
      div(class = "help-box",
          HTML(paste0(
            "<strong>Views in plain English:</strong><br>",
            "&bull; <em>Latest revised series</em> &ndash; today's best estimate, plotted over time.<br>",
            "&bull; <em>Revision history of one date</em> &ndash; how the estimate for a single month/quarter changed across successive releases (its 'vintages').<br>",
            "&bull; <em>First release vs latest</em> &ndash; the early number against today's number."
          ))
      ),
      uiOutput("obs_date_ui"),
      selectInput(
        "history_window", "Display window around the date:",
        choices = c(
          "Full history"                    = "full",
          "Zoom: +/- 8 observations"        = "local_8",
          "Zoom: +/- 16 observations"       = "local_16"
        ),
        selected = "local_16"
      ),
      selectInput(
        "transform", "Display format:",
        choices = c("Level (original units)", "Year-over-year % change", "Index (start = 100)"),
        selected = "Level (original units)"
      ),
      tags$hr(),
      selectInput(
        "window_select", "Crisis window to analyze:",
        choices = setNames(window_meta$window_id, window_meta$window_label),
        selected = "inflation_surge"
      ),
      uiOutput("annual_year_ui"),
      actionButton("run_revision", "Run comparison (window + annual)", class = "btn-primary"),
      br(), br(),
      actionButton("reload_cache", "Reload data")
    ),
    
    mainPanel(
      tabsetPanel(
        id = "main_tabs",
        
        # ---------- Start Here ----------
        tabPanel(
          "Start Here",
          div(class = "tab-header-box", h4("What this dashboard is, in one minute")),
          div(class = "info-box",
              HTML(paste0(
                "Official macroeconomic data are <strong>real-time estimates</strong> before they become settled history. ",
                "The first release is the information set available to policymakers, firms, and markets at the time; ",
                "later revisions show what was learned after more complete source data arrived. ",
                "The policy question behind this dashboard is therefore not only <em>what the economy looks like now</em>, ",
                "but also <em>what a decision-maker could reasonably have concluded in real time</em>."
              ))
          ),
          div(class = "help-box",
              HTML(paste0(
                "<strong>Main economic takeaway:</strong> revisions are most important when the economy is turning. ",
                "If inflation, unemployment, or output are later revised in systematic ways, retrospective judgments about ",
                "policy can differ from the information that was actually available when decisions were made."
              ))
          ),
          h4("What you can do here"),
          tags$ul(
            tags$li(HTML("<strong>Indicator Explorer</strong> &ndash; inspect one indicator at a time and compare first-release values with today's revised history.")),
            tags$li(HTML("<strong>Crisis-Window Comparison</strong> &ndash; see whether revisions became unusually large during the Great Recession, the Pandemic, or the Inflation Surge.")),
            tags$li(HTML("<strong>Revisions in Context</strong> &ndash; compare revision patterns across indicators and ask whether real-time data and revised data imply different macroeconomic or policy conclusions.")),
            tags$li(HTML("<strong>Annual Revision Impact</strong> &ndash; summarize how a full year's path changed from the first release to the latest revised values.")),
            tags$li(HTML("<strong>Revision Replay</strong> &ndash; animate how the first-release and revised paths separate over time.")),
            tags$li(HTML("<strong>AI &amp; Jobs</strong> &ndash; place BLS occupation projections beside a macro labor-market baseline in an appendix-style extension."))
          ),
          h4("A tiny glossary"),
          tags$dl(class = "glossary",
            tags$dt("First release (real-time / first vintage)"),
            tags$dd("The earliest published value for a given month or quarter."),
            tags$dt("Latest revised"),
            tags$dd("Today's best estimate for that same month or quarter, after all revisions so far."),
            tags$dt("Vintage"),
            tags$dd("A snapshot of the data as it stood on a particular release date."),
            tags$dt("Revision gap"),
            tags$dd("Latest revised value minus the first release. Positive means the early number was too low; negative means too high.")
          ),
          div(class = "help-box",
              HTML(sprintf(paste0(
                "Color key used throughout: ",
                "<span class='legend-chip' style='background:%1$s'>First release</span> ",
                "<span class='legend-chip' style='background:%2$s'>Latest revised</span>."
              ), COL_FIRST, COL_REVISED)))
        ),

        # ---------- Indicator Explorer ----------
        tabPanel(
          "Indicator Explorer",
          div(class = "tab-header-box",
              h4(textOutput("main_title", container = span)),
              textOutput("main_subtitle")
          ),
          div(class = "help-box",
              HTML(paste0(
                "<strong>How to use this tab:</strong><br>",
                "1. Use <em>Topic</em> and <em>Indicator</em> on the left to choose a series.<br>",
                "2. Use <em>What do you want to see?</em> to switch between latest values, vintage history, one-date revision, and first-vs-latest comparison.<br>",
                "3. Use <em>Date to examine</em> and <em>Display window</em> to zoom in around a specific observation.<br>",
                "In comparison mode, the main chart shows the two value paths, and the gap-bar panel below shows the largest revisions in the displayed window."
              ))
          ),
          uiOutput("explorer_help"),
          uiOutput("availability_note_main"),
          uiOutput("calc_main_ui"),
          plotOutput("main_mode_plot", height = "420px"),
          br(),
          uiOutput("main_gap_snapshot_header"),
          plotlyOutput("main_gap_snapshot_plot", height = "250px"),
          br(),
          div(
            actionButton("ai_explain_btn", "Explain these numbers in plain English (AI)", class = "btn-default"),
            span(style = "color:#777; font-size:13px; margin-left:8px;",
                 "Optional. Uses a free Gemini key if configured.")
          ),
          br(), br(),
          uiOutput("ai_explain_ui"),
          h4("Expanded summary"),
          DTOutput("main_mode_table")
        ),
        
        # ---------- Crisis-Window Comparison ----------
        tabPanel(
          "Crisis-Window Comparison",
          div(class = "tab-header-box",
              h4(textOutput("window_title", container = span)),
              textOutput("window_subtitle")
          ),
          div(class = "help-box",
              HTML("Pick a crisis window in the sidebar and press <strong>Run comparison</strong>. Each bar is one month/quarter's <em>revision gap</em> (latest minus first release): how much that period's number was later corrected.")),
          uiOutput("availability_note_window"),
          uiOutput("calc_window_ui"),
          plotOutput("window_gap_plot", height = "380px"),
          br(),
          h4("Window revision statistics"),
          DTOutput("window_summary_table"),
          br(),
          h4("Observation-level gaps in selected window"),
          DTOutput("window_gap_table")
        ),
        
        # ---------- Revisions in Context ----------
        if (context_loaded) {
          tabPanel("Revisions in Context", context_ui("context"))
        },

        # ---------- Annual Revision Impact ----------
        tabPanel(
          "Annual Revision Impact",
          div(class = "tab-header-box",
              h4(textOutput("annual_title", container = span)),
              textOutput("annual_subtitle")
          ),
          div(class = "help-box",
              HTML(paste0(
                "<strong>How to use this tab:</strong><br>",
                "1. Choose a topic and indicator from the sidebar.<br>",
                "2. Choose a year under <em>Year for annual impact</em>.<br>",
                "3. Press <em>Run comparison</em> to update the chart and tables.<br>",
                "The chart compares the first-release path with the latest revised path for that year. ",
                "The gap-bar panel below the chart shows whether observations in the selected year were revised upward or downward."
              ))),
          uiOutput("availability_note_annual"),
          uiOutput("calc_annual_ui"),
          plotOutput("annual_gap_plot", height = "380px"),
          br(),
          h4("Revision gaps within selected year"),
          plotlyOutput("annual_gap_snapshot_plot", height = "260px"),
          br(),
          h4("Annual before-vs-after summary"),
          DTOutput("annual_summary_table"),
          br(),
          h4("Observation-level values for selected year"),
          DTOutput("annual_detail_table")
        ),
        
        # ---------- Revision Replay (dynamic demo) ----------
        tabPanel(
          "Revision Replay",
          div(class = "tab-header-box", h4("Revision replay (animated)")),
          div(class = "help-box",
              HTML("Press the &#9654; play button on the slider to watch the <strong>first release</strong> and <strong>latest revised</strong> lines build up through time for the selected indicator. Where the two lines separate, the early estimate was later corrected.")),
          uiOutput("replay_controls"),
          plotOutput("replay_plot", height = "400px")
        ),
        
        # ---------- AI & Jobs (isolated module) ----------
        if (ai_jobs_loaded) {
          tabPanel("AI & Jobs", ai_jobs_ui("ai_jobs"))
        },
        # ---------- Data & Sources ----------
        tabPanel(
          "Data & Sources",
          h4("Runtime status"),
          verbatimTextOutput("status_text"),
          br(),
          h4("Data sources and availability"),
          DTOutput("diagnostics_table")
        )
      )
    )
  )
)

# ============================================================
# Server
# ============================================================
server <- function(input, output, session) {
  
  runtime_state <- reactiveValues(
    latest          = latest_data,
    revision_panel  = revision_panel_data,
    revision_obs    = revision_obs_data,
    revision_annual = revision_annual_data,
    diagnostics     = diagnostics_data,
    status_text     = if (data_load_ok) paste0("Local cache loaded. ", ai_jobs_load_msg, " ", context_load_msg)
    else paste0("Data caches not found in data/. ", ai_jobs_load_msg, " ", context_load_msg),
    calc_main = "", calc_window = "", calc_annual = ""
  )
  
  output$status_text <- renderText(runtime_state$status_text)
  
  output$calc_main_ui   <- renderUI({ if (!nzchar(runtime_state$calc_main))   return(NULL); div(class = "info-box", runtime_state$calc_main) })
  output$calc_window_ui <- renderUI({ if (!nzchar(runtime_state$calc_window)) return(NULL); div(class = "info-box", runtime_state$calc_window) })
  output$calc_annual_ui <- renderUI({ if (!nzchar(runtime_state$calc_annual)) return(NULL); div(class = "info-box", runtime_state$calc_annual) })
  
  # ---- Series picker ----
  output$series_ui <- renderUI({
    choices <- runtime_state$latest %>%
      distinct(theme, series, label) %>%
      filter(theme == input$theme_select)
    selectInput(
      "series_select", "2. Indicator:",
      choices = setNames(choices$series, choices$label),
      selected = choices$series[1]
    )
  })
  
  selected_diag <- reactive({
    req(input$series_select)
    runtime_state$diagnostics %>% filter(series == input$series_select)
  })
  selected_latest <- reactive({
    req(input$series_select)
    runtime_state$latest %>% filter(series == input$series_select) %>% arrange(date)
  })
  selected_revision_panel <- reactive({
    req(input$series_select)
    runtime_state$revision_panel %>% filter(series == input$series_select) %>% arrange(observation_date, vintage_date)
  })
  selected_revision_obs <- reactive({
    req(input$series_select)
    runtime_state$revision_obs %>% filter(series == input$series_select) %>% arrange(observation_date)
  })
  selected_revision_annual <- reactive({
    req(input$series_select)
    runtime_state$revision_annual %>% filter(series == input$series_select) %>% arrange(year)
  })
  
  # ---- Date / year pickers ----
  output$obs_date_ui <- renderUI({
    req(input$series_select)
    if (input$data_mode == "latest") {
      df <- selected_latest()
      if (nrow(df) == 0) return(selectInput("obs_date_select", "Date to highlight:", choices = character(0)))
      choices_dates <- tail(df$date, 240)
    } else {
      df <- selected_revision_obs()
      if (nrow(df) == 0) return(selectInput("obs_date_select", "Date to examine:", choices = character(0)))
      choices_dates <- tail(df$observation_date, 240)
    }
    label_txt <- if (input$data_mode == "latest") "Date to highlight:" else "Date to examine:"
    selectInput(
      "obs_date_select", label_txt,
      choices = rev(as.character(choices_dates)),
      selected = as.character(max(choices_dates))
    )
  })
  
  output$annual_year_ui <- renderUI({
    req(input$series_select)
    years <- selected_revision_annual() %>% distinct(year) %>% arrange(year) %>% pull(year)
    if (length(years) == 0) return(selectInput("annual_year_select", "Year for annual impact:", choices = character(0)))
    selectInput(
      "annual_year_select", "Year for annual impact:",
      choices = rev(years), selected = as.character(max(years))
    )
  })
  
  # ---- Per-tab inline help ----
  output$explorer_help <- renderUI({
    msg <- switch(
      input$data_mode %||% "comparison",
      "latest"     = "You are viewing today's best estimate of this indicator over time. The dot marks the date selected in the sidebar.",
      "vintage"    = "You are viewing how the estimate for one date changed across successive releases (its vintages). A rising/falling line means the number kept being revised.",
      "revision"   = "You are comparing the first release against the latest revised value for the one date selected in the sidebar.",
      "comparison" = "You are comparing the first release (real-time) against the latest revised value across time. Where the two lines diverge, revisions were large.",
      ""
    )
    if (!nzchar(msg)) return(NULL)
    div(class = "help-box", msg)
  })
  
  # ---- Availability message ----
  build_availability_message <- reactive({
    req(input$series_select)
    diag_row <- selected_diag()
    notes <- character()
    if (nrow(diag_row) == 1) {
      notes <- c(notes, paste0("Indicator: ", diag_row$label[1], " | Source: ", diag_row$source_used[1], "."))
      if (!is.na(diag_row$missing_what[1])) notes <- c(notes, paste0("Availability note: ", diag_row$missing_what[1], "."))
    }
    if (input$data_mode == "latest") {
      df <- selected_latest()
      if (nrow(df) == 0) notes <- c(notes, "No latest data are available for the selected indicator.")
      else if (!is.null(input$obs_date_select) && nzchar(input$obs_date_select)) {
        if (!as.Date(input$obs_date_select) %in% df$date)
          notes <- c(notes, paste0("Date ", input$obs_date_select, " is unavailable in the latest cache."))
      }
    } else {
      df <- selected_revision_obs()
      if (nrow(df) == 0) notes <- c(notes, "No revision data are available for the selected indicator.")
      else if (!is.null(input$obs_date_select) && nzchar(input$obs_date_select)) {
        if (!as.Date(input$obs_date_select) %in% df$observation_date)
          notes <- c(notes, paste0("Date ", input$obs_date_select, " is unavailable in the revision cache."))
      }
    }
    if (!is.null(input$annual_year_select) && nzchar(input$annual_year_select)) {
      annual_df <- selected_revision_annual()
      if (nrow(annual_df) == 0 || !as.integer(input$annual_year_select) %in% annual_df$year)
        notes <- c(notes, paste0("Annual data for ", input$annual_year_select, " are unavailable or incomplete for this indicator."))
    }
    if (length(notes) == 0) return(NULL)
    paste(notes, collapse = "\n")
  })
  
  output$availability_note_main   <- renderUI({ msg <- build_availability_message(); if (is.null(msg)) return(NULL); div(class = "warning-box", msg) })
  output$availability_note_window <- renderUI({ msg <- build_availability_message(); if (is.null(msg)) return(NULL); div(class = "warning-box", msg) })
  output$availability_note_annual <- renderUI({ msg <- build_availability_message(); if (is.null(msg)) return(NULL); div(class = "warning-box", msg) })
  
  # ---- Titles / subtitles ----
  mode_label <- function(m) switch(m,
                                   "latest" = "latest revised", "vintage" = "revision history",
                                   "revision" = "first vs latest (one date)", "comparison" = "first vs latest (over time)", m)
  
  output$main_title <- renderText({
    req(input$series_select)
    diag_row <- selected_diag()
    if (nrow(diag_row) == 0) return("Indicator Explorer")
    paste0(diag_row$theme[1], " - ", diag_row$label[1], "  (", mode_label(input$data_mode), ")")
  })
  output$main_subtitle <- renderText({
    req(input$series_select)
    diag_row <- selected_diag()
    if (nrow(diag_row) == 0) return("")
    obs_text <- if (!is.null(input$obs_date_select) && nzchar(input$obs_date_select)) input$obs_date_select else "N/A"
    paste0("Source: ", diag_row$source_used[1], "  |  Selected date: ", obs_text,
           "  |  Window: ", input$history_window, "  |  Format: ", input$transform)
  })
  output$window_title <- renderText({
    req(input$series_select)
    diag_row <- selected_diag()
    if (nrow(diag_row) == 0) return("Crisis-Window Comparison")
    paste0(diag_row$theme[1], " - ", diag_row$label[1], ": revisions during the selected crisis window")
  })
  output$window_subtitle <- renderText({
    req(input$window_select)
    label <- window_meta %>% filter(window_id == input$window_select) %>% pull(window_label)
    paste0("Selected window: ", label)
  })
  output$annual_title <- renderText({
    req(input$series_select)
    diag_row <- selected_diag()
    if (nrow(diag_row) == 0) return("Annual Revision Impact")
    paste0(diag_row$theme[1], " - ", diag_row$label[1], ": annual revision impact")
  })
  output$annual_subtitle <- renderText({
    year_text <- if (!is.null(input$annual_year_select) && nzchar(input$annual_year_select)) input$annual_year_select else "N/A"
    paste0("Selected year: ", year_text)
  })
  
  # ---- Processing flicker ----
  observeEvent(
    list(input$series_select, input$data_mode, input$obs_date_select, input$history_window, input$transform),
    { runtime_state$calc_main <- "Updating view..."; on.exit({ runtime_state$calc_main <- "" }, add = TRUE) },
    ignoreInit = TRUE
  )
  
  observeEvent(input$reload_cache, {
    id <- showNotification("Reloading local cache...", duration = NULL, closeButton = FALSE)
    tryCatch({
      cn <- load_caches()
      runtime_state$latest <- cn$latest
      runtime_state$revision_panel <- cn$revision_panel
      runtime_state$revision_obs <- cn$revision_obs
      runtime_state$revision_annual <- cn$revision_annual
      runtime_state$diagnostics <- cn$diagnostics
      runtime_state$status_text <- "Local cache reloaded into the app."
    }, error = function(e) {
      runtime_state$status_text <- paste("Reload failed:", conditionMessage(e))
    })
    removeNotification(id)
  })
  
  # ---- Main plot ----
  output$main_mode_plot <- renderPlot({
    req(input$series_select, input$data_mode, input$obs_date_select)
    
    if (input$data_mode == "latest") {
      df <- selected_latest()
      if (nrow(df) == 0) { plot.new(); text(0.5, 0.5, "No latest data are available."); return(invisible(NULL)) }
      obs_date <- as.Date(input$obs_date_select)
      label_name <- unique(df$label)[1]
      df <- df %>% mutate(row_id = row_number())
      selected_row <- df %>% filter(date == obs_date)
      if (nrow(selected_row) != 1) { plot.new(); text(0.5, 0.5, "Selected date is unavailable."); return(invisible(NULL)) }
      selected_id <- selected_row$row_id[1]
      df_plot <- switch(input$history_window,
                        "local_8"  = df %>% filter(row_id >= selected_id - 8,  row_id <= selected_id + 8),
                        "local_16" = df %>% filter(row_id >= selected_id - 16, row_id <= selected_id + 16),
                        df)
      df_plot <- apply_transform(df_plot, input$transform, date_var = "date", value_var = "value", group_var = "series")
      highlight_df <- df_plot %>% filter(date == obs_date)
      p <- ggplot(df_plot, aes(x = date, y = plot_value))
      if (nrow(df_plot) <= 1) p <- p + geom_point(size = 3, color = COL_REVISED)
      else p <- p + geom_line(linewidth = 1, color = COL_REVISED) + geom_point(data = highlight_df, size = 3, color = COL_REVISED)
      print(p + labs(title = paste0(label_name, ": latest revised series"),
                     subtitle = paste0("Highlighted date: ", obs_date),
                     x = NULL, y = input$transform) +
              theme_minimal(base_size = 13))
      return(invisible(NULL))
    }
    
    if (input$data_mode == "vintage") {
      df <- selected_revision_panel() %>% filter(observation_date == as.Date(input$obs_date_select))
      if (nrow(df) == 0) { plot.new(); text(0.5, 0.5, "No vintage path is available for this date."); return(invisible(NULL)) }
      label_name <- unique(df$label)[1]
      p <- ggplot(df, aes(x = vintage_date, y = value))
      if (nrow(df) <= 1) p <- p + geom_point(size = 3, color = COL_REVISED)
      else p <- p + geom_line(linewidth = 1, color = COL_REVISED) + geom_point(size = 1.8, color = COL_REVISED)
      print(p + labs(title = paste0(label_name, ": how the estimate for ", input$obs_date_select, " was revised"),
                     subtitle = "Each point is a successive release (vintage) of the same period's value.",
                     x = "Release (vintage) date", y = "Estimated value") +
              theme_minimal(base_size = 13))
      return(invisible(NULL))
    }
    
    if (input$data_mode == "revision") {
      df <- selected_revision_obs() %>% filter(observation_date == as.Date(input$obs_date_select))
      if (nrow(df) == 0) { plot.new(); text(0.5, 0.5, "No revision data are available for this date."); return(invisible(NULL)) }
      gap_df <- tibble(
        version = factor(c("First release", "Latest revised"), levels = c("First release", "Latest revised")),
        value = c(df$first_value[1], df$latest_value[1])
      )
      label_name <- unique(df$label)[1]
      print(
        ggplot(gap_df, aes(x = version, y = value, fill = version)) +
          geom_col(width = 0.6) +
          scale_fill_manual(values = c("First release" = COL_FIRST, "Latest revised" = COL_REVISED), guide = "none") +
          labs(title = paste0(label_name, ": first release vs latest for ", input$obs_date_select),
               x = NULL, y = "Value") +
          theme_minimal(base_size = 13)
      )
      return(invisible(NULL))
    }
    
    if (input$data_mode == "comparison") {
      df <- selected_revision_obs() %>% mutate(row_id = row_number())
      if (nrow(df) == 0) { plot.new(); text(0.5, 0.5, "No comparison data are available."); return(invisible(NULL)) }
      obs_date <- as.Date(input$obs_date_select)
      selected_row <- df %>% filter(observation_date == obs_date)
      if (nrow(selected_row) != 1) { plot.new(); text(0.5, 0.5, "Selected date is unavailable in comparison mode."); return(invisible(NULL)) }
      selected_id <- selected_row$row_id[1]
      df_plot <- switch(input$history_window,
                        "local_8"  = df %>% filter(row_id >= selected_id - 8,  row_id <= selected_id + 8),
                        "local_16" = df %>% filter(row_id >= selected_id - 16, row_id <= selected_id + 16),
                        df)
      label_name <- unique(df_plot$label)[1]
      p <- ggplot(df_plot, aes(x = observation_date))
      if (nrow(df_plot) <= 1) {
        p <- p +
          geom_point(aes(y = first_value,  color = "First release (real-time)"), size = 3) +
          geom_point(aes(y = latest_value, color = "Latest revised"), size = 3)
      } else {
        p <- p +
          geom_line(aes(y = first_value,  color = "First release (real-time)"), linewidth = 1) +
          geom_line(aes(y = latest_value, color = "Latest revised"), linewidth = 1) +
          geom_point(data = df_plot %>% filter(observation_date == obs_date), aes(y = latest_value), size = 2.5, color = COL_REVISED)
      }
      print(
        p +
          scale_color_manual(values = c("First release (real-time)" = COL_FIRST, "Latest revised" = COL_REVISED), name = NULL) +
          labs(title = paste0(label_name, ": first release vs latest revised"),
               subtitle = paste0("Highlighted date: ", obs_date, ". The gap-bar panel below shows the largest revisions in this displayed window."),
               x = NULL, y = "Value") +
          theme_minimal(base_size = 13) +
          theme(legend.position = "top")
      )
      return(invisible(NULL))
    }
  })
  
  # ---- Revision-gap snapshot for the Indicator Explorer ----
  output$main_gap_snapshot_header <- renderUI({
    if ((input$data_mode %||% "") != "comparison") return(NULL)
    tagList(
      h4("Largest revisions in this display window"),
      div(class = "help-box",
          HTML("Bars above zero mean the first release was later revised <strong>up</strong>; bars below zero mean it was later revised <strong>down</strong>. This panel separates revision size and direction from the main trend chart."))
    )
  })

  output$main_gap_snapshot_plot <- renderPlotly({
    req(input$series_select, input$data_mode, input$obs_date_select)
    if (input$data_mode != "comparison") {
      return(plotly::plot_ly() %>%
               plotly::layout(
                 title = "Revision-gap bars appear in first-vs-latest comparison mode.",
                 xaxis = list(visible = FALSE),
                 yaxis = list(visible = FALSE)
               ))
    }

    df <- selected_revision_obs() %>% mutate(row_id = row_number())
    if (nrow(df) == 0) {
      return(plotly::plot_ly() %>%
               plotly::layout(
                 title = "No revision-gap data are available.",
                 xaxis = list(visible = FALSE),
                 yaxis = list(visible = FALSE)
               ))
    }

    obs_date <- as.Date(input$obs_date_select)
    selected_row <- df %>% filter(observation_date == obs_date)
    if (nrow(selected_row) != 1) {
      return(plotly::plot_ly() %>%
               plotly::layout(
                 title = "Selected date is unavailable in comparison mode.",
                 xaxis = list(visible = FALSE),
                 yaxis = list(visible = FALSE)
               ))
    }

    selected_id <- selected_row$row_id[1]
    df_plot <- switch(input$history_window,
                      "local_8"  = df %>% filter(row_id >= selected_id - 8,  row_id <= selected_id + 8),
                      "local_16" = df %>% filter(row_id >= selected_id - 16, row_id <= selected_id + 16),
                      df)

    gap_base <- df_plot %>%
      mutate(
        revision_gap_plot = ifelse(is.na(revision_gap), latest_value - first_value, revision_gap),
        abs_gap_plot = abs(revision_gap_plot)
      ) %>%
      filter(is.finite(revision_gap_plot), is.finite(abs_gap_plot))

    if (nrow(gap_base) == 0) {
      return(plotly::plot_ly() %>%
               plotly::layout(
                 title = "No finite revision gaps are available in this display window.",
                 xaxis = list(visible = FALSE),
                 yaxis = list(visible = FALSE)
               ))
    }

    top_gaps <- gap_base %>% arrange(desc(abs_gap_plot)) %>% slice_head(n = 6)
    selected_gap <- gap_base %>% filter(observation_date == obs_date)
    gap_df <- bind_rows(selected_gap, top_gaps) %>%
      distinct(observation_date, .keep_all = TRUE) %>%
      arrange(observation_date) %>%
      mutate(
        date_label = factor(as.character(observation_date), levels = as.character(observation_date)),
        revision_direction = ifelse(revision_gap_plot >= 0, "Revised up", "Revised down"),
        hover_text = paste0(
          "Date: ", observation_date,
          "<br>Direction: ", revision_direction,
          "<br>First release: ", formatC(first_value, format = "f", digits = 3),
          "<br>Latest revised: ", formatC(latest_value, format = "f", digits = 3),
          "<br>Revision gap: ", ifelse(revision_gap_plot >= 0, "+", ""),
          formatC(revision_gap_plot, format = "f", digits = 3)
        )
      )

    label_name <- unique(gap_df$label)[1]
    p <- ggplot(gap_df, aes(x = date_label, y = revision_gap_plot,
                            fill = revision_direction, text = hover_text)) +
      geom_col(width = 0.65) +
      geom_hline(yintercept = 0, color = "#555555") +
      coord_flip() +
      scale_fill_manual(values = c("Revised up" = COL_REVISED, "Revised down" = COL_FIRST), name = NULL) +
      labs(
        title = NULL,
        subtitle = NULL,
        x = NULL,
        y = "Revision gap"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        legend.position = "top",
        plot.title = element_blank(),
        plot.subtitle = element_blank()
      )

    plotly::ggplotly(p, tooltip = "text") %>%
      plotly::layout(
        margin = list(t = 35),
        legend = list(orientation = "h", x = 0, y = 1.10),
        hoverlabel = list(bgcolor = "white", font = list(color = "#1f2933"), align = "left")
      )
  })

  # ---- Main table ----
  output$main_mode_table <- renderDT({
    req(input$data_mode, input$series_select, input$obs_date_select)
    diag_row <- selected_diag()
    
    if (input$data_mode == "latest") {
      out <- selected_latest() %>%
        filter(date == as.Date(input$obs_date_select)) %>%
        transmute(
          Topic = theme, Indicator = label,
          Source = diag_row$source_used[1] %||% NA_character_,
          Coverage_Start = suppressWarnings(min(selected_latest()$date, na.rm = TRUE)),
          Coverage_End = suppressWarnings(max(selected_latest()$date, na.rm = TRUE)),
          Date = date, Latest_Revised_Value = round(value, 4), Display_Format = input$transform
        )
      if (nrow(out) == 0) return(datatable(tibble(Message = "No latest data are available for this selection."), options = list(dom = "t"), rownames = FALSE))
      return(datatable(out, options = list(dom = "t"), rownames = FALSE))
    }
    
    if (input$data_mode == "vintage") {
      out <- selected_revision_panel() %>%
        filter(observation_date == as.Date(input$obs_date_select)) %>%
        arrange(vintage_date) %>%
        transmute(Date = observation_date, Release_Vintage_Date = vintage_date, Value = round(value, 6))
      if (nrow(out) == 0) return(datatable(tibble(Message = "No vintage data are available for this selection."), options = list(dom = "t"), rownames = FALSE))
      return(datatable(out, rownames = FALSE))
    }
    
    if (input$data_mode %in% c("revision", "comparison")) {
      out <- selected_revision_obs() %>%
        filter(observation_date == as.Date(input$obs_date_select)) %>%
        transmute(
          Topic = theme, Indicator = label,
          Source = diag_row$source_used[1] %||% NA_character_,
          Date = observation_date,
          First_Release_Date = first_vintage_date, Latest_Vintage_Date = latest_vintage_date,
          First_Release_Value = round(first_value, 6), Latest_Revised_Value = round(latest_value, 6),
          Revision_Gap = round(revision_gap, 6), Absolute_Revision_Gap = round(abs_revision_gap, 6),
          Number_of_Vintages = n_vintages
        )
      if (nrow(out) == 0) return(datatable(tibble(Message = "No revision data are available for this selection."), options = list(dom = "t"), rownames = FALSE))
      return(datatable(out, options = list(dom = "t"), rownames = FALSE))
    }
  })
  
  # ---- AI explainer ----
  ai_result <- eventReactive(input$ai_explain_btn, {
    req(input$series_select)
    diag_row <- selected_diag()
    label_name <- if (nrow(diag_row) > 0) diag_row$label[1] else input$series_select
    mode <- input$data_mode
    
    context <- paste0(
      "Indicator: ", label_name, ". View mode: ", mode_label(mode),
      ". Display format: ", input$transform, "."
    )
    
    if (mode %in% c("revision", "comparison") && nzchar(input$obs_date_select %||% "")) {
      row <- selected_revision_obs() %>% filter(observation_date == as.Date(input$obs_date_select))
      if (nrow(row) == 1) {
        context <- paste0(
          context,
          " For the date ", input$obs_date_select,
          ", the first-release value was ", round(row$first_value[1], 3),
          " and the latest revised value is ", round(row$latest_value[1], 3),
          " (revision gap = ", round(row$revision_gap[1], 3),
          ", across ", row$n_vintages[1], " vintages)."
        )
      }
    } else if (mode == "latest" && nzchar(input$obs_date_select %||% "")) {
      row <- selected_latest() %>% filter(date == as.Date(input$obs_date_select))
      if (nrow(row) == 1) context <- paste0(context, " The latest revised value on ", input$obs_date_select, " is ", round(row$value[1], 3), ".")
    }
    
    prompt <- paste0(
      "You are helping a non-economist read a dashboard that compares first-release (real-time) U.S. economic data ",
      "against later revised values. Explain the following in 3-4 short sentences, in plain English, accurately. ",
      "Make clear this is about DATA REVISION (the same period re-estimated over time), not a forecast. ",
      "If a revision gap is given, say what its size and sign imply about how the early estimate was later corrected, ",
      "and add one sentence of caution that revisions are normal and not errors. Do not invent numbers.\n\n",
      "Context:\n", context
    )
    ai_explain(prompt)
  }, ignoreInit = TRUE)
  
  output$ai_explain_ui <- renderUI({
    txt <- tryCatch(ai_result(), error = function(e) NULL)
    if (is.null(txt) || !nzchar(txt)) return(NULL)
    div(class = "ai-box", strong("AI plain-English summary"), tags$div(style = "margin-top:6px;", txt))
  })
  
  # ---- Crisis-window + annual computation ----
  revision_run <- eventReactive(input$run_revision, {
    runtime_state$calc_window <- "Processing..."; runtime_state$calc_annual <- "Processing..."
    on.exit({ runtime_state$calc_window <- ""; runtime_state$calc_annual <- "" }, add = TRUE)
    id <- showNotification("Computing window comparison and annual impact...", duration = NULL, closeButton = FALSE)
    on.exit(removeNotification(id), add = TRUE)
    
    win <- window_meta %>% filter(window_id == input$window_select)
    window_df <- selected_revision_obs() %>%
      filter(observation_date >= win$start_date, observation_date <= win$end_date) %>%
      arrange(observation_date)
    annual_df <- selected_revision_obs() %>%
      filter(year == as.integer(input$annual_year_select)) %>%
      arrange(observation_date)
    annual_summary_df <- selected_revision_annual() %>% filter(year == as.integer(input$annual_year_select))
    
    runtime_state$status_text <- paste0(
      "Analysis computed for ", input$series_select,
      " | window: ", input$window_select, " | year: ", input$annual_year_select
    )
    list(window = window_df, annual = annual_df, annual_summary = annual_summary_df)
  }, ignoreInit = TRUE)
  
  output$window_gap_plot <- renderPlot({
    req(input$run_revision > 0)
    df <- revision_run()$window
    if (nrow(df) == 0) { plot.new(); text(0.5, 0.5, "No window comparison data are available."); return(invisible(NULL)) }
    print(
      ggplot(df, aes(x = observation_date, y = revision_gap)) +
        geom_col(fill = COL_REVISED) +
        geom_hline(yintercept = 0, color = "#666") +
        labs(title = "Revision gap by date (latest revised - first release)",
             subtitle = "Bars above zero: the early number was too low. Below zero: too high.",
             x = NULL, y = "Revision gap") +
        theme_minimal(base_size = 13)
    )
  })
  
  output$window_summary_table <- renderDT({
    req(input$run_revision > 0)
    datatable(summarize_window_gaps(revision_run()$window), rownames = FALSE, options = list(dom = "t"))
  })
  
  output$window_gap_table <- renderDT({
    req(input$run_revision > 0)
    df <- revision_run()$window %>%
      transmute(
        Date = observation_date, First_Release_Date = first_vintage_date, Latest_Vintage_Date = latest_vintage_date,
        First_Release_Value = round(first_value, 3), Latest_Revised_Value = round(latest_value, 3),
        Revision_Gap = round(revision_gap, 3), Absolute_Revision_Gap = round(abs_revision_gap, 3),
        Number_of_Vintages = n_vintages,
        Cumulative_Signed_Gap = round(cumulative_signed_gap, 3), Cumulative_Absolute_Gap = round(cumulative_abs_gap, 3)
      )
    datatable(df, rownames = FALSE)
  })
  
  output$annual_gap_plot <- renderPlot({
    req(input$run_revision > 0)
    df <- revision_run()$annual
    if (nrow(df) == 0) { plot.new(); text(0.5, 0.5, "No annual comparison data are available."); return(invisible(NULL)) }
    p <- ggplot(df, aes(x = observation_date))
    if (nrow(df) <= 1) {
      p <- p +
        geom_point(aes(y = first_value,  color = "First release (real-time)"), size = 3) +
        geom_point(aes(y = latest_value, color = "Latest revised"), size = 3)
    } else {
      p <- p +
        geom_line(aes(y = first_value,  color = "First release (real-time)"), linewidth = 1) +
        geom_line(aes(y = latest_value, color = "Latest revised"), linewidth = 1)
    }
    print(
      p +
        scale_color_manual(values = c("First release (real-time)" = COL_FIRST, "Latest revised" = COL_REVISED), name = NULL) +
        labs(title = paste0("Year ", input$annual_year_select, ": first release vs latest revised"),
             subtitle = "The gap-bar panel below shows whether each observation was revised upward or downward.",
             x = NULL, y = "Value") +
        theme_minimal(base_size = 13) + theme(legend.position = "top")
    )
  })
  
  output$annual_gap_snapshot_plot <- renderPlotly({
    req(input$run_revision > 0)
    df <- revision_run()$annual
    if (nrow(df) == 0) {
      return(plotly::plot_ly() %>%
               plotly::layout(
                 title = "No annual revision-gap data are available.",
                 xaxis = list(visible = FALSE),
                 yaxis = list(visible = FALSE)
               ))
    }

    gap_df <- df %>%
      mutate(
        revision_gap_plot = ifelse(is.na(revision_gap), latest_value - first_value, revision_gap),
        abs_gap_plot = abs(revision_gap_plot)
      ) %>%
      filter(is.finite(revision_gap_plot), is.finite(abs_gap_plot)) %>%
      arrange(observation_date)

    if (nrow(gap_df) == 0) {
      return(plotly::plot_ly() %>%
               plotly::layout(
                 title = "No finite annual revision gaps are available.",
                 xaxis = list(visible = FALSE),
                 yaxis = list(visible = FALSE)
               ))
    }

    if (nrow(gap_df) > 12) {
      gap_df <- gap_df %>% arrange(desc(abs_gap_plot)) %>% slice_head(n = 12) %>% arrange(observation_date)
    }

    gap_df <- gap_df %>%
      mutate(
        date_label = factor(as.character(observation_date), levels = as.character(observation_date)),
        revision_direction = ifelse(revision_gap_plot >= 0, "Revised up", "Revised down"),
        hover_text = paste0(
          "Date: ", observation_date,
          "<br>Direction: ", revision_direction,
          "<br>First release: ", formatC(first_value, format = "f", digits = 3),
          "<br>Latest revised: ", formatC(latest_value, format = "f", digits = 3),
          "<br>Revision gap: ", ifelse(revision_gap_plot >= 0, "+", ""),
          formatC(revision_gap_plot, format = "f", digits = 3)
        )
      )

    p <- ggplot(gap_df, aes(x = date_label, y = revision_gap_plot,
                            fill = revision_direction, text = hover_text)) +
      geom_col(width = 0.65) +
      geom_hline(yintercept = 0, color = "#555555") +
      coord_flip() +
      scale_fill_manual(values = c("Revised up" = COL_REVISED, "Revised down" = COL_FIRST), name = NULL) +
      labs(
        title = NULL,
        subtitle = NULL,
        x = NULL,
        y = "Revision gap"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        legend.position = "top",
        plot.title = element_blank(),
        plot.subtitle = element_blank()
      )

    plotly::ggplotly(p, tooltip = "text") %>%
      plotly::layout(
        margin = list(t = 35),
        legend = list(orientation = "h", x = 0, y = 1.10),
        hoverlabel = list(bgcolor = "white", font = list(color = "#1f2933"), align = "left")
      )
  })

  output$annual_summary_table <- renderDT({
    req(input$run_revision > 0)
    df <- revision_run()$annual_summary
    if (nrow(df) == 0) return(datatable(tibble(Message = "No annual summary data are available."), options = list(dom = "t"), rownames = FALSE))
    out <- df %>%
      transmute(
        Year = year, N_Obs = n_obs,
        Annual_Avg_First_Release = round(annual_avg_first, 3), Annual_Avg_Latest = round(annual_avg_latest, 3),
        Annual_Avg_Gap = round(annual_avg_gap, 3),
        Annual_Sum_Signed_Gap = round(annual_sum_signed_gap, 3), Annual_Sum_Absolute_Gap = round(annual_sum_abs_gap, 3),
        Max_Absolute_Gap = round(max_abs_gap, 3),
        Cumulative_Annual_Signed_Gap = round(cumulative_annual_signed_gap, 3),
        Cumulative_Annual_Absolute_Gap = round(cumulative_annual_abs_gap, 3)
      )
    datatable(out, rownames = FALSE)
  })
  
  output$annual_detail_table <- renderDT({
    req(input$run_revision > 0)
    df <- revision_run()$annual %>%
      transmute(
        Date = observation_date, First_Release_Date = first_vintage_date, Latest_Vintage_Date = latest_vintage_date,
        First_Release_Value = round(first_value, 3), Latest_Revised_Value = round(latest_value, 3),
        Revision_Gap = round(revision_gap, 3), Absolute_Revision_Gap = round(abs_revision_gap, 3),
        Number_of_Vintages = n_vintages
      )
    datatable(df, rownames = FALSE)
  })
  
  # ---- Dynamic demo: revision replay ----
  output$replay_controls <- renderUI({
    df <- selected_revision_obs()
    n <- nrow(df)
    if (n < 2) return(div(class = "help-box", "Revision replay needs at least two observations for this indicator."))
    sliderInput(
      "replay_n", "Reveal observations up to:",
      min = 2, max = n, value = min(12L, n), step = 1,
      animate = animationOptions(interval = 850, loop = TRUE)
    )
  })
  
  output$replay_plot <- renderPlot({
    df <- selected_revision_obs()
    if (nrow(df) < 2) { plot.new(); text(0.5, 0.5, "Not enough data to replay for this indicator."); return(invisible(NULL)) }
    k <- input$replay_n %||% min(12L, nrow(df))
    k <- max(2L, min(as.integer(k), nrow(df)))
    d <- df %>% arrange(observation_date) %>% slice(1:k)
    label_name <- unique(d$label)[1]
    full_range <- range(c(df$first_value, df$latest_value), na.rm = TRUE)
    print(
      ggplot(d, aes(x = observation_date)) +
        geom_line(aes(y = first_value,  color = "First release (real-time)"), linewidth = 1) +
        geom_line(aes(y = latest_value, color = "Latest revised"), linewidth = 1) +
        geom_point(aes(y = first_value,  color = "First release (real-time)"), size = 1.6) +
        geom_point(aes(y = latest_value, color = "Latest revised"), size = 1.6) +
        scale_color_manual(values = c("First release (real-time)" = COL_FIRST, "Latest revised" = COL_REVISED), name = NULL) +
        coord_cartesian(ylim = full_range) +
        labs(title = paste0(label_name, ": revision replay"),
             subtitle = "Press play on the slider. Where the lines separate, the early estimate was later revised.",
             x = NULL, y = "Value") +
        theme_minimal(base_size = 13) + theme(legend.position = "top")
    )
  })
  
  # ---- AI & Jobs module (only if it loaded) ----
  if (ai_jobs_loaded) {
    unrate_fallback <- tryCatch({
      runtime_state$latest %>%
        filter(series == "UNRATE") %>%
        transmute(date, value) %>%
        arrange(date)
    }, error = function(e) NULL)
    tryCatch(
      ai_jobs_server("ai_jobs", unrate_fallback = unrate_fallback),
      error = function(e) message("AI & Jobs server failed: ", conditionMessage(e))
    )
  }
  # ---- Revisions in Context module (only if it loaded) ----
  if (context_loaded) {
    tryCatch(
      context_server("context",
                     episode_summary = context_episode_summary,
                     taylor          = context_taylor,
                     recessions      = context_recessions,
                     ctx_meta        = context_meta,
                     revision_obs    = revision_obs_data),
      error = function(e) message("Revisions-in-Context server failed: ", conditionMessage(e))
    )
  }
  # ---- Diagnostics ----
  output$diagnostics_table <- renderDT({
    base <- runtime_state$diagnostics
    have <- intersect(c("series", "source_used", "rtdsm_status", "latest_available",
                        "revision_available", "annual_available", "missing_what"), names(base))
    df <- base %>% select(all_of(have))
    datatable(df, rownames = FALSE)
  })
}

shinyApp(ui, server)
