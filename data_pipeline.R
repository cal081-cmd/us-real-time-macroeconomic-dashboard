library(dplyr)
library(purrr)
library(readr)
library(jsonlite)
library(tibble)
library(lubridate)
library(here)

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# ============================================================
# data_pipeline.R
# Data preparation pipeline for the real-time macroeconomic dashboard.
#
# This script builds the cache files used by the Shiny app. It prepares
# latest macroeconomic series, vintage/revision panels, observation- and
# annual-level revision summaries, diagnostics, and derived context files
# used by the cross-indicator and Taylor-rule views.
#
# The Shiny app reads the saved files from data/ and does not source this
# script at runtime.
# ============================================================

cat("Project root detected by here():\n")
print(here::here())

dir.create(here::here("data"), showWarnings = FALSE, recursive = TRUE)
dir.create(here::here("data_raw"), showWarnings = FALSE, recursive = TRUE)
dir.create(here::here("data_raw", "phillyfed"), showWarnings = FALSE, recursive = TRUE)

latest_cache_path       <- here::here("data", "latest_series_cache.rds")
revision_panel_path     <- here::here("data", "revision_panel_cache.rds")
revision_obs_path       <- here::here("data", "revision_observation_cache.rds")
revision_annual_path    <- here::here("data", "revision_annual_cache.rds")
pipeline_diag_rds_path  <- here::here("data", "pipeline_diagnostics.rds")
pipeline_diag_csv_path  <- here::here("data", "pipeline_diagnostics.csv")

context_episode_summary_path <- here::here("data", "context_episode_summary.rds")
context_taylor_path          <- here::here("data", "context_taylor.rds")
context_recessions_path      <- here::here("data", "context_recessions.rds")
context_meta_path            <- here::here("data", "context_meta.rds")

phillyfed_dir <- here::here("data_raw", "phillyfed")

# ------------------------------------------------------------
# FRED API configuration
# The pipeline reads the FRED API key from the local R environment.
# For local development, define FRED_API_KEY in a project-level
# .Renviron file or in the user's system environment. The key is not
# stored in this script.
# ------------------------------------------------------------

local_renviron_path <- here::here(".Renviron")

if (file.exists(local_renviron_path)) {
  readRenviron(local_renviron_path)
}

local_env_path <- here::here(".env")

if (file.exists(local_env_path) && requireNamespace("dotenv", quietly = TRUE)) {
  dotenv::load_dot_env(file = local_env_path)
}

fred_key <- Sys.getenv("FRED_API_KEY", unset = "")
has_fred <- nzchar(fred_key)

if (!has_fred) {
  message(
    "FRED_API_KEY is not available in the local environment. ",
    "The pipeline will use local RTDSM files where possible. ",
    "Series requiring FRED or ALFRED access may be unavailable until FRED_API_KEY is configured."
  )
}

if (!has_fred) {
  message(
    "FRED_API_KEY is empty. ",
    "RTDSM-local files will be used where available. ",
    "Series requiring FRED/ALFRED fallback (for example FEDFUNDS) may remain unavailable ",
    "unless you set a local FRED_API_KEY in your environment."
  )
}

# ------------------------------------------------------------
# Optional package checks for RTDSM Excel parsing
# ------------------------------------------------------------
has_readxl <- requireNamespace("readxl", quietly = TRUE)
has_tidyr  <- requireNamespace("tidyr", quietly = TRUE)

if (!has_readxl) {
  message("Package 'readxl' is not installed. RTDSM Excel files cannot be read until it is installed.")
}
if (!has_tidyr) {
  message("Package 'tidyr' is not installed. RTDSM Excel files cannot be reshaped until it is installed.")
}

# ------------------------------------------------------------
# Indicator registry
# revision_required:
#   TRUE  = should try to build revision history if possible
# latest_required:
#   TRUE  = expected in latest cache for the deployed app
# ------------------------------------------------------------
indicator_registry <- tibble::tribble(
  ~theme, ~series, ~label, ~freq_group, ~obs_keep, ~tail_refresh_n, ~revision_expected, ~latest_required,
  "Inflation",              "PCEPI",    "PCE Price Index",       "monthly",   120L, 12L, TRUE,  TRUE,
  "Labor Market",           "UNRATE",   "Unemployment Rate",     "monthly",   120L, 12L, TRUE,  TRUE,
  "Policy Restrictiveness", "FEDFUNDS", "Federal Funds Rate",    "monthly",   120L, 12L, TRUE,  TRUE,
  "Growth Capacity",        "GDPC1",    "Real GDP",              "quarterly",  80L,  8L, TRUE,  TRUE,
  "Recession Risk",         "INDPRO",   "Industrial Production", "monthly",   120L, 12L, TRUE,  TRUE
)

# ------------------------------------------------------------
# Official RTDSM file specs
# PCEPI is mapped to PCON because that is the closest downloaded RTDSM series.
# ------------------------------------------------------------
get_rtdsm_spec <- function(series_id) {
  if (series_id == "GDPC1") {
    return(list(
      available = TRUE,
      source_key = "ROUTPUT",
      primary_file = "ROUTPUTQvQd.xlsx",
      auxiliary_files = c("routputMvQd.xlsx", "routput_first_second_third.xlsx"),
      note = "Use quarterly full-vintage history as primary RTDSM input for GDPC1."
    ))
  }
  
  if (series_id == "UNRATE") {
    return(list(
      available = TRUE,
      source_key = "RUC",
      primary_file = "rucQvMd.xlsx",
      auxiliary_files = character(),
      note = "Use quarterly-vintage/monthly-observation RTDSM file for UNRATE."
    ))
  }
  
  if (series_id == "INDPRO") {
    return(list(
      available = TRUE,
      source_key = "IPT",
      primary_file = "iptMvMd.xlsx",
      auxiliary_files = c("ipt_first_second_third.xlsx"),
      note = "Use total industrial production RTDSM monthly-vintage file as primary input."
    ))
  }
  
  if (series_id == "PCEPI") {
    return(list(
      available = TRUE,
      source_key = "PCON",
      primary_file = "pconQvQd.xlsx",
      auxiliary_files = character(),
      note = "Approximate RTDSM mapping: using PCON as the closest downloaded RTDSM counterpart to FRED PCEPI."
    ))
  }
  
  if (series_id == "FEDFUNDS") {
    return(list(
      available = FALSE,
      source_key = NA_character_,
      primary_file = NA_character_,
      auxiliary_files = character(),
      note = "No RTDSM mapping configured. FRED/ALFRED is required for this series."
    ))
  }
  
  list(
    available = FALSE,
    source_key = NA_character_,
    primary_file = NA_character_,
    auxiliary_files = character(),
    note = "No RTDSM mapping configured."
  )
}

# ------------------------------------------------------------
# Utilities
# ------------------------------------------------------------
safe_json <- function(url, retries = 6, sleep_sec = 0.8) {
  if (!has_fred) return(NULL)
  
  for (i in seq_len(retries)) {
    txt <- tryCatch(readLines(url, warn = FALSE), error = function(e) NULL)
    
    if (!is.null(txt) && length(txt) > 0) {
      out <- tryCatch(
        jsonlite::fromJSON(paste(txt, collapse = "")),
        error = function(e) NULL
      )
      if (!is.null(out)) return(out)
    }
    
    Sys.sleep(sleep_sec * i)
  }
  
  NULL
}

parse_rtdsm_period <- function(x) {
  if (inherits(x, "Date")) return(as.Date(x))
  
  x_chr <- as.character(x)
  x_chr <- trimws(x_chr)
  
  out <- rep(as.Date(NA), length(x_chr))
  
  suppressWarnings({
    x_num <- as.numeric(x_chr)
  })
  idx_num <- !is.na(x_num) & grepl("^[0-9.]+$", x_chr)
  if (any(idx_num)) {
    out[idx_num] <- as.Date(x_num[idx_num], origin = "1899-12-30")
  }
  
  idx_q_obs <- grepl("^\\d{4}:Q[1-4]$", x_chr)
  if (any(idx_q_obs)) {
    yr <- as.integer(substr(x_chr[idx_q_obs], 1, 4))
    q  <- as.integer(sub("^\\d{4}:Q", "", x_chr[idx_q_obs]))
    mo <- c(1L, 4L, 7L, 10L)[q]
    out[idx_q_obs] <- as.Date(sprintf("%04d-%02d-01", yr, mo))
  }
  
  idx_m_obs <- grepl("^\\d{4}:\\d{2}$", x_chr)
  if (any(idx_m_obs)) {
    yr <- as.integer(substr(x_chr[idx_m_obs], 1, 4))
    mo <- as.integer(substr(x_chr[idx_m_obs], 6, 7))
    out[idx_m_obs] <- as.Date(sprintf("%04d-%02d-01", yr, mo))
  }
  
  idx_q_vintage <- grepl("^[A-Za-z]+\\d{2}Q[1-4]$", x_chr)
  if (any(idx_q_vintage)) {
    yr2 <- as.integer(sub(".*?(\\d{2})Q[1-4]$", "\\1", x_chr[idx_q_vintage]))
    q   <- as.integer(sub("^.*\\d{2}Q([1-4])$", "\\1", x_chr[idx_q_vintage]))
    yr  <- ifelse(yr2 >= 50, 1900 + yr2, 2000 + yr2)
    mo  <- c(1L, 4L, 7L, 10L)[q]
    out[idx_q_vintage] <- as.Date(sprintf("%04d-%02d-01", yr, mo))
  }
  
  idx_m_vintage <- grepl("^[A-Za-z]+\\d{2}M\\d{1,2}$", x_chr)
  if (any(idx_m_vintage)) {
    yr2 <- as.integer(sub(".*?(\\d{2})M\\d{1,2}$", "\\1", x_chr[idx_m_vintage]))
    mo  <- as.integer(sub("^.*\\d{2}M(\\d{1,2})$", "\\1", x_chr[idx_m_vintage]))
    yr  <- ifelse(yr2 >= 50, 1900 + yr2, 2000 + yr2)
    out[idx_m_vintage] <- as.Date(sprintf("%04d-%02d-01", yr, mo))
  }
  
  idx_ymd <- grepl("^\\d{4}-\\d{2}-\\d{2}$", x_chr)
  if (any(idx_ymd)) out[idx_ymd] <- as.Date(x_chr[idx_ymd])
  
  idx_ym <- grepl("^\\d{4}-\\d{2}$", x_chr)
  if (any(idx_ym)) out[idx_ym] <- as.Date(paste0(x_chr[idx_ym], "-01"))
  
  idx_slash <- grepl("^\\d{4}/\\d{2}/\\d{2}$", x_chr)
  if (any(idx_slash)) out[idx_slash] <- as.Date(gsub("/", "-", x_chr[idx_slash]))
  
  out
}

# ------------------------------------------------------------
# FRED latest-series fetch
# ------------------------------------------------------------
fetch_latest_series <- function(series_id, fred_key) {
  if (!has_fred) {
    return(tibble(date = as.Date(character()), value = numeric(), series = character()))
  }
  
  url <- paste0(
    "https://api.stlouisfed.org/fred/series/observations?",
    "series_id=", series_id,
    "&api_key=", fred_key,
    "&file_type=json"
  )
  
  out <- safe_json(url)
  
  if (is.null(out) || !"observations" %in% names(out) || !is.data.frame(out$observations)) {
    return(tibble(date = as.Date(character()), value = numeric(), series = character()))
  }
  
  out$observations %>%
    transmute(
      date = as.Date(date),
      value = suppressWarnings(as.numeric(value)),
      series = series_id
    ) %>%
    filter(!is.na(date))
}

# ------------------------------------------------------------
# RTDSM file discovery and ingestion
# ------------------------------------------------------------
find_rtdsm_local_file <- function(series_id) {
  spec <- get_rtdsm_spec(series_id)
  
  if (!isTRUE(spec$available) || is.na(spec$primary_file)) {
    return(NA_character_)
  }
  
  primary_path <- here::here("data_raw", "phillyfed", spec$primary_file)
  
  if (file.exists(primary_path)) {
    return(primary_path)
  }
  
  NA_character_
}

build_missing_rtdsm_message <- function(series_id) {
  spec <- get_rtdsm_spec(series_id)
  
  if (!isTRUE(spec$available) || is.na(spec$primary_file)) {
    return(spec$note)
  }
  
  expected_path <- here::here("data_raw", "phillyfed", spec$primary_file)
  
  paste0(
    "Missing RTDSM file: ", spec$primary_file,
    ". Please place it in ", expected_path,
    ". Falling back to FRED/ALFRED if available."
  )
}

read_rtdsm_wide_history <- function(file_path, series_id) {
  if (!has_readxl) {
    return(list(data = tibble(), status = "RTDSM_readxl_missing__fallback_to_FRED"))
  }
  
  if (!has_tidyr) {
    return(list(data = tibble(), status = "RTDSM_tidyr_missing__fallback_to_FRED"))
  }
  
  raw_df <- tryCatch(
    readxl::read_excel(file_path, .name_repair = "minimal"),
    error = function(e) NULL
  )
  
  if (is.null(raw_df) || !is.data.frame(raw_df) || ncol(raw_df) < 2) {
    return(list(data = tibble(), status = "RTDSM_read_failed__fallback_to_FRED"))
  }
  
  obs_col <- names(raw_df)[1]
  
  long_df <- raw_df %>%
    rename(obs_raw = !!obs_col) %>%
    mutate(obs_raw = as.character(obs_raw)) %>%
    mutate(across(-obs_raw, as.character)) %>%
    tidyr::pivot_longer(
      cols = -obs_raw,
      names_to = "vintage_raw",
      values_to = "value"
    ) %>%
    mutate(
      observation_date = parse_rtdsm_period(obs_raw),
      vintage_date = parse_rtdsm_period(vintage_raw),
      value = suppressWarnings(as.numeric(value)),
      series = series_id
    ) %>%
    filter(!is.na(observation_date), !is.na(vintage_date), !is.na(value)) %>%
    select(series, observation_date, vintage_date, value)
  
  if (nrow(long_df) == 0) {
    return(list(data = tibble(), status = "RTDSM_schema_not_parsed__fallback_to_FRED"))
  }
  
  list(
    data = long_df,
    status = paste0("RTDSM_loaded_from_", basename(file_path))
  )
}

load_rtdsm_series_if_available <- function(series_id) {
  spec <- get_rtdsm_spec(series_id)
  
  if (!isTRUE(spec$available)) {
    return(list(
      data = tibble(),
      status = "RTDSM_not_available_for_series__fallback_to_FRED",
      message = spec$note
    ))
  }
  
  file_path <- find_rtdsm_local_file(series_id)
  
  if (is.na(file_path) || !nzchar(file_path)) {
    return(list(
      data = tibble(),
      status = "RTDSM_missing__fallback_to_FRED",
      message = build_missing_rtdsm_message(series_id)
    ))
  }
  
  parsed <- read_rtdsm_wide_history(file_path, series_id)
  
  list(
    data = parsed$data,
    status = parsed$status,
    message = if (nrow(parsed$data) == 0) {
      paste0("RTDSM file was found but could not be parsed into a usable panel: ", file_path)
    } else {
      paste0("Loaded RTDSM from ", file_path)
    }
  )
}

# ------------------------------------------------------------
# Build latest cache
# Priority:
#   1) FRED latest if available
#   2) otherwise derive latest from RTDSM
#   3) if neither exists, record in diagnostics rather than failing
# ------------------------------------------------------------
build_latest_from_rtdsm <- function(series_id) {
  rtdsm_try <- load_rtdsm_series_if_available(series_id)
  
  if (nrow(rtdsm_try$data) == 0) {
    return(tibble(date = as.Date(character()), value = numeric(), series = character()))
  }
  
  rtdsm_try$data %>%
    group_by(series, observation_date) %>%
    slice_max(vintage_date, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    transmute(
      date = observation_date,
      value = value,
      series = series
    )
}

build_latest_cache <- function() {
  latest_series_cache <- purrr::map_dfr(indicator_registry$series, \(s) {
    fred_df <- fetch_latest_series(s, fred_key)
    
    if (nrow(fred_df) > 0) {
      return(fred_df)
    }
    
    build_latest_from_rtdsm(s)
  }) %>%
    left_join(indicator_registry %>% select(theme, series, label, freq_group), by = "series")
  
  available_series <- unique(latest_series_cache$series)
  missing_latest_series <- setdiff(indicator_registry$series[indicator_registry$latest_required], available_series)
  
  if (nrow(latest_series_cache) == 0) {
    stop("latest_series_cache is empty. Neither RTDSM nor FRED produced usable latest data.")
  }
  
  if (length(missing_latest_series) > 0) {
    message(
      "The following latest series could not be built in the current local run: ",
      paste(missing_latest_series, collapse = ", "),
      ". This is allowed for local precompute, but the deployed prototype app should only use cache files that are actually present and working."
    )
  }
  
  saveRDS(latest_series_cache, latest_cache_path)
  message("Saved latest cache: ", latest_cache_path)
  
  invisible(latest_series_cache)
}

# ------------------------------------------------------------
# ALFRED helpers
# ------------------------------------------------------------
get_vintagedates <- function(series_id, fred_key) {
  if (!has_fred) return(as.Date(character()))
  
  url <- paste0(
    "https://api.stlouisfed.org/fred/series/vintagedates?",
    "series_id=", series_id,
    "&api_key=", fred_key,
    "&file_type=json"
  )
  
  out <- safe_json(url)
  
  if (is.null(out) || !"vintage_dates" %in% names(out)) {
    return(as.Date(character()))
  }
  
  as.Date(out$vintage_dates)
}

fetch_one_vintage_panel <- function(series_id, vintage_date, obs_start, fred_key) {
  if (!has_fred) return(tibble())
  
  url <- paste0(
    "https://api.stlouisfed.org/fred/series/observations?",
    "series_id=", series_id,
    "&realtime_start=", vintage_date,
    "&realtime_end=", vintage_date,
    "&observation_start=", obs_start,
    "&api_key=", fred_key,
    "&file_type=json"
  )
  
  out <- safe_json(url)
  
  if (is.null(out) || !"observations" %in% names(out) || !is.data.frame(out$observations)) {
    return(tibble())
  }
  
  out$observations %>%
    transmute(
      observation_date = as.Date(date),
      value = suppressWarnings(as.numeric(value))
    ) %>%
    filter(!is.na(observation_date)) %>%
    mutate(
      series = series_id,
      vintage_date = as.Date(vintage_date)
    )
}

build_alfred_revision_series <- function(series_id, latest_cache, obs_keep, fred_key) {
  if (!has_fred) return(tibble())
  
  obs_dates <- latest_cache %>%
    filter(series == series_id) %>%
    arrange(date) %>%
    pull(date)
  
  if (length(obs_dates) == 0) return(tibble())
  
  keep_dates <- tail(obs_dates, obs_keep)
  obs_start <- min(keep_dates)
  
  vintages <- get_vintagedates(series_id, fred_key)
  vintages <- vintages[vintages >= obs_start]
  
  if (length(vintages) == 0) return(tibble())
  
  purrr::map_dfr(vintages, \(vd) {
    Sys.sleep(0.6)
    fetch_one_vintage_panel(series_id, vd, obs_start, fred_key)
  }) %>%
    filter(observation_date %in% keep_dates)
}

# ------------------------------------------------------------
# Revision feature construction
# ------------------------------------------------------------
compute_revision_panel_fields <- function(panel_df) {
  if (nrow(panel_df) == 0) return(panel_df)
  
  latest_by_obs <- panel_df %>%
    group_by(series, observation_date) %>%
    slice_max(vintage_date, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    transmute(series, observation_date, latest_value = value, latest_vintage_date = vintage_date)
  
  first_by_obs <- panel_df %>%
    group_by(series, observation_date) %>%
    slice_min(vintage_date, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    transmute(series, observation_date, first_value = value, first_vintage_date = vintage_date)
  
  panel_df %>%
    left_join(first_by_obs, by = c("series", "observation_date")) %>%
    left_join(latest_by_obs, by = c("series", "observation_date")) %>%
    mutate(
      revision_gap = latest_value - first_value,
      abs_revision_gap = abs(revision_gap),
      year = lubridate::year(observation_date)
    )
}

build_observation_level_cache <- function(revision_panel_cache) {
  if (nrow(revision_panel_cache) == 0) return(tibble())
  
  revision_panel_cache %>%
    group_by(series, label, theme, freq_group, observation_date, year) %>%
    summarise(
      first_vintage_date = min(first_vintage_date, na.rm = TRUE),
      latest_vintage_date = max(latest_vintage_date, na.rm = TRUE),
      first_value = first(first_value),
      latest_value = first(latest_value),
      revision_gap = first(revision_gap),
      abs_revision_gap = first(abs_revision_gap),
      n_vintages = n_distinct(vintage_date),
      .groups = "drop"
    ) %>%
    arrange(series, observation_date) %>%
    group_by(series) %>%
    mutate(
      cumulative_signed_gap = cumsum(revision_gap),
      cumulative_abs_gap = cumsum(abs_revision_gap),
      cumulative_first_value = cumsum(first_value),
      cumulative_latest_value = cumsum(latest_value),
      cumulative_level_gap = cumulative_latest_value - cumulative_first_value
    ) %>%
    ungroup()
}

build_annual_level_cache <- function(revision_obs_cache) {
  if (nrow(revision_obs_cache) == 0) return(tibble())
  
  revision_obs_cache %>%
    group_by(series, label, theme, freq_group, year) %>%
    summarise(
      n_obs = n(),
      annual_avg_first = mean(first_value, na.rm = TRUE),
      annual_avg_latest = mean(latest_value, na.rm = TRUE),
      annual_avg_gap = annual_avg_latest - annual_avg_first,
      annual_sum_signed_gap = sum(revision_gap, na.rm = TRUE),
      annual_sum_abs_gap = sum(abs_revision_gap, na.rm = TRUE),
      max_abs_gap = max(abs_revision_gap, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(series, year) %>%
    group_by(series) %>%
    mutate(
      cumulative_annual_signed_gap = cumsum(annual_sum_signed_gap),
      cumulative_annual_abs_gap = cumsum(annual_sum_abs_gap)
    ) %>%
    ungroup()
}

# ------------------------------------------------------------
# Diagnostics
# ------------------------------------------------------------
build_pipeline_diagnostics <- function(latest_cache, revision_obs_cache, revision_annual_cache, source_status_tbl) {
  latest_diag <- latest_cache %>%
    group_by(series, label, theme, freq_group) %>%
    summarise(
      latest_rows = n(),
      latest_min_date = min(date, na.rm = TRUE),
      latest_max_date = max(date, na.rm = TRUE),
      latest_missing_value_n = sum(is.na(value)),
      latest_duplicate_series_date_n = {
        tmp <- pick(everything()) %>% count(date) %>% filter(n > 1)
        nrow(tmp)
      },
      .groups = "drop"
    )
  
  revision_diag <- revision_obs_cache %>%
    group_by(series, label, theme, freq_group) %>%
    summarise(
      revision_observation_n = n(),
      revision_min_observation_date = min(observation_date, na.rm = TRUE),
      revision_max_observation_date = max(observation_date, na.rm = TRUE),
      min_vintages_per_observation = min(n_vintages, na.rm = TRUE),
      median_vintages_per_observation = median(n_vintages, na.rm = TRUE),
      max_vintages_per_observation = max(n_vintages, na.rm = TRUE),
      has_multi_vintage = max(n_vintages, na.rm = TRUE) >= 2,
      .groups = "drop"
    )
  
  annual_diag <- revision_annual_cache %>%
    group_by(series) %>%
    summarise(
      annual_rows = n(),
      annual_min_year = min(year, na.rm = TRUE),
      annual_max_year = max(year, na.rm = TRUE),
      .groups = "drop"
    )
  
  indicator_registry %>%
    left_join(latest_diag, by = c("series", "label", "theme", "freq_group")) %>%
    left_join(revision_diag, by = c("series", "label", "theme", "freq_group")) %>%
    left_join(annual_diag, by = "series") %>%
    left_join(source_status_tbl, by = "series") %>%
    mutate(
      latest_available = !is.na(latest_rows) & latest_rows > 0,
      revision_available = !is.na(revision_observation_n) & revision_observation_n > 0,
      annual_available = !is.na(annual_rows) & annual_rows > 0,
      missing_what = case_when(
        !latest_available & !revision_available ~ "missing_latest_and_revision",
        !latest_available ~ "missing_latest",
        revision_expected & !revision_available ~ "missing_revision",
        revision_expected & revision_available & !annual_available ~ "missing_annual_summary",
        series == "FEDFUNDS" & !has_fred ~ "FRED_key_not_available_for_local_build",
        !is.na(rtdsm_status) & grepl("fallback_to_FRED", rtdsm_status) ~ "RTDSM_not_used_or_unavailable__fallback_attempted",
        TRUE ~ NA_character_
      )
    )
}


# ------------------------------------------------------------
# Context cache construction
# ------------------------------------------------------------
# These outputs support the Revisions in Context module. The episode
# summary uses comparable revision measures: revisions to year-over-year
# growth for level/index series and revisions to rate levels for rate series.

context_taylor_params <- list(
  r_star  = 2.0,
  pi_star = 2.0,
  phi_pi  = 0.5,
  phi_y   = 0.5,
  okun    = 2.0
)

context_nairu_constant <- 4.5
context_start_date     <- as.Date("2000-01-01")
context_infl_bound     <- 25
context_pi_buffer      <- 3

context_episodes <- tibble::tribble(
  ~episode_id,        ~episode_label,                 ~start_date,            ~end_date,
  "great_recession",  "Great Recession (2008-2010)",  as.Date("2008-01-01"),  as.Date("2010-12-31"),
  "pandemic",         "Pandemic Shock (2020-2021)",   as.Date("2020-01-01"),  as.Date("2021-12-31"),
  "inflation_surge",  "Inflation Surge (2021-2023)",  as.Date("2021-01-01"),  as.Date("2023-12-31")
)

context_recessions <- tibble::tribble(
  ~label,             ~start,                 ~end,
  "2001 recession",   as.Date("2001-03-01"),  as.Date("2001-11-30"),
  "Great Recession",  as.Date("2007-12-01"),  as.Date("2009-06-30"),
  "COVID-19",         as.Date("2020-02-01"),  as.Date("2020-04-30")
)

context_growth_series <- c("GDPC1", "PCEPI", "INDPRO")
context_rate_series   <- c("UNRATE", "FEDFUNDS")

build_context_growth_revision <- function(revision_obs_cache, series_id) {
  s <- revision_obs_cache %>%
    filter(series == series_id) %>%
    arrange(observation_date) %>%
    select(observation_date, label, first_value, latest_value)

  if (nrow(s) == 0) return(NULL)

  lagged <- s %>%
    transmute(
      join_date = observation_date %m+% months(12),
      first_lag = first_value,
      latest_lag = latest_value
    )

  s %>%
    left_join(lagged, by = c("observation_date" = "join_date")) %>%
    transmute(
      series = series_id,
      label,
      observation_date,
      rev_comparable =
        (100 * (latest_value / latest_lag - 1)) -
        (100 * (first_value / first_lag - 1)),
      metric_type = "Revision to YoY growth (pp)"
    )
}

build_context_rate_revision <- function(revision_obs_cache, series_id) {
  s <- revision_obs_cache %>% filter(series == series_id)
  if (nrow(s) == 0) return(NULL)

  s %>%
    transmute(
      series = series_id,
      label,
      observation_date,
      rev_comparable = latest_value - first_value,
      metric_type = "Revision to the rate (pp)"
    )
}

build_context_episode_summary <- function(revision_obs_cache) {
  rev_comp <- bind_rows(c(
    lapply(context_growth_series, \(s) build_context_growth_revision(revision_obs_cache, s)),
    lapply(context_rate_series,   \(s) build_context_rate_revision(revision_obs_cache, s))
  ))

  ep_list <- vector("list", nrow(context_episodes))

  for (i in seq_len(nrow(context_episodes))) {
    ep <- context_episodes[i, ]

    sub <- rev_comp %>%
      filter(observation_date >= ep$start_date, observation_date <= ep$end_date)

    if (nrow(sub) == 0) {
      ep_list[[i]] <- tibble(
        episode_id = ep$episode_id,
        episode_label = ep$episode_label,
        start_date = ep$start_date,
        end_date = ep$end_date,
        series = NA_character_,
        label = NA_character_,
        metric_type = NA_character_,
        mean_signed_rev = NA_real_,
        mean_abs_rev = NA_real_,
        max_abs_rev = NA_real_,
        n_obs = 0L
      )
    } else {
      ep_list[[i]] <- sub %>%
        group_by(series, label, metric_type) %>%
        summarise(
          mean_signed_rev = mean(rev_comparable, na.rm = TRUE),
          mean_abs_rev    = mean(abs(rev_comparable), na.rm = TRUE),
          max_abs_rev     = suppressWarnings(max(abs(rev_comparable), na.rm = TRUE)),
          n_obs           = sum(!is.na(rev_comparable)),
          .groups = "drop"
        ) %>%
        mutate(
          episode_id = ep$episode_id,
          episode_label = ep$episode_label,
          start_date = ep$start_date,
          end_date = ep$end_date
        )
    }
  }

  bind_rows(ep_list) %>%
    mutate(max_abs_rev = ifelse(is.finite(max_abs_rev), max_abs_rev, NA_real_)) %>%
    select(
      episode_id, episode_label, start_date, end_date,
      series, label, metric_type,
      mean_signed_rev, mean_abs_rev, max_abs_rev, n_obs
    )
}

build_context_pce_inflation <- function(revision_obs_cache) {
  pce <- revision_obs_cache %>%
    filter(series == "PCEPI") %>%
    arrange(observation_date) %>%
    select(observation_date, first_value, latest_value)

  if (nrow(pce) == 0) {
    return(tibble(observation_date = as.Date(character()), pi_rt = numeric(), pi_rev = numeric()))
  }

  lagged <- pce %>%
    transmute(
      join_date = observation_date %m+% months(12),
      first_lag = first_value,
      latest_lag = latest_value
    )

  pce %>%
    left_join(lagged, by = c("observation_date" = "join_date")) %>%
    transmute(
      observation_date,
      pi_rt  = 100 * (first_value  / first_lag  - 1),
      pi_rev = 100 * (latest_value / latest_lag - 1)
    )
}

context_taylor_rule <- function(pi, u, nairu, params = context_taylor_params) {
  output_gap <- -params$okun * (u - nairu)
  params$r_star + pi + params$phi_pi * (pi - params$pi_star) + params$phi_y * output_gap
}

build_context_taylor <- function(revision_obs_cache, latest_cache) {
  pce <- build_context_pce_inflation(revision_obs_cache)

  unemployment <- revision_obs_cache %>%
    filter(series == "UNRATE") %>%
    transmute(observation_date, u_rt = first_value, u_rev = latest_value)

  fedfunds <- latest_cache %>%
    filter(series == "FEDFUNDS") %>%
    transmute(observation_date = as.Date(date), fedfunds = value)

  taylor_inputs <- pce %>%
    inner_join(unemployment, by = "observation_date") %>%
    left_join(fedfunds, by = "observation_date") %>%
    filter(observation_date >= context_start_date) %>%
    mutate(nairu = context_nairu_constant)

  taylor_inputs <- taylor_inputs %>%
    mutate(
      pi_rt  = ifelse(abs(pi_rt)  > context_infl_bound, NA_real_, pi_rt),
      pi_rev = ifelse(abs(pi_rev) > context_infl_bound, NA_real_, pi_rev)
    )

  n_clip <- 0L
  pi_rev_ok <- taylor_inputs$pi_rev[is.finite(taylor_inputs$pi_rev)]

  if (length(pi_rev_ok) > 0) {
    pi_lo <- min(pi_rev_ok) - context_pi_buffer
    pi_hi <- max(pi_rev_ok) + context_pi_buffer

    n_clip <- sum(
      is.finite(taylor_inputs$pi_rt) &
        (taylor_inputs$pi_rt < pi_lo | taylor_inputs$pi_rt > pi_hi)
    )

    taylor_inputs <- taylor_inputs %>%
      mutate(pi_rt = ifelse(pi_rt < pi_lo | pi_rt > pi_hi, NA_real_, pi_rt))
  }

  taylor_inputs %>%
    mutate(
      rt_infl_proxy = is.na(pi_rt) & is.finite(pi_rev),
      pi_rt_used = ifelse(rt_infl_proxy, pi_rev, pi_rt)
    ) %>%
    transmute(
      date = observation_date,
      pi_rt = pi_rt_used,
      pi_rev,
      u_rt,
      u_rev,
      nairu,
      fedfunds,
      taylor_rt  = context_taylor_rule(pi_rt_used, u_rt,  nairu),
      taylor_rev = context_taylor_rule(pi_rev,     u_rev, nairu),
      taylor_gap = taylor_rt - taylor_rev,
      rt_infl_proxy
    ) %>%
    arrange(date) %>%
    structure(n_clip = n_clip)
}

build_context_cache <- function() {
  required_context_inputs <- c(latest_cache_path, revision_obs_path)
  missing_context_inputs <- required_context_inputs[!file.exists(required_context_inputs)]

  if (length(missing_context_inputs) > 0) {
    stop(
      "Missing input cache files for context build:\n",
      paste(missing_context_inputs, collapse = "\n"),
      "\n\nRun run_data_pipeline('build_all') or run_data_pipeline('build_revision') first."
    )
  }

  latest_cache <- readRDS(latest_cache_path)
  revision_obs_cache <- readRDS(revision_obs_path)

  episode_summary <- build_context_episode_summary(revision_obs_cache)
  taylor <- build_context_taylor(revision_obs_cache, latest_cache)
  n_clip <- attr(taylor, "n_clip") %||% 0L
  attr(taylor, "n_clip") <- NULL

  context_meta <- list(
    built_at = Sys.time(),
    taylor_params = context_taylor_params,
    nairu_source = paste0("constant ", context_nairu_constant, "%"),
    context_start = context_start_date,
    infl_bound = context_infl_bound,
    pi_buffer = context_pi_buffer,
    n_clip = n_clip,
    recession_source = "NBER business-cycle peaks/troughs",
    comparable_note = "Cross-indicator revisions are expressed as revisions to YoY growth for GDP, PCE, and industrial production, and as revisions to the rate level for unemployment and the federal funds rate.",
    inflation_note = "PCE inflation is calculated as year-over-year percent change using a date-based 12-month lookback.",
    taylor_note = "The policy view uses an unemployment-gap Taylor rule with a constant NAIRU assumption.",
    window_note = "The Taylor-rule series is restricted to observations from 2000 onward. Extreme real-time inflation artifacts are set to missing; remaining gaps can use the revised inflation value as a documented proxy.",
    episodes = context_episodes
  )

  saveRDS(episode_summary, context_episode_summary_path)
  saveRDS(taylor,          context_taylor_path)
  saveRDS(context_recessions, context_recessions_path)
  saveRDS(context_meta,    context_meta_path)

  coverage <- episode_summary %>%
    group_by(episode_label) %>%
    summarise(
      indicators_with_data = sum(n_obs > 0, na.rm = TRUE),
      total_obs = sum(n_obs, na.rm = TRUE),
      .groups = "drop"
    )

  message("Saved context episode summary: ", context_episode_summary_path)
  message("Saved context Taylor-rule cache: ", context_taylor_path)
  message("Saved context recession bands: ", context_recessions_path)
  message("Saved context metadata: ", context_meta_path)
  message("Taylor rows: ", nrow(taylor),
          if (nrow(taylor) > 0) paste0(" (", min(taylor$date), " to ", max(taylor$date), ")") else "")
  message("Real-time inflation points using revised-value proxy: ", sum(taylor$rt_infl_proxy, na.rm = TRUE))
  message("Real-time inflation points removed as cross-vintage artifacts: ", n_clip)
  message("Episode coverage:")
  for (i in seq_len(nrow(coverage))) {
    message("  - ", coverage$episode_label[i], ": ",
            coverage$indicators_with_data[i], "/5 indicators, ",
            coverage$total_obs[i], " observations")
  }

  invisible(list(
    episode_summary = episode_summary,
    taylor = taylor,
    recessions = context_recessions,
    meta = context_meta
  ))
}

# ------------------------------------------------------------
# Full build and update interface
# ------------------------------------------------------------
build_revision_cache <- function(latest_cache) {
  source_status_tbl <- purrr::pmap_dfr(
    indicator_registry,
    \(theme, series, label, freq_group, obs_keep, tail_refresh_n, revision_expected, latest_required) {

      rtdsm_try <- load_rtdsm_series_if_available(series)

      if (nrow(rtdsm_try$data) > 0) {
        panel <- rtdsm_try$data
        source_used <- "RTDSM_local"
      } else {
        panel <- build_alfred_revision_series(
          series_id = series,
          latest_cache = latest_cache,
          obs_keep = obs_keep,
          fred_key = fred_key
        )
        source_used <- if (nrow(panel) > 0) "FRED_ALFRED" else "Unavailable_in_current_run"
      }

      tibble(
        series = series,
        source_used = source_used,
        rtdsm_status = rtdsm_try$status,
        rtdsm_message = rtdsm_try$message,
        rtdsm_primary_file = get_rtdsm_spec(series)$primary_file,
        rtdsm_expected_path = if (!is.na(get_rtdsm_spec(series)$primary_file)) {
          here::here("data_raw", "phillyfed", get_rtdsm_spec(series)$primary_file)
        } else {
          NA_character_
        },
        revision_rows_built = nrow(panel)
      )
    }
  )

  revision_panel_cache <- purrr::pmap_dfr(
    indicator_registry,
    \(theme, series, label, freq_group, obs_keep, tail_refresh_n, revision_expected, latest_required) {

      rtdsm_try <- load_rtdsm_series_if_available(series)

      if (nrow(rtdsm_try$data) > 0) {
        panel <- rtdsm_try$data
      } else {
        panel <- build_alfred_revision_series(
          series_id = series,
          latest_cache = latest_cache,
          obs_keep = obs_keep,
          fred_key = fred_key
        )
      }

      if (nrow(panel) == 0) return(tibble())

      panel %>%
        compute_revision_panel_fields() %>%
        mutate(
          theme = theme,
          label = label,
          freq_group = freq_group
        )
    }
  )

  revision_obs_cache    <- build_observation_level_cache(revision_panel_cache)
  revision_annual_cache <- build_annual_level_cache(revision_obs_cache)

  diagnostics_tbl <- build_pipeline_diagnostics(
    latest_cache = latest_cache,
    revision_obs_cache = revision_obs_cache,
    revision_annual_cache = revision_annual_cache,
    source_status_tbl = source_status_tbl
  )

  saveRDS(revision_panel_cache, revision_panel_path)
  saveRDS(revision_obs_cache, revision_obs_path)
  saveRDS(revision_annual_cache, revision_annual_path)
  saveRDS(diagnostics_tbl, pipeline_diag_rds_path)
  readr::write_csv(diagnostics_tbl, pipeline_diag_csv_path)

  message("Saved revision panel cache: ", revision_panel_path)
  message("Saved revision observation cache: ", revision_obs_path)
  message("Saved revision annual cache: ", revision_annual_path)
  message("Saved pipeline diagnostics: ", pipeline_diag_csv_path)

  invisible(list(
    revision_panel_cache = revision_panel_cache,
    revision_obs_cache = revision_obs_cache,
    revision_annual_cache = revision_annual_cache,
    diagnostics = diagnostics_tbl
  ))
}

run_data_pipeline <- function(mode = c(
  "build_all",
  "update_all",
  "build_latest",
  "build_revision",
  "build_context",
  "update_latest",
  "update_revision",
  "update_context"
)) {
  mode <- match.arg(mode)

  if (mode == "build_all") {
    latest_cache <- build_latest_cache()
    build_revision_cache(latest_cache)
    build_context_cache()
  } else if (mode == "update_all") {
    latest_cache <- build_latest_cache()
    build_revision_cache(latest_cache)
    build_context_cache()
  } else if (mode == "build_latest") {
    build_latest_cache()
  } else if (mode == "build_revision") {
    latest_cache <- if (file.exists(latest_cache_path)) readRDS(latest_cache_path) else build_latest_cache()
    build_revision_cache(latest_cache)
  } else if (mode == "build_context") {
    build_context_cache()
  } else if (mode == "update_latest") {
    build_latest_cache()
  } else if (mode == "update_revision") {
    latest_cache <- if (file.exists(latest_cache_path)) readRDS(latest_cache_path) else build_latest_cache()
    build_revision_cache(latest_cache)
  } else if (mode == "update_context") {
    build_context_cache()
  }

  invisible(TRUE)
}

message("Loaded data preparation pipeline.")
message("Latest cache path: ", latest_cache_path)
message("Revision panel path: ", revision_panel_path)
message("Revision observation path: ", revision_obs_path)
message("Revision annual path: ", revision_annual_path)
message("Context episode summary path: ", context_episode_summary_path)
message("Context Taylor-rule path: ", context_taylor_path)
message("Diagnostics path: ", pipeline_diag_csv_path)
message("Run run_data_pipeline('build_all') to build all dashboard caches.")
