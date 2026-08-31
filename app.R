# ============================================================
# FIT5147 DVP Part 2 - Shiny App
# Global Hits, Local Differences: Music Markets
# ============================================================

library(shiny)
library(tidyverse)
library(lubridate)
library(leaflet)
library(plotly)
library(scales)

# ============================================================
# 1. Data path
# ============================================================

DATA_PATH <- "data/analysis_dataset_ready.csv"

# ============================================================
# 2. Fixed orders and palettes
# ============================================================

STYLE_ORDER <- c(
  "pop",
  "hip hop / rap",
  "rock",
  "r&b / soul",
  "dance / electronic",
  "latin / regional",
  "country",
  "afrobeats",
  "asian pop",
  "k-pop",
  "other",
  "unknown"
)

DISPLAY_STYLE_ORDER <- STYLE_ORDER[STYLE_ORDER != "unknown"]

STYLE_PALETTE <- c(
  "pop" = "#E76F51",
  "hip hop / rap" = "#264653",
  "rock" = "#6D597A",
  "r&b / soul" = "#B56576",
  "dance / electronic" = "#2A9D8F",
  "latin / regional" = "#F4A261",
  "country" = "#8AB17D",
  "afrobeats" = "#E9C46A",
  "asian pop" = "#457B9D",
  "k-pop" = "#9B5DE5",
  "other" = "#6C757D",
  "unknown" = "#BDBDBD"
)

LOCAL_STATUS_ALL <- c("local", "non_local", "unknown")
LOCAL_STATUS_DISPLAY <- c("local", "non_local")

LOCAL_STATUS_LABELS <- c(
  "local" = "Local",
  "non_local" = "Non-local"
)

LOCAL_STATUS_COLORS <- c(
  "local" = "#F4A7A3",
  "non_local" = "#A8DDB5"
)

RELEASE_ORDER <- c("new", "recent_catalogue", "older_classic")
RELEASE_ORDER_ALL <- c("new", "recent_catalogue", "older_classic", "unknown")

RELEASE_LABELS <- c(
  "new" = "New",
  "recent_catalogue" = "Recent catalogue",
  "older_classic" = "Older classic",
  "unknown" = "Unknown"
)

METRIC_ORDER <- c("International songs", "Local songs", "Older classics")

METRIC_PALETTE <- c(
  "International songs" = "#6BAED6",
  "Local songs" = "#F4A7A3",
  "Older classics" = "#B8A7D9"
)

CLASSIC_METRIC_COLORS <- c(
  "Older-classic share" = "#B8A7D9",
  "Typical chart days" = "#A9D6E5",
  "Re-entry share" = "#F2C6A0"
)

RANK_GROUP_COLORS <- c(
  "Top 10" = "#F8766D",
  "11-50" = "#00BFC4"
)

# ============================================================
# 3. Country metadata
# ============================================================

country_meta <- tibble::tribble(
  ~country, ~country_name_map, ~lat,      ~lon,       ~region,
  "US",     "United States",    37.0902,  -95.7129,   "North America",
  "JP",     "Japan",            36.2048,  138.2529,   "Asia",
  "IN",     "India",            20.5937,   78.9629,   "Asia",
  "BR",     "Brazil",          -14.2350,  -51.9253,   "South America",
  "DE",     "Germany",          51.1657,   10.4515,   "Europe",
  "AU",     "Australia",       -25.2744,  133.7751,   "Oceania",
  "MX",     "Mexico",           23.6345, -102.5528,   "North America",
  "FR",     "France",           46.2276,    2.2137,   "Europe",
  "TW",     "Taiwan",           23.6978,  120.9605,   "Asia",
  "NG",     "Nigeria",           9.0820,    8.6753,   "Africa"
)

# ============================================================
# 4. Helper functions
# ============================================================

percent_text <- function(x, accuracy = 1) {
  ifelse(is.na(x), "NA", scales::percent(x, accuracy = accuracy))
}

mode_value <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & x != "" & x != "unknown"]
  if (length(x) == 0) return("unknown")
  names(sort(table(x), decreasing = TRUE))[1]
}

longest_streak_days <- function(dates) {
  dates <- sort(unique(as.Date(dates)))
  dates <- dates[!is.na(dates)]
  
  if (length(dates) == 0) return(NA_real_)
  if (length(dates) == 1) return(1)
  
  gap_group <- c(0, cumsum(as.integer(diff(dates)) != 1))
  as.numeric(max(table(gap_group)))
}

has_reentry <- function(dates) {
  dates <- sort(unique(as.Date(dates)))
  dates <- dates[!is.na(dates)]
  
  if (length(dates) <= 1) return(FALSE)
  any(as.integer(diff(dates)) > 1)
}

parse_month_safe <- function(x) {
  x <- as.character(x)
  x <- ifelse(
    stringr::str_detect(x, "^\\d{4}-\\d{2}$"),
    paste0(x, "-01"),
    x
  )
  suppressWarnings(as.Date(x))
}

# ============================================================
# 5. Load and prepare data
# ============================================================

if (!file.exists(DATA_PATH)) {
  stop(paste0("Cannot find data file: ", DATA_PATH))
}

df_all <- readr::read_csv(DATA_PATH, show_col_types = FALSE)

if (!"country" %in% names(df_all)) {
  stop("The data file must contain a country column.")
}

optional_cols <- c(
  "country_name",
  "snapshot_date",
  "chart_month",
  "daily_rank",
  "song_age_years",
  "style_group",
  "local_status",
  "release_period",
  "rank_group",
  "name",
  "artists",
  "spotify_id"
)

for (col in optional_cols) {
  if (!col %in% names(df_all)) {
    df_all[[col]] <- NA
  }
}

df_all <- df_all %>%
  mutate(
    country = as.character(country),
    country = stringr::str_trim(country),
    country = toupper(country),
    
    snapshot_date = suppressWarnings(as.Date(snapshot_date)),
    chart_month = ifelse(
      is.na(chart_month) & !is.na(snapshot_date),
      format(snapshot_date, "%Y-%m"),
      as.character(chart_month)
    ),
    chart_month_date = parse_month_safe(chart_month),
    
    daily_rank = as.numeric(daily_rank),
    song_age_years = as.numeric(song_age_years),
    
    style_group = ifelse(is.na(style_group) | style_group == "", "unknown", as.character(style_group)),
    style_group = stringr::str_to_lower(style_group),
    style_group = ifelse(style_group %in% STYLE_ORDER, style_group, "other"),
    style_group = factor(style_group, levels = STYLE_ORDER),
    
    local_status = ifelse(is.na(local_status) | local_status == "", "unknown", as.character(local_status)),
    local_status = stringr::str_to_lower(local_status),
    local_status = stringr::str_replace_all(local_status, "-", "_"),
    local_status = stringr::str_replace_all(local_status, " ", "_"),
    local_status = ifelse(local_status %in% LOCAL_STATUS_ALL, local_status, "unknown"),
    
    release_period = ifelse(is.na(release_period) | release_period == "", "unknown", as.character(release_period)),
    release_period = stringr::str_to_lower(release_period),
    release_period = stringr::str_replace_all(release_period, " ", "_"),
    release_period = stringr::str_replace_all(release_period, "-", "_"),
    release_period = ifelse(release_period %in% RELEASE_ORDER_ALL, release_period, "unknown"),
    
    rank_group = ifelse(is.na(rank_group) | rank_group == "", "Other", as.character(rank_group)),
    
    song_name = ifelse(is.na(name), "Unknown song", as.character(name)),
    artist_name = ifelse(is.na(artists), "Unknown artist", as.character(artists))
  ) %>%
  left_join(country_meta, by = "country") %>%
  mutate(
    country_name = ifelse(is.na(country_name) | country_name == "", country_name_map, country_name),
    country_name = ifelse(is.na(country_name), country, country_name),
    
    local_status = factor(local_status, levels = LOCAL_STATUS_ALL),
    release_period = factor(release_period, levels = RELEASE_ORDER_ALL),
    
    rank_group = case_when(
      rank_group %in% c("Top 10", "top10", "top_10") ~ "Top 10",
      rank_group %in% c("11-50", "Rank 11-50", "rank_11_50") ~ "11-50",
      !is.na(daily_rank) & daily_rank <= 10 ~ "Top 10",
      !is.na(daily_rank) & daily_rank <= 50 ~ "11-50",
      TRUE ~ "Other"
    ),
    rank_group = factor(rank_group, levels = c("Top 10", "11-50", "Other"))
  ) %>%
  filter(country %in% country_meta$country)

country_choices <- df_all %>%
  distinct(country, country_name) %>%
  arrange(country_name)

COUNTRY_ORDER <- country_choices$country_name

default_countries <- c("AU", "IN", "JP", "MX", "TW", "US")
default_countries <- default_countries[default_countries %in% country_choices$country]

if (length(default_countries) == 0) {
  default_countries <- head(country_choices$country, 5)
}

country_palette <- scales::hue_pal()(length(COUNTRY_ORDER))
names(country_palette) <- COUNTRY_ORDER

date_values <- df_all$snapshot_date[!is.na(df_all$snapshot_date)]

if (length(date_values) == 0) {
  DATE_MIN <- Sys.Date()
  DATE_MAX <- Sys.Date()
} else {
  DATE_MIN <- min(date_values)
  DATE_MAX <- max(date_values)
}

MONTH_SEQ <- seq(
  from = floor_date(DATE_MIN, unit = "month"),
  to = floor_date(DATE_MAX, unit = "month"),
  by = "month"
)

if (length(MONTH_SEQ) == 0) {
  MONTH_SEQ <- floor_date(Sys.Date(), unit = "month")
}

DEFAULT_MONTH_DATE <- MONTH_SEQ[length(MONTH_SEQ)]

# ============================================================
# 6. Summary helper functions
# ============================================================

summarise_older_persistence <- function(data) {
  empty_result <- tibble(
    country = character(),
    country_name = character(),
    older_song_count = integer(),
    median_total_chart_days = numeric(),
    median_longest_streak = numeric(),
    older_reentry_share = numeric()
  )
  
  if (nrow(data) == 0) return(empty_result)
  
  older_song_level <- data %>%
    filter(release_period == "older_classic") %>%
    filter(!is.na(spotify_id), !is.na(snapshot_date)) %>%
    arrange(country, spotify_id, snapshot_date) %>%
    group_by(country, country_name, spotify_id) %>%
    summarise(
      total_chart_days = n_distinct(snapshot_date),
      longest_streak = longest_streak_days(snapshot_date),
      reentered = has_reentry(snapshot_date),
      .groups = "drop"
    )
  
  if (nrow(older_song_level) == 0) return(empty_result)
  
  older_song_level %>%
    group_by(country, country_name) %>%
    summarise(
      older_song_count = n(),
      median_total_chart_days = median(total_chart_days, na.rm = TRUE),
      median_longest_streak = median(longest_streak, na.rm = TRUE),
      older_reentry_share = mean(reentered, na.rm = TRUE),
      .groups = "drop"
    )
}

summarise_country_metrics <- function(data, older_persistence_data) {
  empty_result <- tibble(
    country = character(),
    country_name = factor(character(), levels = COUNTRY_ORDER),
    lat = numeric(),
    lon = numeric(),
    region = character(),
    total_records = integer(),
    known_local_records = integer(),
    local_share_known = numeric(),
    non_local_share_known = numeric(),
    unknown_share_all = numeric(),
    known_release_records = integer(),
    older_share = numeric(),
    dominant_style = character(),
    older_song_count = integer(),
    median_total_chart_days = numeric(),
    median_longest_streak = numeric(),
    older_reentry_share = numeric()
  )
  
  if (nrow(data) == 0) return(empty_result)
  
  data %>%
    group_by(country, country_name, lat, lon, region) %>%
    summarise(
      total_records = n(),
      
      known_local_records = sum(local_status %in% LOCAL_STATUS_DISPLAY, na.rm = TRUE),
      
      local_share_known = ifelse(
        known_local_records > 0,
        sum(local_status == "local", na.rm = TRUE) / known_local_records,
        NA_real_
      ),
      
      non_local_share_known = ifelse(
        known_local_records > 0,
        sum(local_status == "non_local", na.rm = TRUE) / known_local_records,
        NA_real_
      ),
      
      unknown_share_all = mean(local_status == "unknown", na.rm = TRUE),
      
      known_release_records = sum(release_period %in% RELEASE_ORDER, na.rm = TRUE),
      
      older_share = ifelse(
        known_release_records > 0,
        sum(release_period == "older_classic", na.rm = TRUE) / known_release_records,
        NA_real_
      ),
      
      dominant_style = mode_value(style_group),
      
      .groups = "drop"
    ) %>%
    left_join(
      older_persistence_data %>%
        select(country, older_song_count, median_total_chart_days, median_longest_streak, older_reentry_share),
      by = "country"
    ) %>%
    mutate(
      older_song_count = replace_na(older_song_count, 0L),
      older_reentry_share = ifelse(is.na(older_reentry_share), 0, older_reentry_share),
      country_name = factor(country_name, levels = COUNTRY_ORDER)
    )
}

older_persistence_all <- summarise_older_persistence(df_all)
country_summary_all <- summarise_country_metrics(df_all, older_persistence_all)

# ============================================================
# 7. UI
# ============================================================

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        background:
          radial-gradient(circle at top left, rgba(205, 226, 255, 0.70), transparent 34%),
          radial-gradient(circle at top right, rgba(214, 232, 255, 0.55), transparent 32%),
          radial-gradient(circle at center, rgba(218, 244, 225, 0.55), transparent 46%),
          linear-gradient(135deg, #F4F5F6 0%, #EEF0F2 52%, #E8EAEC 100%);
        font-family: Arial, Helvetica, sans-serif;
        color: #222222;
      }

      .hero {
        background: linear-gradient(135deg,
          rgba(248,251,255,0.95) 0%,
          rgba(235,247,241,0.92) 48%,
          rgba(245,247,249,0.94) 100%);
        border: 1px solid rgba(205, 210, 225, 0.85);
        border-radius: 16px;
        padding: 20px 24px;
        margin: 0 0 18px 0;
        box-shadow: 0 8px 24px rgba(120, 120, 150, 0.12);
      }

      .hero h1 {
        font-size: 30px;
        font-weight: 700;
        margin: 0 0 8px 0;
      }

      .hero p {
        max-width: 1050px;
        color: #555555;
        font-size: 15px;
        margin-bottom: 0;
      }

      .box {
        background: linear-gradient(135deg,
          rgba(250,252,255,0.88) 0%,
          rgba(233,247,239,0.90) 50%,
          rgba(245,247,249,0.90) 100%);
        border: 1px solid rgba(205, 210, 225, 0.85);
        border-radius: 14px;
        padding: 16px;
        margin-bottom: 16px;
        box-shadow: 0 8px 24px rgba(130, 130, 160, 0.10);
      }

      .soft-blue {
        background: linear-gradient(135deg,
          rgba(226,239,255,0.90) 0%,
          rgba(250,252,255,0.86) 100%);
      }

      .soft-rose {
        background: linear-gradient(135deg,
          rgba(238,242,246,0.92) 0%,
          rgba(250,252,255,0.86) 100%);
      }

      .soft-lilac {
        background: linear-gradient(135deg,
          rgba(230,247,237,0.90) 0%,
          rgba(250,252,255,0.86) 100%);
      }

      .tab-content {
        padding-top: 16px;
      }

      .tab-content > .tab-pane {
        background: linear-gradient(135deg,
          rgba(250,252,255,0.76) 0%,
          rgba(232,247,238,0.82) 50%,
          rgba(242,245,248,0.80) 100%);
        border: 1px solid rgba(210, 216, 230, 0.82);
        border-radius: 16px;
        padding: 18px 18px 12px 18px;
        box-shadow: 0 8px 24px rgba(130, 130, 160, 0.08);
      }

      .nav-tabs {
        border-bottom: 1px solid rgba(205, 210, 225, 0.9);
      }

      .nav-tabs > li > a {
        background: rgba(255, 255, 255, 0.55);
        border-radius: 10px 10px 0 0;
        color: #476070;
      }

      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover,
      .nav-tabs > li.active > a:focus {
        background: rgba(255, 255, 255, 0.92);
        border: 1px solid rgba(205, 210, 225, 0.85);
        border-bottom-color: transparent;
        color: #222222;
      }

      .small-note {
        font-size: 12px;
        color: #666666;
        line-height: 1.4;
      }

      .source-link {
        font-size: 12px;
        display: block;
        margin-bottom: 4px;
      }

      .takeaway {
        font-size: 14px;
        line-height: 1.5;
      }

      .snapshot-grid {
        display: flex;
        flex-wrap: wrap;
        gap: 10px;
      }

      .metric-card {
        flex: 1 1 30%;
        min-width: 225px;
        background: linear-gradient(135deg,
          rgba(242,248,255,0.98) 0%,
          rgba(255,255,255,0.92) 100%);
        border: 1px solid rgba(220, 224, 235, 0.9);
        border-radius: 10px;
        padding: 10px 12px;
      }

      .metric-card .country {
        font-weight: 700;
        font-size: 16px;
        margin-bottom: 5px;
      }

      .metric-card .metric {
        font-size: 12px;
        color: #444444;
        line-height: 1.45;
        white-space: nowrap;
      }

      .chart-gap {
        height: 30px;
      }

      .centered-chart {
        width: 98%;
        max-width: 1320px;
        margin-left: auto;
        margin-right: auto;
      }

      .manual-legend {
        display: flex;
        justify-content: center;
        gap: 24px;
        align-items: center;
        margin-top: 6px;
        margin-bottom: 4px;
        font-size: 13px;
      }

      .legend-item {
        display: inline-flex;
        align-items: center;
        gap: 7px;
      }

      .legend-swatch {
        width: 15px;
        height: 15px;
        border-radius: 4px;
        display: inline-block;
        border: 1px solid #dddddd;
      }

      .swatch-local { background-color: #F4A7A3; }
      .swatch-nonlocal { background-color: #A8DDB5; }

      .selected-chip-grid {
        display: flex;
        flex-wrap: wrap;
        gap: 6px;
        margin: 8px 0 10px 0;
      }

      .selected-chip {
        display: inline-flex;
        align-items: center;
        gap: 6px;
        background: rgba(255,255,255,0.80);
        border: 1px solid rgba(190,200,215,0.95);
        border-radius: 999px;
        padding: 5px 10px;
        font-size: 12px;
        box-shadow: 0 2px 6px rgba(120, 120, 150, 0.08);
      }

      .selected-chip-code {
        font-weight: 700;
        color: #2f4f65;
      }

      .explain-card {
        background: rgba(255,255,255,0.72);
        border: 1px solid rgba(215, 220, 235, 0.9);
        border-radius: 12px;
        padding: 14px 16px;
        margin-top: 18px;
        font-size: 13px;
        line-height: 1.5;
      }

      .explain-card h4 {
        margin-top: 0;
        font-size: 17px;
      }

      .explain-card ul {
        padding-left: 18px;
      }

      .explain-card li {
        margin-bottom: 8px;
      }

      .floating-time-panel {
        background: rgba(255, 255, 255, 0.94);
        border: 1px solid rgba(190, 200, 215, 0.95);
        border-radius: 14px;
        padding: 12px 14px;
        box-shadow: 0 10px 28px rgba(80, 90, 120, 0.20);
        z-index: 9999;
        cursor: move;
      }

      .floating-time-panel h4 {
        margin-top: 0;
        margin-bottom: 8px;
        font-size: 15px;
        font-weight: 700;
      }

      .floating-time-panel .form-group {
        margin-bottom: 8px;
      }

      .floating-time-panel .irs {
        margin-top: -6px;
        margin-bottom: -4px;
      }

      .floating-time-panel .irs-grid {
        display: none;
      }

      .floating-time-panel .btn {
        margin-bottom: 8px;
        margin-right: 4px;
      }

      .floating-time-panel .radio {
        margin-top: 3px;
        margin-bottom: 3px;
      }

      .floating-time-panel label {
        font-size: 12px;
      }

      .time-button-row {
        margin-top: 4px;
        margin-bottom: 6px;
      }

      /* =====================================================
         Typography and narrative emphasis
         ===================================================== */

      body {
        font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif;
        color: #24313A;
      }

      .hero h1 {
        font-family: Georgia, 'Times New Roman', serif;
        font-size: 34px;
        line-height: 1.12;
        color: #172A3A;
        letter-spacing: -0.4px;
      }

      .hero p {
        font-size: 16px;
        line-height: 1.6;
        color: #465A66;
        max-width: 1120px;
      }

      .box h4 {
        color: #1F4E5F;
        font-weight: 700;
        letter-spacing: 0.1px;
        margin-top: 0;
      }

      .tab-content h3 {
        font-family: Georgia, 'Times New Roman', serif;
        color: #213547;
        font-size: 25px;
        line-height: 1.25;
        margin-top: 2px;
        margin-bottom: 8px;
        padding-left: 12px;
        border-left: 5px solid #7FB7A6;
      }

      .small-note {
        color: #5D6B73;
        font-size: 12.5px;
        line-height: 1.55;
      }

      .takeaway {
        color: #2B3A42;
        font-size: 14px;
        line-height: 1.55;
      }

      .takeaway b {
        color: #9A4E5A;
        font-weight: 800;
      }

      .metric-card .country {
        color: #17324D;
        font-weight: 800;
      }

      .metric-card .metric {
        color: #4A5963;
      }

      .selected-chip {
        color: #2B3A42;
        font-weight: 500;
      }

      .selected-chip-code {
        color: #245D75;
        font-weight: 800;
      }

      .nav-tabs > li > a {
        color: #496575;
        font-weight: 600;
      }

      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover,
      .nav-tabs > li.active > a:focus {
        color: #17324D;
        font-weight: 800;
      }

      .floating-time-panel h4 {
        color: #8A4B5D;
        font-weight: 800;
      }

      .floating-time-panel .small-note {
        color: #5B6268;
      }

      .source-link {
        color: #2F6F8F;
        font-weight: 600;
      }
    "))
  ),
  
  div(
    class = "hero",
    h1("Global Hits, Local Differences: Music Markets"),
    p("Streaming makes music feel global, but Spotify charts still keep local differences. Start by choosing markets on the map, then follow the story through style, local artist presence, and older-song behaviour. Use the floating time lens to check whether the same patterns appear in a single month.")
  ),
  
  absolutePanel(
    id = "time_control_panel",
    class = "floating-time-panel",
    fixed = TRUE,
    draggable = TRUE,
    top = 88,
    right = 24,
    width = 320,
    h4("Time lens"),
    radioButtons(
      inputId = "time_mode",
      label = NULL,
      choices = c(
        "Full period" = "full",
        "Single month" = "month"
      ),
      selected = "full"
    ),
    conditionalPanel(
      condition = "input.time_mode == 'month'",
      sliderInput(
        inputId = "month_date",
        label = NULL,
        min = MONTH_SEQ[1],
        max = MONTH_SEQ[length(MONTH_SEQ)],
        value = DEFAULT_MONTH_DATE,
        step = 31,
        timeFormat = "%Y-%m",
        ticks = FALSE,
        width = "100%"
      ),
      div(
        class = "time-button-row",
        actionButton("play_month_btn", "Play", class = "btn btn-primary btn-sm"),
        actionButton("pause_month_btn", "Pause", class = "btn btn-warning btn-sm")
      )
    ),
    actionButton("reset_date_btn", "Reset to full period", class = "btn btn-default btn-sm"),
    p(
      class = "small-note",
      "Start with the full-period story, then switch to one month to test whether the pattern still holds. The monthly local share trend stays as the full timeline."
    )
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      
      div(
        class = "box soft-blue",
        h4("How to read this story"),
        tags$ol(
          tags$li("Start with the map: choose the music markets you want to compare."),
          tags$li("Read the selected-market cards for a quick first impression."),
          tags$li("Move through the tabs from Overview to Evidence to follow the argument."),
          tags$li("Use the floating time lens to compare the full period with one month."),
          tags$li("Hover over charts when you want exact values and record counts.")
        )
      ),
      
      div(
        class = "box soft-rose",
        h4("What to notice"),
        uiOutput("insight_text")
      ),
      
      div(
        class = "box soft-blue",
        h4("Data sources"),
        p(
          class = "small-note",
          "Main chart data: Top Spotify Songs in 73 Countries. Artist metadata was matched using MusicBrainz. Spotify Charts was used for spot-checking selected chart records."
        ),
        tags$a(
          "Kaggle chart dataset",
          href = "https://www.kaggle.com/datasets/asaniczka/top-spotify-songs-in-73-countries-daily-updated",
          target = "_blank",
          class = "source-link"
        ),
        tags$a(
          "MusicBrainz",
          href = "https://musicbrainz.org/",
          target = "_blank",
          class = "source-link"
        ),
        tags$a(
          "Spotify Charts",
          href = "https://charts.spotify.com/",
          target = "_blank",
          class = "source-link"
        ),
        p(
          class = "small-note",
          "Audience-facing charts focus on known records where possible, while unknown metadata values are retained in the prepared dataset."
        )
      )
    ),
    
    mainPanel(
      width = 9,
      
      fluidRow(
        column(
          5,
          div(
            class = "box soft-blue",
            h4("Choose the markets"),
            p(
              class = "small-note",
              "The story starts with place. Choose 1–10 markets on the map, then every view below follows your selection."
            ),
            leafletOutput("map", height = 360),
            div(class = "chart-gap"),
            h4("Selected markets"),
            uiOutput("map_selected_markets"),
            actionButton("reset_btn", "Reset selection"),
            p(
              class = "small-note",
              "These markets become the comparison group for the rest of the story."
            )
          )
        ),
        column(
          7,
          div(
            class = "box soft-lilac",
            h4("First clues from the selected markets"),
            p(
              class = "small-note",
              "Before reading the detailed charts, use these cards to see each market’s dominant style, localness, and older-classic signal."
            ),
            uiOutput("summary_cards")
          )
        )
      ),
      
      div(
        class = "box",
        tabsetPanel(
          id = "analysis_tab",
          
          tabPanel(
            title = "Overview",
            value = "overview",
            h3("Start here: markets differ in more than one way"),
            p(
              class = "small-note",
              "This opening view compares local songs, international songs, and older classics, so users can see the broad market differences before moving into the themes."
            ),
            div(class = "centered-chart", plotlyOutput("overview_metric_plot", height = 530)),
            div(class = "chart-gap"),
            hr(),
            div(class = "chart-gap"),
            div(class = "centered-chart", plotlyOutput("market_position_plot", height = 660))
          ),
          
          tabPanel(
            title = "Style",
            value = "style",
            h3("Each market has its own style fingerprint"),
            p(
              class = "small-note",
              "Larger bubbles mean that a style appears more often in that market’s chart records for the selected time view."
            ),
            div(class = "centered-chart", plotlyOutput("style_bubble_plot", height = 600)),
            div(class = "chart-gap"),
            div(
              class = "box soft-lilac",
              h4("The biggest style contrasts"),
              p(
                class = "small-note",
                "This view highlights the styles that create the strongest contrast between the selected markets."
              ),
              div(class = "centered-chart", plotlyOutput("style_difference_plot", height = 360))
            )
          ),
          
          tabPanel(
            title = "Localness",
            value = "localness",
            h3("Some charts sound more local than others"),
            p(
              class = "small-note",
              "The donut charts show the local/non-local split for the selected time view. The line chart stays as the full timeline, so users can compare one moment with the broader pattern."
            ),
            div(
              class = "manual-legend",
              div(class = "legend-item", span(class = "legend-swatch swatch-local"), span("Local")),
              div(class = "legend-item", span(class = "legend-swatch swatch-nonlocal"), span("Non-local"))
            ),
            div(class = "centered-chart", plotlyOutput("local_status_donut_plot", height = 650)),
            hr(),
            div(class = "centered-chart", plotlyOutput("monthly_local_combined_plot", height = 500))
          ),
          
          tabPanel(
            title = "Classics",
            value = "classics",
            h3("Older songs do not return equally everywhere"),
            p(
              class = "small-note",
              "This section shows where older classics are visible, how long they usually stay, and how often they come back after disappearing. Single-month views may make these measures more volatile."
            ),
            uiOutput("classics_summary_cards"),
            div(class = "chart-gap"),
            div(class = "centered-chart", plotlyOutput("release_period_matrix_plot", height = 460)),
            div(class = "chart-gap"),
            hr(),
            div(class = "chart-gap"),
            div(class = "centered-chart", plotlyOutput("classic_behaviour_matrix_plot", height = 670)),
            div(
              class = "explain-card",
              h4("How to read the classic measures"),
              tags$ul(
                tags$li(
                  HTML("<b>Older-classic share:</b> the share of known release-period chart records that are older classic songs.")
                ),
                tags$li(
                  HTML("<b>Typical chart days:</b> the median number of distinct days that older classic songs appear on the chart within the selected time view.")
                ),
                tags$li(
                  HTML("<b>Re-entry share:</b> the share of older classic songs that return to the chart after disappearing for at least one day within the selected time view.")
                )
              ),
              p(
                class = "small-note",
                "Circle size is used as a quick visual cue within each metric row, while the printed value gives the exact comparison."
              )
            )
          ),
          
          tabPanel(
            title = "Evidence",
            value = "evidence",
            h3("Check the pattern inside the chart rankings"),
            p(
              class = "small-note",
              "The final section checks whether the story also appears at different chart positions, not only in the overall country summaries."
            ),
            
            fluidRow(
              column(
                6,
                div(
                  class = "box soft-blue",
                  h4("Do local songs reach the very top?"),
                  p(
                    class = "small-note",
                    "This view compares whether local songs are more visible in the Top 10 or lower down the Top 50."
                  ),
                  plotlyOutput("rank_group_bar_plot", height = 430)
                )
              ),
              column(
                6,
                div(
                  class = "box soft-lilac",
                  h4("Are top-ranked songs newer or older?"),
                  p(
                    class = "small-note",
                    "This view checks whether the top of the chart is dominated by newer songs or whether older songs also appear strongly."
                  ),
                  plotlyOutput("song_age_rank_bar_plot", height = 430)
                )
              )
            )
          )
        )
      )
    )
  )
)

# ============================================================
# 8. Server
# ============================================================

server <- function(input, output, session) {
  
  selected_markets <- reactiveVal(default_countries)
  is_playing <- reactiveVal(FALSE)
  
  selected <- reactive({
    selected_markets()
  })
  
  get_month_index <- function(date_value) {
    date_value <- floor_date(as.Date(date_value), unit = "month")
    which.min(abs(as.numeric(MONTH_SEQ - date_value)))
  }
  
  observeEvent(input$reset_btn, {
    selected_markets(default_countries)
  })
  
  observeEvent(input$reset_date_btn, {
    is_playing(FALSE)
    
    updateRadioButtons(
      session,
      inputId = "time_mode",
      selected = "full"
    )
    
    updateSliderInput(
      session,
      inputId = "month_date",
      value = DEFAULT_MONTH_DATE
    )
  })
  
  observeEvent(input$play_month_btn, {
    updateRadioButtons(
      session,
      inputId = "time_mode",
      selected = "month"
    )
    
    current_index <- get_month_index(input$month_date)
    
    if (current_index >= length(MONTH_SEQ)) {
      is_playing(FALSE)
    } else {
      is_playing(TRUE)
    }
  })
  
  observeEvent(input$pause_month_btn, {
    is_playing(FALSE)
  })
  
  observeEvent(input$time_mode, {
    if (!identical(input$time_mode, "month")) {
      is_playing(FALSE)
    }
  })
  
  observe({
    if (isTRUE(is_playing())) {
      invalidateLater(1500, session)
      
      isolate({
        current_index <- get_month_index(input$month_date)
        
        if (current_index >= length(MONTH_SEQ)) {
          is_playing(FALSE)
        } else {
          next_index <- current_index + 1
          
          updateSliderInput(
            session,
            inputId = "month_date",
            value = MONTH_SEQ[next_index]
          )
          
          if (next_index >= length(MONTH_SEQ)) {
            is_playing(FALSE)
          }
        }
      })
    }
  })
  
  selected_period <- reactive({
    req(input$time_mode)
    
    if (input$time_mode == "month") {
      req(input$month_date)
      
      month_index <- get_month_index(input$month_date)
      
      start_date <- MONTH_SEQ[month_index]
      end_date <- ceiling_date(start_date, unit = "month") - days(1)
      
      start_date <- max(start_date, DATE_MIN)
      end_date <- min(end_date, DATE_MAX)
      
      return(c(start_date, end_date))
    }
    
    c(DATE_MIN, DATE_MAX)
  })
  
  is_full_period <- reactive({
    req(input$time_mode)
    input$time_mode == "full"
  })
  
  period_label <- reactive({
    period <- selected_period()
    
    if (is_full_period()) {
      return("Full period")
    }
    
    paste0("Month: ", format(period[1], "%Y-%m"))
  })
  
  filtered_df_all <- reactive({
    period <- selected_period()
    
    if (is_full_period()) {
      return(df_all)
    }
    
    df_all %>%
      filter(
        !is.na(snapshot_date),
        snapshot_date >= period[1],
        snapshot_date <= period[2]
      )
  })
  
  selected_df <- reactive({
    filtered_df_all() %>%
      filter(country %in% selected()) %>%
      mutate(country_name = factor(country_name, levels = COUNTRY_ORDER))
  })
  
  selected_df_full_time <- reactive({
    df_all %>%
      filter(country %in% selected()) %>%
      mutate(country_name = factor(country_name, levels = COUNTRY_ORDER))
  })
  
  older_persistence_current <- reactive({
    summarise_older_persistence(filtered_df_all())
  })
  
  country_summary_current_all <- reactive({
    summarise_country_metrics(filtered_df_all(), older_persistence_current())
  })
  
  selected_country_summary <- reactive({
    country_summary_current_all() %>%
      filter(country %in% selected()) %>%
      mutate(country_name = factor(country_name, levels = COUNTRY_ORDER)) %>%
      arrange(country_name)
  })
  
  observeEvent(input$map_marker_click, {
    clicked <- input$map_marker_click$id
    current <- selected_markets()
    
    if (is.null(current)) {
      current <- character(0)
    }
    
    if (clicked %in% current) {
      new_selection <- setdiff(current, clicked)
    } else {
      if (length(current) >= 10) {
        showNotification(
          "You can select up to 10 markets. Remove one country before adding another.",
          type = "message",
          duration = 3
        )
        new_selection <- current
      } else {
        new_selection <- c(current, clicked)
      }
    }
    
    selected_markets(new_selection)
  })
  
  output$map_selected_markets <- renderUI({
    if (length(selected()) == 0) {
      return(
        p(
          class = "small-note",
          "No markets selected. Click countries on the map to begin the story."
        )
      )
    }
    
    selected_names <- country_choices %>%
      filter(country %in% selected()) %>%
      arrange(country_name)
    
    tagList(
      div(
        class = "selected-chip-grid",
        lapply(seq_len(nrow(selected_names)), function(i) {
          span(
            class = "selected-chip",
            span(class = "selected-chip-code", as.character(selected_names$country[i])),
            span(as.character(selected_names$country_name[i]))
          )
        })
      ),
      p(
        class = "small-note",
        paste0(
          length(selected()), 
          " market(s) selected. Period: ", 
          period_label(), 
          "."
        )
      )
    )
  })
  
  output$insight_text <- renderUI({
    s <- selected_country_summary()
    validate(need(nrow(s) > 0, "No records for the selected markets and time view."))
    
    most_local <- s %>%
      filter(!is.na(local_share_known)) %>%
      arrange(desc(local_share_known)) %>%
      slice_head(n = 1)
    
    most_old <- s %>%
      filter(!is.na(older_share)) %>%
      arrange(desc(older_share)) %>%
      slice_head(n = 1)
    
    most_return <- s %>%
      filter(older_song_count > 0) %>%
      arrange(desc(older_reentry_share)) %>%
      slice_head(n = 1)
    
    dominant_styles <- s %>%
      count(dominant_style, sort = TRUE) %>%
      filter(dominant_style != "unknown") %>%
      slice_head(n = 3) %>%
      pull(dominant_style)
    
    local_sentence <- if (nrow(most_local) == 0) {
      "Local-share data is unavailable for the selected time view."
    } else {
      paste0(
        most_local$country_name,
        " has the highest known local artist share in this selection (",
        percent_text(most_local$local_share_known),
        ")."
      )
    }
    
    old_sentence <- if (nrow(most_old) == 0) {
      "Older-song data is unavailable for the selected time view."
    } else {
      paste0(
        most_old$country_name,
        " has the highest older-classic chart-record share (",
        percent_text(most_old$older_share),
        ")."
      )
    }
    
    return_sentence <- if (nrow(most_return) == 0) {
      ""
    } else {
      paste0(
        most_return$country_name,
        " has the highest older-classic re-entry share (",
        percent_text(most_return$older_reentry_share),
        ")."
      )
    }
    
    style_sentence <- if (length(dominant_styles) == 0) {
      "Dominant style information is limited for this time view."
    } else {
      paste0(
        "Dominant styles in this selection include ",
        paste(dominant_styles, collapse = ", "),
        "."
      )
    }
    
    HTML(paste0(
      "<div class='takeaway'>",
      "<b>Main message:</b><br>",
      "<span class='small-note'>Period: ", period_label(), "</span><br>",
      local_sentence, " ",
      old_sentence, " ",
      return_sentence, " ",
      style_sentence,
      "</div>"
    ))
  })
  
  output$summary_cards <- renderUI({
    s <- selected_country_summary()
    validate(need(nrow(s) > 0, "No records for the selected markets and time view."))
    
    tagList(
      div(
        class = "snapshot-grid",
        lapply(seq_len(nrow(s)), function(i) {
          div(
            class = "metric-card",
            div(class = "country", as.character(s$country_name[i])),
            div(class = "metric", paste0("Music style: ", s$dominant_style[i])),
            div(
              class = "metric",
              paste0(
                "Local / international: ",
                percent_text(s$local_share_known[i]),
                " / ",
                percent_text(s$non_local_share_known[i])
              )
            ),
            div(
              class = "metric",
              paste0("Older classic share: ", percent_text(s$older_share[i]))
            ),
            div(
              class = "metric",
              paste0(
                "Classic return: ",
                ifelse(
                  s$older_song_count[i] > 0,
                  percent_text(s$older_reentry_share[i]),
                  "NA"
                )
              )
            )
          )
        })
      )
    )
  })
  
  output$map <- renderLeaflet({
    current_summary <- country_summary_current_all() %>%
      select(
        country,
        country_name,
        total_records,
        dominant_style,
        local_share_known,
        non_local_share_known,
        older_share,
        older_reentry_share
      )
    
    map_df <- country_meta %>%
      left_join(current_summary, by = "country") %>%
      mutate(
        country_name = ifelse(is.na(country_name), country_name_map, as.character(country_name)),
        total_records = replace_na(total_records, 0L),
        dominant_style = ifelse(is.na(dominant_style), "unknown", dominant_style),
        older_reentry_share = replace_na(older_reentry_share, 0),
        is_selected = country %in% selected(),
        popup_html = paste0(
          "<b>", country_name, "</b><br>",
          "Period: ", period_label(), "<br>",
          "Records: ", comma(total_records), "<br>",
          "Dominant style: ", dominant_style, "<br>",
          "Known local share: ", percent_text(local_share_known), "<br>",
          "Non-local share: ", percent_text(non_local_share_known), "<br>",
          "Older-classic share: ", percent_text(older_share), "<br>",
          "Older-classic re-entry: ", percent_text(older_reentry_share)
        )
      )
    
    leaflet(map_df) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      fitBounds(
        lng1 = -170,
        lat1 = -55,
        lng2 = 170,
        lat2 = 70
      ) %>%
      addCircleMarkers(
        lng = ~lon,
        lat = ~lat,
        layerId = ~country,
        label = ~country,
        labelOptions = labelOptions(
          noHide = TRUE,
          direction = "top",
          textOnly = TRUE,
          textsize = "11px",
          style = list(
            "font-weight" = "bold",
            "color" = "#1f2933",
            "text-shadow" = "0 0 3px white, 0 0 3px white"
          )
        ),
        popup = ~popup_html,
        radius = 4,
        stroke = TRUE,
        weight = 1,
        color = ~ifelse(is_selected, "#2563EB", "#64748B"),
        fillColor = ~ifelse(is_selected, "#2563EB", "#94A3B8"),
        fillOpacity = ~ifelse(is_selected, 0.85, 0.35)
      )
  })
  
  output$overview_metric_plot <- renderPlotly({
    s <- selected_country_summary()
    validate(need(nrow(s) > 0, "No records for the selected markets and time view."))
    
    d <- s %>%
      select(country_name, local_share_known, non_local_share_known, older_share) %>%
      pivot_longer(
        cols = c(local_share_known, non_local_share_known, older_share),
        names_to = "metric",
        values_to = "share"
      ) %>%
      mutate(
        metric = recode(
          metric,
          local_share_known = "Local songs",
          non_local_share_known = "International songs",
          older_share = "Older classics"
        ),
        metric = factor(metric, levels = METRIC_ORDER),
        country_name = factor(country_name, levels = COUNTRY_ORDER),
        hover_text = paste0(
          "Country: ", country_name,
          "<br>Metric: ", metric,
          "<br>Share: ", percent(share, accuracy = 1),
          "<br>Period: ", period_label()
        )
      )
    
    p <- d %>%
      ggplot(
        aes(
          x = country_name,
          y = share,
          shape = metric,
          color = metric,
          text = hover_text
        )
      ) +
      geom_point(
        position = position_dodge(width = 0.55),
        size = 3.8,
        alpha = 0.9
      ) +
      scale_color_manual(values = METRIC_PALETTE) +
      scale_y_continuous(
        labels = percent_format(accuracy = 1),
        limits = c(0, 1)
      ) +
      labs(
        title = "How each market balances local, international, and older songs",
        subtitle = paste0("Selected period: ", period_label()),
        x = "Country",
        y = "Share",
        shape = "Metric",
        color = "Metric"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        axis.text.x = element_text(angle = 25, hjust = 1),
        legend.position = "bottom",
        plot.background = element_rect(fill = alpha("white", 0), color = NA),
        panel.background = element_rect(fill = alpha("white", 0.35), color = NA),
        plot.margin = margin(20, 20, 60, 20)
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.22),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(255,255,255,0.25)",
        margin = list(t = 100, b = 120, l = 80, r = 40)
      )
  })
  
  output$market_position_plot <- renderPlotly({
    s <- selected_country_summary()
    validate(need(nrow(s) > 0, "No records for the selected markets and time view."))
    
    y_max <- max(s$older_share, na.rm = TRUE)
    if (!is.finite(y_max)) y_max <- 0.25
    
    y_min <- -0.015
    y_limit <- max(0.27, y_max + 0.05)
    
    x_mid <- 0.5
    y_mid <- (y_min + y_limit) / 2
    
    used_country_palette <- country_palette[as.character(s$country_name)]
    
    p <- ggplot(
      s,
      aes(
        x = local_share_known,
        y = older_share,
        fill = country_name,
        text = paste0(
          "Country: ", country_name,
          "<br>Known local share: ", percent_text(local_share_known),
          "<br>Older-classic share: ", percent_text(older_share),
          "<br>Older-classic re-entry: ", percent_text(older_reentry_share),
          "<br>Dominant style: ", dominant_style,
          "<br>Records: ", comma(total_records),
          "<br>Period: ", period_label()
        )
      )
    ) +
      geom_vline(xintercept = x_mid, linetype = "dashed", alpha = 0.5) +
      geom_hline(yintercept = y_mid, linetype = "dashed", alpha = 0.5) +
      geom_point(shape = 21, size = 9.2, colour = "grey25", alpha = 0.86) +
      geom_text(aes(label = country), size = 4.2) +
      scale_fill_manual(values = used_country_palette) +
      scale_x_continuous(
        labels = percent_format(accuracy = 1),
        limits = c(-0.02, 1.05),
        breaks = seq(0, 1, 0.25)
      ) +
      scale_y_continuous(
        labels = percent_format(accuracy = 1),
        limits = c(y_min, y_limit),
        breaks = seq(0, 0.30, 0.05)
      ) +
      labs(
        title = "Local strength and older classics are not the same story",
        subtitle = paste0("Selected period: ", period_label(), ". Circle size is fixed."),
        x = "Known local artist share",
        y = "Older-classic share",
        fill = "Country"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "bottom",
        plot.background = element_rect(fill = alpha("white", 0), color = NA),
        panel.background = element_rect(fill = alpha("white", 0.35), color = NA),
        plot.margin = margin(25, 25, 70, 25)
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.22),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(255,255,255,0.25)",
        margin = list(t = 100, b = 135, l = 85, r = 50)
      )
  })
  
  output$style_bubble_plot <- renderPlotly({
    d <- selected_df() %>%
      filter(!is.na(style_group)) %>%
      mutate(style_group = as.character(style_group)) %>%
      filter(style_group %in% DISPLAY_STYLE_ORDER)
    
    validate(need(nrow(d) > 0, "No usable style data for selected markets and time view."))
    
    style_share <- d %>%
      count(country, country_name, style_group, name = "n") %>%
      group_by(country, country_name) %>%
      mutate(share = n / sum(n)) %>%
      ungroup() %>%
      mutate(
        style_group = factor(style_group, levels = DISPLAY_STYLE_ORDER),
        country_name = factor(country_name, levels = rev(COUNTRY_ORDER)),
        hover_text = paste0(
          "Country: ", country_name,
          "<br>Style: ", style_group,
          "<br>Share within country: ", percent(share, accuracy = 1),
          "<br>Records: ", comma(n),
          "<br>Period: ", period_label()
        )
      )
    
    p <- style_share %>%
      ggplot(
        aes(
          x = style_group,
          y = country_name,
          size = share,
          fill = style_group,
          text = hover_text
        )
      ) +
      geom_point(
        shape = 21,
        colour = "grey35",
        stroke = 0.45,
        alpha = 0.82
      ) +
      scale_fill_manual(
        values = STYLE_PALETTE[DISPLAY_STYLE_ORDER],
        drop = FALSE
      ) +
      scale_size_continuous(
        labels = percent_format(accuracy = 1),
        range = c(3, 18)
      ) +
      labs(
        title = "Style fingerprints across selected markets",
        subtitle = paste0("Selected period: ", period_label()),
        x = "Style group",
        y = "Country",
        size = "Style share",
        fill = "Style group"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        axis.text.x = element_text(angle = 35, hjust = 1),
        legend.position = "right",
        plot.background = element_rect(fill = alpha("white", 0), color = NA),
        panel.background = element_rect(fill = alpha("white", 0.35), color = NA),
        plot.margin = margin(20, 20, 50, 20)
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(255,255,255,0.25)",
        margin = list(t = 90, b = 120, l = 110, r = 80)
      )
  })
  
  output$style_difference_plot <- renderPlotly({
    d <- selected_df() %>%
      filter(!is.na(style_group)) %>%
      mutate(style_group = as.character(style_group)) %>%
      filter(style_group %in% DISPLAY_STYLE_ORDER)
    
    validate(need(nrow(d) > 0, "No usable style data for selected markets and time view."))
    
    base_counts <- d %>%
      count(country, country_name, style_group, name = "n")
    
    country_totals <- base_counts %>%
      group_by(country, country_name) %>%
      summarise(total = sum(n), .groups = "drop")
    
    range_data <- base_counts %>%
      tidyr::complete(
        nesting(country, country_name),
        style_group = DISPLAY_STYLE_ORDER,
        fill = list(n = 0)
      ) %>%
      left_join(country_totals, by = c("country", "country_name")) %>%
      mutate(
        total = replace_na(total, 0),
        share = ifelse(total > 0, n / total, 0)
      )
    
    plot_data <- range_data %>%
      group_by(style_group) %>%
      summarise(
        min_share = min(share, na.rm = TRUE),
        max_share = max(share, na.rm = TRUE),
        range_share = max_share - min_share,
        highest_country = as.character(country_name[which.max(share)]),
        lowest_country = as.character(country_name[which.min(share)]),
        .groups = "drop"
      ) %>%
      filter(range_share > 0) %>%
      arrange(desc(range_share)) %>%
      slice_head(n = 6) %>%
      mutate(
        style_group = factor(style_group, levels = style_group),
        hover_text = paste0(
          "Style: ", style_group,
          "<br>Difference range: ", percent(range_share, accuracy = 1),
          "<br>Highest: ", highest_country, " (", percent(max_share, accuracy = 1), ")",
          "<br>Lowest: ", lowest_country, " (", percent(min_share, accuracy = 1), ")",
          "<br>Period: ", period_label()
        )
      )
    
    validate(need(nrow(plot_data) > 0, "No cross-country style difference data available."))
    
    p <- plot_data %>%
      ggplot(
        aes(
          x = style_group,
          y = range_share,
          fill = style_group,
          text = hover_text
        )
      ) +
      geom_col(width = 0.45, alpha = 0.88) +
      geom_text(
        aes(label = percent(range_share, accuracy = 1)),
        vjust = -0.35,
        size = 3.5,
        color = "#333333"
      ) +
      scale_fill_manual(values = STYLE_PALETTE[DISPLAY_STYLE_ORDER], drop = FALSE) +
      scale_y_continuous(
        labels = percent_format(accuracy = 1),
        limits = c(0, max(plot_data$range_share, na.rm = TRUE) * 1.18)
      ) +
      labs(
        title = "The styles that separate selected markets most",
        subtitle = paste0("Selected period: ", period_label(), ". Range = highest country share minus lowest country share."),
        x = "Style group",
        y = "Difference range",
        fill = "Style group"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        axis.text.x = element_text(angle = 25, hjust = 1),
        legend.position = "none",
        plot.background = element_rect(fill = alpha("white", 0), color = NA),
        panel.background = element_rect(fill = alpha("white", 0.35), color = NA),
        plot.margin = margin(20, 30, 70, 20)
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(255,255,255,0.25)",
        margin = list(t = 100, b = 110, l = 80, r = 60)
      )
  })
  
  output$local_status_donut_plot <- renderPlotly({
    known_df <- selected_df() %>%
      filter(local_status %in% LOCAL_STATUS_DISPLAY)
    
    validate(need(nrow(known_df) > 0, "No local/non-local data for selected markets and time view."))
    
    base_counts <- known_df %>%
      count(country, country_name, local_status, name = "n")
    
    country_totals <- base_counts %>%
      group_by(country, country_name) %>%
      summarise(total = sum(n), .groups = "drop")
    
    base <- base_counts %>%
      tidyr::complete(
        nesting(country, country_name),
        local_status = factor(LOCAL_STATUS_DISPLAY, levels = LOCAL_STATUS_DISPLAY),
        fill = list(n = 0)
      ) %>%
      left_join(country_totals, by = c("country", "country_name")) %>%
      mutate(
        total = replace_na(total, 0),
        share = ifelse(total > 0, n / total, 0)
      )
    
    overall <- known_df %>%
      count(local_status, name = "n") %>%
      tidyr::complete(
        local_status = factor(LOCAL_STATUS_DISPLAY, levels = LOCAL_STATUS_DISPLAY),
        fill = list(n = 0)
      ) %>%
      mutate(
        country = "OVERALL",
        country_name = "Overall selected",
        total = sum(n),
        share = ifelse(total > 0, n / total, 0)
      )
    
    d <- bind_rows(overall, base) %>%
      mutate(
        local_status = factor(as.character(local_status), levels = LOCAL_STATUS_DISPLAY),
        status_label = LOCAL_STATUS_LABELS[as.character(local_status)]
      )
    
    country_order <- base %>%
      distinct(country_name) %>%
      mutate(country_name = factor(country_name, levels = COUNTRY_ORDER)) %>%
      arrange(country_name) %>%
      pull(country_name) %>%
      as.character()
    
    plot_labels <- c("Overall selected", country_order)
    
    d <- d %>%
      mutate(country_name = factor(country_name, levels = plot_labels)) %>%
      arrange(country_name, local_status)
    
    n_panels <- length(plot_labels)
    ncols <- ifelse(n_panels <= 4, n_panels, 4)
    nrows <- ceiling(n_panels / ncols)
    
    x_gap <- 0.035
    y_gap <- 0.115
    panel_w <- (1 - x_gap * (ncols + 1)) / ncols
    panel_h <- (1 - y_gap * (nrows + 1)) / nrows
    
    fig <- plot_ly()
    annotations <- list()
    
    for (i in seq_along(plot_labels)) {
      panel_name <- plot_labels[i]
      dd <- d %>%
        filter(country_name == panel_name) %>%
        arrange(local_status)
      
      row_id <- ceiling(i / ncols)
      col_id <- i - (row_id - 1) * ncols
      
      x0 <- x_gap + (col_id - 1) * (panel_w + x_gap)
      x1 <- x0 + panel_w
      
      y1 <- 1 - y_gap - (row_id - 1) * (panel_h + y_gap)
      y0 <- y1 - panel_h
      
      fig <- fig %>%
        add_pie(
          labels = dd$status_label,
          values = dd$n,
          hole = 0.62,
          sort = FALSE,
          direction = "clockwise",
          textinfo = "none",
          hovertemplate = paste0(
            "<b>", panel_name, "</b>",
            "<br>Status: %{label}",
            "<br>Share: %{percent}",
            "<br>Known records: %{value}",
            "<br>Period: ", period_label(),
            "<extra></extra>"
          ),
          marker = list(
            colors = unname(LOCAL_STATUS_COLORS[as.character(dd$local_status)]),
            line = list(color = "white", width = 2)
          ),
          showlegend = FALSE,
          domain = list(x = c(x0, x1), y = c(y0, y1)),
          name = panel_name
        )
      
      annotations[[i]] <- list(
        text = paste0("<b>", panel_name, "</b>"),
        x = (x0 + x1) / 2,
        y = y1 + 0.04,
        xref = "paper",
        yref = "paper",
        showarrow = FALSE,
        font = list(size = 14, color = "#333333")
      )
    }
    
    fig %>%
      layout(
        title = list(text = paste0("How local each selected market looks<br><sup>Selected period: ", period_label(), "</sup>")),
        annotations = annotations,
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(t = 110, b = 40, l = 30, r = 30),
        autosize = TRUE
      )
  })
  
  output$monthly_local_combined_plot <- renderPlotly({
    d <- selected_df_full_time() %>%
      filter(local_status %in% LOCAL_STATUS_DISPLAY) %>%
      filter(!is.na(chart_month_date)) %>%
      count(country, country_name, chart_month_date, local_status, name = "n") %>%
      tidyr::pivot_wider(
        names_from = local_status,
        values_from = n,
        values_fill = 0
      ) %>%
      mutate(
        local = ifelse(is.na(local), 0, local),
        non_local = ifelse(is.na(non_local), 0, non_local),
        known_records = local + non_local,
        share = ifelse(known_records > 0, local / known_records, NA_real_)
      ) %>%
      filter(!is.na(share)) %>%
      mutate(
        country_name = factor(country_name, levels = COUNTRY_ORDER),
        hover_text = paste0(
          "Country: ", country_name,
          "<br>Month: ", format(chart_month_date, "%Y-%m"),
          "<br>Local share: ", percent(share, accuracy = 1),
          "<br>Known records: ", comma(known_records)
        )
      )
    
    validate(need(nrow(d) > 0, "No monthly local/non-local data for selected markets."))
    
    used_country_palette <- country_palette[as.character(unique(d$country_name))]
    
    p <- d %>%
      ggplot(
        aes(
          x = chart_month_date,
          y = share,
          color = country_name,
          group = country_name,
          text = hover_text
        )
      ) +
      geom_line(linewidth = 1.15, alpha = 0.82) +
      geom_point(size = 2.8, alpha = 0.95) +
      scale_color_manual(values = used_country_palette) +
      scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
      labs(
        title = "Local artist presence changes over time",
        subtitle = "This chart keeps the full time series and is not filtered by the global time control.",
        x = "Month",
        y = "Local share",
        color = "Country"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "bottom",
        plot.background = element_rect(fill = alpha("white", 0), color = NA),
        panel.background = element_rect(fill = alpha("white", 0.35), color = NA),
        plot.margin = margin(20, 30, 80, 20)
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.22),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(255,255,255,0.25)",
        margin = list(t = 90, b = 120, l = 80, r = 40)
      )
  })
  
  output$classics_summary_cards <- renderUI({
    s <- selected_country_summary()
    validate(need(nrow(s) > 0, "No records for the selected markets and time view."))
    
    older_selected <- older_persistence_current() %>%
      filter(country %in% selected()) %>%
      mutate(country_name = factor(country_name, levels = COUNTRY_ORDER)) %>%
      arrange(country_name)
    
    most_old <- s %>%
      filter(!is.na(older_share)) %>%
      arrange(desc(older_share)) %>%
      slice_head(n = 1)
    
    most_persistent <- older_selected %>%
      filter(!is.na(median_total_chart_days)) %>%
      arrange(desc(median_total_chart_days)) %>%
      slice_head(n = 1)
    
    most_return <- older_selected %>%
      filter(!is.na(older_reentry_share)) %>%
      arrange(desc(older_reentry_share)) %>%
      slice_head(n = 1)
    
    tagList(
      div(
        class = "snapshot-grid",
        
        div(
          class = "metric-card",
          div(class = "country", "Most older-classic heavy"),
          div(
            class = "metric",
            if (nrow(most_old) == 0) {
              "No data available"
            } else {
              paste0(
                most_old$country_name,
                ": ",
                percent_text(most_old$older_share),
                " of known release-period records are older classics."
              )
            }
          )
        ),
        
        div(
          class = "metric-card",
          div(class = "country", "Longest classic persistence"),
          div(
            class = "metric",
            if (nrow(most_persistent) == 0) {
              "No data available"
            } else {
              paste0(
                most_persistent$country_name,
                ": median ",
                round(most_persistent$median_total_chart_days, 1),
                " chart days for older classics."
              )
            }
          )
        ),
        
        div(
          class = "metric-card",
          div(class = "country", "Most likely to return"),
          div(
            class = "metric",
            if (nrow(most_return) == 0) {
              "No data available"
            } else {
              paste0(
                most_return$country_name,
                ": ",
                percent_text(most_return$older_reentry_share),
                " of older classics re-enter the chart."
              )
            }
          )
        )
      )
    )
  })
  
  output$release_period_matrix_plot <- renderPlotly({
    known_release_df <- selected_df() %>%
      filter(release_period %in% RELEASE_ORDER)
    
    validate(need(nrow(known_release_df) > 0, "No release-period data for selected markets and time view."))
    
    d <- known_release_df %>%
      count(country, country_name, release_period, name = "n") %>%
      group_by(country, country_name) %>%
      mutate(share = n / sum(n)) %>%
      ungroup() %>%
      tidyr::complete(
        nesting(country, country_name),
        release_period = factor(RELEASE_ORDER, levels = RELEASE_ORDER),
        fill = list(n = 0, share = 0)
      ) %>%
      mutate(
        country_name = factor(country_name, levels = COUNTRY_ORDER),
        release_period = factor(as.character(release_period), levels = RELEASE_ORDER),
        release_label = RELEASE_LABELS[as.character(release_period)],
        release_label = factor(release_label, levels = RELEASE_LABELS[RELEASE_ORDER])
      )
    
    p <- d %>%
      ggplot(
        aes(
          x = country_name,
          y = release_label,
          fill = share,
          text = paste0(
            "Country: ", country_name,
            "<br>Release period: ", release_label,
            "<br>Share: ", percent(share, accuracy = 1),
            "<br>Known records: ", comma(n),
            "<br>Period: ", period_label()
          )
        )
      ) +
      geom_tile(color = "white", linewidth = 1.2) +
      geom_text(
        aes(label = ifelse(share > 0.015, percent(share, accuracy = 1), "")),
        size = 3.5,
        color = "#222222"
      ) +
      scale_fill_gradient(
        low = "#F7F4FA",
        high = "#6C5B9A",
        labels = percent_format(accuracy = 1)
      ) +
      labs(
        title = "New releases and older classics mix differently by market",
        subtitle = paste0("Selected period: ", period_label()),
        x = "Country",
        y = "Release period",
        fill = "Share"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        panel.grid = element_blank(),
        axis.text.x = element_text(angle = 25, hjust = 1),
        plot.background = element_rect(fill = alpha("white", 0), color = NA),
        panel.background = element_rect(fill = alpha("white", 0.35), color = NA),
        plot.margin = margin(20, 30, 40, 20)
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(255,255,255,0.25)",
        margin = list(t = 90, b = 95, l = 110, r = 80)
      )
  })
  
  output$classic_behaviour_matrix_plot <- renderPlotly({
    d <- older_persistence_current() %>%
      filter(country %in% selected()) %>%
      left_join(
        country_summary_current_all() %>%
          select(country, older_share, dominant_style, total_records),
        by = "country"
      ) %>%
      filter(!is.na(median_total_chart_days), !is.na(older_reentry_share))
    
    validate(need(nrow(d) > 0, "No older-classic persistence data for selected markets and time view."))
    
    plot_df <- d %>%
      transmute(
        country,
        country_name,
        dominant_style,
        older_song_count,
        older_share,
        median_total_chart_days,
        older_reentry_share,
        `Older-classic share` = older_share,
        `Typical chart days` = median_total_chart_days,
        `Re-entry share` = older_reentry_share
      ) %>%
      pivot_longer(
        cols = c(`Older-classic share`, `Typical chart days`, `Re-entry share`),
        names_to = "metric",
        values_to = "raw_value"
      ) %>%
      group_by(metric) %>%
      mutate(
        scaled_value = ifelse(
          max(raw_value, na.rm = TRUE) == min(raw_value, na.rm = TRUE),
          0.65,
          scales::rescale(raw_value, to = c(0.28, 1))
        )
      ) %>%
      ungroup() %>%
      mutate(
        country_name = factor(country_name, levels = COUNTRY_ORDER),
        metric = factor(metric, levels = c("Older-classic share", "Typical chart days", "Re-entry share")),
        display_value = case_when(
          metric == "Older-classic share" ~ percent(older_share, accuracy = 1),
          metric == "Typical chart days" ~ paste0(round(median_total_chart_days, 1), " days"),
          metric == "Re-entry share" ~ percent(older_reentry_share, accuracy = 1),
          TRUE ~ ""
        ),
        hover_text = paste0(
          "Country: ", country_name,
          "<br>Metric: ", metric,
          "<br>Value: ", display_value,
          "<br>Older-classic songs: ", comma(older_song_count),
          "<br>Dominant style: ", dominant_style,
          "<br>Period: ", period_label()
        )
      )
    
    p <- plot_df %>%
      ggplot(
        aes(
          x = country_name,
          y = metric,
          size = scaled_value,
          fill = metric,
          text = hover_text
        )
      ) +
      geom_point(shape = 21, colour = "white", alpha = 0.92) +
      geom_text(
        aes(label = display_value),
        size = 3.25,
        color = "#222222"
      ) +
      scale_size_continuous(range = c(9, 24), limits = c(0, 1), guide = "none") +
      scale_fill_manual(values = CLASSIC_METRIC_COLORS) +
      scale_x_discrete(expand = expansion(add = 0.9)) +
      scale_y_discrete(expand = expansion(add = 0.7)) +
      labs(
        title = "Older classics return and persist in different ways",
        subtitle = paste0("Selected period: ", period_label(), ". Single-month views may make persistence and re-entry measures more volatile."),
        x = "Country",
        y = "Metric",
        fill = "Metric"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        panel.grid.major = element_line(color = "#eeeeee"),
        panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 25, hjust = 1),
        legend.position = "bottom",
        plot.background = element_rect(fill = alpha("white", 0), color = NA),
        panel.background = element_rect(fill = alpha("white", 0.35), color = NA),
        plot.margin = margin(25, 25, 90, 25)
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.22),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(255,255,255,0.25)",
        margin = list(t = 110, b = 140, l = 125, r = 40)
      )
  })
  
  output$rank_group_bar_plot <- renderPlotly({
    d <- selected_df() %>%
      filter(local_status %in% LOCAL_STATUS_DISPLAY) %>%
      filter(rank_group %in% c("Top 10", "11-50")) %>%
      group_by(country, country_name, rank_group) %>%
      summarise(
        local_share = mean(local_status == "local", na.rm = TRUE),
        records = n(),
        .groups = "drop"
      ) %>%
      mutate(
        country_name = factor(country_name, levels = COUNTRY_ORDER),
        rank_group = factor(rank_group, levels = c("Top 10", "11-50")),
        hover_text = paste0(
          "Country: ", country_name,
          "<br>Rank group: ", rank_group,
          "<br>Local share: ", percent(local_share, accuracy = 1),
          "<br>Known records: ", comma(records),
          "<br>Period: ", period_label()
        )
      )
    
    validate(need(nrow(d) > 0, "No local-share rank data for selected markets and time view."))
    
    p <- d %>%
      ggplot(
        aes(
          x = country_name,
          y = local_share,
          fill = rank_group,
          text = hover_text
        )
      ) +
      geom_col(
        position = position_dodge(width = 0.75),
        width = 0.62,
        alpha = 0.9
      ) +
      scale_fill_manual(values = RANK_GROUP_COLORS) +
      scale_y_continuous(
        labels = percent_format(accuracy = 1),
        limits = c(0, 1)
      ) +
      labs(
        subtitle = paste0("Selected period: ", period_label()),
        x = "Country",
        y = "Local share",
        fill = "Rank group"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        axis.text.x = element_text(angle = 30, hjust = 1),
        legend.position = "right",
        plot.background = element_rect(fill = alpha("white", 0), color = NA),
        panel.background = element_rect(fill = alpha("white", 0.35), color = NA),
        plot.margin = margin(20, 20, 50, 20)
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(255,255,255,0.25)",
        margin = list(t = 90, b = 90, l = 70, r = 40)
      )
  })
  
  output$song_age_rank_bar_plot <- renderPlotly({
    d <- selected_df() %>%
      filter(!is.na(song_age_years), song_age_years >= 0) %>%
      filter(rank_group %in% c("Top 10", "11-50")) %>%
      group_by(country, country_name, rank_group) %>%
      summarise(
        median_age_years = median(song_age_years, na.rm = TRUE),
        mean_age_years = mean(song_age_years, na.rm = TRUE),
        records = n(),
        .groups = "drop"
      ) %>%
      mutate(
        country_name = factor(country_name, levels = COUNTRY_ORDER),
        rank_group = factor(rank_group, levels = c("Top 10", "11-50")),
        hover_text = paste0(
          "Country: ", country_name,
          "<br>Rank group: ", rank_group,
          "<br>Median song age: ", round(median_age_years, 2), " years",
          "<br>Mean song age: ", round(mean_age_years, 2), " years",
          "<br>Records: ", comma(records),
          "<br>Period: ", period_label()
        )
      )
    
    validate(need(nrow(d) > 0, "No song-age rank data for selected markets and time view."))
    
    p <- d %>%
      ggplot(
        aes(
          x = country_name,
          y = median_age_years,
          fill = rank_group,
          text = hover_text
        )
      ) +
      geom_col(
        position = position_dodge(width = 0.75),
        width = 0.62,
        alpha = 0.9
      ) +
      scale_fill_manual(values = RANK_GROUP_COLORS) +
      labs(
        subtitle = paste0("Selected period: ", period_label()),
        x = "Country",
        y = "Median song age (years)",
        fill = "Rank group"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        axis.text.x = element_text(angle = 30, hjust = 1),
        legend.position = "right",
        plot.background = element_rect(fill = alpha("white", 0), color = NA),
        panel.background = element_rect(fill = alpha("white", 0.35), color = NA),
        plot.margin = margin(20, 20, 50, 20)
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(255,255,255,0.25)",
        margin = list(t = 90, b = 90, l = 70, r = 40)
      )
  })
}

# ============================================================
# 9. Run app
# ============================================================

shinyApp(ui = ui, server = server)