library(shiny)
library(dplyr)
library(purrr)
library(readr)
library(stringr)
library(tidyr)
library(DT)
source("R/ensemble_vote.R", local = TRUE)
source("R/nextgen_probability.R", local = TRUE)
nextgen_probability_paths <- c(Early = "data/nextgen_probability.rds",
                               Late = "data/nextgen_probability_late.rds")
nextgen_probability_bundles <- lapply(nextgen_probability_paths[file.exists(nextgen_probability_paths)], readRDS)
source("R/nextgen_cover_probability.R", local = TRUE, encoding = "UTF-8")
nextgen_ats_rows <- nextgen_ats_probability_data(
  readRDS("data/nextgen_cover.rds"), readRDS("data/nextgen_win_cover.rds"),
  nextgen_probability_bundles[["Early"]])

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

canonical_game_id <- function(x) {
  sub("^(\\d{4})_0([1-9])_", "\\1_\\2_", as.character(x), perl = TRUE)
}

filter_dashboard_picks <- function(rows, early_ids, no_minus_3_5 = TRUE,
                                   no_minus_7_5 = TRUE, no_plus_2_5 = TRUE,
                                   no_early_week = TRUE, no_big_favorites = TRUE) {
  if (!nrow(rows)) return(rows)
  pick_line <- rep(NA_real_, nrow(rows))
  if (all(c("market_line", "consensus_pick") %in% names(rows))) {
    line <- suppressWarnings(as.numeric(rows$market_line))
    pick_line <- ifelse(rows$consensus_pick == "Home", -line, line)
  }
  spread <- rows$market == "spread"
  blocked <- spread & is.finite(pick_line) & (
    (isTRUE(no_minus_3_5) & dplyr::near(pick_line, -3.5)) |
    (isTRUE(no_minus_7_5) & dplyr::near(pick_line, -7.5)) |
    (isTRUE(no_big_favorites) & pick_line <= -10.5) |
    (isTRUE(no_plus_2_5) & dplyr::near(pick_line, 2.5)))
  blocked[is.na(blocked)] <- FALSE
  if (isTRUE(no_early_week) && "game_id" %in% names(rows)) {
    blocked <- blocked | canonical_game_id(rows$game_id) %in% canonical_game_id(early_ids)
  }
  rows[!blocked, , drop = FALSE]
}

app_data_dir <- file.path(getwd(), "data")
early_lines_path <- file.path(app_data_dir, "early_lines.csv")
current_lines_path <- file.path(app_data_dir, "current_lines_2026.csv")

early_lines <- if (file.exists(early_lines_path)) {
  read_csv(early_lines_path, show_col_types = FALSE) %>%
    transmute(
      game_id = canonical_game_id(.data[["game_id"]]),
      early_spread_line = suppressWarnings(as.numeric(.data[["Mid-week Spread"]])),
      early_total_line = suppressWarnings(as.numeric(.data[["Mid-week Total"]]))
    )
} else {
  tibble(
    game_id = character(),
    early_spread_line = numeric(),
    early_total_line = numeric()
  )
}

current_lines <- if (file.exists(current_lines_path)) {
  raw_lines <- read_csv(current_lines_path, show_col_types = FALSE)
  raw_lines$posted_spread_line <- suppressWarnings(as.numeric(raw_lines$spread_line))
  raw_lines$posted_total_line <- suppressWarnings(as.numeric(raw_lines$total_line))
  raw_lines$current_spread_line <- raw_lines$posted_spread_line
  raw_lines$current_total_line <- raw_lines$posted_total_line
  if (all(c("market_spread_line", "market_total_line") %in% names(raw_lines))) {
    raw_lines$current_spread_line <- coalesce(as.numeric(raw_lines$market_spread_line), raw_lines$posted_spread_line)
    raw_lines$current_total_line <- coalesce(as.numeric(raw_lines$market_total_line), raw_lines$posted_total_line)
  }
  raw_lines %>%
    transmute(game_id = canonical_game_id(.data[["game_id"]]),
      posted_spread_line, posted_total_line, current_spread_line, current_total_line) %>%
    distinct(game_id, .keep_all = TRUE)
} else {
  tibble(
    game_id = character(),
    posted_spread_line = numeric(), posted_total_line = numeric(),
    current_spread_line = numeric(),
    current_total_line = numeric()
  )
}

# The weekly 2026 market control is the Tuesday early-line source. The older
# early_lines.csv contains only the 2024-25 historical early-line snapshots.
early_lines <- bind_rows(
  early_lines %>% filter(!str_detect(game_id, "^2026_")),
  current_lines %>% transmute(
    game_id, early_spread_line = posted_spread_line,
    early_total_line = posted_total_line
  )
) %>% distinct(game_id, .keep_all = TRUE)

midweek_path <- file.path(app_data_dir,"midweek_lines_2026.csv")
midweek_lines <- if(file.exists(midweek_path)) read_csv(midweek_path,show_col_types=FALSE) else tibble()
saved_market_path <- file.path(app_data_dir,"pre_midweek_lines_2026.csv")
saved_market_lines <- if(file.exists(saved_market_path)) read_csv(saved_market_path,show_col_types=FALSE) else tibble()
apply_backtest_lines <- function(base, line_source = "midweek") {
  completed <- if(all(c("home_score","away_score") %in% names(base)))
    is.finite(base$home_score) & is.finite(base$away_score) else rep(TRUE,nrow(base))
  ids <- canonical_game_id(base$game_id)
  use <- rep(FALSE,nrow(base))
  if(identical(line_source,"early")) {
    i<-match(ids,early_lines$game_id);use<-completed | !is.na(i)
    base$spread_line[use]<-early_lines$early_spread_line[i[use]]
    base$total_line[use]<-early_lines$early_total_line[i[use]]
  } else if(identical(line_source,"midweek") && nrow(midweek_lines)) {
    i<-match(ids,canonical_game_id(midweek_lines$game_id));use<-!completed & !is.na(i)
    base$spread_line[use]<-midweek_lines$spread_line[i[use]]
    base$total_line[use]<-midweek_lines$total_line[i[use]]
  } else if(identical(line_source,"closing") && nrow(saved_market_lines)) {
    i<-match(ids,canonical_game_id(saved_market_lines$game_id));use<-!completed & !is.na(i)
    base$spread_line[use]<-coalesce(saved_market_lines$market_spread_line,saved_market_lines$spread_line)[i[use]]
    base$total_line[use]<-coalesce(saved_market_lines$market_total_line,saved_market_lines$total_line)[i[use]]
  }
  if("home_implied"%in%names(base))base$home_implied[use]<-(base$total_line[use]+base$spread_line[use])/2
  if("away_implied"%in%names(base))base$away_implied[use]<-(base$total_line[use]-base$spread_line[use])/2
  if("line"%in%names(base))base$line[use]<-NA_real_
  base
}

legacy_pregame_lines_path <- file.path(app_data_dir, "legacy_pregame_lines_2026.csv")
if (!file.exists(legacy_pregame_lines_path)) {
  stop("Archived 2026 Legacy pregame lines are missing.")
}
legacy_pregame_lines <- read_csv(legacy_pregame_lines_path, show_col_types = FALSE) %>%
  mutate(game_id = paste(season, week, away_team, home_team, sep = "_")) %>%
  select(game_id, archived_spread_line = spread_line,
         archived_total_line = total_line)
if (anyDuplicated(legacy_pregame_lines$game_id) ||
    any(!is.finite(legacy_pregame_lines$archived_spread_line)) ||
    any(!is.finite(legacy_pregame_lines$archived_total_line))) {
  stop("Archived 2026 Legacy pregame lines are invalid.")
}

apply_legacy_pregame_lines <- function(df) {
  if (!all(c("game_id", "home_score", "away_score") %in% names(df))) return(df)
  idx <- match(canonical_game_id(df$game_id), legacy_pregame_lines$game_id)
  completed <- is.finite(suppressWarnings(as.numeric(df$home_score))) &
    is.finite(suppressWarnings(as.numeric(df$away_score)))
  use <- completed & !is.na(idx)
  if ("spread_line" %in% names(df)) {
    df$spread_line[use] <- legacy_pregame_lines$archived_spread_line[idx[use]]
  }
  if ("total_line" %in% names(df)) {
    df$total_line[use] <- legacy_pregame_lines$archived_total_line[idx[use]]
  }
  if ("home_implied" %in% names(df)) {
    df$home_implied[use] <- (df$total_line[use] + df$spread_line[use]) / 2
  }
  if ("away_implied" %in% names(df)) {
    df$away_implied[use] <- (df$total_line[use] - df$spread_line[use]) / 2
  }
  df
}

apply_current_lines <- function(df, preserve_completed = FALSE) {
  if (is.data.frame(df) && "game_id" %in% names(df)) df$game_id <- canonical_game_id(df$game_id)
  if (!is.data.frame(df) || nrow(df) == 0 || !"game_id" %in% names(df) || nrow(current_lines) == 0) {
    return(df)
  }

  line_row <- match(as.character(df$game_id), current_lines$game_id)
  allow_update <- rep(TRUE, nrow(df))
  if (isTRUE(preserve_completed) && all(c("home_score", "away_score") %in% names(df))) {
    allow_update <- !(is.finite(suppressWarnings(as.numeric(df$home_score))) &
      is.finite(suppressWarnings(as.numeric(df$away_score))))
  }
  if ("spread_line" %in% names(df)) {
    replacement <- current_lines$current_spread_line[line_row]
    replace_at <- allow_update & !is.na(line_row) & !is.na(replacement)
    df$spread_line[replace_at] <- replacement[replace_at]
  }
  if ("total_line" %in% names(df)) {
    replacement <- current_lines$current_total_line[line_row]
    replace_at <- allow_update & !is.na(line_row) & !is.na(replacement)
    df$total_line[replace_at] <- replacement[replace_at]
  }
  if (all(c("spread_line", "total_line") %in% names(df))) {
    has_market_lines <- allow_update & !is.na(df$spread_line) & !is.na(df$total_line)
    if ("home_implied" %in% names(df)) {
      df$home_implied[has_market_lines] <- (df$total_line[has_market_lines] + df$spread_line[has_market_lines]) / 2
    }
    if ("away_implied" %in% names(df)) {
      df$away_implied[has_market_lines] <- (df$total_line[has_market_lines] - df$spread_line[has_market_lines]) / 2
    }
  }
  df
}

apply_consensus_edge_threshold <- function(rows, minimum_edge = 2) {
  if (!is.data.frame(rows) || nrow(rows) == 0 || !"avg_edge" %in% names(rows)) return(rows)
  threshold <- suppressWarnings(as.numeric(minimum_edge))
  if (length(threshold) == 0 || !is.finite(threshold[[1L]])) threshold <- 2
  threshold <- max(0, threshold[[1L]])
  rows[!is.na(rows$avg_edge) & abs(rows$avg_edge) >= threshold, , drop = FALSE]
}

read_injury_csv <- function(path) {
  if (file.exists(path)) read_csv(path, show_col_types = FALSE) else tibble()
}

tbl_col <- function(df, nm, default = NA) {
  if (nm %in% names(df)) df[[nm]] else rep(default, nrow(df))
}

game_injury_path <- file.path(app_data_dir, "hiddengame_injury_adjustments.csv")
team_injury_2025_path <- file.path(app_data_dir, "hiddengame_team_injury_adjustments_2025.csv")
forecast_team_adjustments_2026_path <- file.path(app_data_dir, "forecast_team_off_def_injuries_2026.csv")

game_injury_raw <- read_injury_csv(game_injury_path)
game_injuries <- tibble(
  game_id = canonical_game_id(coalesce(tbl_col(game_injury_raw, "game_id_input"), tbl_col(game_injury_raw, "game_id"))),
  injury_adj = suppressWarnings(as.numeric(coalesce(
    tbl_col(game_injury_raw, "injury_adj"),
    tbl_col(game_injury_raw, "injury_adjust"),
    tbl_col(game_injury_raw, "injury_adjustment")
  )))
)

team_injury_2025_raw <- read_injury_csv(team_injury_2025_path)
team_injuries_2025 <- tibble(
  game_id = canonical_game_id(tbl_col(team_injury_2025_raw, "game_id")),
  home_off_injury_adj = suppressWarnings(as.numeric(tbl_col(team_injury_2025_raw, "home_off_injury_adj"))),
  home_def_injury_adj = suppressWarnings(as.numeric(tbl_col(team_injury_2025_raw, "home_def_injury_adj"))),
  away_off_injury_adj = suppressWarnings(as.numeric(tbl_col(team_injury_2025_raw, "away_off_injury_adj"))),
  away_def_injury_adj = suppressWarnings(as.numeric(tbl_col(team_injury_2025_raw, "away_def_injury_adj")))
)

forecast_team_adjustments_2026_raw <- read_injury_csv(forecast_team_adjustments_2026_path)
forecast_team_adjustments_2026 <- tibble(
  season = suppressWarnings(as.integer(tbl_col(forecast_team_adjustments_2026_raw, "season"))),
  week = suppressWarnings(as.integer(tbl_col(forecast_team_adjustments_2026_raw, "week"))),
  home_team = toupper(trimws(as.character(tbl_col(forecast_team_adjustments_2026_raw, "home_team")))),
  away_team = toupper(trimws(as.character(tbl_col(forecast_team_adjustments_2026_raw, "away_team")))),
  future_home_spread_adj = suppressWarnings(as.numeric(tbl_col(forecast_team_adjustments_2026_raw, "home_spread_adj"))),
  future_away_spread_adj = suppressWarnings(as.numeric(tbl_col(forecast_team_adjustments_2026_raw, "away_spread_adj"))),
  future_home_score_adj = suppressWarnings(as.numeric(tbl_col(forecast_team_adjustments_2026_raw, "home_score_adj"))),
  future_away_score_adj = suppressWarnings(as.numeric(tbl_col(forecast_team_adjustments_2026_raw, "away_score_adj"))),
  home_adjust_amortization = suppressWarnings(as.numeric(tbl_col(forecast_team_adjustments_2026_raw, "home_adjust_amortization"))),
  away_adjust_amortization = suppressWarnings(as.numeric(tbl_col(forecast_team_adjustments_2026_raw, "away_adjust_amortization")))
)

apply_projection_adjustments <- function(base, injury_source = "apply", apply_amortization = TRUE) {
  injury_enabled <- identical(injury_source, "apply")
  amortization_enabled <- isTRUE(apply_amortization)
  if (!injury_enabled && !amortization_enabled) {
    return(base %>%
      mutate(
        spread_projection_adj = 0,
        total_projection_adj = 0,
        home_score_projection_adj = 0,
        away_score_projection_adj = 0
      ))
  }

  base %>%
    left_join(game_injuries, by = "game_id") %>%
    left_join(team_injuries_2025, by = "game_id") %>%
    left_join(
      forecast_team_adjustments_2026,
      by = c("season", "week", "home_team", "away_team")
    ) %>%
    mutate(
      home_score_injury_component = if (injury_enabled) {
        coalesce(
          future_home_score_adj,
          coalesce(home_off_injury_adj, 0) + coalesce(away_def_injury_adj, 0),
          0
        )
      } else 0,
      away_score_injury_component = if (injury_enabled) {
        coalesce(
          future_away_score_adj,
          coalesce(away_off_injury_adj, 0) + coalesce(home_def_injury_adj, 0),
          0
        )
      } else 0,
      spread_injury_component = if (injury_enabled) {
        coalesce(
          future_home_score_adj - future_away_score_adj,
          injury_adj,
          home_score_injury_component - away_score_injury_component,
          0
        )
      } else 0,
      spread_amortization_component = if (amortization_enabled) {
        coalesce(home_adjust_amortization, 0) - coalesce(away_adjust_amortization, 0)
      } else 0,
      forecast_spread_available = !is.na(future_home_spread_adj) | !is.na(future_away_spread_adj),
      home_score_projection_adj = home_score_injury_component,
      away_score_projection_adj = away_score_injury_component,
      spread_projection_adj = if (injury_enabled && amortization_enabled) {
        if_else(
          forecast_spread_available,
          coalesce(future_home_spread_adj, 0) - coalesce(future_away_spread_adj, 0),
          spread_injury_component + spread_amortization_component
        )
      } else {
        spread_injury_component + spread_amortization_component
      },
      total_projection_adj = home_score_injury_component + away_score_injury_component
    ) %>%
    select(
      -injury_adj,
      -home_off_injury_adj,
      -home_def_injury_adj,
      -away_off_injury_adj,
      -away_def_injury_adj,
      -future_home_spread_adj,
      -future_away_spread_adj,
      -future_home_score_adj,
      -future_away_score_adj,
      -home_adjust_amortization,
      -away_adjust_amortization,
      -home_score_injury_component,
      -away_score_injury_component,
      -spread_injury_component,
      -spread_amortization_component,
      -forecast_spread_available
    )
}

family_labels <- c(
  ScoresTrees = "Scores Trees",
  BillyTrees = "Billy Trees",
  ScoresLateReg = "Scores Late Regression",
  Billy = "Billy"
)

next_gen_family_labels <- c(
  elastic_net_lasso = "Elastic Net Lasso",
  weighted_linear_regression = "Weighted Linear Regression",
  decision_tree_rpart = "Decision Tree",
  random_forest_ranger = "Random Forest",
  gbm_boosted_trees = "GBM Boosted Trees",
  xgboost_regression = "XGBoost Regression"
)

default_consensus_win_rate <- 50
default_nextgen_win_rate <- 40
default_legacy_families <- c("ScoresTrees", "ScoresLateReg", "Billy")

nextgen_default_families <- function(group_id) {
  switch(group_id,
    ng_early_direct = c("weighted_linear_regression", "decision_tree_rpart",
                        "gbm_boosted_trees", "xgboost_regression"),
    ng_late_direct = c("elastic_net_lasso", "weighted_linear_regression", "decision_tree_rpart",
                       "random_forest_ranger", "xgboost_regression"),
    ng_early_implied = c("elastic_net_lasso", "decision_tree_rpart"),
    names(next_gen_family_labels)
  )
}
default_source_agreement <- 55

nextgen_vote_groups <- tibble::tribble(
  ~id,                 ~label,           ~framework, ~source,               ~enabled,
  "ng_early_direct",   "Early direct",   "early",    "direct",              TRUE,
  "ng_early_implied",  "Early implied",  "early",    "implied_team_scores", FALSE,
  "ng_late_direct",    "Late direct",    "late",     "direct",              TRUE,
  "ng_late_implied",   "Late implied",   "late",     "implied_team_scores", FALSE
)

market_labels <- c(
  all = "All markets",
  spread = "Spread / score diff",
  straight_up = "Straight up",
  total = "Total",
  home_implied = "Home implied",
  away_implied = "Away implied",
  team_implied = "Team implied",
  opp_implied = "Opponent implied",
  score = "Team score"
)

market_choices <- stats::setNames(names(market_labels), market_labels)
dashboard_market_keys <- c("spread", "straight_up", "total", "home_implied", "away_implied")

circa_team_aliases <- c(
  CARDINALS = "ARI", FALCONS = "ATL", RAVENS = "BAL", BILLS = "BUF",
  PANTHERS = "CAR", BEARS = "CHI", BENGALS = "CIN", BROWNS = "CLE",
  COWBOYS = "DAL", BRONCOS = "DEN", LIONS = "DET", PACKERS = "GB",
  TEXANS = "HOU", COLTS = "IND", JAGUARS = "JAX", CHIEFS = "KC",
  RAIDERS = "LV", CHARGERS = "LAC", RAMS = "LA", DOLPHINS = "MIA",
  VIKINGS = "MIN", PATRIOTS = "NE", SAINTS = "NO", GIANTS = "NYG",
  JETS = "NYJ", EAGLES = "PHI", STEELERS = "PIT", `49ERS` = "SF",
  SEAHAWKS = "SEA", BUCS = "TB", TITANS = "TEN", COMMANDERS = "WAS",
  A9ERS = "SF", AYERS = "SF"
)

circa_normalize_team <- function(x) {
  key <- toupper(gsub("[^A-Z0-9]", "", trimws(as.character(x))))
  mapped <- unname(circa_team_aliases[key])
  ifelse(!is.na(mapped), mapped, key)
}

circa_match_ocr_team <- function(key) {
  # OCR can add/drop one glyph (for example A9OERS). Accept a correction only
  # when every closest alias identifies the same NFL team; never guess between
  # teams. Full-slate and home/away validation still run after recognition.
  exact <- unname(circa_team_aliases[key])
  if (!is.na(exact)) return(exact)
  if (is.na(key) || nchar(key) < 4L) return(NA_character_)
  distance <- as.integer(utils::adist(key, names(circa_team_aliases)))
  nearest <- unique(unname(circa_team_aliases[distance == min(distance)]))
  if (min(distance) == 1L && length(nearest) == 1L) nearest else NA_character_
}

circa_parse_ocr_spread <- function(token) {
  token <- as.character(token %||% "")
  cleaned <- token
  for (code_point in c(0x2212, 0x2013, 0x2014, 0x2018, 0x2019, 0x201C, 0x201D)) {
    cleaned <- str_replace_all(cleaned, fixed(intToUtf8(code_point)), "-")
  }
  upper <- toupper(cleaned)
  if (str_detect(upper, "PK|PICK")) return(0)

  sign <- case_when(
    str_detect(upper, fixed("+")) ~ 1,
    str_detect(upper, fixed("-")) ~ -1,
    TRUE ~ NA_real_
  )
  if (is.na(sign)) return(NA_real_)
  numeric_token <- str_extract(upper, "^[+-][0-9]+\\.[0-9]+$")
  if (!is.na(numeric_token)) return(as.numeric(numeric_token))

  digits <- str_extract(upper, "[0-9]+")
  whole <- suppressWarnings(as.numeric(digits))
  if (is.na(whole) && str_detect(upper, "A")) whole <- 4
  half_mark <- str_detect(upper, "[%HVY,]") | str_detect(upper, fixed(intToUtf8(0x00BD)))
  # Tesseract sometimes reads the sheet's half-point glyph as a trailing 4.
  if (!is.na(whole) && whole > 20 && whole < 100 && str_detect(upper, "^[+-][0-9]4$")) {
    whole <- floor(whole / 10)
    half_mark <- TRUE
  }
  if (is.na(whole) && gsub("[+-]", "", upper) %in% c("½", "H", "%")) whole <- 0
  if (is.na(whole)) return(NA_real_)
  sign * (whole + ifelse(half_mark, 0.5, 0))
}

validate_circa_lines <- function(rows) {
  required <- c("contest", "season", "week", "game_id", "away_team", "home_team", "circa_away_line", "circa_home_line")
  missing <- setdiff(required, names(rows))
  if (length(missing) > 0) stop("Circa lines are missing: ", paste(missing, collapse = ", "))
  if (nrow(rows) == 0) stop("No Circa matchups were found.")
  if (any(is.na(rows$season) | is.na(rows$week)) || n_distinct(rows$season) != 1L || n_distinct(rows$week) != 1L) {
    stop("The Circa sheet must contain exactly one season and one week.")
  }
  if (any(is.na(rows$circa_away_line)) || any(is.na(rows$circa_home_line))) stop("At least one Circa spread could not be read.")
  if (any(abs(rows$circa_away_line + rows$circa_home_line) > 0.001)) stop("At least one Circa matchup has non-opposite spreads.")
  teams <- c(rows$away_team, rows$home_team)
  if (any(is.na(teams) | teams == "") || anyDuplicated(teams)) stop("Each team must appear exactly once on the Circa weekly sheet.")
  expected_ids <- paste(rows$season, rows$week, rows$away_team, rows$home_team, sep = "_")
  if (any(is.na(rows$game_id)) || any(rows$game_id != expected_ids) || anyDuplicated(rows$game_id)) {
    stop("Circa game IDs must match the season, week, away team, and home team exactly.")
  }
  scheduled_ids <- current_lines$game_id[str_detect(current_lines$game_id, paste0("^", first(rows$season), "_", first(rows$week), "_"))]
  if (length(scheduled_ids) > 0 && !setequal(rows$game_id, scheduled_ids)) {
    stop("The Circa sheet does not match the complete scheduled slate or home/away orientation for the selected week.")
  }
  rows
}

read_circa_lines_csv <- function(path, default_season = 2026L, default_week = 1L) {
  raw <- read_csv(path, show_col_types = FALSE)
  find_col <- function(options) {
    found <- intersect(options, names(raw))
    if (length(found) == 0) NULL else found[[1L]]
  }
  away_team_col <- find_col(c("away_team", "away", "visitor_team", "visitor"))
  home_team_col <- find_col(c("home_team", "home"))
  away_line_col <- find_col(c("circa_away_line", "away_line", "away_spread", "visitor_line"))
  home_line_col <- find_col(c("circa_home_line", "home_line", "home_spread"))
  if (is.null(away_team_col) || is.null(home_team_col)) stop("CSV must include away_team and home_team columns.")
  if (is.null(away_line_col) && is.null(home_line_col)) stop("CSV must include a Circa spread column for at least one team.")

  season <- if ("season" %in% names(raw)) suppressWarnings(as.integer(raw$season)) else rep(as.integer(default_season), nrow(raw))
  week <- if ("week" %in% names(raw)) suppressWarnings(as.integer(raw$week)) else rep(as.integer(default_week), nrow(raw))
  away_line <- if (!is.null(away_line_col)) suppressWarnings(as.numeric(raw[[away_line_col]])) else -suppressWarnings(as.numeric(raw[[home_line_col]]))
  home_line <- if (!is.null(home_line_col)) suppressWarnings(as.numeric(raw[[home_line_col]])) else -away_line
  rows <- tibble(
    contest = if ("contest" %in% names(raw)) as.character(raw$contest) else "Circa Sports Million",
    season = season,
    week = week,
    away_team = circa_normalize_team(raw[[away_team_col]]),
    home_team = circa_normalize_team(raw[[home_team_col]]),
    circa_away_line = away_line,
    circa_home_line = home_line
  ) %>%
    mutate(
      game_id = if ("game_id" %in% names(raw)) as.character(raw$game_id) else paste(season, week, away_team, home_team, sep = "_")
    ) %>%
    select(contest, season, week, game_id, away_team, home_team, circa_away_line, circa_home_line)
  validate_circa_lines(rows)
}

parse_circa_pdf <- function(path, season = 2026L, week = 1L) {
  needed <- c("pdftools", "tesseract", "magick")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0) stop("PDF import requires: ", paste(missing, collapse = ", "), ". A CSV upload is also supported.")

  png_pattern <- paste0(tempfile(pattern = "circa-"), "-%d.%s")
  png_files <- pdftools::pdf_convert(path, format = "png", dpi = 300, pages = 1, filenames = png_pattern, verbose = FALSE)
  on.exit(unlink(png_files, force = TRUE), add = TRUE)
  image <- magick::image_read(png_files[[1L]])
  image_width <- magick::image_info(image)$width[[1L]]
  ocr <- tesseract::ocr_data(image, engine = tesseract::tesseract(options = list(tessedit_pageseg_mode = 11)))
  bbox <- str_split_fixed(as.character(ocr$bbox), ",", 4)
  words <- tibble(
    word = as.character(ocr$word),
    x1 = suppressWarnings(as.numeric(bbox[, 1])),
    y1 = suppressWarnings(as.numeric(bbox[, 2])),
    x2 = suppressWarnings(as.numeric(bbox[, 3])),
    y2 = suppressWarnings(as.numeric(bbox[, 4]))
  ) %>%
    mutate(x = (x1 + x2) / 2, y = (y1 + y2) / 2, x_ratio = x / image_width,
           key = gsub("[^A-Z0-9]", "", toupper(word)),
           ocr_team = map_chr(key, circa_match_ocr_team))

  header_words <- words %>% filter(y < magick::image_info(image)$height[[1L]] * 0.15)
  week_labels <- header_words %>% filter(key == "WEEK")
  printed_week <- map_int(seq_len(nrow(week_labels)), function(index) {
    candidates <- header_words %>%
      filter(x > week_labels$x[[index]], x < week_labels$x[[index]] + 180,
             abs(y - week_labels$y[[index]]) < 45, str_detect(word, "^[0-9]{1,2}$")) %>%
      arrange(x)
    if (nrow(candidates) == 0) NA_integer_ else as.integer(candidates$word[[1L]])
  })
  printed_week <- printed_week[!is.na(printed_week)]
  if (length(printed_week) > 0 && !as.integer(week) %in% printed_week) {
    stop("The PDF header's week does not match the selected Circa week.")
  }

  team_rows <- words %>%
    filter(!is.na(ocr_team)) %>%
    transmute(team = ocr_team, x2, y1, y2, y,
              side = ifelse(x_ratio < 0.5, "left", "right")) %>%
    distinct(team, .keep_all = TRUE)
  side_counts <- table(team_rows$side)
  if (nrow(team_rows) < 2 || nrow(team_rows) %% 2 != 0 || any(side_counts %% 2 != 0) || n_distinct(team_rows$team) != nrow(team_rows)) {
    stop("The PDF import did not find a valid set of paired NFL matchups. Upload the official one-page Circa sheet or use CSV.")
  }

  # Sheets can place their odds at different horizontal positions. Read the
  # numeric portion of each team's row instead of relying on fixed columns or
  # whole-page OCR, which loses half-point glyphs and confuses 7 with 1.
  odds_engine <- tesseract::tesseract(options = list(
    tessedit_pageseg_mode = 7,
    tessedit_char_whitelist = "0123456789+-½.%PKIC"
  ))
  odds_region <- words %>%
    filter(y >= min(team_rows$y) - 36, y <= max(team_rows$y) + 36,
           (x_ratio > 0.35 & x_ratio < 0.5) | x_ratio > 0.74) %>%
    mutate(side = ifelse(x_ratio < 0.5, "left", "right"))
  odds_words <- odds_region %>%
    mutate(parsed_line = map_dbl(word, circa_parse_ocr_spread),
           side = ifelse(x_ratio < 0.5, "left", "right")) %>%
    filter(is.finite(parsed_line))
  attach_line <- function(x2, y1, y2, side) {
    column <- odds_words[odds_words$side == side, , drop = FALSE]
    if (!nrow(column)) return(NA_real_)
    # Learn the odds column from all rows, including intact glyphs elsewhere
    # on the sheet. Crop out the next column's date/time on older templates.
    # A half-point can be a separate OCR word. Include that fragment when
    # measuring the column, even when it has no standalone numeric value.
    right_edge <- max(odds_region$x2[odds_region$side == side]) + 10
    left_edge <- max(x2 + 10, min(column$x1) - 10)
    crop <- magick::image_crop(image, magick::geometry_area(
      width = right_edge - left_edge, height = y2 - y1 + 20,
      x_off = left_edge, y_off = max(0, y1 - 10)
    ))
    token <- trimws(tesseract::ocr(crop, engine = odds_engine))
    cropped <- circa_parse_ocr_spread(token)
    row_words <- odds_region %>%
      filter(.data$side == .env$side, y >= .env$y1 - 10, y <= .env$y2 + 10,
             x1 >= left_edge - 10, x2 <= right_edge) %>% arrange(x1)
    full_row <- circa_parse_ocr_spread(paste(row_words$word, collapse = ""))
    if (is.na(cropped)) return(full_row)
    # Different OCR versions can lose a half glyph in the single-line pass.
    # Recover it only when the independent whole-page pass agrees on sign
    # and the whole number; it cannot replace a 7 with a misread 1.
    if (is.finite(full_row) && sign(cropped) == sign(full_row) &&
        floor(abs(cropped)) == floor(abs(full_row))) {
      return(sign(cropped) * max(abs(cropped), abs(full_row)))
    }
    cropped
  }

  ordered <- team_rows %>%
    arrange(side, y) %>%
    group_by(side) %>%
    mutate(row_in_column = row_number(), game_in_column = ceiling(row_in_column / 2), team_role = ifelse(row_in_column %% 2 == 1, "away", "home")) %>%
    ungroup() %>%
    rowwise() %>%
    mutate(parsed_line = attach_line(x2, y1, y2, side)) %>%
    ungroup()

  games <- ordered %>%
    group_by(side, game_in_column) %>%
    summarise(
      away_team = team[team_role == "away"][[1L]],
      home_team = team[team_role == "home"][[1L]],
      parsed_away = parsed_line[team_role == "away"][[1L]],
      parsed_home = parsed_line[team_role == "home"][[1L]],
      .groups = "drop"
    ) %>%
    # A missing half-point glyph can be recovered from the opposing team's
    # printed line. Reject larger differences instead of guessing the number.
    mutate(ocr_pair_conflict = !is.na(parsed_away) & !is.na(parsed_home) & abs(parsed_away + parsed_home) > 0.51)
  if (any(games$ocr_pair_conflict)) {
    conflicts <- games %>% filter(ocr_pair_conflict)
    stop("The PDF import read conflicting spreads for ",
         paste(paste(conflicts$away_team, "at", conflicts$home_team,
                     "(", conflicts$parsed_away, "/", conflicts$parsed_home, ")"), collapse = "; "),
         ". Check the official sheet or use a verified CSV.")
  }
  games <- games %>%
    rowwise() %>%
    mutate(
      magnitude = if (all(is.na(c(parsed_away, parsed_home)))) NA_real_ else max(abs(c(parsed_away, parsed_home)), na.rm = TRUE),
      away_sign = case_when(!is.na(parsed_away) ~ sign(parsed_away), !is.na(parsed_home) ~ -sign(parsed_home), TRUE ~ NA_real_),
      circa_away_line = away_sign * magnitude,
      circa_home_line = -circa_away_line
    ) %>%
    ungroup() %>%
    transmute(
      contest = "Circa Sports Million",
      season = as.integer(season),
      week = as.integer(week),
      game_id = paste(season, week, away_team, home_team, sep = "_"),
      away_team,
      home_team,
      circa_away_line,
      circa_home_line
    )
  validate_circa_lines(games)
}

load_circa_lines <- function(path, season = 2026L, week = 1L, filename = path) {
  extension <- tolower(tools::file_ext(filename))
  switch(
    extension,
    pdf = parse_circa_pdf(path, season, week),
    csv = read_circa_lines_csv(path, season, week),
    stop("Upload a PDF or CSV file.")
  )
}

download_circa_week_from_web <- function(season = 2026L, week = 1L) {
  season <- as.integer(season)
  week <- as.integer(week)
  if (!is.finite(season) || !is.finite(week)) stop("Enter a valid Circa season and week.")
  contest_number <- season - 2018L
  if (contest_number < 1L) stop("Automatic Circa refresh is available for Million I and later.")
  contest_roman <- as.character(as.roman(contest_number))
  filename <- paste0(
    "Circa-Sports-Million-", contest_roman,
    "-Contest-Point-Spreads-Week-", week, ".pdf"
  )
  estimated_month <- case_when(
    week <= 3 ~ "09",
    week <= 8 ~ "10",
    week <= 13 ~ "11",
    week <= 17 ~ "12",
    TRUE ~ "01"
  )
  months <- unique(c(estimated_month, "09", "10", "11", "12", "01"))
  candidates <- map_chr(months, function(month) {
    upload_year <- if (identical(month, "01")) season + 1L else season
    paste0(
      "https://www.circasports.com/wp-content/uploads/", upload_year, "/", month, "/", filename
    )
  })
  downloaded <- NULL
  source_url <- NULL
  blocked <- FALSE
  for (candidate in candidates) {
    destination <- tempfile(fileext = ".pdf")
    # Circa rejects the default R user agent with HTTP 403. Send normal browser
    # request headers and check HTTP status AND PDF bytes, not an HTML error.
    handle <- curl::new_handle(
      useragent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 Chrome/131.0.0.0 Safari/537.36",
      referer = "https://www.circasports.com/",
      connecttimeout = 10, timeout = 20
    )
    curl::handle_setheaders(handle, Accept = "application/pdf,*/*;q=0.8")
    status <- tryCatch(curl::curl_fetch_disk(candidate, destination, handle)$status_code,
                       error = function(e) NA_integer_)
    blocked <- blocked || isTRUE(status %in% c(401L, 403L))
    is_pdf <- isTRUE(status == 200L) && file.exists(destination) && file.info(destination)$size > 4 &&
      identical(rawToChar(readBin(destination, what = "raw", n = 4)), "%PDF")
    if (is_pdf) {
      downloaded <- destination
      source_url <- candidate
      break
    }
    unlink(destination, force = TRUE)
  }
  if (is.null(downloaded)) {
    if (blocked) stop("Circa Sports blocked the web request. Upload the official PDF/CSV or use verified bundled lines for this week.")
    stop("The official Circa weekly sheet was not found yet. It is normally posted Thursday; use the manual PDF/CSV fallback if you already have it.")
  }
  on.exit(unlink(downloaded, force = TRUE), add = TRUE)
  rows <- parse_circa_pdf(downloaded, season, week)
  rows$contest <- paste("Circa Sports Million", contest_roman)
  attr(rows, "source_url") <- source_url
  rows
}

read_circa_bundled_lines <- function(season, week) {
  path <- file.path(app_data_dir, paste0("circa_million_", as.integer(season), "_week_", as.integer(week), ".csv"))
  if (file.exists(path)) read_circa_lines_csv(path, season, week) else tibble()
}

parse_model_file <- function(path) {
  nm <- basename(path)
  m <- str_match(nm, "^(\\d{4})_(.+)_(home|away|home_score|away_score)\\.csv$")
  if (any(is.na(m))) return(NULL)
  tibble(
    path = path,
    file = nm,
    season = as.integer(m[, 2]),
    family = m[, 3],
    family_label = family_labels[m[, 3]] %||% m[, 3],
    split = m[, 4]
  )
}

file_inventory <- function() {
  files <- list.files(app_data_dir, pattern = "\\.csv$", full.names = TRUE)
  purrr::map_dfr(files, parse_model_file) %>%
    filter(family %in% names(family_labels)) %>%
    arrange(family, season, split)
}

inventory_rds <- file.path(app_data_dir, "model_inventory.rds")
compact_models_rds <- file.path(app_data_dir, "compact_models.rds")
nextgen_inventory_rds <- file.path(app_data_dir, "nextgen_model_inventory.rds")
nextgen_compact_models_rds <- file.path(app_data_dir, "nextgen_compact_models.rds")

compact_data_available <- file.exists(inventory_rds) && file.exists(compact_models_rds)
nextgen_data_available <- file.exists(nextgen_inventory_rds) && file.exists(nextgen_compact_models_rds)

inventory <- if (compact_data_available) {
  readRDS(inventory_rds) %>%
    mutate(path = file.path(getwd(), path))
} else {
  tibble(
    path = character(),
    file = character(),
    season = integer(),
    family = character(),
    family_label = character(),
    split = character()
  )
}

compact_models <- if (compact_data_available) readRDS(compact_models_rds) else list()
model_game_dates <- purrr::map_dfr(compact_models, function(model_rows) {
  if (!all(c("game_id", "game_date") %in% names(model_rows))) return(tibble())
  tibble(
    game_id = canonical_game_id(model_rows$game_id),
    game_date = suppressWarnings(as.Date(model_rows$game_date))
  ) %>%
    filter(!is.na(game_id), nzchar(game_id), !is.na(game_date)) %>%
    distinct(game_id, game_date)
}) %>%
  arrange(game_date) %>%
  distinct(game_id, .keep_all = TRUE)
model_week_dates <- model_game_dates %>%
  mutate(
    season = suppressWarnings(as.integer(stringr::str_match(game_id, "^(\\d{4})_(\\d{1,2})_")[, 2])),
    week = suppressWarnings(as.integer(stringr::str_match(game_id, "^(\\d{4})_(\\d{1,2})_")[, 3]))
  ) %>%
  filter(!is.na(season), !is.na(week)) %>%
  group_by(season, week) %>%
  summarise(last_game_date = max(game_date), .groups = "drop")
circa_active_season <- if (nrow(model_week_dates) > 0) max(model_week_dates$season) else 2026L
circa_upcoming_weeks <- model_week_dates %>%
  filter(season == circa_active_season, last_game_date >= as.Date(Sys.time(), tz = "America/New_York")) %>%
  pull(week)
circa_active_week <- if (length(circa_upcoming_weeks) > 0) min(circa_upcoming_weeks) else 1L
circa_default_lines <- read_circa_bundled_lines(circa_active_season, circa_active_week)

# A newly published card can advance before the previous Monday game finishes.
# Keep that publication default separate from the contest sheet's active week.
dashboard_defaults <- read.csv(file.path('data', 'dashboard_defaults.csv'))
stopifnot(all(c('season', 'week') %in% names(dashboard_defaults)),
          !anyDuplicated(dashboard_defaults$season),
          all(dashboard_defaults$week >= 1L & dashboard_defaults$week <= 18L))
dashboard_default_week <- function(season, weeks, upcoming) {
  published <- dashboard_defaults$week[dashboard_defaults$season == season]
  eligible <- upcoming[upcoming >= if (length(published)) published[[1L]] else 1L]
  if (length(eligible)) min(eligible)
  else if (length(published) && published[[1L]] %in% weeks) published[[1L]]
  else if (length(upcoming)) min(upcoming)
  else if (length(weeks)) min(weeks)
  else NA_integer_
}
early_week_game_ids <- model_game_dates %>%
  filter(as.POSIXlt(game_date)$wday %in% 2:5) %>%
  pull(game_id)

# PoolHost's signed-in pick sheet is not accessible to this hosted app. Bundle
# verified current-week lines and accept a pasted pick sheet for later weeks.
poolhost_schedule_parts <- stringr::str_match(
  model_game_dates$game_id, "^(\\d{4})_(\\d{1,2})_([^_]+)_([^_]+)$"
)
poolhost_schedule <- model_game_dates %>%
  mutate(
    season = as.integer(poolhost_schedule_parts[, 2]),
    week = as.integer(poolhost_schedule_parts[, 3]),
    away_team = poolhost_schedule_parts[, 4],
    home_team = poolhost_schedule_parts[, 5],
    weekday = as.POSIXlt(game_date)$wday
  ) %>%
  filter(!is.na(season), !is.na(week), weekday %in% c(0L, 1L))

poolhost_team_aliases <- c(
  "ARIZONA" = "ARI", "ATLANTA" = "ATL", "BALTIMORE" = "BAL",
  "BUFFALO" = "BUF", "CAROLINA" = "CAR", "CHICAGO" = "CHI",
  "CINCINNATI" = "CIN", "CLEVELAND" = "CLE", "DALLAS" = "DAL",
  "DENVER" = "DEN", "DETROIT" = "DET", "GREEN BAY" = "GB",
  "HOUSTON" = "HOU", "INDIANAPOLIS" = "IND", "JACKSONVILLE" = "JAX",
  "KANSAS CITY" = "KC", "LAS VEGAS" = "LV", "LOS ANGELES (A)" = "LAC",
  "LOS ANGELES (N)" = "LA", "MIAMI" = "MIA", "MINNESOTA" = "MIN",
  "NEW ENGLAND" = "NE", "NEW ORLEANS" = "NO", "NEW YORK (A)" = "NYJ",
  "NEW YORK (N)" = "NYG", "PHILADELPHIA" = "PHI",
  "PITTSBURGH" = "PIT", "SAN FRANCISCO" = "SF", "SEATTLE" = "SEA",
  "TAMPA BAY" = "TB", "TENNESSEE" = "TEN", "WASHINGTON" = "WAS"
)

poolhost_normalize_team <- function(x) {
  key <- toupper(stringr::str_squish(as.character(x)))
  mapped <- unname(poolhost_team_aliases[key])
  ifelse(!is.na(mapped), mapped, circa_normalize_team(key))
}

poolhost_validate_lines <- function(rows, season, week) {
  expected <- poolhost_schedule %>% filter(.data$season == !!as.integer(season),
                                            .data$week == !!as.integer(week))
  if (!nrow(expected)) stop("No Sunday/Monday games are in the selected model schedule.")
  if (!nrow(rows) || anyNA(rows[c("away_team", "home_team", "poolhost_home_line")]) ||
      any(!is.finite(rows$poolhost_home_line)) ||
      anyDuplicated(rows$game_id) ||
      anyDuplicated(c(rows$away_team, rows$home_team))) {
    stop("PoolHost lines contain missing, duplicate, or invalid matchups.")
  }
  if (!setequal(rows$game_id, expected$game_id)) {
    missing <- setdiff(expected$game_id, rows$game_id)
    extra <- setdiff(rows$game_id, expected$game_id)
    stop("PoolHost lines do not match all eligible games. Missing: ",
         if (length(missing)) paste(missing, collapse = ", ") else "none",
         "; unexpected: ", if (length(extra)) paste(extra, collapse = ", ") else "none", ".")
  }
  rows
}

poolhost_make_lines <- function(away, home, home_line, season, week) {
  rows <- tibble::tibble(
    season = as.integer(season), week = as.integer(week),
    away_team = poolhost_normalize_team(away),
    home_team = poolhost_normalize_team(home),
    poolhost_home_line = suppressWarnings(as.numeric(home_line))
  ) %>%
    mutate(game_id = paste(season, week, away_team, home_team, sep = "_"))
  poolhost_validate_lines(rows, season, week)
}

poolhost_read_bundled_lines <- function(season, week) {
  path <- file.path(app_data_dir, paste0("poolhost_", as.integer(season),
                                        "_week_", as.integer(week), ".csv"))
  if (!file.exists(path)) return(tibble::tibble())
  raw <- readr::read_csv(path, show_col_types = FALSE)
  if (any(raw$season != as.integer(season) | raw$week != as.integer(week))) {
    stop("Bundled PoolHost season or week does not match its file name.")
  }
  poolhost_make_lines(raw$away_team, raw$home_team, raw$poolhost_home_line,
                      season, week)
}

poolhost_parse_pasted_lines <- function(text, season, week) {
  text <- gsub("\\r", "", as.character(text), fixed = TRUE)
  printed_week <- stringr::str_match(text, "(?i)Week\\s+([0-9]{1,2})\\s+Picks")
  if (!is.na(printed_week[1, 2]) && as.integer(printed_week[1, 2]) != as.integer(week)) {
    stop("The pasted PoolHost sheet is for a different week.")
  }
  tokens <- stringr::str_squish(strsplit(text, "\\n", perl = TRUE)[[1L]])
  tokens <- tokens[nzchar(tokens)]
  if (!length(tokens)) stop("Paste the PoolHost pick-sheet text first.")
  # Also accept one compact matchup per line: LAC at BUF | -7.
  compact <- stringr::str_match(
    tokens, "(?i)^([A-Z]{2,3})\\s+(?:at|@)\\s+([A-Z]{2,3})\\s*[|,:]\\s*([+-]?[0-9]+(?:\\.[0-9]+)?|PK)$"
  )
  if (all(!is.na(compact[, 1]))) {
    line <- ifelse(toupper(compact[, 4]) == "PK", "0", compact[, 4])
    return(poolhost_make_lines(compact[, 2], compact[, 3], line, season, week))
  }
  if (length(tokens) < 3L) stop("No complete away/home/spread rows were found in the pasted text.")
  inline_rows <- purrr::map_dfr(tokens, function(token) {
    spread <- stringr::str_match(token, "(?i)([+-]?[0-9]+(?:\\.[0-9]+)?|PK)\\s*$")[, 2]
    if (is.na(spread)) return(tibble())
    positions <- vapply(names(poolhost_team_aliases), function(alias) {
      regexpr(alias, toupper(token), fixed = TRUE)[[1L]]
    }, integer(1))
    found <- which(positions > 0L)
    if (length(found) != 2L) return(tibble())
    found <- found[order(positions[found])]
    tibble(away = unname(poolhost_team_aliases[found[[1L]]]),
           home = unname(poolhost_team_aliases[found[[2L]]]),
           line = ifelse(toupper(spread) == "PK", "0", spread))
  })
  teams <- poolhost_normalize_team(tokens)
  valid_teams <- unique(c(poolhost_schedule$away_team, poolhost_schedule$home_team))
  is_team <- teams %in% valid_teams
  line_token <- toupper(gsub("−", "-", tokens, fixed = TRUE))
  is_line <- grepl("^[+-]?[0-9]+(?:\\.[0-9]+)?$|^PK$", line_token, perl = TRUE)
  starts <- which(head(is_team, -2L) & is_team[2:(length(tokens) - 1L)] &
                    is_line[3:length(tokens)])
  line <- line_token[starts + 2L]
  line[line == "PK"] <- "0"
  parsed_rows <- dplyr::bind_rows(
    inline_rows,
    tibble(away = teams[starts], home = teams[starts + 1L], line = line)
  ) %>% distinct(away, home, .keep_all = TRUE)
  if (!nrow(parsed_rows)) stop("No complete away/home/spread rows were found in the pasted text.")
  rows <- poolhost_make_lines(parsed_rows$away, parsed_rows$home, parsed_rows$line,
                              season, week)
  reported_count <- stringr::str_match(text, "(?i)Pick\\s+([0-9]{1,2})\\s+games?\\s+this\\s+week")
  if (!is.na(reported_count[1, 2]) && nrow(rows) != as.integer(reported_count[1, 2])) {
    stop("The number of parsed matchups differs from the PoolHost page count.")
  }
  rows
}

poolhost_default_lines <- poolhost_read_bundled_lines(circa_active_season, circa_active_week)

# A user-supplied market snapshot is deliberately separate from the model's
# bundled lines. Never label a bundled Tuesday/Wednesday line as current odds.
market_make_lines <- function(away, home, home_line, season, week, total_line = NA_real_) {
  season <- as.integer(season)
  week <- as.integer(week)
  rows <- tibble::tibble(
    season = season, week = week,
    away_team = poolhost_normalize_team(away),
    home_team = poolhost_normalize_team(home),
    market_home_line = suppressWarnings(as.numeric(ifelse(toupper(trimws(as.character(home_line))) == "PK", "0", home_line))),
    market_total_line = suppressWarnings(as.numeric(total_line))
  ) %>%
    mutate(game_id = paste(season, week, away_team, home_team, sep = "_"))
  expected <- model_game_dates$game_id[
    grepl(paste0("^", season, "_", week, "_"), model_game_dates$game_id)
  ]
  if (!nrow(rows) || !length(expected) || anyNA(rows[c("away_team", "home_team", "market_home_line")]) ||
      any(!is.finite(rows$market_home_line)) ||
      any(abs(rows$market_home_line * 2 - round(rows$market_home_line * 2)) > 0.001) ||
      any(!is.na(rows$market_total_line) & (!is.finite(rows$market_total_line) |
          rows$market_total_line <= 0 | rows$market_total_line > 100)) ||
      anyDuplicated(rows$game_id) || any(!rows$game_id %in% expected)) {
    stop("Market lines must have unique scheduled matchups and valid home-team half-point spreads for the selected week.")
  }
  rows
}

market_parse_pasted_lines <- function(text, season, week) {
  text <- gsub("\r", "", as.character(text), fixed = TRUE)
  # Use code points rather than non-ASCII source literals so sportsbook minus
  # signs normalize consistently on Windows and the hosted Linux app.
  for (code_point in c(0x2212, 0x2012, 0x2013, 0x2014, 0xFF0D)) {
    text <- gsub(intToUtf8(code_point), "-", text, fixed = TRUE)
  }
  printed_week <- stringr::str_match(text, "(?i)Week\\s+([0-9]{1,2})")
  if (!is.na(printed_week[1, 2]) && as.integer(printed_week[1, 2]) != as.integer(week)) {
    stop("The pasted market lines are labeled for a different week.")
  }
  lines <- stringr::str_squish(strsplit(text, "\n", perl = TRUE)[[1L]])
  lines <- lines[nzchar(lines)]
  lines <- lines[!grepl("(?i)^away(?:_team)?\\s*,\\s*home(?:_team)?\\s*,", lines)]
  if (!length(lines)) stop("Paste market lines first.")
  parsed <- stringr::str_match(
    lines,
    "(?i)^([A-Z]{2,3})\\s+(?:at|@)\\s+([A-Z]{2,3})\\s*(?:\\||,|:)\\s*([+-]?[0-9]+(?:\\.[0-9]+)?|PK)(?:\\s*\\|\\s*([0-9]+(?:\\.[0-9]+)?))?$"
  )
  csv <- stringr::str_match(
    lines,
    "(?i)^([A-Z]{2,3})\\s*,\\s*([A-Z]{2,3})\\s*,\\s*([+-]?[0-9]+(?:\\.[0-9]+)?|PK)(?:\\s*,\\s*([0-9]+(?:\\.[0-9]+)?))?$"
  )
  use_csv <- is.na(parsed[, 1]) & !is.na(csv[, 1])
  parsed[use_csv, ] <- csv[use_csv, ]
  if (!anyNA(parsed[, 1])) {
    return(market_make_lines(parsed[, 2], parsed[, 3], parsed[, 4], season, week, parsed[, 5]))
  }

  # Also accept the multiline sportsbook copy format: two team lines separated
  # by "at", followed by away/home spreads and their prices/totals. Require
  # the opposite spread later in the same game block to avoid guessing a line.
  team_token <- stringr::str_match(lines, "^([A-Z]{2,3})\\s+[A-Za-z0-9]")[, 2]
  # Sportsbook copy uses city abbreviations here, not our game identifiers.
  # NY and LA must be resolved by the team name before schedule validation.
  team_token[team_token == "NY" & grepl("(?i)^NY\\s+Jets\\b", lines)] <- "NYJ"
  team_token[team_token == "NY" & grepl("(?i)^NY\\s+Giants\\b", lines)] <- "NYG"
  team_token[team_token == "LA" & grepl("(?i)^LA\\s+Chargers\\b", lines)] <- "LAC"
  valid_teams <- unique(c(poolhost_schedule$away_team, poolhost_schedule$home_team))
  team_token[!team_token %in% valid_teams] <- NA_character_
  at_rows <- which(tolower(lines) == "at")
  sportsbook <- purrr::map_dfr(seq_along(at_rows), function(i) {
    at_row <- at_rows[[i]]
    away_rows <- which(!is.na(team_token) & seq_along(lines) < at_row)
    home_rows <- which(!is.na(team_token) & seq_along(lines) > at_row)
    if (!length(away_rows) || !length(home_rows)) return(tibble())
    away <- team_token[max(away_rows)]
    home_row <- min(home_rows)
    home <- team_token[home_row]
    next_at <- if (i < length(at_rows)) at_rows[[i + 1L]] else length(lines) + 1L
    if (home_row + 1L >= next_at) return(tibble())
    block <- lines[(home_row + 1L):(next_at - 1L)]
    numbers <- block[grepl("^[+-]?[0-9]+(?:\\.[0-9]+)?$|^PK$", block, perl = TRUE)]
    values <- suppressWarnings(as.numeric(ifelse(toupper(numbers) == "PK", "0", numbers)))
    spread_candidates <- values[is.finite(values) & abs(values) <= 30]
    if (!length(spread_candidates)) return(tibble())
    away_spread <- spread_candidates[[1L]]
    if (length(spread_candidates) < 2L ||
        !any(abs(spread_candidates[-1L] + away_spread) < 0.001)) return(tibble())
    total_tokens <- stringr::str_match(block, "(?i)^(?:O|U)(?:VER|NDER)?\\s*([0-9]+(?:\\.[0-9]+)?)?$")
    total_rows <- which(!is.na(total_tokens[, 1]))
    totals <- vapply(total_rows, function(index) {
      value <- total_tokens[index, 2]
      if (is.na(value) && index < length(block)) value <- block[index + 1L]
      suppressWarnings(as.numeric(value))
    }, numeric(1))
    totals <- unique(totals[is.finite(totals)])
    if (length(totals) > 1L) stop("The copied over/under totals disagree for ", away, " at ", home, ".")
    tibble(away = away, home = home, home_line = -away_spread,
           total_line = if (length(totals)) totals[[1L]] else NA_real_)
  })
  if (nrow(sportsbook) != length(at_rows) || !nrow(sportsbook)) {
    stop("Could not safely identify every matchup and both spreads. Paste AWAY at HOME | HOME_SPREAD (for example, PIT at CLE | +2.5), or AWAY,HOME,HOME_SPREAD.")
  }
  market_make_lines(sportsbook$away, sportsbook$home, sportsbook$home_line, season, week, sportsbook$total_line)
}

draftkings_lines_from_poolhost <- function(rows) {
  if (!nrow(rows)) return(tibble::tibble())
  rows %>%
    dplyr::transmute(
      game_id, season, week, away_team, home_team,
      draftkings_home_line = as.numeric(poolhost_home_line)
    )
}

draftkings_validate_lines <- function(rows) {
  if (!nrow(rows)) stop("Load the selected week's PoolHost lines first.")
  if (any(!is.finite(rows$draftkings_home_line)) ||
      any(abs(rows$draftkings_home_line * 2 - round(rows$draftkings_home_line * 2)) > 0.001)) {
    stop("Every DraftKings home spread must be a finite half-point line.")
  }
  poolhost_validate_lines(
    rows %>% dplyr::transmute(game_id, season, week, away_team, home_team,
                             poolhost_home_line = draftkings_home_line),
    unique(rows$season), unique(rows$week)
  )
  rows
}

nextgen_inventory <- if (nextgen_data_available) {
  readRDS(nextgen_inventory_rds) %>%
    mutate(path = file.path(getwd(), path))
} else {
  tibble(
    path = character(),
    file = character(),
    season = integer(),
    framework = character(),
    sample = character(),
    family = character(),
    family_label = character()
  )
}
nextgen_original_models <- if (nextgen_data_available) readRDS(nextgen_compact_models_rds) else list()
nextgen_clean_path <- file.path(app_data_dir, "nextgen_clean_refit_models.rds")
nextgen_clean_mode <- nextgen_data_available && file.exists(nextgen_clean_path)
nextgen_compact_models <- if (nextgen_clean_mode) readRDS(nextgen_clean_path) else nextgen_original_models
if (nextgen_clean_mode) stopifnot(identical(names(nextgen_compact_models), names(nextgen_original_models)))

# Some Billy exports carry frozen forecasts without their final scores. Resolve
# completed-game facts from scored pipeline exports, independently of forecasts
# and the weekly market controls, so every model uses the same game outcome.
build_pipeline_game_results <- function(models) {
  facts <- purrr::map_dfr(models, function(df) {
    needed <- c("game_id", "home_score", "away_score", "spread_line", "total_line")
    if (!all(needed %in% names(df))) return(tibble())
    df %>% transmute(
      game_id = canonical_game_id(game_id),
      home_score = suppressWarnings(as.numeric(home_score)),
      away_score = suppressWarnings(as.numeric(away_score)),
      spread_line = suppressWarnings(as.numeric(spread_line)),
      total_line = suppressWarnings(as.numeric(total_line))
    ) %>% filter(!is.na(game_id), is.finite(home_score), is.finite(away_score))
  })
  if (nrow(facts) == 0L) return(tibble(
    game_id = character(), home_score = double(), away_score = double(),
    spread_line = double(), total_line = double()
  ))
  conflicts <- facts %>% group_by(game_id) %>% summarise(
    across(c(home_score, away_score, spread_line, total_line),
           ~ n_distinct(.x[is.finite(.x)])), .groups = "drop"
  ) %>% filter(if_any(-game_id, ~ .x > 1L))
  if (nrow(conflicts) > 0L) {
    stop("Pipeline completed-game facts disagree for: ",
         paste(head(conflicts$game_id, 5L), collapse = ", "))
  }
  facts %>% group_by(game_id) %>% summarise(
    across(c(home_score, away_score, spread_line, total_line), function(x) {
      values <- x[is.finite(x)]
      if (length(values)) values[[1L]] else NA_real_
    }), .groups = "drop"
  )
}
pipeline_game_results <- build_pipeline_game_results(c(compact_models, nextgen_original_models))
# Add verified final scores as facts, without refitting any saved forecast.
verified_results_path <- file.path(app_data_dir,"current_results_2026.csv")
if(file.exists(verified_results_path)) {
  verified<-read_csv(verified_results_path,show_col_types=FALSE) %>% filter(tolower(status)=="final")
  verified$game_id<-canonical_game_id(paste(verified$season,verified$week,verified$away_team,verified$home_team,sep="_"))
  i<-match(verified$game_id,pipeline_game_results$game_id);old<-which(!is.na(i))
  stopifnot(all(verified$actual_home_pts[old]==pipeline_game_results$home_score[i[old]]),all(verified$actual_away_pts[old]==pipeline_game_results$away_score[i[old]]))
  fresh<-which(is.na(i));li<-match(verified$game_id[fresh],current_lines$game_id)
  if(length(fresh)) {
    stopifnot(!anyNA(li))
    pipeline_game_results<-bind_rows(pipeline_game_results,tibble(game_id=verified$game_id[fresh],home_score=verified$actual_home_pts[fresh],away_score=verified$actual_away_pts[fresh],spread_line=current_lines$current_spread_line[li],total_line=current_lines$current_total_line[li]))
  }
}


# Choose the latest labeled board for the first week with unplayed games.
latest_live_line_source <- function(schedule_ids, final_ids, boards) {
  season_ids <- schedule_ids[startsWith(schedule_ids, "2026_")]
  weeks <- as.integer(sub("^2026_([0-9]+)_.*$", "\\1", season_ids))
  pending <- !season_ids %in% final_ids
  if (!any(pending) || !all(c("game_id", "market_phase", "received_date") %in% names(boards)))
    return("early")
  active_ids <- season_ids[pending & weeks == min(weeks[pending])]
  phase <- tolower(trimws(boards$market_phase))
  valid <- canonical_game_id(boards$game_id) %in% active_ids &
    is.finite(boards$spread_line) & is.finite(boards$total_line)
  date <- substr(as.character(boards$received_date), 1L, 10L)
  date[is.na(date) | !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date)] <- ""
  last_early <- max(c("", date[valid & phase %in% c("early", "early week")]))
  last_midweek <- max(c("", date[valid & phase %in% c("midweek", "midweek / current odds", "current")]))
  if (nzchar(last_midweek) && last_midweek >= last_early) "midweek" else "early"
}
default_live_line_source <- latest_live_line_source(
  current_lines$game_id, pipeline_game_results$game_id, midweek_lines
)

apply_pipeline_game_results <- function(df) {
  if (!"game_id" %in% names(df)) return(df)
  df$game_id <- canonical_game_id(df$game_id)
  idx <- match(df$game_id, pipeline_game_results$game_id)
  for (col in c("home_score", "away_score", "spread_line", "total_line")) {
    if (!col %in% names(df)) df[[col]] <- NA_real_
    value <- pipeline_game_results[[col]][idx]
    use <- !is.na(idx) & is.finite(value)
    df[[col]][use] <- value[use]
  }
  implied_rows <- !is.na(idx) & is.finite(df$total_line) & is.finite(df$spread_line)
  if ("home_implied" %in% names(df)) {
    df$home_implied[implied_rows] <- (df$total_line[implied_rows] + df$spread_line[implied_rows]) / 2
  }
  if ("away_implied" %in% names(df)) {
    df$away_implied[implied_rows] <- (df$total_line[implied_rows] - df$spread_line[implied_rows]) / 2
  }
  df
}

nextgen_backtest_seasons <- sort(unique(nextgen_inventory$season[nextgen_inventory$sample == "test"]))
nextgen_future_seasons <- sort(unique(nextgen_inventory$season[nextgen_inventory$sample == "val"]))
nextgen_backtest_season_choices <- c(
  `All backtest seasons` = "all",
  stats::setNames(as.character(nextgen_backtest_seasons), as.character(nextgen_backtest_seasons))
)
nextgen_future_season_choices <- if (length(nextgen_future_seasons) == 0) {
  c(`No future seasons available` = "none")
} else {
  c(`All future seasons` = "all", stats::setNames(as.character(nextgen_future_seasons), as.character(nextgen_future_seasons)))
}
file_cache <- new.env(parent = emptyenv())
header_cache <- new.env(parent = emptyenv())

file_header <- function(path) {
  nm <- basename(path)
  if (nm %in% names(compact_models)) return(names(compact_models[[nm]]))
  stop("Compact prepared data is missing for ", nm, ". Run prepare_data.R locally and deploy data/compact_models.rds plus data/model_inventory.rds.")
}

prediction_cols_from_names <- function(cols) {
  cols[str_detect(cols, regex("^(ScoreDiff|ScoreTotal|TotalScore|Implied|Score_(xgb|forward|stepwise|avg|final)|OppScore|Billy$)", TRUE)) &
         !str_detect(cols, regex("^Cover_|_target|_cover$|_pm1$", TRUE))]
}

key_cols_from_names <- function(cols) {
  intersect(
    c("game_id", "season", "week", "game_date", "posteam", "defteam", "home_team", "away_team",
      "home_score", "away_score", "spread_line", "total_line"),
    cols
  )
}

cols_needed_for_file <- function(path) {
  cols <- file_header(path)
  cover_cols <- grep("^Cover_", cols, value = TRUE)
  cover_projection_cols <- unique(unlist(purrr::map(cover_cols, projection_candidates_for_cover), use.names = FALSE))
  unique(c(
    key_cols_from_names(cols),
    cover_cols,
    prediction_cols_from_names(cols),
    cover_projection_cols
  )) %>%
    intersect(cols)
}

read_model_file <- function(path) {
  nm <- basename(path)
  if (nm %in% names(compact_models)) {
    return(apply_current_lines(
      apply_pipeline_game_results(compact_models[[nm]]), preserve_completed = TRUE
    ))
  }
  stop("Compact prepared data is missing for ", nm, ". Run prepare_data.R locally and deploy data/compact_models.rds plus data/model_inventory.rds.")
}

file_has_graded_results <- function(path) {
  df <- read_model_file(path)
  if (!all(c("home_score", "away_score") %in% names(df))) return(FALSE)
  any(is.finite(suppressWarnings(as.numeric(df$home_score))) &
        is.finite(suppressWarnings(as.numeric(df$away_score))))
}

graded_seasons <- function() {
  if (nrow(inventory) == 0) return(integer())
  inventory %>%
    mutate(has_results = vapply(path, file_has_graded_results, logical(1))) %>%
    filter(has_results) %>%
    pull(season) %>%
    unique() %>%
    sort()
}

backtest_seasons <- graded_seasons()
if (length(backtest_seasons) == 0) {
  backtest_seasons <- sort(unique(inventory$season))
}
backtest_season_choices <- c("All graded seasons" = "all", stats::setNames(as.character(backtest_seasons), as.character(backtest_seasons)))
future_seasons <- setdiff(sort(unique(inventory$season)), backtest_seasons)
future_season_choices <- if (length(future_seasons) == 0) {
  c("No future seasons available" = "none")
} else {
  c("All future seasons" = "all", stats::setNames(as.character(future_seasons), as.character(future_seasons)))
}

cover_market <- function(col) {
  case_when(
    str_detect(col, "Team_ImpliedTotal") ~ "team_implied",
    str_detect(col, "Opp_ImpliedTotal") ~ "opp_implied",
    str_detect(col, "Total|ScoreTotal") ~ "total",
    str_detect(col, "ScoreDiff|ImpliedScoreDiff") ~ "spread",
    str_detect(col, "^Cover_Score") ~ "score",
    TRUE ~ "all"
  )
}

projection_candidates_for_cover <- function(cover_col) {
  base <- str_remove(cover_col, "^Cover_")
  c(
    base,
    str_replace(base, "^Total_", "ImpliedTotal_"),
    str_replace(base, "^Team_ImpliedTotal_", "ImpliedTeamScored_"),
    str_replace(base, "^Opp_ImpliedTotal_", "ImpliedOppScored_"),
    str_replace(base, "^Score$", "Score_final"),
    str_replace(base, "^ScoreDiff$", "ScoreDiff_final")
  ) %>% unique()
}

detect_cover_summary <- function(df, split) {
  cover_cols <- grep("^Cover_", names(df), value = TRUE, ignore.case = TRUE)
  if (length(cover_cols) == 0) return(tibble())

  purrr::map_dfr(cover_cols, function(col) {
    proj <- projection_candidates_for_cover(col)
    proj <- proj[proj %in% names(df)][1] %||% NA_character_
    market <- cover_market(col)
    is_home <- !str_detect(split, "^away")
    numeric_col <- function(name) {
      if (name %in% names(df)) suppressWarnings(as.numeric(df[[name]])) else rep(NA_real_, nrow(df))
    }
    raw <- if (!is.na(proj)) numeric_col(proj) else rep(NA_real_, nrow(df))
    home_score <- numeric_col("home_score")
    away_score <- numeric_col("away_score")
    spread <- numeric_col("spread_line")
    total <- numeric_col("total_line")
    line <- switch(market,
      spread = spread,
      total = total,
      team_implied = (total + if (is_home) spread else -spread) / 2,
      opp_implied = (total + if (is_home) -spread else spread) / 2,
      score = (total + if (is_home) spread else -spread) / 2,
      rep(NA_real_, nrow(df))
    )
    predicted <- if (market == "spread" && !is_home) -raw else raw
    actual <- switch(market,
      spread = home_score - away_score,
      total = home_score + away_score,
      team_implied = if (is_home) home_score else away_score,
      opp_implied = if (is_home) away_score else home_score,
      score = if (is_home) home_score else away_score,
      rep(NA_real_, nrow(df))
    )
    valid <- is.finite(predicted) & is.finite(line) & is.finite(actual) &
      predicted != line & actual != line
    wins <- sum(valid & sign(predicted - line) == sign(actual - line))
    losses <- sum(valid) - wins
    picks <- wins + losses
    tibble(
      market = market,
      market_label = market_labels[market] %||% market,
      result_col = col,
      projection_col = proj,
      picks = picks,
      wins = wins,
      losses = losses,
      win_pct = ifelse(picks > 0, wins / picks, NA_real_)
    )
  }) %>%
    arrange(market_label, desc(win_pct), desc(picks), result_col)
}

file_debug_summary <- function(files) {
  if (nrow(files) == 0) return(tibble(File = character(), Rows = integer(), Columns = integer(), CoverColumns = integer()))
  purrr::pmap_dfr(files, function(path, file, season, family, family_label, split) {
    df <- read_model_file(path)
    tibble(
      File = file,
      Rows = nrow(df),
      Columns = ncol(df),
      CoverColumns = length(grep("^Cover_", names(df), value = TRUE, ignore.case = TRUE)),
      FirstCoverColumns = paste(head(grep("^Cover_", names(df), value = TRUE, ignore.case = TRUE), 5), collapse = ", ")
    )
  })
}

prediction_cols <- function(df) {
  prediction_cols_from_names(names(df))
}

key_cols <- function(df) {
  key_cols_from_names(names(df))
}

norm_key <- function(x) {
  str_replace_all(str_to_lower(as.character(x)), "[^a-z0-9]", "")
}

family_tab_ui <- function(id, label) {
  tabPanel(
    label,
    sidebarLayout(
      sidebarPanel(
        width = 3,
        selectInput(paste0(id, "_season"), "Backtest season", choices = backtest_season_choices, selected = "all"),
        selectInput(paste0(id, "_future_season"), "Future projection season", choices = future_season_choices, selected = if (length(future_seasons) == 0) "none" else "all"),
        selectInput(paste0(id, "_market"), "Market", choices = market_choices, selected = "all"),
        actionButton(paste0(id, "_build"), "Build family summary", class = "btn-primary"),
        tags$hr(),
        downloadButton(paste0(id, "_download_summary"), "Download summary CSV")
      ),
        mainPanel(
          tags$p(tags$small("Click Build family summary to summarize graded files in this family for the selected season. Future seasons with blank cover results are excluded from this backtest selector.")),
          h4("Future projection preview"),
          DTOutput(paste0(id, "_future_preview")),
          tags$hr(),
          h4("Build status"),
          verbatimTextOutput(paste0(id, "_status"), placeholder = TRUE),
          tags$hr(),
          h4("Backtest summary by file and result column"),
          verbatimTextOutput(paste0(id, "_summary"), placeholder = TRUE)
        )
      )
    )
}

nextgen_family_tab_ui <- function(id, label) {
  tabPanel(
    label,
    sidebarLayout(
      sidebarPanel(
        width = 3,
        checkboxGroupInput(
          paste0(id, "_frameworks"),
          "Frameworks",
          choices = c("Early framework" = "early", "Late framework" = "late"),
          selected = c("early", "late")
        ),
        selectInput(paste0(id, "_season"), "Backtest season", choices = nextgen_backtest_season_choices, selected = "all"),
        selectInput(
          paste0(id, "_future_season"),
          "Future projection season",
          choices = nextgen_future_season_choices,
          selected = if (length(nextgen_future_seasons) == 0) "none" else "all"
        ),
        selectInput(paste0(id, "_market"), "Market", choices = market_choices, selected = "all"),
        actionButton(paste0(id, "_build"), "Build family summary", class = "btn-primary"),
        tags$hr(),
        downloadButton(paste0(id, "_download_summary"), "Download summary CSV")
      ),
      mainPanel(
        tags$p(tags$small("Click Build family summary to summarize graded next-gen files in this family for the selected framework and season.")),
        h4("Future projection preview"),
        DTOutput(paste0(id, "_future_preview")),
        tags$hr(),
        h4("Build status"),
        verbatimTextOutput(paste0(id, "_status"), placeholder = TRUE),
        tags$hr(),
        h4("Backtest summary by file and result column"),
        verbatimTextOutput(paste0(id, "_summary"), placeholder = TRUE)
      )
    )
  )
}

market_comparison_ui <- function(id) {
  tagList(
    p("Compare the listed line with your Current Market snapshot. Spread differences use the picked team's line; a positive difference gives you a better contest spread."),
    textOutput(paste0(id, "_market_status")),
    actionButton(paste0(id, "_open_market"), "Load / update current market", class = "btn-default"),
    tags$hr()
  )
}

ui <- fluidPage(
  tags$head(
    tags$title("NFL Ensemble Model 1.0"),
    tags$link(rel = "icon", type = "image/png", href = "ensemble-icon.png"),
    tags$link(rel = "apple-touch-icon", href = "ensemble-icon.png"),
    tags$style(HTML("
      .top-scroll {
        overflow-x: auto;
        overflow-y: hidden;
        height: 18px;
        margin-bottom: 4px;
      }

      .top-scroll-inner {
        height: 1px;
      }

      .app-header {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 16px;
        margin: 8px 0 10px;
      }

      .app-header h2 {
        margin: 0;
        font-size: 26px;
        line-height: 1.2;
        font-weight: 700;
      }

      .prepared-badge {
        margin: 0;
        padding: 6px 10px;
        font-size: 13px;
        line-height: 1.2;
        white-space: nowrap;
      }

      .section-title-row {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 12px;
        margin-bottom: 8px;
      }

      .section-title-row h4 {
        margin: 0;
      }

      body.splash-active {
        overflow: hidden;
      }

      #splash_screen {
        position: fixed;
        inset: 0;
        z-index: 9999;
        display: flex;
        align-items: center;
        justify-content: center;
        padding: 32px;
        color: #f7fbff;
        background:
          linear-gradient(180deg, rgba(0,0,0,0), rgba(0,0,0,0.12)),
          url('stadium-splash.png') center center / cover no-repeat;
      }

      #splash_screen::before {
        content: '';
        position: absolute;
        inset: 0;
        z-index: 0;
        background:
          radial-gradient(ellipse at 50% 48%, rgba(0,0,0,0) 0%, rgba(0,0,0,0.04) 52%, rgba(0,0,0,0.22) 100%),
          linear-gradient(180deg, rgba(0,0,0,0.02), rgba(0,0,0,0) 42%, rgba(0,0,0,0.08));
        opacity: 0.45;
        pointer-events: none;
      }

      #splash_screen::after {
        display: none;
      }

      .splash-card {
        position: relative;
        z-index: 2;
        width: min(760px, 94vw);
        padding: 44px 40px 38px;
        text-align: center;
        border: 0;
        border-radius: 0;
        background: transparent;
        box-shadow: none;
        backdrop-filter: none;
        overflow: hidden;
        isolation: isolate;
      }

      .splash-card::before {
        display: none;
      }

      .splash-nfl-logo {
        width: 192px;
        max-width: 42vw;
        height: auto;
        margin: 0 auto 18px;
        display: block;
        filter: drop-shadow(0 16px 28px rgba(0,0,0,0.5));
      }

      .splash-title {
        margin: 0;
        font-size: clamp(34px, 5.6vw, 58px);
        line-height: 0.95;
        font-weight: 800;
        letter-spacing: 0;
        text-shadow: 0 5px 18px rgba(0,0,0,0.86), 0 1px 2px rgba(0,0,0,0.9);
      }

      .splash-subtitle {
        margin: 16px auto 30px;
        max-width: 620px;
        font-size: 19px;
        line-height: 1.45;
        color: rgba(247,251,255,0.94);
        text-shadow: 0 3px 12px rgba(0,0,0,0.88), 0 1px 2px rgba(0,0,0,0.92);
      }

      #splash_enter {
        min-width: 190px;
        padding: 13px 22px;
        border: 0;
        border-radius: 7px;
        background: #f4f8ff;
        color: #10234e;
        font-weight: 800;
        font-size: 17px;
        box-shadow: 0 10px 24px rgba(0,0,0,0.26);
      }

      #splash_enter:hover,
      #splash_enter:focus {
        background: #ffffff;
        color: #081733;
      }

      #splash_screen.splash-hidden {
        opacity: 0;
        visibility: hidden;
        transition: opacity 220ms ease, visibility 220ms ease;
      }
    ")),
    tags$script(HTML("
      document.addEventListener('DOMContentLoaded', function() {
        document.body.classList.add('splash-active');
        var splash = document.getElementById('splash_screen');
        var enter = document.getElementById('splash_enter');
        if (enter && splash) {
          enter.addEventListener('click', function() {
            splash.classList.add('splash-hidden');
            document.body.classList.remove('splash-active');
          });
        }
      });

      function attachTopScrollbar(tableId) {
        var table = document.getElementById(tableId);
        if (!table) return;
        var wrapper = table.closest('.dataTables_wrapper');
        if (!wrapper || wrapper.querySelector('.top-scroll')) return;
        var body = wrapper.querySelector('.dataTables_scrollBody');
        if (!body) return;

        var top = document.createElement('div');
        top.className = 'top-scroll';
        var inner = document.createElement('div');
        inner.className = 'top-scroll-inner';
        top.appendChild(inner);

        var scroll = wrapper.querySelector('.dataTables_scroll');
        wrapper.insertBefore(top, scroll);

        var syncWidth = function() {
          inner.style.width = body.scrollWidth + 'px';
        };
        syncWidth();
        setTimeout(syncWidth, 250);
        window.addEventListener('resize', syncWidth);

        top.addEventListener('scroll', function() {
          body.scrollLeft = top.scrollLeft;
        });
        body.addEventListener('scroll', function() {
          top.scrollLeft = body.scrollLeft;
        });
      }

      $(document).on('draw.dt init.dt', function(e, settings) {
        if (settings && settings.sTableId) {
          attachTopScrollbar(settings.sTableId);
        }
      });

      Shiny.addCustomMessageHandler('toggleMinWinSlider', function(disabled) {
        var wrapper = $('#cons_min_win').closest('.form-group');
        var sliderObj = $('#cons_min_win').data('ionRangeSlider');
        if (sliderObj) {
          sliderObj.update({ disable: disabled });
        }
        wrapper.css('opacity', disabled ? 0.45 : 1);
        wrapper.find('.irs').css('pointer-events', disabled ? 'none' : 'auto');
      });
    "))
  ),
  div(
    id = "splash_screen",
    div(
      class = "splash-card",
      tags$img(src = "nfl-logo.png", class = "splash-nfl-logo", alt = "NFL logo"),
      h1(class = "splash-title", "NFL Ensemble Model 1.0"),
      div(class = "splash-subtitle", "Projection wrangler for model families and consensus signals."),
      actionButton("splash_enter", "Enter Model")
    )
  ),
  div(
    class = "app-header",
    h2("NFL Ensemble Model 1.0"),
    if (!compact_data_available) {
      div(
        class = "alert alert-danger prepared-badge",
        strong("Prepared data missing. "),
        "Run prepare_data.R and deploy the compact RDS files."
      )
    } else {
      div(
        class = "alert alert-success prepared-badge",
        paste0(
          "Prepared data loaded: ",
          length(compact_models), " legacy compact model files",
          if (nextgen_data_available) paste0(" and ", length(nextgen_compact_models), " next-gen compact model files.") else "."
        )
      )
    }
  ),
  tabsetPanel(
    id = "main_tabs",
    tabPanel(
      "Legacy Consensus",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          actionButton("cons_run_top", "Build consensus", class = "btn-primary"),
          tags$hr(),
          checkboxGroupInput(
            "cons_families",
            "Families",
            choices = stats::setNames(names(family_labels), family_labels),
            selected = default_legacy_families
          ),
          checkboxGroupInput("cons_seasons", "Backtest seasons", choices = backtest_seasons, selected = backtest_seasons),
          checkboxGroupInput("cons_future_seasons", "Future projection seasons", choices = future_seasons, selected = future_seasons),
          selectInput(
            "cons_market",
            "Market",
            choices = c("Spread" = "spread", "Straight up" = "straight_up", "Total" = "total", "Home implied" = "home_implied", "Away implied" = "away_implied"),
            selected = "spread"
          ),
          selectInput(
            "cons_line_source",
            "Backtest line source",
            choices = c("Midweek / current odds" = "midweek", "Closing / saved lines" = "closing", "Early lines" = "early"),
            selected = default_live_line_source
          ),
          helpText("Defaults to the latest Early or Midweek board for the active week. Choose Closing / saved lines for saved-line backtests."),
          selectInput(
            "cons_injury_source",
            "Projection injury adjustment",
            choices = c("No injury adjustment" = "none", "Apply injury adjustments" = "apply"),
            selected = "apply"
          ),
          checkboxInput(
            "cons_apply_amortization",
            "Apply 2026 offseason amortization",
            value = TRUE
          ),
          helpText("2026 source: Forecast Team Off Def Injuries. With both adjustments enabled, spread uses home F minus away G; home and away scores use H and I, and the total uses H plus I."),
          actionButton("cons_view_adjustments", "View 2026 adjustments", class = "btn-default"),
          sliderInput("cons_agree", "Minimum agreement", min = 50, max = 100, value = default_source_agreement, step = 5, post = "%"),
          sliderInput("cons_min_win", "Minimum model win rate", min = 40, max = 60, value = default_consensus_win_rate, step = 1, post = "%"),
          actionButton("cons_run", "Build consensus", class = "btn-primary"),
          tags$hr(),
          downloadButton("cons_download", "Download consensus rows")
        ),
        mainPanel(
          h4("Legacy consensus status"),
          verbatimTextOutput("cons_status", placeholder = TRUE),
          tags$hr(),
          h4("Legacy consensus summary"),
          tableOutput("cons_summary"),
          tags$hr(),
          h4("Legacy consensus results splits"),
          tableOutput("cons_splits"),
          tags$hr(),
          div(
            class = "section-title-row",
            h4("Legacy consensus game-level rows"),
            downloadButton("cons_games_download", "Download game-level CSV")
          ),
          DTOutput("cons_games")
        )
      )
    ),
    tabPanel(
      "Next-Gen Consensus",
      if (nextgen_clean_mode) tags$p(class = "alert alert-info",
        "Historical selections are retrospective. Model win-rate filters use earlier seasons only. The 2024 view has no earlier record."),
      sidebarLayout(
        sidebarPanel(
          width = 3,
          actionButton("ng_cons_run_top", "Build next-gen consensus", class = "btn-primary"),
          tags$hr(),
          tags$h4("Projection sources"),
          helpText("Implied uses the projected team scores to build spreads and totals. Either group can use those scores for team totals, counted once per model."),
          do.call(tabsetPanel, c(list(id = "ng_projection_group", type = "pills"),
            purrr::pmap(nextgen_vote_groups, function(id, label, framework, source, enabled) {
              tabPanel(label,
                checkboxInput(paste0(id, "_enabled"), "Use this group", value = enabled),
                checkboxGroupInput(paste0(id, "_families"), "Families",
                  choices = stats::setNames(names(next_gen_family_labels), next_gen_family_labels),
                  selected = nextgen_default_families(id))
              )
            })
          )),
          checkboxGroupInput("ng_cons_seasons", "Backtest seasons", choices = c(2024, 2025), selected = c(2024, 2025)),
          checkboxGroupInput("ng_cons_future_seasons", "Future projection seasons", choices = 2026, selected = 2026),
          selectInput(
            "ng_cons_market",
            "Market",
            choices = c("Spread" = "spread", "Straight up" = "straight_up", "Total" = "total", "Home implied" = "home_implied", "Away implied" = "away_implied"),
            selected = "spread"
          ),
          selectInput(
            "ng_cons_line_source",
            "Backtest line source",
            choices = c("Midweek / current odds" = "midweek", "Closing / saved lines" = "closing", "Early lines" = "early"),
            selected = default_live_line_source
          ),
          helpText("Defaults to the latest Early or Midweek board for the active week. Choose Closing / saved lines for saved-line backtests."),
          selectInput(
            "ng_cons_injury_source",
            "Projection injury adjustment",
            choices = c("No injury adjustment" = "none", "Apply injury adjustments" = "apply"),
            selected = "apply"
          ),
          checkboxInput(
            "ng_cons_apply_amortization",
            "Apply 2026 offseason amortization",
            value = TRUE
          ),
          helpText("2026 source: Forecast Team Off Def Injuries. With both adjustments enabled, spread uses home F minus away G; home and away scores use H and I, and the total uses H plus I."),
          actionButton("ng_cons_view_adjustments", "View 2026 adjustments", class = "btn-default"),
          sliderInput("ng_cons_agree", "Minimum agreement", min = 50, max = 100, value = default_source_agreement, step = 5, post = "%"),
          sliderInput("ng_cons_min_win", "Minimum model win rate", min = 40, max = 60, value = default_nextgen_win_rate, step = 1, post = "%"),
          actionButton("ng_cons_run", "Build next-gen consensus", class = "btn-primary"),
          tags$hr(),
          downloadButton("ng_cons_download", "Download next-gen consensus rows")
        ),
        mainPanel(
          h4("Next-gen consensus status"),
          verbatimTextOutput("ng_cons_status", placeholder = TRUE),
          tags$hr(),
          h4("Next-gen consensus summary"),
          tableOutput("ng_cons_summary"),
          tags$hr(),
          h4("Next-gen consensus results splits"),
          tableOutput("ng_cons_splits"),
          tags$hr(),
          div(
            class = "section-title-row",
            h4("Next-gen consensus game-level rows"),
            downloadButton("ng_cons_games_download", "Download game-level CSV")
          ),
          DTOutput("ng_cons_games")
        )
      )
    ),
    tabPanel("Next Gen Win %", nextgen_probability_ui("nextgen_probability", nextgen_probability_bundles)),
    tabPanel("Next Gen Cover %", nextgen_ats_probability_ui("nextgen_cover", nextgen_ats_rows)),
    tabPanel(
      "Consensus",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          checkboxGroupInput(
            "overall_cons_sources",
            "Consensus sources",
            choices = c("Legacy consensus" = "legacy", "Next-gen consensus" = "next_gen"),
            selected = c("legacy", "next_gen")
          ),
          checkboxInput(
            "overall_cons_require_all_sources",
            "Require every selected source to qualify",
            value = TRUE
          ),
          selectInput(
            "overall_cons_market",
            "Market",
            choices = c("Spread" = "spread", "Straight up" = "straight_up", "Total" = "total", "Home implied" = "home_implied", "Away implied" = "away_implied"),
            selected = "spread"
          ),
          sliderInput("overall_cons_agree", "Minimum agreement", min = 50, max = 100, value = 60, step = 5, post = "%"),
          sliderInput("overall_cons_min_edge", "Minimum edge", min = 0, max = 10, value = 2, step = 0.5, post = " pts"),
          checkboxInput("overall_cons_no_minus_3_5_favorites", "No -3.5 favorites", value = TRUE),
          checkboxInput("overall_cons_no_minus_7_5_favorites", "No -7.5 favorites", value = TRUE),
          checkboxInput("overall_cons_no_big_favorites", "No favorites of 10.5+ points", value = TRUE),
          checkboxInput("overall_cons_no_plus_2_5_underdogs", "No +2.5 underdogs", value = TRUE),
          checkboxInput("overall_cons_no_early_week_games", "No early-week games", value = TRUE),
          helpText("Dashboard results and downloads use these settings for every consensus source. Spread restrictions apply to ATS; early-week games are skipped in every market."),
          actionButton("overall_cons_run", "Build combined consensus", class = "btn-primary")
        ),
        mainPanel(
          h4("Combined consensus status"),
          verbatimTextOutput("overall_cons_status", placeholder = TRUE),
          tags$hr(),
          h4("Combined consensus summary"),
          tableOutput("overall_cons_summary"),
          tags$hr(),
          h4("Combined consensus results splits"),
          tableOutput("overall_cons_splits"),
          tags$hr(),
          h4("Combined consensus game-level rows"),
          DTOutput("overall_cons_games")
        )
      )
    ),
    tabPanel(
      "Dashboard",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          selectInput(
            "dashboard_source",
            "Consensus source",
            choices = c("Legacy consensus" = "legacy", "Next-gen consensus" = "next_gen", "Combined consensus" = "combined"),
            selected = "combined"
          ),
          selectInput("dashboard_season", "Season", choices = character()),
          selectInput("dashboard_week", "Week", choices = character()),
          checkboxGroupInput(
            "dashboard_markets",
            "Markets",
            choices = c("Against the spread" = "spread", "Straight up" = "straight_up", "Over / under" = "total", "Home implied" = "home_implied", "Away implied" = "away_implied"),
            selected = c("spread", "straight_up", "total", "home_implied", "away_implied")
          ),
          tags$hr(),
          h4("Downloads"),
          downloadButton("dashboard_download", "Download selected markets", class = "btn-success btn-block"),
          downloadButton("dashboard_download_spread", "Download against the spread", class = "btn-default btn-block"),
          downloadButton("dashboard_download_straight_up", "Download straight up", class = "btn-default btn-block"),
          downloadButton("dashboard_download_total", "Download total", class = "btn-default btn-block"),
          downloadButton("dashboard_download_home_implied", "Download home implied", class = "btn-default btn-block"),
          downloadButton("dashboard_download_away_implied", "Download away implied", class = "btn-default btn-block"),
          helpText("Each CSV uses the selected consensus source, season, and week. A single-market filename ends with that market; a combined selection ends with multiple_markets.")
        ),
        mainPanel(
          h4("Weekly dashboard"),
          market_comparison_ui("dashboard"),
          tableOutput("dashboard_summary"),
          tags$hr(),
          h4("Against the spread"),
          DTOutput("dashboard_spread"),
          tags$hr(),
          h4("Straight up"),
          DTOutput("dashboard_straight_up"),
          tags$hr(),
          h4("Over / under"),
          DTOutput("dashboard_total"),
          tags$hr(),
          h4("Home implied"),
          DTOutput("dashboard_home_implied"),
          tags$hr(),
          h4("Away implied"),
          DTOutput("dashboard_away_implied")
        )
      )
    ),
    tabPanel(
      "Current Market",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          fluidRow(
            column(6, numericInput("market_season", "Season", value = circa_active_season,
                                   min = 2024, max = 2100, step = 1)),
            column(6, numericInput("market_week", "Week", value = circa_active_week,
                                   min = 1, max = 22, step = 1))
          ),
          textAreaInput("market_paste", "Paste current market spreads",
                        placeholder = "AWAY at HOME | HOME_SPREAD | TOTAL (optional)\nPIT at CLE | +2.5 | 38.5\nIND at WAS | +3.5",
                        rows = 12),
          actionButton("market_load", "Use pasted market lines", class = "btn-primary btn-block"),
          helpText("Paste copied multiline DraftKings odds, or one game per line with the home team's spread and an optional total; PK is accepted. This snapshot feeds the consensus, Circa, PoolHost and DraftKings comparisons. You may paste only the games you need.")
        ),
        mainPanel(
          h4("Current market comparison lines"),
          p("Paste a fresh market snapshot once per session. The consensus Dashboard, Circa, PoolHost, and DraftKings Picks all use it for their contest-versus-current comparisons. Positive contest minus current means the contest offers a better spread on that pick; positive current-market edge means the model still favors that pick at the supplied market spread. Contest-line edges and projections are unchanged."),
          verbatimTextOutput("market_status", placeholder = TRUE),
          DTOutput("market_lines_preview")
        )
      )
    ),
    tabPanel(
      "Circa Dashboard",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          fluidRow(
            column(6, numericInput("circa_season", "Season", value = circa_active_season, min = 2024, max = 2100, step = 1)),
            column(6, numericInput("circa_week", "Week", value = circa_active_week, min = 1, max = 22, step = 1))
          ),
          tags$a(
            "Open official Circa Million page",
            href = "https://www.circasports.com/circa-million",
            target = "_blank",
            rel = "noopener noreferrer"
          ),
          tags$hr(),
          h5("Import weekly lines"),
          fileInput(
            "circa_lines_file",
            "Upload weekly Circa lines",
            accept = c(".pdf", ".csv")
          ),
          actionButton("circa_use_default", "Use bundled selected-week lines", class = "btn-default btn-block"),
          helpText("The Circa week follows the Dashboard week. Verified bundled lines load when available. Upload the official weekly PDF or CSV to replace them."),
          tags$hr(),
          selectInput(
            "circa_source",
            "Consensus source",
            choices = c("Legacy consensus" = "legacy", "Next-gen consensus" = "next_gen", "Combined consensus" = "combined"),
            selected = "combined"
          ),
          sliderInput("circa_min_edge", "Minimum Circa edge", min = 0, max = 10, value = 0, step = 0.5, post = " pts"),
          checkboxInput("circa_no_minus_3_5_favorites", "No -3.5 favorites", value = TRUE),
          checkboxInput("circa_no_minus_7_5_favorites", "No -7.5 favorites", value = TRUE),
          checkboxInput("circa_no_big_favorites", "No favorites of 10.5+ points", value = TRUE),
          checkboxInput("circa_no_plus_2_5_underdogs", "No +2.5 underdogs", value = TRUE),
          checkboxInput("circa_no_early_week_games", "No early-week games", value = TRUE),
          selectizeInput("circa_skip_matchups", "Skip matchups", choices = NULL, multiple = TRUE),
          actionButton("circa_build", "Build Circa dashboard", class = "btn-primary btn-block"),
          tags$hr(),
          downloadButton("circa_download_top_five", "Download top five", class = "btn-success btn-block"),
          downloadButton("circa_download_all", "Download all Circa plays", class = "btn-default btn-block")
        ),
        mainPanel(
          h4("Circa Sports Million VIII"),
          p("Official contest spreads are fixed for the week. The dashboard reapplies the active consensus projections to those stale lines."),
          uiOutput("circa_status_notice"),
          market_comparison_ui("circa"),
          tags$hr(),
          h4("Top five shadow card"),
          DTOutput("circa_top_five"),
          h4("Next three alternates"),
          DTOutput("circa_alternates"),
          h4("Largest Circa-versus-current market gaps"),
          DTOutput("circa_market_gaps"),
          tags$hr(),
          h4("Final five-pick card"),
          checkboxGroupInput("circa_final_picks", "Select five plays", choices = NULL),
          textOutput("circa_final_status"),
          DTOutput("circa_final_card"),
          downloadButton("circa_download_final", "Download final card", class = "btn-success"),
          tags$hr(),
          h4("All potential Circa plays"),
          DTOutput("circa_all_plays"),
          tags$hr(),
          h4("Loaded contest lines"),
          DTOutput("circa_lines_preview")
        )
      )
    ),
    tabPanel(
      "PoolHost Picks",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          fluidRow(
            column(6, numericInput("poolhost_season", "Season", value = circa_active_season,
                                   min = 2024, max = 2100, step = 1)),
            column(6, numericInput("poolhost_week", "Week", value = circa_active_week,
                                   min = 1, max = 22, step = 1))
          ),
          selectInput("poolhost_source", "Consensus source",
                      choices = c("Combined consensus" = "combined",
                                  "Legacy consensus" = "legacy",
                                  "Next-gen consensus" = "next_gen"),
                      selected = "combined"),
          tags$a("Open PoolHost pick sheet", href = "https://www.poolhost.com/profootball/picks",
                 target = "_blank", rel = "noopener noreferrer"),
          textAreaInput("poolhost_paste", "Paste PoolHost pick-sheet text",
                        placeholder = "Copy the weekly PoolHost picks page, or paste one line per game: LAC at BUF | -7",
                        rows = 8),
          actionButton("poolhost_load_text", "Load pasted lines", class = "btn-default btn-block"),
          actionButton("poolhost_build", "Build weekly picks", class = "btn-primary btn-block")
        ),
        mainPanel(
          h4("PoolHost weekly picks"),
          p("Every Sunday and Monday game on the selected pick sheet. Contest spreads are compared with your manually loaded Current Market snapshot."),
          verbatimTextOutput("poolhost_status", placeholder = TRUE),
          market_comparison_ui("poolhost"),
          DTOutput("poolhost_picks"),
          h4("Largest PoolHost-versus-current market gaps"),
          DTOutput("poolhost_market_gaps"),
          h4("Monday night tiebreaker"),
          DTOutput("poolhost_tiebreakers"),
          h4("Loaded PoolHost lines"),
          DTOutput("poolhost_lines_preview")
        )
      )
    ),
    tabPanel(
      "DraftKings Picks",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          fluidRow(
            column(6, numericInput("dkp_season", "Season", value = circa_active_season,
                                   min = 2024, max = 2100, step = 1)),
            column(6, numericInput("dkp_week", "Week", value = circa_active_week,
                                   min = 1, max = 22, step = 1))
          ),
          selectInput("dkp_source", "Consensus source",
                      choices = c("Combined consensus" = "combined",
                                  "Legacy consensus" = "legacy",
                                  "Next-gen consensus" = "next_gen"),
                      selected = "combined"),
          actionButton("dkp_reset_poolhost", "Reset lines from PoolHost", class = "btn-default btn-block"),
          helpText("Loads the PoolHost pick-sheet spreads as starting values. Change any home spread below to match DraftKings; your edits do not change PoolHost."),
          tags$hr(),
          sliderInput("dkp_min_edge", "Minimum DraftKings edge", min = 0, max = 10,
                      value = 0, step = 0.5, post = " pts"),
          checkboxInput("dkp_no_minus_3_5_favorites", "No -3.5 favorites", value = TRUE),
          checkboxInput("dkp_no_minus_7_5_favorites", "No -7.5 favorites", value = TRUE),
          checkboxInput("dkp_no_big_favorites", "No favorites of 10.5+ points", value = TRUE),
          checkboxInput("dkp_no_plus_2_5_underdogs", "No +2.5 underdogs", value = TRUE),
          checkboxInput("dkp_no_early_week_games", "No early-week games", value = TRUE),
          selectizeInput("dkp_skip_matchups", "Skip matchups", choices = NULL, multiple = TRUE),
          actionButton("dkp_build", "Build DraftKings dashboard", class = "btn-primary btn-block"),
          tags$hr(),
          downloadButton("dkp_download_top_five", "Download top five", class = "btn-success btn-block"),
          downloadButton("dkp_download_all", "Download all plays", class = "btn-default btn-block")
        ),
        mainPanel(
          h4("DraftKings five-pick dashboard"),
          p("PoolHost spreads are editable starting values, not verified DraftKings lines. Check each line against the DraftKings contest before using the card."),
          verbatimTextOutput("dkp_status", placeholder = TRUE),
          market_comparison_ui("dkp"),
          tags$details(
            open = "open",
            tags$summary("Edit DraftKings home spreads"),
            uiOutput("dkp_line_inputs")
          ),
          tags$hr(),
          h4("Top five shadow card"),
          DTOutput("dkp_top_five"),
          h4("Next three alternates"),
          DTOutput("dkp_alternates"),
          h4("Largest DraftKings-versus-current market gaps"),
          DTOutput("dkp_market_gaps"),
          tags$hr(),
          h4("Final five-pick card"),
          checkboxGroupInput("dkp_final_picks", "Select five plays", choices = NULL),
          textOutput("dkp_final_status"),
          DTOutput("dkp_final_card"),
          downloadButton("dkp_download_final", "Download final card", class = "btn-success"),
          tags$hr(),
          h4("All eligible DraftKings plays"),
          DTOutput("dkp_all_plays")
        )
      )
    ),
    tabPanel(
      "Files",
      h4("Loaded app data files"),
      tableOutput("file_table")
    )
  )
)

server <- function(input, output, session) {
  nextgen_probability_server("nextgen_probability", nextgen_probability_bundles)
  nextgen_ats_probability_server("nextgen_cover", nextgen_ats_rows)
  show_forecast_adjustments <- function() {
    showModal(modalDialog(
      title = "2026 forecast adjustments",
      DTOutput("forecast_adjustments_preview"),
      size = "l",
      easyClose = TRUE,
      footer = tagList(
        downloadButton("forecast_adjustments_download", "Download CSV"),
        modalButton("Close")
      )
    ))
  }

  observeEvent(input$cons_view_adjustments, show_forecast_adjustments(), ignoreInit = TRUE)
  observeEvent(input$ng_cons_view_adjustments, show_forecast_adjustments(), ignoreInit = TRUE)

  output$forecast_adjustments_preview <- renderDT({
    if (nrow(forecast_team_adjustments_2026_raw) == 0) {
      return(datatable(tibble(Message = "The deployed 2026 adjustment source is empty."), rownames = FALSE))
    }
    datatable(
      forecast_team_adjustments_2026_raw,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 16, lengthMenu = c(16, 32, 64, 272), scrollX = TRUE)
    )
  })

  output$forecast_adjustments_download <- downloadHandler(
    filename = function() paste0("forecast_team_off_def_injuries_2026_", Sys.Date(), ".csv"),
    content = function(file) write_csv(forecast_team_adjustments_2026_raw, file, na = "")
  )

  bind_family <- function(id, family_key) {
    family_key_norm <- norm_key(family_key)
    target_label_norm <- norm_key(family_labels[[family_key]] %||% family_key)

    family_files_for_season <- reactive({
      req(input[[paste0(id, "_season")]])
      selected_season <- input[[paste0(id, "_season")]]
      inventory %>%
        mutate(
          family_norm = norm_key(family),
          family_label_norm = norm_key(family_label),
          file_norm = norm_key(file)
        ) %>%
        filter(
          if (identical(selected_season, "all")) season %in% backtest_seasons else season == as.integer(selected_season),
          family_norm == family_key_norm |
            family_label_norm == target_label_norm |
            str_detect(file_norm, fixed(family_key_norm))
        ) %>%
        select(path, file, season, family, family_label, split)
    })

    family_future_files <- reactive({
      req(input[[paste0(id, "_future_season")]])
      selected_season <- input[[paste0(id, "_future_season")]]
      if (identical(selected_season, "none") || length(future_seasons) == 0) {
        return(tibble(path = character(), file = character(), season = integer(), family = character(), family_label = character(), split = character()))
      }
      inventory %>%
        mutate(
          family_norm = norm_key(family),
          family_label_norm = norm_key(family_label),
          file_norm = norm_key(file)
        ) %>%
        filter(
          if (identical(selected_season, "all")) season %in% future_seasons else season == as.integer(selected_season),
          family_norm == family_key_norm |
            family_label_norm == target_label_norm |
            str_detect(file_norm, fixed(family_key_norm))
        ) %>%
        select(path, file, season, family, family_label, split)
    })

    family_summary <- reactive({
      req(input[[paste0(id, "_build")]] > 0)
      market <- input[[paste0(id, "_market")]] %||% "all"
      files <- family_files_for_season()
      if (nrow(files) == 0) return(tibble())

      summary_rows <- pmap_dfr(files, function(path, file, season, family, family_label, split) {
        out <- detect_cover_summary(read_model_file(path), split)
        if (nrow(out) == 0) return(tibble())
        if (!identical(market, "all")) out <- filter(out, market == !!market)
        if (nrow(out) == 0) return(tibble())
        mutate(out, Season = season, File = file, Split = split, .before = 1)
      })

      if (nrow(summary_rows) == 0) return(tibble())

      # Legacy spread and total predictions are game-level signals copied into
      # both the home and away exports. Away spreads become exact copies after
      # normalization to the home perspective. Keep every CSV for spreadsheet
      # compatibility, but show each independent signal only once in the app.
      # The two XGBoost tree families also export ImpliedScoreDiff_xgb as an
      # exact alias of ScoreDiff_xgb_score.
      summary_rows <- summary_rows %>%
        mutate(
          .signal_key = case_when(
            market == "spread" & projection_col == "ImpliedScoreDiff_xgb" ~ "ScoreDiff_xgb_score",
            market %in% c("spread", "total") ~ projection_col,
            TRUE ~ paste(File, projection_col, sep = "::")
          ),
          .home_first = !str_detect(Split, "^home")
        ) %>%
        arrange(.home_first) %>%
        group_by(Season, market, .signal_key) %>%
        slice_head(n = 1) %>%
        ungroup() %>%
        select(-.signal_key, -.home_first)

      summary_rows <- mutate(summary_rows, WinPct = round(100 * win_pct, 1))
      summary_rows <- select(
        summary_rows,
        Season,
        File,
        Split,
        Market = market_label,
        Result = result_col,
        Projection = projection_col,
        Picks = picks,
        Wins = wins,
        Losses = losses,
        WinPct
      )
      arrange(summary_rows, desc(WinPct), desc(Picks), File, Result)
    })

    output[[paste0(id, "_status")]] <- renderText({
      req(input[[paste0(id, "_build")]] > 0)
      s <- family_summary()
      f <- family_files_for_season()
      fd <- file_debug_summary(f)
      paste(
        paste("Family:", family_key),
        paste("Season:", input[[paste0(id, "_season")]]),
        paste("Market:", input[[paste0(id, "_market")]]),
        paste("Files included:", nrow(f)),
        paste("Summary rows:", nrow(s)),
        paste("Available families:", paste(sort(unique(inventory$family)), collapse = ", ")),
        paste("Available seasons:", paste(sort(unique(inventory$season)), collapse = ", ")),
        "File debug:",
        paste(capture.output(print(fd, n = 20, width = 180)), collapse = "\n"),
        sep = "\n"
      )
    })

    output[[paste0(id, "_summary")]] <- renderPrint({
      if (is.null(input[[paste0(id, "_build")]]) || input[[paste0(id, "_build")]] <= 0) {
        return(invisible(NULL))
      }
      tryCatch({
        s <- family_summary() %>% dplyr::slice_head(n = 80)
        if (nrow(s) == 0) {
          fd <- file_debug_summary(family_files_for_season())
          cat("No summary rows for this selection.\n")
          cat("File debug:\n")
          print(as.data.frame(fd), row.names = FALSE)
          return(invisible(NULL))
        }
        print(as.data.frame(s), row.names = FALSE)
      }, error = function(err) {
        cat("Summary render error:\n")
        cat(conditionMessage(err), "\n")
        cat("\nFile debug:\n")
        print(as.data.frame(file_debug_summary(family_files_for_season())), row.names = FALSE)
      })
    })

    output[[paste0(id, "_download_summary")]] <- downloadHandler(
      filename = function() paste0(family_key, "_summary_", input[[paste0(id, "_season")]], "_", Sys.Date(), ".csv"),
      content = function(file) write_csv(family_summary(), file)
    )

    output[[paste0(id, "_future_preview")]] <- renderDT({
      req(input[[paste0(id, "_build")]] > 0)
      files <- family_future_files()
      if (nrow(files) == 0) {
        return(datatable(tibble(Message = "No future projection files for this family/season selection."), rownames = FALSE))
      }
      market <- input[[paste0(id, "_market")]] %||% "all"
      rows <- pmap_dfr(files, function(path, file, season, family, family_label, split) {
        df <- read_model_file(path)
        cols <- if (identical(market, "all")) prediction_cols(df) else projection_columns_for_market(df, market)
        cols <- cols[cols %in% names(df)]
        cols <- cols[vapply(df[cols], function(x) any(!is.na(x)), logical(1))]
        if (length(cols) == 0) return(tibble())
        keep <- unique(c("game_id", "season", "week", "home_team", "away_team", "spread_line", "total_line", cols))
        keep <- keep[keep %in% names(df)]
        df %>%
          select(all_of(keep)) %>%
          mutate(File = file, Split = split, .before = 1)
      })
      if (nrow(rows) == 0) {
        return(datatable(tibble(Message = "No future projection columns for this selection."), rownames = FALSE))
      }
      rows <- rows %>%
        mutate(
          season = as.integer(season),
          week = as.integer(week)
        )
      decimal_cols <- setdiff(
        names(rows)[vapply(rows, is.numeric, logical(1))],
        c("season", "week")
      )
      rows <- rows %>%
        mutate(across(all_of(decimal_cols), ~ ifelse(is.na(.x), NA_character_, sprintf("%.1f", .x))))
      dt <- datatable(
        rows,
        rownames = FALSE,
        filter = "top",
        options = list(
          dom = '<"top"lfrip>t<"bottom"lfrip>',
          pageLength = 25,
          lengthMenu = c(10, 25, 50, 100),
          scrollX = TRUE
        )
      )
      dt
    })
  }

  bind_family("scorestrees", "ScoresTrees")
  bind_family("billytrees", "BillyTrees")
  bind_family("scoreslatereg", "ScoresLateReg")
  bind_family("billy", "Billy")

  consensus_status <- reactiveVal("Ready.")
  nextgen_consensus_status <- reactiveVal(if (nextgen_data_available) "Ready." else "Next-gen prepared data is missing.")
  overall_consensus_status <- reactiveVal("Build legacy and/or next-gen consensus first.")
  nextgen_consensus_rows <- reactiveVal(tibble())
  overall_consensus_rows <- reactiveVal(tibble())
  circa_lines_state <- reactiveVal(circa_default_lines)
  circa_results_state <- reactiveVal(tibble())
  circa_source_url_state <- reactiveVal(if (nrow(circa_default_lines) > 0) paste("Bundled verified Week", circa_active_week, "copy") else "")
  circa_status_state <- reactiveVal(
    if (nrow(circa_default_lines) > 0) {
      paste0("Bundled Week ", circa_active_week, " contest sheet loaded: ", nrow(circa_default_lines), " matchups. Click Build Circa dashboard.")
    } else {
      paste0("Upload the official Circa PDF or CSV for Week ", circa_active_week, ".")
    }
  )
  poolhost_lines_state <- reactiveVal(poolhost_default_lines)
  poolhost_results_state <- reactiveVal(tibble())
  poolhost_tiebreaker_state <- reactiveVal(tibble())
  poolhost_status_state <- reactiveVal(
    if (nrow(poolhost_default_lines)) {
      paste0("Loaded ", nrow(poolhost_default_lines), " PoolHost Week ", circa_active_week,
             " spreads. Build weekly picks when ready.")
    } else {
      "Open the current PoolHost pick sheet and paste its lines to build this week's picks."
    }
  )
  dkp_lines_state <- reactiveVal(draftkings_lines_from_poolhost(poolhost_default_lines))
  dkp_results_state <- reactiveVal(tibble())
  dkp_status_state <- reactiveVal(
    if (nrow(poolhost_default_lines)) {
      paste0("Loaded ", nrow(poolhost_default_lines), " PoolHost Week ", circa_active_week,
             " spreads as editable defaults. Verify against DraftKings before building.")
    } else {
      "Load this week's PoolHost pick-sheet text on the PoolHost Picks tab, then edit the spreads here."
    }
  )
  market_lines_state <- reactiveVal(tibble())
  market_loaded_at <- reactiveVal(NA_character_)
  market_status_state <- reactiveVal("No current market snapshot loaded. Paste spreads on this tab before comparing contest lines.")

  observeEvent(input$market_load, {
    loaded <- tryCatch(
      market_parse_pasted_lines(input$market_paste %||% "", input$market_season, input$market_week),
      error = function(e) {
        market_status_state(paste("Market paste error (previous snapshot retained):", conditionMessage(e)))
        NULL
      }
    )
    if (is.null(loaded)) return()
    market_lines_state(loaded)
    market_loaded_at(format(Sys.time(), "%Y-%m-%d %I:%M %p ET", tz = "America/New_York"))
    market_status_state(paste0("Loaded ", nrow(loaded), " current market spreads for Week ",
                               first(loaded$week), " at ", market_loaded_at(), "."))
  }, ignoreInit = TRUE)

  market_snapshot_note <- reactive({
    lines <- market_lines_state()
    if (!nrow(lines)) return("Load current lines on the Current Market tab to see comparisons.")
    paste0("Manual current market snapshot: ", nrow(lines), " Week ", first(lines$week),
           " games, loaded ", market_loaded_at(), ". Missing games show a blank comparison.")
  })
  output$market_status <- renderText(market_status_state())
  output$circa_market_status <- renderText(market_snapshot_note())
  output$poolhost_market_status <- renderText(market_snapshot_note())
  output$dkp_market_status <- renderText(market_snapshot_note())
  output$dashboard_market_status <- renderText(market_snapshot_note())
  for (panel in c("dashboard", "circa", "poolhost", "dkp")) local({
    panel_id <- panel
    observeEvent(input[[paste0(panel_id, "_open_market")]], {
      season <- input[[paste0(panel_id, "_season")]] %||% circa_active_season
      week <- input[[paste0(panel_id, "_week")]] %||% circa_active_week
      updateNumericInput(session, "market_season", value = as.integer(season))
      updateNumericInput(session, "market_week", value = as.integer(week))
      updateTabsetPanel(session, "main_tabs", selected = "Current Market")
    }, ignoreInit = TRUE)
  })
  output$market_lines_preview <- renderDT({
    lines <- market_lines_state()
    display <- if (!nrow(lines)) tibble(Message = "No current market spreads loaded.") else
      lines %>% transmute(Matchup = paste(away_team, "@", home_team),
                          `Current home spread` = format_spread_price(market_home_line),
                          `Current total` = ifelse(is.na(market_total_line), "-", sprintf("%.1f", market_total_line)))
    datatable(display, rownames = FALSE,
              options = list(dom = "t", pageLength = max(1L, nrow(display)), scrollX = TRUE))
  })

  observeEvent(circa_lines_state(), {
    lines <- circa_lines_state()
    if (nrow(lines) == 0) {
      updateSelectizeInput(session, "circa_skip_matchups", choices = character(), selected = character())
      return()
    }
    choices <- setNames(lines$game_id, paste(lines$away_team, "@", lines$home_team))
    selected <- intersect(input$circa_skip_matchups %||% character(), lines$game_id)
    updateSelectizeInput(session, "circa_skip_matchups", choices = choices, selected = selected)
  }, ignoreInit = FALSE)

  observe({
    session$sendCustomMessage("toggleMinWinSlider", identical(input$cons_market, "straight_up"))
  })

  output$file_table <- renderTable({
    legacy_files <- inventory %>%
      transmute(Source = "Legacy", Framework = NA_character_, Season = season, Family = family_label, Split = split, File = file)
    nextgen_files <- nextgen_inventory %>%
      transmute(Source = "Next-gen", Framework = framework, Season = season, Family = family_label, Split = sample, File = file)
    bind_rows(legacy_files, nextgen_files)
  })

  get_line <- function(df, col) if (col %in% names(df)) suppressWarnings(as.numeric(df[[col]])) else rep(NA_real_, nrow(df))

  first_non_na <- function(x) {
    x <- x[!is.na(x)]
    if (length(x) == 0) NA_real_ else x[[1]]
  }

  summarize_consensus_table <- function(df) {
    df <- df[is.finite(df$actual_result) & !is.na(df$consensus_pick), , drop = FALSE]
    if (nrow(df) == 0) return(tibble(Message = "No consensus rows for the current selections."))
    summarize_consensus <- function(data, label) {
      tibble(
        Season = label,
        Games = nrow(data),
        `Avg projections per game` = mean(data$projections),
        `Avg models per game` = mean(data$models_used),
        `Avg agreement` = mean(data$agree_pct),
        Wins = sum(data$correct %in% TRUE, na.rm = TRUE),
        Losses = sum(data$correct %in% FALSE, na.rm = TRUE),
        Pushes = sum(is.na(data$correct)),
        `Win %` = ifelse(sum(!is.na(data$correct)) > 0, sum(data$correct %in% TRUE, na.rm = TRUE) / sum(!is.na(data$correct)), NA_real_)
      )
    }
    bind_rows(
      summarize_consensus(df, "Total"),
      df %>%
        group_split(season) %>%
        map_dfr(~ summarize_consensus(.x, as.character(first(.x$season))))
    ) %>%
      mutate(
        `Avg projections per game` = sprintf("%.0f", `Avg projections per game`),
        `Avg models per game` = sprintf("%.0f", `Avg models per game`),
        `Avg agreement` = ifelse(is.na(`Avg agreement`), NA_character_, paste0(sprintf("%.1f", 100 * `Avg agreement`), "%")),
        `Win %` = ifelse(is.na(`Win %`), NA_character_, paste0(sprintf("%.1f", 100 * `Win %`), "%"))
      )
  }

  consensus_splits_table <- function(df, market) {
    df <- df[is.finite(df$actual_result) & !is.na(df$consensus_pick), , drop = FALSE]
    if (nrow(df) == 0) return(tibble(Message = "No consensus rows for the current selections."))

    summarize_split <- function(data, category, split_label) {
      graded <- sum(!is.na(data$correct))
      tibble(
        Category = category,
        Split = split_label,
        Games = nrow(data),
        Wins = sum(data$correct %in% TRUE, na.rm = TRUE),
        Losses = sum(data$correct %in% FALSE, na.rm = TRUE),
        Pushes = sum(is.na(data$correct)),
        `Win %` = ifelse(graded > 0, sum(data$correct %in% TRUE, na.rm = TRUE) / graded, NA_real_)
      )
    }

    classify_favorite_side <- function(spread_line) {
      case_when(
        spread_line > 0 ~ "Home",
        spread_line < 0 ~ "Away",
        spread_line == 0 ~ "Pick'em",
        TRUE ~ NA_character_
      )
    }

    rows <- df %>%
      mutate(
        favorite_side = classify_favorite_side(spread_line),
        selected_team_side = case_when(
          market %in% c("spread", "straight_up") ~ consensus_pick,
          market == "home_implied" ~ "Home",
          market == "away_implied" ~ "Away",
          TRUE ~ NA_character_
        ),
        favorite_role = case_when(
          is.na(selected_team_side) | is.na(favorite_side) ~ NA_character_,
          favorite_side == "Pick'em" ~ "Pick'em",
          selected_team_side == favorite_side ~ "Favorite",
          selected_team_side %in% c("Home", "Away") ~ "Underdog",
          TRUE ~ NA_character_
        ),
        total_favorite_context = case_when(
          favorite_side == "Home" ~ "Home favorite games",
          favorite_side == "Away" ~ "Away favorite games",
          favorite_side == "Pick'em" ~ "Pick'em games",
          TRUE ~ NA_character_
        )
      )

    overall <- summarize_split(rows, "Overall", "All consensus rows")
    pick_splits <- rows %>%
      filter(!is.na(consensus_pick)) %>%
      group_split(consensus_pick) %>%
      map_dfr(~ summarize_split(.x, "Consensus pick", first(.x$consensus_pick)))

    home_away_splits <- if (market %in% c("spread", "straight_up", "home_implied", "away_implied")) {
      rows %>%
        filter(!is.na(selected_team_side)) %>%
        group_split(selected_team_side) %>%
        map_dfr(~ summarize_split(.x, "Home/Away", first(.x$selected_team_side)))
    } else {
      rows %>%
        filter(!is.na(total_favorite_context)) %>%
        group_split(total_favorite_context) %>%
        map_dfr(~ summarize_split(.x, "Favorite context", first(.x$total_favorite_context)))
    }

    favorite_splits <- if (market == "total") {
      tibble()
    } else {
      rows %>%
        filter(!is.na(favorite_role)) %>%
        group_split(favorite_role) %>%
        map_dfr(~ summarize_split(.x, "Favorite/Underdog", first(.x$favorite_role)))
    }

    bind_rows(overall, pick_splits, home_away_splits, favorite_splits) %>%
      mutate(`Win %` = ifelse(is.na(`Win %`), NA_character_, paste0(sprintf("%.1f", 100 * `Win %`), "%")))
  }

  projection_columns_for_market <- function(df, market) {
    cols <- prediction_cols(df)
    cols <- cols[!str_detect(cols, "^Cover_")]
    if (market == "spread") {
      cols[str_detect(cols, "ScoreDiff|ImpliedScoreDiff|Billy")]
    } else if (market == "straight_up") {
      cols[str_detect(cols, "ScoreDiff|ImpliedScoreDiff|Billy")]
    } else if (market == "total") {
      cols[str_detect(cols, "Total|ScoreTotal|TotalScore")]
    } else if (market == "home_implied" || market == "away_implied") {
      cols[str_detect(cols, "Score_|Score$|OppScore|ImpliedTeamScored|ImpliedOppScored|Score_final")]
    } else {
      character()
    }
  }

  read_nextgen_model_file <- function(path) {
    nm <- basename(path)
    if (nm %in% names(nextgen_compact_models)) return(apply_current_lines(apply_pipeline_game_results(nextgen_compact_models[[nm]]), preserve_completed = TRUE))
    stop("Next-gen compact prepared data is missing for ", nm, ". Run prepare_data_nextgen.R and deploy data/nextgen_compact_models.rds plus data/nextgen_model_inventory.rds.")
  }

  nextgen_prediction_cols <- function(df) {
    family_suffix <- paste0("_(", paste(names(next_gen_family_labels), collapse = "|"), ")$")
    names(df)[
      str_detect(
        names(df),
        regex("^Score_|^HomeScore_|^AwayScore_|^OppScore_|^ScoreTotal_|^TotalScore_|^ScoreDiff_|^HomeMargin_", TRUE)
      ) &
        str_detect(names(df), regex(family_suffix, TRUE)) &
        !str_detect(names(df), regex("^Cover_|_target|_cover$|_pm1$", TRUE))
    ]
  }

  dedupe_exact_prediction_cols <- function(df, cols, tolerance = 1e-12) {
    kept <- character()
    for (col in cols) {
      candidate <- suppressWarnings(as.numeric(df[[col]]))
      is_duplicate <- any(vapply(kept, function(existing) {
        prior <- suppressWarnings(as.numeric(df[[existing]]))
        if (length(candidate) != length(prior) || !identical(is.na(candidate), is.na(prior))) return(FALSE)
        complete <- !is.na(candidate)
        !any(complete) || max(abs(candidate[complete] - prior[complete])) <= tolerance
      }, logical(1)))
      if (!is_duplicate) kept <- c(kept, col)
    }
    kept
  }

  nextgen_projection_source <- function(cols) {
    ifelse(
      str_detect(cols, regex("ImpliedFromTeamScores", TRUE)),
      "Implied from team scores",
      "Direct model projection"
    )
  }

  nextgen_filter_projection_sources <- function(cols, market, projection_sources) {
    projection_sources <- projection_sources %||% c("direct", "implied_team_scores")
    if (market %in% c("home_implied", "away_implied")) {
      # Both groups share the same team-score forecast.
      if (any(projection_sources %in% c("direct", "implied_team_scores"))) return(cols)
      return(character())
    }
    if (length(projection_sources) == 0) return(character())

    is_implied <- str_detect(cols, regex("ImpliedFromTeamScores", TRUE))
    keep <- rep(FALSE, length(cols))
    if ("direct" %in% projection_sources) keep <- keep | !is_implied
    if ("implied_team_scores" %in% projection_sources) keep <- keep | is_implied
    cols[keep]
  }

  nextgen_projection_columns_for_market <- function(df, market, projection_sources = c("direct", "implied_team_scores")) {
    cols <- nextgen_prediction_cols(df)
    market_cols <- if (market == "spread" || market == "straight_up") {
      cols[str_detect(cols, regex("^ScoreDiff_|^HomeMargin_", TRUE))]
    } else if (market == "total") {
      cols[str_detect(cols, regex("^ScoreTotal_|^TotalScore_", TRUE))]
    } else if (market == "home_implied") {
      cols[str_detect(cols, regex("^Score_|^HomeScore_", TRUE))]
    } else if (market == "away_implied") {
      cols[str_detect(cols, regex("^OppScore_|^AwayScore_", TRUE))]
    } else {
      character()
    }
    market_cols <- nextgen_filter_projection_sources(market_cols, market, projection_sources)
    dedupe_exact_prediction_cols(df, market_cols)
  }

  nextgen_cover_market <- function(col) {
    case_when(
      str_detect(col, "ScoreDiff|HomeMargin") ~ "spread",
      str_detect(col, "Total") ~ "total",
      str_detect(col, "^Cover_Score_") ~ "home_implied",
      str_detect(col, "^Cover_OppScore_") ~ "away_implied",
      TRUE ~ "all"
    )
  }

  nextgen_projection_candidates_for_cover <- function(cover_col) {
    base <- str_remove(cover_col, "^Cover_")
    c(
      base,
      str_replace(base, "^Total_", "ScoreTotal_"),
      str_replace(base, "^Total_", "TotalScore_")
    ) %>% unique()
  }

  detect_nextgen_cover_summary <- function(df) {
    cover_cols <- grep("^Cover_", names(df), value = TRUE, ignore.case = TRUE)
    if (length(cover_cols) == 0) return(tibble())
    out <- purrr::map_dfr(cover_cols, function(col) {
      vals <- suppressWarnings(as.numeric(df[[col]]))
      proj <- nextgen_projection_candidates_for_cover(col)
      proj <- proj[proj %in% names(df)][1] %||% NA_character_
      market <- nextgen_cover_market(col)
      if (nextgen_clean_mode && !is.na(proj) && market != "all") {
        home <- get_line(df, "home_score")
        away <- get_line(df, "away_score")
        spread <- get_line(df, "spread_line")
        total <- get_line(df, "total_line")
        actual <- switch(market, spread = home - away, total = home + away,
                         home_implied = home, away_implied = away)
        line <- switch(market, spread = spread, total = total,
                       home_implied = (total + spread) / 2,
                       away_implied = (total - spread) / 2)
        actual_side <- sign(actual - line)
        projected_side <- sign(as.numeric(df[[proj]]) - line)
        settled <- !is.na(actual_side) & !is.na(projected_side) &
          actual_side != 0 & projected_side != 0
        vals <- ifelse(settled, as.integer(actual_side == projected_side), NA_integer_)
      }
      tibble(
        market = market,
        result_col = col,
        projection_col = proj,
        projection_source = nextgen_projection_source(proj),
        picks = sum(!is.na(vals)),
        wins = sum(vals == 1, na.rm = TRUE),
        losses = sum(vals == 0, na.rm = TRUE),
        win_pct = ifelse(picks > 0, wins / picks, NA_real_)
      )
    })
    if (nrow(out) == 0) return(out)

    # If direct and team-score-derived projections are numerically identical,
    # keep the first canonical result instead of reporting/scoring it twice.
    out %>%
      group_by(market) %>%
      group_modify(~ {
        candidates <- unique(stats::na.omit(.x$projection_col))
        keep <- dedupe_exact_prediction_cols(df, candidates)
        filter(.x, is.na(projection_col) | projection_col %in% keep)
      }) %>%
      ungroup()
  }

  historical_nextgen_model_scores <- function(market, before_season = Inf) {
    selected <- nextgen_inventory %>% filter(season %in% c(2024, 2025), season < before_season)
    rows <- pmap_dfr(selected, function(path, file, season, framework, sample, family, family_label) {
      detect_nextgen_cover_summary(read_nextgen_model_file(path)) %>%
        filter(!is.na(projection_col)) %>%
        mutate(
          framework = framework,
          family = family,
          family_label = family_label,
          file = file,
          season = season,
          .before = 1
        )
    })
    if (nrow(rows) == 0) return(tibble())
    score_market <- if (identical(market, "straight_up")) "spread" else market
    rows %>%
      filter(market == score_market) %>%
      group_by(framework, family, family_label, market, projection_col) %>%
      summarise(
        model_result_col = first(result_col),
        model_picks = sum(picks, na.rm = TRUE),
        model_wins = sum(wins, na.rm = TRUE),
        model_losses = sum(losses, na.rm = TRUE),
        model_win_pct = ifelse(model_picks > 0, model_wins / model_picks, NA_real_),
        .groups = "drop"
      )
  }

  nextgen_line_for_market <- function(base, market) {
    if (market == "spread") {
      ifelse(!is.na(base$spread_line), base$spread_line, NA_real_)
    } else if (market == "straight_up") {
      rep(0, nrow(base))
    } else if (market == "total") {
      ifelse(!is.na(base$total_line), base$total_line, NA_real_)
    } else if (market == "home_implied") {
      coalesce(ifelse(!is.na(base$total_line) & !is.na(base$spread_line), (base$total_line + base$spread_line) / 2, NA_real_), base$home_implied, base$line)
    } else {
      coalesce(ifelse(!is.na(base$total_line) & !is.na(base$spread_line), (base$total_line - base$spread_line) / 2, NA_real_), base$away_implied, base$line)
    }
  }

  long_nextgen_predictions_for_file <- function(meta, market, min_win_pct = 0.40, line_source = "closing", injury_source = "apply", apply_amortization = TRUE, projection_sources = c("direct", "implied_team_scores")) {
    df <- read_nextgen_model_file(meta$path)
    cols <- nextgen_projection_columns_for_market(df, market, projection_sources)
    if (length(cols) == 0) return(tibble())

    score_market <- if (identical(market, "straight_up")) "spread" else market
    use_historical_score_lookup <- !identical(meta$sample, "test") || suppressWarnings(as.integer(meta$season)) >= 2026L
    if (nextgen_clean_mode) {
      prior_scores <- historical_nextgen_model_scores(market, before_season = as.integer(meta$season))
      score_lookup <- if (nrow(prior_scores)) {
        prior_scores %>% filter(framework == meta$framework, family == meta$family) %>%
          select(projection_col, model_result_col, model_picks, model_win_pct)
      } else tibble(projection_col = character(), model_result_col = character(),
                    model_picks = integer(), model_win_pct = numeric())
    } else if (isTRUE(use_historical_score_lookup)) {
      score_lookup <- historical_nextgen_model_scores(market) %>%
        filter(framework == meta$framework, family == meta$family) %>%
        select(projection_col, model_result_col, model_picks, model_win_pct)
    } else {
      score_lookup <- detect_nextgen_cover_summary(df) %>%
        filter(market == score_market, !is.na(projection_col)) %>%
        select(projection_col, model_result_col = result_col, model_picks = picks, model_win_pct = win_pct)
    }
    if (!nextgen_clean_mode &&
        (nrow(score_lookup) == 0 || all(is.na(score_lookup$model_win_pct))) &&
        market == "home_implied" &&
        all(c("actual_market_result", "predicted_market_result") %in% names(df))) {
      actual_market_result <- suppressWarnings(as.numeric(df[["actual_market_result"]]))
      predicted_market_result <- suppressWarnings(as.numeric(df[["predicted_market_result"]]))
      actual_push <- if ("actual_push" %in% names(df)) as.logical(df[["actual_push"]]) else rep(FALSE, nrow(df))
      scored <- !is.na(actual_market_result) & !is.na(predicted_market_result) & !actual_push
      if (any(scored)) {
        score_lookup <- tibble(
          projection_col = cols,
          model_result_col = "predicted_market_result",
          model_picks = sum(scored),
          model_win_pct = mean(predicted_market_result[scored] == actual_market_result[scored])
        )
      }
    }
    if (!nextgen_clean_mode && (nrow(score_lookup) == 0 || all(is.na(score_lookup$model_win_pct)))) {
      score_lookup <- historical_nextgen_model_scores(market) %>%
        filter(framework == meta$framework, family == meta$family) %>%
        select(projection_col, model_result_col, model_picks, model_win_pct)
    }

    base <- df %>%
      transmute(
        game_id = .data[["game_id"]],
        season = .data[["season"]],
        week = .data[["week"]],
        home_team = .data[["home_team"]],
        away_team = .data[["away_team"]],
        home_score = get_line(df, "home_score"),
        away_score = get_line(df, "away_score"),
        spread_line = get_line(df, "spread_line"),
        total_line = get_line(df, "total_line"),
        home_implied = get_line(df, "home_implied"),
        away_implied = get_line(df, "away_implied"),
        line = get_line(df, "line"),
        actual_market_result = get_line(df, "actual_market_result"),
        actual_push = if ("actual_push" %in% names(df)) as.logical(df[["actual_push"]]) else rep(FALSE, nrow(df))
      )
    base <- apply_backtest_lines(base, line_source)
    base <- apply_projection_adjustments(base, injury_source, apply_amortization)

    implied_only_team_total <- market %in% c("home_implied", "away_implied") &&
      "implied_team_scores" %in% projection_sources && !"direct" %in% projection_sources
    out <- map_dfr(cols, function(col) {
      model_score <- score_lookup %>% filter(projection_col == col) %>% dplyr::slice_head(n = 1)
      if (nrow(model_score) == 0) {
        model_result_col <- NA_character_
        model_picks <- NA_integer_
        model_win_pct <- NA_real_
      } else {
        model_result_col <- model_score$model_result_col
        model_picks <- model_score$model_picks
        model_win_pct <- model_score$model_win_pct
      }

      pred <- suppressWarnings(as.numeric(df[[col]]))
      if (market %in% c("spread", "straight_up")) {
        pred <- pred + base$spread_projection_adj
      } else if (market == "total") {
        pred <- pred + base$total_projection_adj
      } else if (market == "home_implied") {
        pred <- pred + base$home_score_projection_adj
      } else if (market == "away_implied") {
        pred <- pred + base$away_score_projection_adj
      }

      line <- nextgen_line_for_market(base, market)
      actual <- if (market %in% c("spread", "straight_up")) {
        base$home_score - base$away_score
      } else if (market == "total") {
        base$home_score + base$away_score
      } else if (market == "home_implied") {
        base$home_score
      } else {
        base$away_score
      }

      pick <- dplyr::case_when(pred > line ~ 1, pred < line ~ -1, TRUE ~ NA_real_)
      actual_side <- dplyr::case_when(
        !is.na(actual) & actual > line ~ 1,
        !is.na(actual) & actual < line ~ -1,
        !identical(line_source, "early") & is.na(actual) & !is.na(base$actual_market_result) & !base$actual_push & base$actual_market_result == 1 ~ 1,
        !identical(line_source, "early") & is.na(actual) & !is.na(base$actual_market_result) & !base$actual_push & base$actual_market_result == 0 ~ -1,
        TRUE ~ NA_real_
      )

      bind_cols(base %>% select(game_id, season, week, home_team, away_team, home_score, away_score, spread_line, total_line), tibble(
        framework = meta$framework,
        family = meta$family_label,
        file = meta$file,
        split = meta$sample,
        projection_col = col,
        projection_source = if (implied_only_team_total) "Implied from team scores" else nextgen_projection_source(col),
        projection = pred,
        market_line = line,
        actual = actual,
        pick = pick,
        actual_side = actual_side,
        correct = ifelse(!is.na(pick) & !is.na(actual_side), pick == actual_side, NA),
        model_result_col = model_result_col,
        model_picks = model_picks,
        model_win_pct = model_win_pct
      ))
    })

    out %>%
      filter(!is.na(projection), !is.na(market_line)) %>%
      filter((nextgen_clean_mode & (min_win_pct == 0 | as.integer(meta$season) == 2024L)) |
             (!is.na(model_win_pct) & model_win_pct >= min_win_pct))
  }

  bind_nextgen_family <- function(id, family_key) {
    nextgen_files_for_season <- reactive({
      req(input[[paste0(id, "_season")]])
      selected_season <- input[[paste0(id, "_season")]]
      frameworks <- input[[paste0(id, "_frameworks")]] %||% unique(nextgen_inventory$framework)
      nextgen_inventory %>%
        filter(
          framework %in% frameworks,
          family == family_key,
          sample == "test",
          if (identical(selected_season, "all")) season %in% nextgen_backtest_seasons else season == as.integer(selected_season)
        ) %>%
        select(path, file, season, framework, sample, family, family_label)
    })

    nextgen_future_files <- reactive({
      req(input[[paste0(id, "_future_season")]])
      selected_season <- input[[paste0(id, "_future_season")]]
      frameworks <- input[[paste0(id, "_frameworks")]] %||% unique(nextgen_inventory$framework)
      if (identical(selected_season, "none") || length(nextgen_future_seasons) == 0) {
        return(tibble(path = character(), file = character(), season = integer(), framework = character(), sample = character(), family = character(), family_label = character()))
      }
      nextgen_inventory %>%
        filter(
          framework %in% frameworks,
          family == family_key,
          sample == "val",
          if (identical(selected_season, "all")) season %in% nextgen_future_seasons else season == as.integer(selected_season)
        ) %>%
        select(path, file, season, framework, sample, family, family_label)
    })

    nextgen_family_summary <- reactive({
      req(input[[paste0(id, "_build")]] > 0)
      market <- input[[paste0(id, "_market")]] %||% "all"
      files <- nextgen_files_for_season()
      if (nrow(files) == 0) return(tibble())

      summary_rows <- pmap_dfr(files, function(path, file, season, framework, sample, family, family_label) {
        out <- detect_nextgen_cover_summary(read_nextgen_model_file(path))
        if (nrow(out) == 0) return(tibble())
        if (!identical(market, "all")) {
          score_market <- if (identical(market, "straight_up")) "spread" else market
          out <- filter(out, market == !!score_market)
        }
        if (nrow(out) == 0) return(tibble())
        mutate(out, Season = season, Framework = framework, File = file, Sample = sample, .before = 1)
      })

      if (nrow(summary_rows) == 0) return(tibble())

      summary_rows <- mutate(
        summary_rows,
        Market = market_labels[market] %||% market,
        WinPct = round(100 * win_pct, 1)
      )
      summary_rows <- select(
        summary_rows,
        Season,
        Framework,
        File,
        Sample,
        Market,
        Result = result_col,
        Projection = projection_col,
        Picks = picks,
        Wins = wins,
        Losses = losses,
        WinPct
      )
      arrange(summary_rows, Framework, desc(WinPct), desc(Picks), File, Result)
    })

    output[[paste0(id, "_status")]] <- renderText({
      req(input[[paste0(id, "_build")]] > 0)
      s <- nextgen_family_summary()
      f <- nextgen_files_for_season()
      paste(
        paste("Family:", next_gen_family_labels[[family_key]] %||% family_key),
        paste("Frameworks:", paste(input[[paste0(id, "_frameworks")]] %||% character(), collapse = ", ")),
        paste("Season:", input[[paste0(id, "_season")]]),
        paste("Market:", input[[paste0(id, "_market")]]),
        paste("Files included:", nrow(f)),
        paste("Summary rows:", nrow(s)),
        paste("Available next-gen frameworks:", paste(sort(unique(nextgen_inventory$framework)), collapse = ", ")),
        paste("Available next-gen seasons:", paste(sort(unique(nextgen_inventory$season)), collapse = ", ")),
        sep = "\n"
      )
    })

    output[[paste0(id, "_summary")]] <- renderPrint({
      if (is.null(input[[paste0(id, "_build")]]) || input[[paste0(id, "_build")]] <= 0) {
        return(invisible(NULL))
      }
      s <- nextgen_family_summary() %>% dplyr::slice_head(n = 80)
      if (nrow(s) == 0) {
        cat("No next-gen summary rows for this selection.\n")
        return(invisible(NULL))
      }
      print(as.data.frame(s), row.names = FALSE)
    })

    output[[paste0(id, "_download_summary")]] <- downloadHandler(
      filename = function() paste0(family_key, "_nextgen_summary_", input[[paste0(id, "_season")]], "_", Sys.Date(), ".csv"),
      content = function(file) write_csv(nextgen_family_summary(), file)
    )

    output[[paste0(id, "_future_preview")]] <- renderDT({
      req(input[[paste0(id, "_build")]] > 0)
      files <- nextgen_future_files()
      if (nrow(files) == 0) {
        return(datatable(tibble(Message = "No future next-gen projection files for this family/framework/season selection."), rownames = FALSE))
      }
      market <- input[[paste0(id, "_market")]] %||% "all"
      rows <- pmap_dfr(files, function(path, file, season, framework, sample, family, family_label) {
        df <- read_nextgen_model_file(path)
        cols <- if (identical(market, "all")) {
          dedupe_exact_prediction_cols(df, nextgen_prediction_cols(df))
        } else {
          nextgen_projection_columns_for_market(df, market)
        }
        cols <- cols[cols %in% names(df)]
        cols <- cols[vapply(df[cols], function(x) any(!is.na(x)), logical(1))]
        if (length(cols) == 0) return(tibble())
        keep <- unique(c("game_id", "season", "week", "home_team", "away_team", "spread_line", "total_line", "home_implied", "away_implied", "line", cols))
        keep <- keep[keep %in% names(df)]
        df %>%
          select(all_of(keep)) %>%
          mutate(File = file, Framework = framework, .before = 1)
      })
      if (nrow(rows) == 0) {
        return(datatable(tibble(Message = "No future next-gen projection columns for this selection."), rownames = FALSE))
      }
      rows <- rows %>%
        mutate(season = as.integer(season), week = as.integer(week))
      decimal_cols <- setdiff(names(rows)[vapply(rows, is.numeric, logical(1))], c("season", "week"))
      rows <- rows %>%
        mutate(across(all_of(decimal_cols), ~ ifelse(is.na(.x), NA_character_, sprintf("%.1f", .x))))
      datatable(
        rows,
        rownames = FALSE,
        filter = "top",
        options = list(
          dom = '<"top"lfrip>t<"bottom"lfrip>',
          pageLength = 25,
          lengthMenu = c(10, 25, 50, 100),
          scrollX = TRUE,
          autoWidth = FALSE,
          columnDefs = list(
            list(targets = 2, width = "190px", className = "dt-nowrap")
          )
        )
      )
    })
  }

  bind_nextgen_family("ng_elasticnet", "elastic_net_lasso")
  bind_nextgen_family("ng_weightedlinear", "weighted_linear_regression")
  bind_nextgen_family("ng_decisiontree", "decision_tree_rpart")
  bind_nextgen_family("ng_randomforest", "random_forest_ranger")
  bind_nextgen_family("ng_gbm", "gbm_boosted_trees")
  bind_nextgen_family("ng_xgboost", "xgboost_regression")

  historical_model_scores <- function(market, cutoff_season = Inf) {
    score_market <- if (identical(market, "straight_up")) {
      "spread"
    } else if (market %in% c("home_implied", "away_implied")) {
      c("team_implied", "opp_implied")
    } else {
      market
    }
    selected <- inventory %>% filter(season %in% backtest_seasons, season < cutoff_season)
    rows <- pmap_dfr(selected, function(path, file, season, family, family_label, split) {
      detect_cover_summary(read_model_file(path), split) %>%
        filter(!is.na(projection_col)) %>%
        mutate(
          family = family,
          family_label = family_label,
          split = split,
          file = file,
          season = season,
          .before = 1
        )
    })
    if (nrow(rows) == 0) return(tibble())
    if (!identical(score_market, "all")) rows <- rows %>% filter(market %in% score_market)
    rows %>%
      group_by(family, family_label, split, market, projection_col) %>%
      summarise(
        model_result_col = first(result_col),
        model_picks = sum(picks, na.rm = TRUE),
        model_wins = sum(wins, na.rm = TRUE),
        model_losses = sum(losses, na.rm = TRUE),
        model_win_pct = ifelse(model_picks > 0, model_wins / model_picks, NA_real_),
        .groups = "drop"
      )
  }

  long_predictions_for_file <- function(meta, market, min_win_pct = 0.40, line_source = "closing", injury_source = "apply", apply_amortization = TRUE) {
    df <- read_model_file(meta$path)
    cols <- projection_columns_for_market(df, market)
    if (length(cols) == 0) return(tibble())

    score_season <- suppressWarnings(as.integer(meta$season %||% NA_integer_))
    target_family <- meta$family[[1L]]
    target_split <- meta$split[[1L]]
    historical_score_lookup <- function(cutoff_season) {
      scored <- historical_model_scores(market, cutoff_season = cutoff_season)
      if (nrow(scored) == 0L) {
        return(tibble(
          projection_col = character(), model_result_col = character(),
          model_picks = integer(), model_win_pct = double()
        ))
      }
      scored %>%
        filter(.data$family == .env$target_family, .data$split == .env$target_split) %>%
        select(projection_col, model_result_col, model_picks, model_win_pct)
    }
    score_market <- if (identical(market, "straight_up")) {
      "spread"
    } else if (market %in% c("home_implied", "away_implied")) {
      c("team_implied", "opp_implied")
    } else {
      market
    }
    # A 2026 row must not select/weight its model using outcomes from the
    # same 2026 prediction file, even when the model fit itself is frozen.
    if (is.finite(score_season) && score_season >= 2026L) {
      score_lookup <- historical_score_lookup(score_season)
    } else {
      score_lookup <- detect_cover_summary(df, target_split)
      if (!identical(score_market, "all")) score_lookup <- filter(score_lookup, market %in% score_market)
      score_lookup <- score_lookup %>%
        filter(!is.na(projection_col)) %>%
        select(projection_col, model_result_col = result_col, model_picks = picks, model_win_pct = win_pct)
    }
    if (nrow(score_lookup) == 0 || all(is.na(score_lookup$model_win_pct))) {
      score_lookup <- historical_score_lookup(if (is.finite(score_season)) score_season else Inf)
    }

    base <- df %>%
      transmute(
        game_id = .data[["game_id"]],
        season = .data[["season"]],
        week = .data[["week"]],
        home_team = .data[["home_team"]],
        away_team = .data[["away_team"]],
        home_score = get_line(df, "home_score"),
        away_score = get_line(df, "away_score"),
        spread_line = get_line(df, "spread_line"),
        total_line = get_line(df, "total_line")
      )
    base <- apply_backtest_lines(base, line_source)
    base <- apply_projection_adjustments(base, injury_source, apply_amortization)

    out <- map_dfr(cols, function(col) {
      model_score <- score_lookup %>% filter(projection_col == col) %>% dplyr::slice_head(n = 1)
      if (nrow(model_score) == 0) {
        model_result_col <- NA_character_
        model_picks <- NA_integer_
        model_win_pct <- NA_real_
      } else {
        model_result_col <- model_score$model_result_col
        model_picks <- model_score$model_picks
        model_win_pct <- model_score$model_win_pct
      }

      raw <- suppressWarnings(as.numeric(df[[col]]))
      split <- meta$split
      pred <- raw
      if (market %in% c("spread", "straight_up") && str_detect(split, "^away")) pred <- -pred
      if (market == "home_implied" && str_detect(split, "^away") && str_detect(col, "^(Score_|Score$|Score_final|ImpliedTeamScored)")) pred <- NA_real_
      if (market == "home_implied" && str_detect(split, "^home") && str_detect(col, "OppScore|ImpliedOppScored")) pred <- NA_real_
      if (market == "away_implied" && str_detect(split, "^home") && str_detect(col, "^(Score_|Score$|Score_final|ImpliedTeamScored)")) pred <- NA_real_
      if (market == "away_implied" && str_detect(split, "^away") && str_detect(col, "OppScore|ImpliedOppScored")) pred <- NA_real_
      if (market %in% c("spread", "straight_up")) {
        pred <- pred + base$spread_projection_adj
      } else if (market == "total") {
        pred <- pred + base$total_projection_adj
      } else if (market == "home_implied") {
        pred <- pred + base$home_score_projection_adj
      } else if (market == "away_implied") {
        pred <- pred + base$away_score_projection_adj
      }

      line <- if (market == "spread") {
        base$spread_line
      } else if (market == "straight_up") {
        rep(0, nrow(base))
      } else if (market == "total") {
        base$total_line
      } else if (market == "home_implied") {
        (base$total_line + base$spread_line) / 2
      } else {
        (base$total_line - base$spread_line) / 2
      }

      actual <- if (market %in% c("spread", "straight_up")) {
        base$home_score - base$away_score
      } else if (market == "total") {
        base$home_score + base$away_score
      } else if (market == "home_implied") {
        base$home_score
      } else {
        base$away_score
      }

      pick <- dplyr::case_when(pred > line ~ 1, pred < line ~ -1, TRUE ~ NA_real_)
      actual_side <- dplyr::case_when(actual > line ~ 1, actual < line ~ -1, TRUE ~ NA_real_)

      bind_cols(base, tibble(
        family = meta$family_label,
        file = meta$file,
        split = meta$split,
        projection_col = col,
        projection = pred,
        market_line = line,
        actual = actual,
        pick = pick,
        actual_side = actual_side,
        correct = ifelse(!is.na(pick) & !is.na(actual_side), pick == actual_side, NA),
        model_result_col = model_result_col,
        model_picks = model_picks,
        model_win_pct = model_win_pct
      ))
    })

    out %>%
      filter(!is.na(projection), !is.na(market_line)) %>%
      filter(!is.na(model_win_pct), model_win_pct >= min_win_pct)
  }

  consensus_rows <- reactiveVal(tibble())

  build_consensus_rows <- function() {
    consensus_status("Building consensus...")
    families <- input$cons_families %||% default_legacy_families
    markets <- dashboard_market_keys
    line_source <- input$cons_line_source %||% default_live_line_source
    injury_source <- input$cons_injury_source %||% "apply"
    apply_amortization <- isTRUE(input$cons_apply_amortization)
    min_agree <- (input$cons_agree %||% default_source_agreement) / 100
    withProgress(message = "Building consensus, please wait...", value = 0, {
      selected_seasons <- unique(c(as.integer(input$cons_seasons %||% integer()), as.integer(input$cons_future_seasons %||% integer())))
      if (length(selected_seasons) == 0 || all(is.na(selected_seasons))) {
        consensus_status("No seasons selected.")
        return(tibble())
      }
      selected <- inventory %>%
        filter(family %in% families, season %in% selected_seasons)
      if (nrow(selected) == 0) {
        consensus_status("No model files matched the selected families and seasons.")
        return(tibble())
      }

      incProgress(0.2, detail = "Collecting model projections")
      long <- purrr::map_dfr(markets, function(market) {
        min_win <- if (identical(market, "straight_up")) 0 else (input$cons_min_win %||% default_consensus_win_rate) / 100
        pmap_dfr(selected, function(path, file, season, family, family_label, split) {
          long_predictions_for_file(
            tibble(path = path, file = file, season = season, family = family, family_label = family_label, split = split),
            market,
            min_win,
            line_source,
            injury_source,
            apply_amortization
          )
        }) %>%
          mutate(market = .env$market)
      })

      if (nrow(long) == 0) {
        consensus_status("No projections passed the current selections.")
        return(tibble())
      }

      # Do not let duplicated legacy home/away exports or XGBoost aliases count
      # as separate votes. Home/away team-score markets remain distinct.
      long <- long %>%
        mutate(
          .signal_key = case_when(
            market %in% c("spread", "straight_up") & projection_col == "ImpliedScoreDiff_xgb" ~ "ScoreDiff_xgb_score",
            market %in% c("spread", "straight_up", "total") ~ projection_col,
            TRUE ~ paste(file, projection_col, sep = "::")
          ),
          .home_first = !str_detect(split, "^home")
        ) %>%
        arrange(.home_first) %>%
        group_by(game_id, season, week, market, family, .signal_key) %>%
        slice_head(n = 1) %>%
        ungroup() %>%
        select(-.signal_key, -.home_first)

      incProgress(0.7, detail = "Averaging model signals")
      rows <- long %>%
        group_by(game_id, season, week, home_team, away_team, market) %>%
        summarise(
          projections = n(),
          models_used = n_distinct(paste(file, projection_col, sep = "::")),
          avg_projection = mean(projection, na.rm = TRUE),
          market_line = first_non_na(market_line),
          spread_line = first_non_na(spread_line),
          total_line = first_non_na(total_line),
          avg_edge = ifelse(is.na(market_line), NA_real_, avg_projection - market_line),
          agree_pct = ensemble_vote_agreement(pick),
          consensus_pick = ifelse(
            ensemble_majority_pick(pick, avg_projection, market_line) > 0,
            ifelse(first(market) %in% c("spread", "straight_up"), "Home", "Over"),
            ifelse(first(market) %in% c("spread", "straight_up"), "Away", "Under")
          ),
          actual_side = first_non_na(actual_side),
          actual_result = first_non_na(actual),
          correct = ifelse(!is.na(actual_side), ifelse(consensus_pick %in% c("Home", "Over"), 1, -1) == actual_side, NA),
          .groups = "drop"
        ) %>%
        filter(is.na(agree_pct) | agree_pct >= min_agree) %>%
        arrange(market, season, week, game_id)
      consensus_status(paste0("Complete. Built ", nrow(rows), " consensus rows across ", length(markets), " markets from ", nrow(selected), " model files. Use the Market dropdown to view one market at a time."))
      rows
    })
  }

  observeEvent(input$cons_run, {
    rows <- tryCatch(
      build_consensus_rows(),
      error = function(e) {
        consensus_status(paste("Consensus build error:", conditionMessage(e)))
        tibble()
      }
    )
    consensus_rows(rows)
  }, ignoreInit = TRUE, priority = 100)

  observeEvent(input$cons_run_top, {
    rows <- tryCatch(
      build_consensus_rows(),
      error = function(e) {
        consensus_status(paste("Consensus build error:", conditionMessage(e)))
        tibble()
      }
    )
    consensus_rows(rows)
  }, ignoreInit = TRUE, priority = 100)

  nextgen_selected_inventory <- reactive({
    selected_groups <- purrr::pmap(nextgen_vote_groups, function(id, label, framework, source, enabled) {
      use_group <- input[[paste0(id, "_enabled")]]
      families <- input[[paste0(id, "_families")]]
      if (is.null(use_group)) {
        use_group <- enabled
        families <- nextgen_default_families(id)
      }
      if (!isTRUE(use_group)) families <- character()
      tibble(framework = rep(framework, length(families)),
             family = as.character(families), source = rep(source, length(families)))
    })
    sources <- bind_rows(selected_groups) %>%
      group_by(framework, family) %>%
      summarise(projection_sources = list(source), .groups = "drop")
    inner_join(nextgen_inventory, sources, by = c("framework", "family"))
  })

  build_nextgen_consensus_rows <- function() {
    nextgen_consensus_status("Building next-gen consensus...")
    if (!nextgen_data_available) {
      nextgen_consensus_status("Next-gen prepared data is missing. Run prepare_data_nextgen.R and deploy the nextgen RDS files.")
      return(tibble())
    }
    markets <- dashboard_market_keys
    line_source <- input$ng_cons_line_source %||% default_live_line_source
    injury_source <- input$ng_cons_injury_source %||% "apply"
    apply_amortization <- isTRUE(input$ng_cons_apply_amortization)
    min_agree <- (input$ng_cons_agree %||% default_source_agreement) / 100

    withProgress(message = "Building next-gen consensus, please wait...", value = 0, {
      selected_seasons <- unique(c(as.integer(input$ng_cons_seasons %||% integer()), as.integer(input$ng_cons_future_seasons %||% integer())))
      if (length(selected_seasons) == 0 || all(is.na(selected_seasons))) {
        nextgen_consensus_status("No seasons selected.")
        return(tibble())
      }
      selected <- nextgen_selected_inventory() %>% filter(season %in% selected_seasons)
      if (nrow(selected) == 0) {
        nextgen_consensus_status("No next-gen model files matched the selected frameworks, families, and seasons.")
        return(tibble())
      }

      incProgress(0.2, detail = "Collecting next-gen model projections")
      long <- purrr::map_dfr(markets, function(market) {
        min_win <- if (identical(market, "straight_up")) 0 else (input$ng_cons_min_win %||% default_nextgen_win_rate) / 100
        pmap_dfr(selected, function(path, file, season, framework, sample, family, family_label, projection_sources) {
          long_nextgen_predictions_for_file(
            tibble(path = path, file = file, season = season, framework = framework, sample = sample, family = family, family_label = family_label),
            market,
            min_win,
            line_source,
            injury_source,
            apply_amortization,
            projection_sources
          )
        }) %>%
          mutate(market = .env$market)
      })

      if (nrow(long) == 0) {
        nextgen_consensus_status("No next-gen projections passed the current selections.")
        return(tibble())
      }

      incProgress(0.7, detail = "Averaging next-gen model signals")
      rows <- long %>%
        group_by(game_id, season, week, home_team, away_team, market) %>%
        summarise(
          projections = n(),
          models_used = n_distinct(paste(file, projection_col, sep = "::")),
          frameworks_used = paste(sort(unique(framework)), collapse = ", "),
          projection_sources_used = paste(sort(unique(projection_source)), collapse = ", "),
          direct_models_used = n_distinct(paste(file[projection_source == "Direct model projection"], projection_col[projection_source == "Direct model projection"], sep = "::")),
          implied_models_used = n_distinct(paste(file[projection_source == "Implied from team scores"], projection_col[projection_source == "Implied from team scores"], sep = "::")),
          avg_projection = mean(projection, na.rm = TRUE),
          market_line = first_non_na(market_line),
          spread_line = first_non_na(spread_line),
          total_line = first_non_na(total_line),
          avg_edge = ifelse(is.na(market_line), NA_real_, avg_projection - market_line),
          agree_pct = ensemble_vote_agreement(pick),
          consensus_pick = ifelse(
            ensemble_majority_pick(pick, avg_projection, market_line) > 0,
            ifelse(first(market) %in% c("spread", "straight_up"), "Home", "Over"),
            ifelse(first(market) %in% c("spread", "straight_up"), "Away", "Under")
          ),
          actual_side = first_non_na(actual_side),
          actual_result = first_non_na(actual),
          correct = ifelse(!is.na(actual_side), ifelse(consensus_pick %in% c("Home", "Over"), 1, -1) == actual_side, NA),
          .groups = "drop"
        ) %>%
        filter(is.na(agree_pct) | agree_pct >= min_agree) %>%
        arrange(market, season, week, game_id)
      if (nextgen_clean_mode) {
        rows <- rows %>% mutate(
          forecast_version = "clean_refit",
          selection_context = if_else(
            season < max(nextgen_inventory$season) | !is.na(actual_result),
            "retrospective_review", "unsettled_at_export"
          )
        )
      }
      nextgen_consensus_status(paste0(
        "Complete. Built ", nrow(rows), " next-gen consensus rows across ", length(markets), " markets from ", nrow(selected),
        " model files. Use the Market dropdown to view one market at a time."
      ))
      rows
    })
  }

  observeEvent(input$ng_cons_run, {
    rows <- tryCatch(
      build_nextgen_consensus_rows(),
      error = function(e) {
        nextgen_consensus_status(paste("Next-gen consensus build error:", conditionMessage(e)))
        tibble()
      }
    )
    nextgen_consensus_rows(rows)
  }, ignoreInit = TRUE, priority = 100)

  observeEvent(input$ng_cons_run_top, {
    rows <- tryCatch(
      build_nextgen_consensus_rows(),
      error = function(e) {
        nextgen_consensus_status(paste("Next-gen consensus build error:", conditionMessage(e)))
        tibble()
      }
    )
    nextgen_consensus_rows(rows)
  }, ignoreInit = TRUE, priority = 100)

  market_line_is_consistent <- function(rows) {
    if (nrow(rows) == 0) return(rep(TRUE, 0))
    close_enough <- function(a, b) is.na(a) | is.na(b) | abs(a - b) < 0.001
    expected_home_implied <- ifelse(!is.na(rows$total_line) & !is.na(rows$spread_line), (rows$total_line + rows$spread_line) / 2, NA_real_)
    expected_away_implied <- ifelse(!is.na(rows$total_line) & !is.na(rows$spread_line), (rows$total_line - rows$spread_line) / 2, NA_real_)
    case_when(
      rows$market == "spread" ~ close_enough(rows$market_line, rows$spread_line),
      rows$market == "straight_up" ~ is.na(rows$market_line) | abs(rows$market_line) < 0.001,
      rows$market == "total" ~ close_enough(rows$market_line, rows$total_line),
      rows$market == "home_implied" ~ close_enough(rows$market_line, expected_home_implied),
      rows$market == "away_implied" ~ close_enough(rows$market_line, expected_away_implied),
      TRUE ~ TRUE
    )
  }

  aggregate_circa_model_rows <- function(long, source_label, min_agree) {
    if (nrow(long) == 0) return(tibble())
    long %>%
      mutate(
        circa_vote = case_when(
          projection > circa_market_line ~ 1,
          projection < circa_market_line ~ -1,
          TRUE ~ NA_real_
        )
      ) %>%
      group_by(
        game_id, season, week, home_team, away_team,
        circa_away_line, circa_home_line, circa_market_line
      ) %>%
      summarise(
        projections = n(),
        models_used = n_distinct(paste(file, projection_col, sep = "::")),
        avg_projection = mean(projection, na.rm = TRUE),
        current_market_line = first_non_na(market_line),
        positive_votes = sum(circa_vote == 1, na.rm = TRUE),
        negative_votes = sum(circa_vote == -1, na.rm = TRUE),
        vote_count = sum(!is.na(circa_vote)),
        agree_pct = ifelse(
          all(is.na(circa_vote)),
          NA_real_,
          max(mean(circa_vote == 1, na.rm = TRUE), mean(circa_vote == -1, na.rm = TRUE))
        ),
        .groups = "drop"
      ) %>%
      mutate(
        source = source_label,
        source_pick = case_when(
          vote_count == 0 ~ NA_character_,
          positive_votes > negative_votes ~ "Home",
          negative_votes > positive_votes ~ "Away",
          avg_projection > circa_market_line ~ "Home",
          avg_projection < circa_market_line ~ "Away",
          TRUE ~ NA_character_
        )
      ) %>%
      select(-positive_votes, -negative_votes, -vote_count) %>%
      filter(is.na(agree_pct) | agree_pct >= min_agree)
  }

  build_circa_legacy_source <- function(lines, include_all = FALSE) {
    families <- input$cons_families %||% names(family_labels)
    seasons <- unique(as.integer(lines$season))
    selected <- inventory %>% filter(family %in% families, season %in% seasons)
    if (nrow(selected) == 0) return(tibble())
    min_win <- if (include_all) 0 else (input$cons_min_win %||% default_consensus_win_rate) / 100
    long <- pmap_dfr(selected, function(path, file, season, family, family_label, split) {
      long_predictions_for_file(
        tibble(path = path, file = file, season = season, family = family, family_label = family_label, split = split),
        "spread",
        min_win,
        input$cons_line_source %||% default_live_line_source,
        input$cons_injury_source %||% "apply",
        isTRUE(input$cons_apply_amortization)
      )
    }) %>%
      inner_join(
        lines %>% select(game_id, circa_away_line, circa_home_line),
        by = "game_id"
      ) %>%
      mutate(
        circa_market_line = -circa_home_line,
        .signal_key = case_when(
          projection_col == "ImpliedScoreDiff_xgb" ~ "ScoreDiff_xgb_score",
          TRUE ~ projection_col
        ),
        .home_first = !str_detect(split, "^home")
      ) %>%
      arrange(.home_first) %>%
      group_by(game_id, season, week, family, .signal_key) %>%
      slice_head(n = 1) %>%
      ungroup() %>%
      select(-.signal_key, -.home_first)
    aggregate_circa_model_rows(long, "Legacy",
                               if (include_all) 0 else (input$cons_agree %||% default_source_agreement) / 100)
  }

  build_circa_nextgen_source <- function(lines, include_all = FALSE) {
    if (!nextgen_data_available) return(tibble())
    seasons <- unique(as.integer(lines$season))
    selected <- nextgen_selected_inventory() %>% filter(season %in% seasons)
    if (nrow(selected) == 0) return(tibble())
    min_win <- if (include_all) 0 else (input$ng_cons_min_win %||% default_nextgen_win_rate) / 100
    long <- pmap_dfr(selected, function(path, file, season, framework, sample, family, family_label, projection_sources) {
      long_nextgen_predictions_for_file(
        tibble(path = path, file = file, season = season, framework = framework, sample = sample, family = family, family_label = family_label),
        "spread",
        min_win,
        input$ng_cons_line_source %||% default_live_line_source,
        input$ng_cons_injury_source %||% "apply",
        isTRUE(input$ng_cons_apply_amortization),
        projection_sources
      )
    })
    if (!nrow(long)) return(tibble())
    long <- long %>%
      inner_join(
        lines %>% select(game_id, circa_away_line, circa_home_line),
        by = "game_id"
      ) %>%
      mutate(circa_market_line = -circa_home_line)
    aggregate_circa_model_rows(long, "Next-gen",
                               if (include_all) 0 else (input$ng_cons_agree %||% default_source_agreement) / 100)
  }

  combine_circa_sources <- function(source_rows, selected_source, include_all = FALSE) {
    if (nrow(source_rows) == 0) return(tibble())
    if (!identical(selected_source, "combined")) {
      return(source_rows %>%
        transmute(
          game_id, season, week, home_team, away_team,
          circa_away_line, circa_home_line, circa_market_line,
          projections, models_used, sources_used = source,
          sources_used_count = 1L,
          avg_projection, current_market_line, agree_pct,
          consensus_pick = source_pick
        ))
    }

    required <- input$overall_cons_sources %||% c("legacy", "next_gen")
    required_labels <- c(if ("legacy" %in% required) "Legacy", if ("next_gen" %in% required) "Next-gen")
    require_all <- !include_all && isTRUE(input$overall_cons_require_all_sources %||% TRUE)
    min_agree <- if (include_all) 0 else (input$overall_cons_agree %||% 50) / 100
    source_rows %>%
      filter(source %in% required_labels) %>%
      mutate(source_vote = case_when(source_pick == "Home" ~ 1, source_pick == "Away" ~ -1, TRUE ~ NA_real_)) %>%
      group_by(
        game_id, season, week, home_team, away_team,
        circa_away_line, circa_home_line, circa_market_line
      ) %>%
      summarise(
        projections = sum(projections, na.rm = TRUE),
        models_used = sum(models_used, na.rm = TRUE),
        sources_used = paste(sort(unique(source)), collapse = ", "),
        sources_used_count = n_distinct(source),
        avg_projection = mean(avg_projection, na.rm = TRUE),
        current_market_line = first_non_na(current_market_line),
        positive_votes = sum(source_vote == 1, na.rm = TRUE),
        negative_votes = sum(source_vote == -1, na.rm = TRUE),
        vote_count = sum(!is.na(source_vote)),
        agree_pct = ifelse(
          all(is.na(source_vote)),
          NA_real_,
          max(mean(source_vote == 1, na.rm = TRUE), mean(source_vote == -1, na.rm = TRUE))
        ),
        .groups = "drop"
      ) %>%
      mutate(
        consensus_pick = case_when(
          vote_count == 0 ~ NA_character_,
          positive_votes > negative_votes ~ "Home",
          negative_votes > positive_votes ~ "Away",
          avg_projection > circa_market_line ~ "Home",
          avg_projection < circa_market_line ~ "Away",
          TRUE ~ NA_character_
        )
      ) %>%
      select(-positive_votes, -negative_votes, -vote_count) %>%
      filter(!require_all | sources_used_count == length(required_labels)) %>%
      filter(is.na(agree_pct) | agree_pct >= min_agree)
  }

  build_poolhost_tiebreakers <- function(lines, selected_source) {
    monday <- poolhost_schedule %>%
      filter(.data$season == first(lines$season), .data$week == first(lines$week),
             .data$weekday == 1L) %>%
      semi_join(lines, by = "game_id") %>%
      arrange(game_date, game_id)
    if (!nrow(monday)) return(tibble())

    required <- if (identical(selected_source, "combined")) {
      input$overall_cons_sources %||% c("legacy", "next_gen")
    } else selected_source
    long <- tibble()
    if ("legacy" %in% required) {
      families <- input$cons_families %||% names(family_labels)
      selected <- inventory %>%
        filter(family %in% families, season == first(lines$season))
      legacy <- pmap_dfr(selected, function(path, file, season, family, family_label, split) {
        long_predictions_for_file(
          tibble(path = path, file = file, season = season, family = family,
                 family_label = family_label, split = split),
          "total", 0, input$cons_line_source %||% default_live_line_source,
          input$cons_injury_source %||% "apply",
          isTRUE(input$cons_apply_amortization)
        )
      }) %>%
        semi_join(monday, by = "game_id") %>%
        mutate(source = "Legacy", home_first = !str_detect(split, "^home")) %>%
        arrange(home_first) %>%
        group_by(game_id, family, projection_col) %>%
        slice_head(n = 1) %>%
        ungroup() %>%
        select(-home_first)
      long <- bind_rows(long, legacy)
    }
    if ("next_gen" %in% required && nextgen_data_available) {
      selected <- nextgen_selected_inventory() %>% filter(season == first(lines$season))
      nextgen <- pmap_dfr(selected, function(path, file, season, framework, sample,
                                             family, family_label, projection_sources) {
        long_nextgen_predictions_for_file(
          tibble(path = path, file = file, season = season, framework = framework,
                 sample = sample, family = family, family_label = family_label),
          "total", 0, input$ng_cons_line_source %||% default_live_line_source,
          input$ng_cons_injury_source %||% "apply",
          isTRUE(input$ng_cons_apply_amortization),
          projection_sources
        )
      })
      if (nrow(nextgen)) {
        long <- bind_rows(long, nextgen %>%
          semi_join(monday, by = "game_id") %>%
          mutate(source = "Next-gen"))
      }
    }
    if (!nrow(long)) stop("Total-score projections are missing for the selected model groups.")
    source_means <- long %>%
      filter(is.finite(projection)) %>%
      group_by(game_id, source) %>%
      summarise(source_total = mean(projection), .groups = "drop")
    totals <- source_means %>%
      group_by(game_id) %>%
      summarise(projected_total = mean(source_total), .groups = "drop")
    if (!setequal(monday$game_id, totals$game_id)) {
      stop("Total-score projections are missing for: ",
           paste(setdiff(monday$game_id, totals$game_id), collapse = ", "), ".")
    }
    monday %>%
      left_join(totals, by = "game_id") %>%
      mutate(tiebreaker_entry = as.integer(round(projected_total)))
  }

  set_circa_lines <- function(rows, source_note) {
    removeNotification("circa-import-error")
    circa_lines_state(rows)
    circa_results_state(tibble())
    circa_source_url_state(source_note)
    circa_status_state(paste0(
      "Loaded ", nrow(rows), " Circa matchups for ", first(rows$season),
      " Week ", first(rows$week), ". Click Build Circa dashboard."
    ))
  }

  reject_circa_lines <- function(message) {
    circa_lines_state(tibble())
    circa_results_state(tibble())
    circa_source_url_state("")
    circa_status_state(message)
    showNotification(message, type = "error", duration = NULL, id = "circa-import-error")
  }

  observeEvent(list(input$dashboard_season, input$dashboard_week), {
    season <- suppressWarnings(as.integer(input$dashboard_season))
    week <- suppressWarnings(as.integer(input$dashboard_week))
    if (length(season) != 1 || length(week) != 1 || is.na(season) || is.na(week)) return()
    if (!identical(as.integer(input$circa_season), season)) updateNumericInput(session, "circa_season", value = season)
    if (!identical(as.integer(input$circa_week), week)) updateNumericInput(session, "circa_week", value = week)
  }, ignoreInit = TRUE)

  observeEvent(list(input$circa_season, input$circa_week), {
    season <- suppressWarnings(as.integer(input$circa_season))
    week <- suppressWarnings(as.integer(input$circa_week))
    if (length(season) != 1 || length(week) != 1 || is.na(season) || is.na(week)) return()
    loaded <- circa_lines_state()
    if (nrow(loaded) > 0 && all(loaded$season == season, loaded$week == week)) return()
    circa_lines_state(tibble())
    circa_results_state(tibble())
    circa_source_url_state("")
    bundled <- tryCatch(read_circa_bundled_lines(season, week), error = function(e) tibble())
    if (nrow(bundled) > 0) {
      set_circa_lines(bundled, paste("Bundled verified Week", week, "copy"))
    } else {
      removeNotification("circa-import-error")
      circa_status_state(paste0("Upload the official Circa PDF or CSV for ", season, " Week ", week, "."))
    }
  }, ignoreInit = FALSE)

  observeEvent(input$circa_lines_file, {
    req(input$circa_lines_file$datapath)
    circa_status_state("Reading the uploaded Circa sheet...")
    rows <- tryCatch(
      withProgress(
        message = "Reading Circa contest lines, please wait...",
        value = 0.5,
        load_circa_lines(
          input$circa_lines_file$datapath,
          input$circa_season %||% 2026L,
          input$circa_week %||% 1L,
          input$circa_lines_file$name
        )
      ),
      error = function(e) {
        reject_circa_lines(paste("Circa upload error:", conditionMessage(e)))
        NULL
      }
    )
    if (!is.null(rows)) {
      set_circa_lines(rows, paste("Manual upload:", input$circa_lines_file$name))
    }
  }, ignoreInit = TRUE)

  observeEvent(input$circa_use_default, {
    season <- input$circa_season %||% circa_active_season
    week <- input$circa_week %||% circa_active_week
    bundled <- tryCatch(read_circa_bundled_lines(season, week), error = function(e) tibble())
    if (nrow(bundled) == 0) {
      circa_status_state(paste0("No bundled Circa lines are available for ", season, " Week ", week, "."))
    } else {
      set_circa_lines(bundled, paste("Bundled verified Week", week, "copy"))
    }
  }, ignoreInit = TRUE)

  observeEvent(input$circa_build, {
    lines <- circa_lines_state()
    if (nrow(lines) == 0) {
      if (!str_detect(circa_status_state(), "error")) {
        circa_status_state(paste0("No Circa lines are loaded for ", input$circa_season, " Week ", input$circa_week, ". Upload the official PDF or CSV."))
      }
      showNotification(circa_status_state(), type = "error", duration = NULL, id = "circa-import-error")
      circa_results_state(tibble())
      return()
    }
    if (!all(lines$season == as.integer(input$circa_season), lines$week == as.integer(input$circa_week))) {
      circa_status_state("The loaded Circa sheet is for a different week. Upload the selected week's PDF or CSV.")
      circa_results_state(tibble())
      return()
    }
    selected_source <- input$circa_source %||% "combined"
    circa_status_state("Building Circa plays from the active model settings...")
    rows <- tryCatch(
      withProgress(message = "Building Circa dashboard, please wait...", value = 0, {
        required <- if (identical(selected_source, "combined")) input$overall_cons_sources %||% c("legacy", "next_gen") else selected_source
        incProgress(0.1, detail = "Applying the stale contest lines")
        source_rows <- bind_rows(
          if ("legacy" %in% required) build_circa_legacy_source(lines) else tibble(),
          if ("next_gen" %in% required) build_circa_nextgen_source(lines) else tibble()
        )
        incProgress(0.8, detail = "Ranking the contest sides")
        combine_circa_sources(source_rows, selected_source)
      }),
      error = function(e) {
        circa_status_state(paste("Circa dashboard error:", conditionMessage(e)))
        tibble()
      }
    )
    circa_results_state(rows)
    if (nrow(rows) > 0) {
      circa_status_state(paste0(
        "Complete. Ranked ", nrow(rows), " Circa sides from ",
        if (identical(selected_source, "combined")) "the selected consensus sources" else paste0("the ", selected_source, " consensus"),
        ". The top five are the shadow card."
      ))
    } else if (!str_detect(circa_status_state(), "error")) {
      circa_status_state("No Circa plays passed the active model and agreement settings.")
    }
  }, ignoreInit = TRUE)

  format_spread_price <- function(x) {
    rounded <- round(as.numeric(x), 1)
    magnitude <- sub("\\.0$", "", sprintf("%.1f", abs(rounded)))
    case_when(
      is.na(rounded) ~ "-",
      abs(rounded) < 0.001 ~ "PK",
      rounded > 0 ~ paste0("+", magnitude),
      TRUE ~ paste0("-", magnitude)
    )
  }

  circa_ranked_rows <- reactive({
    rows <- circa_results_state()
    if (nrow(rows) == 0) return(tibble())
    minimum_edge <- suppressWarnings(as.numeric(input$circa_min_edge %||% 0))
    if (!is.finite(minimum_edge)) minimum_edge <- 0
    current_threshold <- if (identical(input$circa_source %||% "combined", "combined")) suppressWarnings(as.numeric(input$overall_cons_min_edge %||% 2)) else 0
    rows %>%
      mutate(
        current_pick = case_when(
          avg_projection > current_market_line ~ "Home",
          avg_projection < current_market_line ~ "Away",
          TRUE ~ NA_character_
        ),
        current_signed_edge = avg_projection - current_market_line,
        current_edge = abs(current_signed_edge),
        circa_signed_edge = avg_projection - circa_market_line,
        circa_edge = abs(circa_signed_edge),
        circa_pick = case_when(circa_signed_edge > 0 ~ "Home", circa_signed_edge < 0 ~ "Away", TRUE ~ NA_character_),
        pick_team = ifelse(circa_pick == "Home", home_team, away_team),
        pick_line = ifelse(circa_pick == "Home", circa_home_line, circa_away_line),
        projected_line = ifelse(circa_pick == "Home", -avg_projection, avg_projection),
        current_pick_team = ifelse(current_pick == "Home", home_team, away_team),
        current_pick_line = ifelse(current_pick == "Home", -current_market_line, current_market_line),
        current_line_for_pick = ifelse(circa_pick == "Home", -current_market_line, current_market_line),
        line_difference = pick_line - current_line_for_pick,
        current_qualifies = !is.na(current_edge) & current_edge >= current_threshold,
        circa_qualifies = !is.na(circa_edge) & circa_edge >= minimum_edge,
        status = case_when(
          is.na(current_pick) ~ "Circa only",
          circa_pick != current_pick ~ "Side flips",
          circa_qualifies & !current_qualifies ~ "New at Circa",
          !circa_qualifies & current_qualifies ~ "Drops at Circa",
          circa_qualifies & current_qualifies ~ "Same side qualifies",
          TRUE ~ "Below threshold"
        )
      ) %>%
      filter(
        circa_qualifies,
        !is.na(circa_pick),
        !(isTRUE(input$circa_no_minus_3_5_favorites) & dplyr::near(pick_line, -3.5)),
        !(isTRUE(input$circa_no_minus_7_5_favorites) & dplyr::near(pick_line, -7.5)),
        !(isTRUE(input$circa_no_big_favorites %||% TRUE) & pick_line <= -10.5),
        !(isTRUE(input$circa_no_plus_2_5_underdogs) & dplyr::near(pick_line, 2.5)),
        !(isTRUE(input$circa_no_early_week_games) & game_id %in% early_week_game_ids)
      ) %>%
      arrange(desc(circa_edge), away_team, home_team) %>%
      mutate(rank = row_number())
  })

  circa_card_rows <- reactive({
    rows <- circa_ranked_rows()
    if (nrow(rows) == 0) return(rows)
    skipped <- input$circa_skip_matchups %||% character()
    rows %>% filter(!game_id %in% skipped) %>% mutate(rank = row_number())
  })

  circa_final_choices <- reactive(circa_card_rows() %>% slice_head(n = 8))
  observeEvent(circa_final_choices(), {
    choices <- circa_final_choices()
    if (!nrow(choices)) {
      updateCheckboxGroupInput(session, "circa_final_picks", choices = character(), selected = character())
      return()
    }
    labels <- sprintf("%s @ %s: %s %s (%.1f-point edge)",
      choices$away_team, choices$home_team, choices$pick_team,
      format_spread_price(choices$pick_line), choices$circa_edge)
    selected <- intersect(isolate(input$circa_final_picks) %||% character(), choices$game_id)
    if (!length(selected)) selected <- head(choices$game_id, 5)
    updateCheckboxGroupInput(session, "circa_final_picks",
      choices = stats::setNames(choices$game_id, labels), selected = selected)
  })

  circa_final_rows <- reactive({
    selected <- input$circa_final_picks %||% character()
    rows <- circa_card_rows()
    if (!nrow(rows)) return(rows)
    rows %>% filter(game_id %in% selected)
  })

  output$circa_final_status <- renderText({
    n <- nrow(circa_final_rows())
    if (n == 5L) "Five plays selected." else sprintf("Select exactly five plays (%d selected).", n)
  })

  output$circa_final_card <- renderDT({
    rows <- circa_final_rows()
    display <- if (!nrow(rows)) tibble(Message = "Select plays from the list above.") else format_circa_table(rows)
    datatable(display, rownames = FALSE, options = list(dom = "t", pageLength = 5, scrollX = TRUE))
  }, server = FALSE)

  # Weekly cards are small: send their rows with the render, avoiding a second
  # DataTables request that can fail while a card is rebuilt.
  format_circa_table <- function(rows) {
    if (nrow(rows) == 0) return(tibble(Message = "Build the Circa dashboard to rank the uploaded contest lines."))
    rows <- market_compare_rows(rows, "circa_pick", "pick_line", "projected_line")
    rows %>%
      transmute(
        Rank = rank,
        Matchup = paste(away_team, "@", home_team),
        Pick = paste(pick_team, format_spread_price(pick_line)),
        `Current market line` = paste(pick_team, format_spread_price(current_market_pick_line)),
        `Circa − current` = ifelse(is.na(contest_market_difference), "-", sprintf("%+.1f", contest_market_difference)),
        `Projected line` = paste(pick_team, format_spread_price(projected_line)),
        `Circa edge` = sprintf("%.1f", circa_edge),
        `Current market edge` = ifelse(is.na(current_market_edge), "-", sprintf("%+.1f", current_market_edge)),
        Agreement = ifelse(is.na(agree_pct), "-", paste0(sprintf("%.0f", 100 * agree_pct), "%")),
        Models = models_used
      )
  }

  output$circa_status <- renderText({
    source_note <- circa_source_url_state()
    paste0(circa_status_state(), if (nzchar(source_note)) paste0("\nSource: ", source_note) else "")
  })

  output$circa_status_notice <- renderUI({
    message <- circa_status_state()
    style <- if (str_detect(message, "error:")) "danger" else if (startsWith(message, "Complete.")) {
      "success"
    } else if (startsWith(message, "No Circa") || startsWith(message, "The loaded")) "warning" else "info"
    source_note <- circa_source_url_state()
    tags$div(class = paste("alert", paste0("alert-", style)), role = "status",
             `aria-live` = "polite", tags$strong(message),
             if (nzchar(source_note)) tags$div(paste("Source:", source_note)))
  })

  output$circa_lines_preview <- renderDT({
    rows <- circa_lines_state()
    if (nrow(rows) == 0) return(datatable(tibble(Message = "No Circa lines loaded."), rownames = FALSE))
    display <- rows %>%
      transmute(
        Season = season,
        Week = week,
        Matchup = paste(away_team, "@", home_team),
        Away = paste(away_team, format_spread_price(circa_away_line)),
        Home = paste(home_team, format_spread_price(circa_home_line))
      )
    datatable(display, rownames = FALSE, options = list(dom = "t", pageLength = nrow(display), scrollX = TRUE))
  })

  output$circa_top_five <- renderDT({
    datatable(
      format_circa_table(circa_card_rows() %>% slice_head(n = 5)),
      rownames = FALSE,
      options = list(dom = "t", pageLength = 5, scrollX = TRUE)
    )
  }, server = FALSE)

  output$circa_alternates <- renderDT({
    rows <- circa_card_rows() %>% slice(6:8)
    display <- if (nrow(rows) == 0) tibble(Message = "No additional eligible plays.") else format_circa_table(rows)
    datatable(display, rownames = FALSE, options = list(dom = "t", pageLength = 3, scrollX = TRUE))
  }, server = FALSE)

  output$circa_market_gaps <- renderDT({
    datatable(market_gap_display(circa_ranked_rows(), "circa_pick", "pick_line"),
              rownames = FALSE, options = list(dom = "t", pageLength = 7, scrollX = TRUE))
  }, server = FALSE)

  output$circa_all_plays <- renderDT({
    datatable(
      format_circa_table(circa_ranked_rows()),
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 16, lengthMenu = c(16, 32, 64), scrollX = TRUE)
    )
  }, server = FALSE)

  output$circa_download_top_five <- downloadHandler(
    filename = function() paste0("circa_shadow_card_", first(circa_lines_state()$season), "_week_", first(circa_lines_state()$week), ".csv"),
    content = function(file) {
      rows <- circa_card_rows() %>% slice_head(n = 5)
      req(nrow(rows) > 0)
      write_csv(rows, file)
    }
  )

  output$circa_download_final <- downloadHandler(
    filename = function() paste0("circa_final_card_", first(circa_lines_state()$season), "_week_", first(circa_lines_state()$week), ".csv"),
    content = function(file) {
      rows <- circa_final_rows()
      req(nrow(rows) == 5L)
      write_csv(rows, file)
    }
  )

  output$circa_download_all <- downloadHandler(
    filename = function() paste0("circa_all_plays_", first(circa_lines_state()$season), "_week_", first(circa_lines_state()$week), ".csv"),
    content = function(file) {
      rows <- circa_ranked_rows()
      req(nrow(rows) > 0)
      write_csv(rows, file)
    }
  )

  observeEvent(list(input$dashboard_season, input$dashboard_week), {
    season <- suppressWarnings(as.integer(input$dashboard_season))
    week <- suppressWarnings(as.integer(input$dashboard_week))
    if (length(season) != 1L || length(week) != 1L || is.na(season) || is.na(week)) return()
    if (!identical(as.integer(input$poolhost_season), season)) {
      updateNumericInput(session, "poolhost_season", value = season)
    }
    if (!identical(as.integer(input$poolhost_week), week)) {
      updateNumericInput(session, "poolhost_week", value = week)
    }
  }, ignoreInit = TRUE)

  observeEvent(list(input$poolhost_season, input$poolhost_week), {
    season <- suppressWarnings(as.integer(input$poolhost_season))
    week <- suppressWarnings(as.integer(input$poolhost_week))
    if (length(season) != 1L || length(week) != 1L || is.na(season) || is.na(week)) return()
    poolhost_results_state(tibble())
    poolhost_tiebreaker_state(tibble())
    bundled <- tryCatch(poolhost_read_bundled_lines(season, week), error = function(e) {
      poolhost_status_state(paste("PoolHost line error:", conditionMessage(e)))
      tibble()
    })
    poolhost_lines_state(bundled)
    if (nrow(bundled)) {
      poolhost_status_state(paste0("Loaded ", nrow(bundled), " PoolHost Week ", week,
                                   " spreads. Build weekly picks when ready."))
    } else if (!grepl("error", poolhost_status_state(), fixed = TRUE)) {
      poolhost_status_state("Paste the selected week's signed-in PoolHost pick sheet, then load its lines.")
    }
  }, ignoreInit = FALSE)

  observeEvent(input$poolhost_load_text, {
    season <- suppressWarnings(as.integer(input$poolhost_season))
    week <- suppressWarnings(as.integer(input$poolhost_week))
    rows <- tryCatch(
      poolhost_parse_pasted_lines(input$poolhost_paste %||% "", season, week),
      error = function(e) {
        poolhost_status_state(paste("PoolHost paste error:", conditionMessage(e)))
        NULL
      }
    )
    if (is.null(rows)) return()
    poolhost_lines_state(rows)
    poolhost_results_state(tibble())
    poolhost_tiebreaker_state(tibble())
    poolhost_status_state(paste0("Loaded and checked all ", nrow(rows),
                                 " PoolHost games for Week ", week, ". Build weekly picks when ready."))
  }, ignoreInit = TRUE)

  observeEvent(input$poolhost_source, {
    poolhost_results_state(tibble())
    poolhost_tiebreaker_state(tibble())
  }, ignoreInit = TRUE)

  observeEvent(input$poolhost_build, {
    lines <- poolhost_lines_state()
    if (!nrow(lines)) {
      poolhost_status_state("No PoolHost contest lines are loaded for the selected week.")
      poolhost_results_state(tibble())
      return()
    }
    result <- tryCatch(withProgress(message = "Building PoolHost picks...", value = 0, {
      selected_source <- input$poolhost_source %||% "combined"
      required <- if (identical(selected_source, "combined")) {
        input$overall_cons_sources %||% c("legacy", "next_gen")
      } else selected_source
      contest_lines <- lines %>%
        transmute(game_id, season, week, circa_away_line = -poolhost_home_line,
                  circa_home_line = poolhost_home_line)
      incProgress(0.1, detail = "Applying model projections to PoolHost lines")
      sources <- bind_rows(
        if ("legacy" %in% required) build_circa_legacy_source(contest_lines, include_all = TRUE) else tibble(),
        if ("next_gen" %in% required) build_circa_nextgen_source(contest_lines, include_all = TRUE) else tibble()
      )
      combined <- combine_circa_sources(sources, selected_source, include_all = TRUE)
      if (!setequal(combined$game_id, lines$game_id) || anyDuplicated(combined$game_id)) {
        stop("Consensus projections are missing for: ",
             paste(setdiff(lines$game_id, combined$game_id), collapse = ", "), ".")
      }
      incProgress(0.85, detail = "Checking every matchup")
      monday_totals <- build_poolhost_tiebreakers(lines, selected_source)
      picks <- lines %>%
        left_join(combined %>% select(game_id, avg_projection, current_market_line,
                                      agree_pct, models_used), by = "game_id") %>%
        mutate(
          poolhost_home_margin = -poolhost_home_line,
          signed_edge = avg_projection - poolhost_home_margin,
          pick_side = ifelse(signed_edge >= 0, "Home", "Away"),
          pick_team = ifelse(pick_side == "Home", home_team, away_team),
          poolhost_pick_line = ifelse(pick_side == "Home", poolhost_home_line, -poolhost_home_line),
          model_market_pick_line = ifelse(pick_side == "Home", -current_market_line, current_market_line),
          projected_pick_line = ifelse(pick_side == "Home", -avg_projection, avg_projection),
          line_difference = poolhost_pick_line - model_market_pick_line,
          edge = abs(signed_edge)
        )
      attr(picks, "monday_totals") <- monday_totals
      picks
    }), error = function(e) {
      poolhost_status_state(paste("PoolHost build error:", conditionMessage(e)))
      tibble()
    })
    if (nrow(result) && all(is.finite(result$avg_projection)) &&
        all(is.finite(result$current_market_line)) &&
        all(is.finite(result$poolhost_home_line))) {
      poolhost_results_state(result)
      poolhost_tiebreaker_state(attr(result, "monday_totals") %||% tibble())
      poolhost_status_state(paste0("Picks ready for all ", nrow(result),
                                   " eligible Week ", first(lines$week), " games."))
    } else {
      poolhost_results_state(tibble())
      poolhost_tiebreaker_state(tibble())
      if (nrow(result)) poolhost_status_state("A model or contest spread is missing; no incomplete pick sheet was shown.")
    }
  }, ignoreInit = TRUE)

  output$poolhost_status <- renderText(poolhost_status_state())
  output$poolhost_lines_preview <- renderDT({
    rows <- poolhost_lines_state()
    display <- if (!nrow(rows)) tibble(Message = "No PoolHost lines loaded for this week.") else
      rows %>% transmute(Matchup = paste(away_team, "@", home_team),
                         `PoolHost home spread` = format_spread_price(poolhost_home_line))
    datatable(display, rownames = FALSE, options = list(dom = "t", pageLength = max(1L, nrow(display))))
  })
  output$poolhost_picks <- renderDT({
    rows <- poolhost_results_state()
    display <- if (!nrow(rows)) tibble(Message = "Load lines and build the weekly picks.") else
      market_compare_rows(rows, "pick_side", "poolhost_pick_line", "projected_pick_line") %>% transmute(
        Matchup = paste(away_team, "@", home_team),
        Pick = paste(pick_team, format_spread_price(poolhost_pick_line)),
        `Current market line` = paste(pick_team, format_spread_price(current_market_pick_line)),
        `PoolHost − current` = ifelse(is.na(contest_market_difference), "-", sprintf("%+.1f", contest_market_difference)),
        `Projected line` = paste(pick_team, format_spread_price(projected_pick_line)),
        `PoolHost line` = paste(pick_team, format_spread_price(poolhost_pick_line)),
        `Current market edge` = ifelse(is.na(current_market_edge), "-", sprintf("%+.1f", current_market_edge)),
        Edge = sprintf("%.1f", edge),
        Agreement = paste0(sprintf("%.0f", 100 * agree_pct), "%"),
        Models = models_used
      )
    datatable(display, rownames = FALSE,
              options = list(dom = "t", pageLength = max(1L, nrow(display)), scrollX = TRUE))
  }, server = FALSE)

  output$poolhost_market_gaps <- renderDT({
    datatable(market_gap_display(poolhost_results_state(), "pick_side", "poolhost_pick_line"),
              rownames = FALSE, options = list(dom = "t", pageLength = 7, scrollX = TRUE))
  }, server = FALSE)
  output$poolhost_tiebreakers <- renderDT({
    rows <- poolhost_tiebreaker_state()
    display <- if (!nrow(rows)) {
      tibble(Message = "Build weekly picks to see Monday total-score projections.")
    } else {
      rows %>% transmute(
        Matchup = paste(away_team, "@", home_team),
        Date = format(game_date, "%a %b %d"),
        `Projected total` = sprintf("%.1f", projected_total),
        `Tiebreaker entry` = tiebreaker_entry
      )
    }
    datatable(display, rownames = FALSE,
              options = list(dom = "t", pageLength = max(1L, nrow(display))))
  })

  observeEvent(poolhost_lines_state(), {
    rows <- draftkings_lines_from_poolhost(poolhost_lines_state())
    dkp_lines_state(rows)
    dkp_results_state(tibble())
    if (nrow(rows)) {
      updateNumericInput(session, "dkp_season", value = first(rows$season))
      updateNumericInput(session, "dkp_week", value = first(rows$week))
      dkp_status_state(paste0("Loaded ", nrow(rows), " PoolHost Week ", first(rows$week),
                              " spreads as editable defaults. Verify against DraftKings before building."))
    } else {
      dkp_status_state("Load this week's PoolHost pick-sheet text on the PoolHost Picks tab, then edit the spreads here.")
    }
  }, ignoreInit = TRUE)

  observeEvent(list(input$dkp_season, input$dkp_week), {
    season <- suppressWarnings(as.integer(input$dkp_season))
    week <- suppressWarnings(as.integer(input$dkp_week))
    if (length(season) != 1L || length(week) != 1L || is.na(season) || is.na(week)) return()
    if (!identical(as.integer(input$poolhost_season), season)) {
      updateNumericInput(session, "poolhost_season", value = season)
    }
    if (!identical(as.integer(input$poolhost_week), week)) {
      updateNumericInput(session, "poolhost_week", value = week)
    }
    dkp_results_state(tibble())
  }, ignoreInit = TRUE)

  observeEvent(input$dkp_reset_poolhost, {
    rows <- poolhost_lines_state()
    if (!nrow(rows) || !all(rows$season == as.integer(input$dkp_season),
                             rows$week == as.integer(input$dkp_week))) {
      dkp_status_state("No PoolHost lines are loaded for the selected week. Load its pick sheet on PoolHost Picks first.")
      return()
    }
    dkp_lines_state(draftkings_lines_from_poolhost(rows))
    dkp_results_state(tibble())
    dkp_status_state("DraftKings spreads reset to the PoolHost starting values. Verify and edit them before building.")
  }, ignoreInit = TRUE)

  output$dkp_line_inputs <- renderUI({
    rows <- dkp_lines_state()
    if (!nrow(rows)) return(helpText("No lines loaded. Paste the current week's PoolHost sheet on the PoolHost Picks tab."))
    values <- seq(-30, 30, by = 0.5)
    choices <- stats::setNames(as.character(values), format_spread_price(values))
    tagList(lapply(seq_len(nrow(rows)), function(i) {
      row <- rows[i, , drop = FALSE]
      column(6, selectInput(
        paste0("dkp_line_", row$game_id),
        paste(row$away_team, "@", row$home_team, "— home spread"),
        choices = choices, selected = as.character(row$draftkings_home_line)
      ))
    }))
  })

  observeEvent(dkp_lines_state(), {
    rows <- dkp_lines_state()
    choices <- if (nrow(rows)) stats::setNames(rows$game_id,
                                               paste(rows$away_team, "@", rows$home_team)) else character()
    selected <- intersect(input$dkp_skip_matchups %||% character(),
                          if (nrow(rows)) rows$game_id else character())
    updateSelectizeInput(session, "dkp_skip_matchups", choices = choices, selected = selected)
  }, ignoreInit = FALSE)

  observeEvent(input$dkp_source, {
    dkp_results_state(tibble())
  }, ignoreInit = TRUE)

  observeEvent(input$dkp_build, {
    lines <- dkp_lines_state()
    if (!nrow(lines)) {
      dkp_status_state("Load the selected week's PoolHost lines before building DraftKings picks.")
      return()
    }
    built <- tryCatch(withProgress(message = "Building DraftKings picks...", value = 0, {
      if (!all(lines$season == as.integer(input$dkp_season),
               lines$week == as.integer(input$dkp_week))) {
        stop("Loaded lines are for a different week. Load the selected week's PoolHost sheet first.")
      }
      selected_lines <- vapply(lines$game_id, function(game_id) {
        value <- input[[paste0("dkp_line_", game_id)]]
        if (is.null(value) || length(value) != 1L) stop("A DraftKings line selector is not ready. Try Build again.")
        suppressWarnings(as.numeric(value))
      }, numeric(1))
      lines$draftkings_home_line <- unname(selected_lines)
      draftkings_validate_lines(lines)
      selected_source <- input$dkp_source %||% "combined"
      required <- if (identical(selected_source, "combined")) {
        input$overall_cons_sources %||% c("legacy", "next_gen")
      } else selected_source
      contest_lines <- lines %>%
        transmute(game_id, season, week, circa_away_line = -draftkings_home_line,
                  circa_home_line = draftkings_home_line)
      incProgress(0.15, detail = "Applying the edited contest lines")
      sources <- bind_rows(
        if ("legacy" %in% required) build_circa_legacy_source(contest_lines, include_all = TRUE) else tibble(),
        if ("next_gen" %in% required) build_circa_nextgen_source(contest_lines, include_all = TRUE) else tibble()
      )
      combined <- combine_circa_sources(sources, selected_source, include_all = TRUE)
      if (!setequal(combined$game_id, lines$game_id) || anyDuplicated(combined$game_id) ||
          any(!is.finite(combined$avg_projection))) {
        stop("Consensus projections are missing or invalid for: ",
             paste(setdiff(lines$game_id, combined$game_id), collapse = ", "), ".")
      }
      incProgress(0.85, detail = "Ranking picks and alternatives")
      list(lines = lines, results = combined)
    }), error = function(e) {
      dkp_status_state(paste("DraftKings build error:", conditionMessage(e)))
      NULL
    })
    if (is.null(built)) {
      dkp_results_state(tibble())
      return()
    }
    dkp_lines_state(built$lines)
    dkp_results_state(built$results)
    dkp_status_state(paste0("Built ", nrow(built$results), " DraftKings matchups for Week ",
                            first(built$lines$week), ". The top five and three alternates use the edited spreads."))
  }, ignoreInit = TRUE)

  dkp_ranked_rows <- reactive({
    rows <- dkp_results_state()
    if (!nrow(rows)) return(tibble())
    minimum_edge <- suppressWarnings(as.numeric(input$dkp_min_edge %||% 0))
    if (!is.finite(minimum_edge)) minimum_edge <- 0
    rows %>%
      mutate(
        signed_edge = avg_projection - circa_market_line,
        edge = abs(signed_edge),
        pick_side = case_when(signed_edge > 0 ~ "Home", signed_edge < 0 ~ "Away", TRUE ~ NA_character_),
        pick_team = ifelse(pick_side == "Home", home_team, away_team),
        pick_line = ifelse(pick_side == "Home", circa_home_line, circa_away_line),
        projected_line = ifelse(pick_side == "Home", -avg_projection, avg_projection),
        model_market_pick_line = ifelse(pick_side == "Home", -current_market_line, current_market_line),
        line_difference = pick_line - model_market_pick_line
      ) %>%
      filter(
        is.finite(edge), edge >= minimum_edge, !is.na(pick_side),
        !(isTRUE(input$dkp_no_minus_3_5_favorites) & dplyr::near(pick_line, -3.5)),
        !(isTRUE(input$dkp_no_minus_7_5_favorites) & dplyr::near(pick_line, -7.5)),
        !(isTRUE(input$dkp_no_big_favorites %||% TRUE) & pick_line <= -10.5),
        !(isTRUE(input$dkp_no_plus_2_5_underdogs) & dplyr::near(pick_line, 2.5)),
        !(isTRUE(input$dkp_no_early_week_games) & game_id %in% early_week_game_ids)
      ) %>%
      arrange(desc(edge), away_team, home_team) %>%
      mutate(rank = row_number())
  })

  dkp_card_rows <- reactive({
    rows <- dkp_ranked_rows()
    if (!nrow(rows)) return(rows)
    rows %>% filter(!game_id %in% (input$dkp_skip_matchups %||% character())) %>%
      mutate(rank = row_number())
  })

  dkp_final_choices <- reactive(dkp_card_rows() %>% slice_head(n = 8))
  observeEvent(dkp_final_choices(), {
    rows <- dkp_final_choices()
    if (!nrow(rows)) {
      updateCheckboxGroupInput(session, "dkp_final_picks", choices = character(), selected = character())
      return()
    }
    labels <- sprintf("%s @ %s: %s %s (%.1f-point edge)",
                      rows$away_team, rows$home_team, rows$pick_team,
                      format_spread_price(rows$pick_line), rows$edge)
    selected <- intersect(isolate(input$dkp_final_picks) %||% character(), rows$game_id)
    if (!length(selected)) selected <- head(rows$game_id, 5)
    updateCheckboxGroupInput(session, "dkp_final_picks",
                             choices = stats::setNames(rows$game_id, labels), selected = selected)
  })

  dkp_final_rows <- reactive({
    rows <- dkp_card_rows()
    if (!nrow(rows)) return(rows)
    rows %>% filter(game_id %in% (input$dkp_final_picks %||% character()))
  })

  format_dkp_table <- function(rows) {
    if (!nrow(rows)) return(tibble(Message = "Build DraftKings picks to see eligible plays."))
    rows <- market_compare_rows(rows, "pick_side", "pick_line", "projected_line")
    rows %>% transmute(
      Rank = rank,
      Matchup = paste(away_team, "@", home_team),
      Pick = paste(pick_team, format_spread_price(pick_line)),
      `Current market line` = paste(pick_team, format_spread_price(current_market_pick_line)),
      `DK − current` = ifelse(is.na(contest_market_difference), "-", sprintf("%+.1f", contest_market_difference)),
      `Projected line` = paste(pick_team, format_spread_price(projected_line)),
      `DraftKings edge` = sprintf("%.1f", edge),
      `Current market edge` = ifelse(is.na(current_market_edge), "-", sprintf("%+.1f", current_market_edge)),
      Agreement = ifelse(is.na(agree_pct), "-", paste0(sprintf("%.0f", 100 * agree_pct), "%")),
      Models = models_used
    )
  }

  market_compare_rows <- function(rows, side_col, contest_line_col, projected_line_col = NULL) {
    if (!nrow(rows)) return(rows)
    snapshot <- market_lines_state()
    if (nrow(snapshot)) {
      rows <- rows %>% left_join(snapshot %>% select(game_id, market_home_line), by = "game_id")
    } else {
      rows$market_home_line <- NA_real_
    }
    rows$current_market_pick_line <- ifelse(
      rows[[side_col]] == "Home", rows$market_home_line, -rows$market_home_line
    )
    rows$contest_market_difference <- rows[[contest_line_col]] - rows$current_market_pick_line
    if (!is.null(projected_line_col)) {
      rows$current_market_edge <- rows$current_market_pick_line - rows[[projected_line_col]]
    }
    rows
  }

  market_compare_consensus <- function(rows) {
    if (!nrow(rows)) return(rows)
    snapshot <- market_lines_state()
    index <- if (nrow(snapshot)) match(rows$game_id, snapshot$game_id) else rep(NA_integer_,nrow(rows))
    home_line <- if (nrow(snapshot)) snapshot$market_home_line[index] else rep(NA_real_,nrow(rows))
    total <- if (nrow(snapshot) && "market_total_line" %in% names(snapshot)) {
      snapshot$market_total_line[index]
    } else rep(NA_real_,nrow(rows))
    spread <- rows$market == "spread"
    rows$contest_pick_line <- ifelse(spread,
      ifelse(rows$consensus_pick == "Home", -rows$market_line, rows$market_line), rows$market_line)
    rows$current_market_pick_line <- case_when(
      spread & rows$consensus_pick == "Home" ~ home_line,
      spread & rows$consensus_pick == "Away" ~ -home_line,
      rows$market == "total" ~ total,
      rows$market == "home_implied" ~ (total - home_line) / 2,
      rows$market == "away_implied" ~ (total + home_line) / 2,
      TRUE ~ NA_real_
    )
    rows$contest_market_difference <- rows$contest_pick_line - rows$current_market_pick_line
    rows$current_market_edge <- case_when(
      spread ~ rows$current_market_pick_line - ifelse(rows$consensus_pick == "Home", -rows$avg_projection, rows$avg_projection),
      rows$consensus_pick == "Over" ~ rows$avg_projection - rows$current_market_pick_line,
      rows$consensus_pick == "Under" ~ rows$current_market_pick_line - rows$avg_projection,
      TRUE ~ NA_real_
    )
    rows
  }

  market_gap_display <- function(rows, side_col, contest_line_col) {
    if (!nrow(rows)) return(tibble(Message = "Build this contest dashboard to compare lines."))
    rows <- market_compare_rows(rows, side_col, contest_line_col) %>%
      filter(is.finite(contest_market_difference)) %>%
      arrange(desc(abs(contest_market_difference)), away_team, home_team) %>%
      slice_head(n = 7)
    if (!nrow(rows)) return(tibble(Message = "No matching current market lines are loaded for these games."))
    rows %>% transmute(
      Matchup = paste(away_team, "@", home_team),
      Pick = pick_team,
      `Contest line` = format_spread_price(.data[[contest_line_col]]),
      `Current market line` = format_spread_price(current_market_pick_line),
      `Contest − current` = sprintf("%+.1f", contest_market_difference)
    )
  }

  output$dkp_status <- renderText(dkp_status_state())
  output$dkp_top_five <- renderDT({
    datatable(format_dkp_table(dkp_card_rows() %>% slice_head(n = 5)),
              rownames = FALSE, options = list(dom = "t", pageLength = 5, scrollX = TRUE))
  }, server = FALSE)
  output$dkp_alternates <- renderDT({
    rows <- dkp_card_rows() %>% slice(6:8)
    display <- if (!nrow(rows)) tibble(Message = "No additional eligible plays.") else format_dkp_table(rows)
    datatable(display, rownames = FALSE,
              options = list(dom = "t", pageLength = 3, scrollX = TRUE))
  }, server = FALSE)

  output$dkp_market_gaps <- renderDT({
    datatable(market_gap_display(dkp_ranked_rows(), "pick_side", "pick_line"),
              rownames = FALSE, options = list(dom = "t", pageLength = 7, scrollX = TRUE))
  }, server = FALSE)
  output$dkp_final_status <- renderText({
    n <- nrow(dkp_final_rows())
    if (n == 5L) "Five plays selected." else sprintf("Select exactly five plays (%d selected).", n)
  })
  output$dkp_final_card <- renderDT({
    rows <- dkp_final_rows()
    display <- if (!nrow(rows)) tibble(Message = "Select plays from the top eight.") else format_dkp_table(rows)
    datatable(display, rownames = FALSE,
              options = list(dom = "t", pageLength = 5, scrollX = TRUE))
  }, server = FALSE)
  output$dkp_all_plays <- renderDT({
    datatable(format_dkp_table(dkp_ranked_rows()), rownames = FALSE,
              filter = "top", options = list(pageLength = 16, scrollX = TRUE))
  }, server = FALSE)
  output$dkp_download_top_five <- downloadHandler(
    filename = function() paste0("draftkings_shadow_card_", input$dkp_season,
                                 "_week_", input$dkp_week, ".csv"),
    content = function(file) {
      rows <- dkp_card_rows() %>% slice_head(n = 5)
      req(nrow(rows) == 5L)
      write_csv(rows, file)
    }
  )
  output$dkp_download_final <- downloadHandler(
    filename = function() paste0("draftkings_final_card_", input$dkp_season,
                                 "_week_", input$dkp_week, ".csv"),
    content = function(file) {
      rows <- dkp_final_rows()
      req(nrow(rows) == 5L)
      write_csv(rows, file)
    }
  )
  output$dkp_download_all <- downloadHandler(
    filename = function() paste0("draftkings_all_plays_", input$dkp_season,
                                 "_week_", input$dkp_week, ".csv"),
    content = function(file) {
      rows <- dkp_ranked_rows()
      req(nrow(rows) > 0)
      write_csv(rows, file)
    }
  )

  build_overall_consensus_rows <- function() {
    overall_consensus_status("Building combined consensus...")
    sources <- input$overall_cons_sources %||% c("legacy", "next_gen")
    markets <- dashboard_market_keys
    min_agree <- (input$overall_cons_agree %||% 50) / 100
    min_edge <- input$overall_cons_min_edge %||% 2
    require_all_sources <- isTRUE(input$overall_cons_require_all_sources %||% TRUE)
    required_source_labels <- c(
      if ("legacy" %in% sources) "Legacy",
      if ("next_gen" %in% sources) "Next-gen"
    )

    source_rows <- bind_rows(
      if ("legacy" %in% sources && nrow(consensus_rows()) > 0) consensus_rows() %>% mutate(source = "Legacy") else tibble(),
      if ("next_gen" %in% sources && nrow(nextgen_consensus_rows()) > 0) nextgen_consensus_rows() %>% mutate(source = "Next-gen") else tibble()
    ) %>%
      filter(!is.na(.data$market), .data$market %in% .env$markets) %>%
      filter(market_line_is_consistent(.))

    if (nrow(source_rows) == 0) {
      built_markets <- bind_rows(
        if ("legacy" %in% sources && nrow(consensus_rows()) > 0) consensus_rows() %>% mutate(source = "Legacy") else tibble(),
        if ("next_gen" %in% sources && nrow(nextgen_consensus_rows()) > 0) nextgen_consensus_rows() %>% mutate(source = "Next-gen") else tibble()
      ) %>%
        filter(!is.na(.data$market)) %>%
        distinct(source, market) %>%
        arrange(source, market)
      market_msg <- if (nrow(built_markets) == 0) {
        "No source consensus rows have been built yet."
      } else {
        paste(
          paste(built_markets$source, built_markets$market, sep = ": "),
          collapse = "; "
        )
      }
      overall_consensus_status(paste0(
        "No built source consensus rows are available for the dashboard markets. Built source markets: ",
        market_msg
      ))
      return(tibble())
    }

    rows <- source_rows %>%
      mutate(source_pick = case_when(consensus_pick %in% c("Home", "Over") ~ 1, consensus_pick %in% c("Away", "Under") ~ -1, TRUE ~ NA_real_)) %>%
      group_by(game_id, season, week, home_team, away_team, market) %>%
      summarise(
        projections = sum(projections, na.rm = TRUE),
        models_used = sum(models_used, na.rm = TRUE),
        sources_used = paste(sort(unique(source)), collapse = ", "),
        sources_used_count = dplyr::n_distinct(source),
        avg_projection = mean(avg_projection, na.rm = TRUE),
        market_line = first_non_na(market_line),
        spread_line = first_non_na(spread_line),
        total_line = first_non_na(total_line),
        positive_source_picks = sum(source_pick == 1, na.rm = TRUE),
        negative_source_picks = sum(source_pick == -1, na.rm = TRUE),
        source_pick_count = sum(!is.na(source_pick)),
        agree_pct = ifelse(all(is.na(source_pick)), NA_real_, max(mean(source_pick == 1, na.rm = TRUE), mean(source_pick == -1, na.rm = TRUE))),
        positive_avg_projection = mean(avg_projection[source_pick == 1], na.rm = TRUE),
        negative_avg_projection = mean(avg_projection[source_pick == -1], na.rm = TRUE),
        actual_side = first_non_na(actual_side),
        actual_result = first_non_na(actual_result),
        .groups = "drop"
      ) %>%
      mutate(
        positive_avg_projection = ifelse(is.nan(positive_avg_projection), NA_real_, positive_avg_projection),
        negative_avg_projection = ifelse(is.nan(negative_avg_projection), NA_real_, negative_avg_projection),
        avg_edge = ifelse(is.na(market_line), NA_real_, avg_projection - market_line),
        consensus_pick = case_when(
          source_pick_count == 0 ~ NA_character_,
          market %in% c("spread", "straight_up") & positive_source_picks > negative_source_picks ~ "Home",
          market %in% c("spread", "straight_up") & negative_source_picks > positive_source_picks ~ "Away",
          market %in% c("spread", "straight_up") & avg_projection > market_line ~ "Home",
          market %in% c("spread", "straight_up") & avg_projection < market_line ~ "Away",
          market %in% c("spread", "straight_up") ~ NA_character_,
          positive_source_picks > negative_source_picks ~ "Over",
          negative_source_picks > positive_source_picks ~ "Under",
          avg_projection > market_line ~ "Over",
          avg_projection < market_line ~ "Under",
          TRUE ~ NA_character_
        ),
        correct = ifelse(!is.na(actual_side), ifelse(consensus_pick %in% c("Home", "Over"), 1, -1) == actual_side, NA)
      ) %>%
      select(-positive_source_picks, -negative_source_picks, -source_pick_count, -positive_avg_projection, -negative_avg_projection) %>%
      filter(!require_all_sources | sources_used_count == length(required_source_labels)) %>%
      filter(is.na(agree_pct) | agree_pct >= min_agree) %>%
      apply_consensus_edge_threshold(min_edge) %>%
      arrange(market, season, week, game_id)

    overall_consensus_status(paste0(
      "Complete. Built ", nrow(rows), " combined consensus rows across ", length(markets),
      " markets from ", paste(unique(source_rows$source), collapse = " + "),
      ". Source rule: ", if (require_all_sources) "intersection (every selected source must qualify)." else "union (any selected source may qualify).",
      " Minimum edge: ", format(as.numeric(min_edge), trim = TRUE), " points.",
      " Use the Market dropdown to view one market at a time, or the Dashboard to view them together."
    ))
    rows
  }

  observeEvent(input$overall_cons_run, {
    rows <- tryCatch(
      build_overall_consensus_rows(),
      error = function(e) {
        overall_consensus_status(paste("Combined consensus build error:", conditionMessage(e)))
        tibble()
      }
    )
    overall_consensus_rows(rows)
  }, ignoreInit = TRUE, priority = 100)

  output$cons_status <- renderText({
    consensus_status()
  })

  output$ng_cons_status <- renderText({
    nextgen_consensus_status()
  })

  output$overall_cons_status <- renderText({
    overall_consensus_status()
  })

  legacy_consensus_built <- reactive({
    (input$cons_run %||% 0) + (input$cons_run_top %||% 0) > 0
  })

  nextgen_consensus_built <- reactive({
    (input$ng_cons_run %||% 0) + (input$ng_cons_run_top %||% 0) > 0
  })

  consensus_display_rows <- reactive({
    rows <- consensus_rows()
    market <- input$cons_market %||% "spread"
    if (nrow(rows) == 0 || !"market" %in% names(rows)) return(tibble())
    rows %>%
      filter(!is.na(.data$market), .data$market == .env$market)
  })

  nextgen_consensus_display_rows <- reactive({
    rows <- nextgen_consensus_rows()
    market <- input$ng_cons_market %||% "spread"
    if (nrow(rows) == 0 || !"market" %in% names(rows)) return(tibble())
    rows %>%
      filter(!is.na(.data$market), .data$market == .env$market)
  })

  overall_consensus_display_rows <- reactive({
    rows <- overall_consensus_rows()
    market <- input$overall_cons_market %||% "spread"
    if (nrow(rows) == 0 || !"market" %in% names(rows)) return(tibble())
    rows %>%
      filter(!is.na(.data$market), .data$market == .env$market) %>%
      filter(market_line_is_consistent(.))
  })

  output$ng_cons_summary <- renderTable({
    req(nextgen_consensus_built())
    summarize_consensus_table(nextgen_consensus_display_rows())
  })

  output$ng_cons_splits <- renderTable({
    req(nextgen_consensus_built())
    consensus_splits_table(nextgen_consensus_display_rows(), input$ng_cons_market %||% "spread")
  })

  output$ng_cons_games <- renderDT({
    req(nextgen_consensus_built())
    if (nrow(nextgen_consensus_display_rows()) == 0) {
      return(datatable(tibble(Message = "No next-gen consensus rows for the current selections."), rownames = FALSE))
    }
    rows <- nextgen_consensus_display_rows() %>%
      mutate(
        season = as.integer(season),
        week = as.integer(week),
        avg_projection = sprintf("%.1f", avg_projection),
        market_line = ifelse(is.na(market_line), NA_character_, sprintf("%.1f", market_line)),
        avg_edge = ifelse(is.na(avg_edge), NA_character_, sprintf("%.1f", avg_edge)),
        actual_result = ifelse(is.na(actual_result), NA_character_, sprintf("%.1f", actual_result)),
        agree_pct = ifelse(is.na(agree_pct), NA_character_, paste0(sprintf("%.0f", 100 * agree_pct), "%")),
        actual_side = ifelse(is.na(actual_side), NA_character_, as.character(as.integer(actual_side)))
      )
    datatable(
      rows,
      rownames = FALSE,
      filter = "top",
      options = list(
        dom = '<"top"lfrip>t<"bottom"lfrip>',
        pageLength = 25,
        lengthMenu = c(10, 25, 50, 100),
        scrollX = TRUE
      )
    )
  })

  output$overall_cons_summary <- renderTable({
    req(input$overall_cons_run > 0)
    rows <- overall_consensus_display_rows()
    if (nrow(rows) == 0) return(tibble(Message = "No combined consensus rows for the currently selected market. Click Build combined consensus."))
    summarize_consensus_table(rows)
  })

  output$overall_cons_splits <- renderTable({
    req(input$overall_cons_run > 0)
    rows <- overall_consensus_display_rows()
    if (nrow(rows) == 0) return(tibble(Message = "No combined consensus rows for the currently selected market. Click Build combined consensus."))
    consensus_splits_table(rows, input$overall_cons_market %||% "spread")
  })

  output$overall_cons_games <- renderDT({
    req(input$overall_cons_run > 0)
    if (nrow(overall_consensus_display_rows()) == 0) {
      return(datatable(tibble(Message = "No combined consensus rows for the currently selected market. Click Build combined consensus."), rownames = FALSE))
    }
    rows <- overall_consensus_display_rows() %>%
      mutate(
        season = as.integer(season),
        week = as.integer(week),
        avg_projection = sprintf("%.1f", avg_projection),
        market_line = ifelse(is.na(market_line), NA_character_, sprintf("%.1f", market_line)),
        avg_edge = ifelse(is.na(avg_edge), NA_character_, sprintf("%.1f", avg_edge)),
        actual_result = ifelse(is.na(actual_result), NA_character_, sprintf("%.1f", actual_result)),
        agree_pct = ifelse(is.na(agree_pct), NA_character_, paste0(sprintf("%.0f", 100 * agree_pct), "%")),
        actual_side = ifelse(is.na(actual_side), NA_character_, as.character(as.integer(actual_side)))
      )
    datatable(
      rows,
      rownames = FALSE,
      filter = "top",
      options = list(
        dom = '<"top"lfrip>t<"bottom"lfrip>',
        pageLength = 25,
        lengthMenu = c(10, 25, 50, 100),
        scrollX = TRUE
      )
    )
  })

  dashboard_source_rows <- reactive({
    source <- input$dashboard_source %||% "combined"
    rows <- switch(
      source,
      legacy = consensus_rows(),
      next_gen = nextgen_consensus_rows(),
      combined = overall_consensus_rows(),
      tibble()
    )
    if (nrow(rows) == 0) return(tibble())
    if (!"market" %in% names(rows)) rows <- mutate(rows, market = NA_character_)
    rows
  })

  observe({
    rows <- dashboard_source_rows()
    seasons <- if (nrow(rows) == 0) character() else sort(unique(as.integer(rows$season)))
    current <- isolate(input$dashboard_season)
    selected <- if (length(seasons) == 0) character() else if (length(current) > 0 && current %in% as.character(seasons)) current else as.character(max(seasons, na.rm = TRUE))
    updateSelectInput(session, "dashboard_season", choices = stats::setNames(as.character(seasons), as.character(seasons)), selected = selected)
  })

  observe({
    rows <- dashboard_source_rows()
    selected_season <- suppressWarnings(as.integer(input$dashboard_season))
    weeks <- if (nrow(rows) == 0 || length(selected_season) == 0 || is.na(selected_season)) {
      character()
    } else {
      sort(unique(as.integer(rows$week[rows$season == selected_season])))
    }
    current <- isolate(input$dashboard_week)
    upcoming <- if (length(weeks) == 0 || length(selected_season) == 0 || is.na(selected_season)) {
      integer()
    } else {
      model_week_dates %>%
        filter(
          season == selected_season,
          week %in% weeks,
          last_game_date >= as.Date(Sys.time(), tz = "America/New_York")
        ) %>%
        pull(week)
    }
    default_week <- dashboard_default_week(selected_season, weeks, upcoming)
    selected <- if (length(weeks) == 0) character() else if (length(current) > 0 && current %in% as.character(weeks)) current else as.character(default_week)
    week_choices <- if (length(weeks) == 0) character() else stats::setNames(as.character(weeks), paste("Week", weeks))
    updateSelectInput(session, "dashboard_week", choices = week_choices, selected = selected)
  })

  apply_consensus_setup_exclusions <- function(rows) {
    filter_dashboard_picks(rows, early_week_game_ids,
      no_minus_3_5 = input$overall_cons_no_minus_3_5_favorites %||% TRUE,
      no_minus_7_5 = input$overall_cons_no_minus_7_5_favorites %||% TRUE,
      no_big_favorites = input$overall_cons_no_big_favorites %||% TRUE,
      no_plus_2_5 = input$overall_cons_no_plus_2_5_underdogs %||% TRUE,
      no_early_week = input$overall_cons_no_early_week_games %||% TRUE)
  }

  dashboard_filtered_rows <- reactive({
    rows <- dashboard_source_rows()
    selected_season <- suppressWarnings(as.integer(input$dashboard_season))
    selected_week <- suppressWarnings(as.integer(input$dashboard_week))
    markets <- input$dashboard_markets %||% character()
    if (nrow(rows) == 0 || length(selected_season) == 0 || length(selected_week) == 0 || is.na(selected_season) || is.na(selected_week)) return(tibble())
    rows %>%
      filter(season == selected_season, week == selected_week, market %in% markets) %>%
      apply_consensus_setup_exclusions()
  })

  format_dashboard_export_rows <- function(rows) {
    if (nrow(rows) == 0) return(tibble())

    source_key <- input$dashboard_source %||% "combined"
    source_label <- recode(
      source_key,
      legacy = "Legacy consensus",
      next_gen = "Next-gen consensus",
      combined = "Combined consensus",
      .default = source_key
    )
    line_source <- switch(
      source_key,
      legacy = input$cons_line_source %||% default_live_line_source,
      next_gen = input$ng_cons_line_source %||% default_live_line_source,
      combined = paste(unique(c(input$cons_line_source %||% default_live_line_source, input$ng_cons_line_source %||% default_live_line_source)), collapse = "+"),
      NA_character_
    )
    injury_adjustment <- switch(
      source_key,
      legacy = input$cons_injury_source %||% "apply",
      next_gen = input$ng_cons_injury_source %||% "apply",
      combined = paste(unique(c(input$cons_injury_source %||% "apply", input$ng_cons_injury_source %||% "apply")), collapse = "+"),
      NA_character_
    )
    offseason_amortization <- switch(
      source_key,
      legacy = isTRUE(input$cons_apply_amortization),
      next_gen = isTRUE(input$ng_cons_apply_amortization),
      combined = paste(unique(c(isTRUE(input$cons_apply_amortization), isTRUE(input$ng_cons_apply_amortization))), collapse = "+"),
      NA
    )

    market_compare_consensus(rows) %>%
      mutate(
        consensus_source = source_label,
        line_source = line_source,
        injury_adjustment = injury_adjustment,
        offseason_amortization = offseason_amortization,
        matchup = paste(away_team, "@", home_team),
        market_label = recode(
          market,
          spread = "Against the spread",
          straight_up = "Straight up",
          total = "Over / under",
          home_implied = "Home implied",
          away_implied = "Away implied",
          .default = market
        ),
        agreement_pct = 100 * agree_pct,
        result_status = case_when(
          correct %in% TRUE ~ "Win",
          correct %in% FALSE ~ "Loss",
          !is.na(actual_result) ~ "Push",
          TRUE ~ "Future"
        )
      ) %>%
      select(
        consensus_source,
        line_source,
        injury_adjustment,
        offseason_amortization,
        game_id,
        season,
        week,
        away_team,
        home_team,
        matchup,
        market,
        market_label,
        consensus_pick,
        spread_line,
        total_line,
        market_line,
        contest_pick_line,
        current_market_pick_line,
        contest_market_difference,
        current_market_edge,
        avg_projection,
        avg_edge,
        agreement_pct,
        projections,
        models_used,
        any_of(c("sources_used", "sources_used_count")),
        actual_result,
        actual_side,
        result_status,
        correct
      ) %>%
      arrange(market, desc(abs(avg_edge)), away_team, home_team)
  }

  dashboard_export_rows <- reactive({
    format_dashboard_export_rows(dashboard_filtered_rows())
  })

  dashboard_export_rows_for_market <- function(market_key) {
    rows <- dashboard_source_rows()
    selected_season <- suppressWarnings(as.integer(input$dashboard_season))
    selected_week <- suppressWarnings(as.integer(input$dashboard_week))
    if (
      nrow(rows) == 0 ||
        length(selected_season) == 0 ||
        length(selected_week) == 0 ||
        is.na(selected_season) ||
        is.na(selected_week)
    ) {
      return(tibble())
    }

    rows %>%
      filter(
        season == selected_season,
        week == selected_week,
        market == market_key
      ) %>%
      apply_consensus_setup_exclusions() %>%
      format_dashboard_export_rows()
  }

  dashboard_market_file_suffix <- function(markets) {
    markets <- unique(markets %||% character())
    if (length(markets) == 1) return(markets[[1]])
    if (length(markets) > 1) return("multiple_markets")
    "no_markets"
  }

  dashboard_download_filename <- function(market_suffix) {
    source_key <- input$dashboard_source %||% "combined"
    selected_season <- input$dashboard_season %||% "season"
    selected_week <- input$dashboard_week %||% "week"
    paste0(
      "nfl_consensus_", source_key, "_", selected_season,
      "_week_", selected_week, "_", Sys.Date(), "_", market_suffix, ".csv"
    )
  }

  dashboard_table_for_market <- function(market_key) {
    rows <- dashboard_filtered_rows()
    source_rows <- apply_consensus_setup_exclusions(dashboard_source_rows())
    if (nrow(rows) == 0 || !market_key %in% (input$dashboard_markets %||% character())) {
      return(tibble(Message = "No built consensus rows for this source, season, week, and market."))
    }
    market_rows <- rows %>% filter(market == market_key)
    if (nrow(market_rows) == 0) {
      return(tibble(Message = "No built consensus rows for this market. Build that market in its consensus tab first."))
    }
    history <- source_rows %>%
      filter(market == market_key, !is.na(correct), !is.na(consensus_pick)) %>%
      group_by(consensus_pick) %>%
      summarise(
        hist_n = n(),
        hist_win_pct = mean(correct %in% TRUE),
        .groups = "drop"
      )
    market_compare_consensus(market_rows) %>%
      left_join(history, by = "consensus_pick") %>%
      transmute(
        Season = as.integer(season),
        Week = as.integer(week),
        Game = paste(away_team, "@", home_team),
        Pick = consensus_pick,
        Projection = sprintf("%.1f", avg_projection),
        Line = ifelse(market == "spread",
          paste(ifelse(consensus_pick == "Home",home_team,away_team),format_spread_price(contest_pick_line)),
          ifelse(is.na(market_line), NA_character_, sprintf("%.1f", market_line))),
        `Current market line` = ifelse(market == "spread",
          paste(ifelse(consensus_pick == "Home",home_team,away_team),format_spread_price(current_market_pick_line)),
          ifelse(is.na(current_market_pick_line), "-", sprintf("%.1f", current_market_pick_line))),
        `Line − current` = ifelse(is.na(contest_market_difference), "-", sprintf("%+.1f", contest_market_difference)),
        `Current market edge` = ifelse(is.na(current_market_edge), "-", sprintf("%+.1f", current_market_edge)),
        Edge = ifelse(is.na(avg_edge), NA_character_, sprintf("%.1f", avg_edge)),
        Agreement = ifelse(is.na(agree_pct), NA_character_, paste0(sprintf("%.0f", 100 * agree_pct), "%")),
        Models = models_used,
        `Historical Win %` = ifelse(is.na(hist_win_pct), NA_character_, paste0(sprintf("%.1f", 100 * hist_win_pct), "%")),
        `Historical N` = ifelse(is.na(hist_n), NA_integer_, hist_n),
        Result = case_when(
          correct %in% TRUE ~ "Win",
          correct %in% FALSE ~ "Loss",
          is.na(correct) ~ "Future/Push",
          TRUE ~ NA_character_
        ),
        `Actual Result` = ifelse(is.na(actual_result), NA_character_, sprintf("%.1f", actual_result))
      ) %>%
      arrange(desc(abs(suppressWarnings(as.numeric(Edge)))), Game)
  }

  render_dashboard_market <- function(market_key) {
    renderDT({
      datatable(
        dashboard_table_for_market(market_key),
        rownames = FALSE,
        filter = "top",
        options = list(
          dom = '<"top"lfrip>t<"bottom"lfrip>',
          pageLength = 25,
          lengthMenu = c(10, 25, 50, 100),
          scrollX = TRUE
        )
      )
    }, server = FALSE)
  }

  output$dashboard_summary <- renderTable({
    rows <- dashboard_filtered_rows()
    if (nrow(rows) == 0) {
      return(tibble(Message = "Build a consensus first, then choose a season and week."))
    }
    summary_rows <- rows %>%
      group_by(Market = market) %>%
      summarise(
        Plays = n(),
        Wins = sum(correct %in% TRUE, na.rm = TRUE),
        Losses = sum(correct %in% FALSE, na.rm = TRUE),
        `Future/Push` = sum(is.na(correct)),
        `Win %` = ifelse(sum(!is.na(correct)) > 0, sum(correct %in% TRUE, na.rm = TRUE) / sum(!is.na(correct)), NA_real_),
        .groups = "drop"
      ) %>%
      mutate(
        Market = recode(Market, spread = "Against the spread", straight_up = "Straight up", total = "Over / under", home_implied = "Home implied", away_implied = "Away implied"),
        `Win %` = ifelse(is.na(`Win %`), NA_character_, paste0(sprintf("%.1f", 100 * `Win %`), "%"))
      )

    graded_total <- sum(!is.na(rows$correct))
    bind_rows(
      summary_rows,
      tibble(
        Market = "Total",
        Plays = nrow(rows),
        Wins = sum(rows$correct %in% TRUE, na.rm = TRUE),
        Losses = sum(rows$correct %in% FALSE, na.rm = TRUE),
        `Future/Push` = sum(is.na(rows$correct)),
        `Win %` = ifelse(
          graded_total > 0,
          paste0(sprintf("%.1f", 100 * sum(rows$correct %in% TRUE, na.rm = TRUE) / graded_total), "%"),
          NA_character_
        )
      )
    )
  })

  output$dashboard_spread <- render_dashboard_market("spread")
  output$dashboard_straight_up <- render_dashboard_market("straight_up")
  output$dashboard_total <- render_dashboard_market("total")
  output$dashboard_home_implied <- render_dashboard_market("home_implied")
  output$dashboard_away_implied <- render_dashboard_market("away_implied")

  output$dashboard_download <- downloadHandler(
    filename = function() {
      dashboard_download_filename(dashboard_market_file_suffix(input$dashboard_markets))
    },
    content = function(file) {
      rows <- dashboard_export_rows()
      req(nrow(rows) > 0)
      write_csv(rows, file)
    }
  )

  bind_dashboard_market_download <- function(output_id, market_key) {
    output[[output_id]] <- downloadHandler(
      filename = function() dashboard_download_filename(market_key),
      content = function(file) {
        rows <- dashboard_export_rows_for_market(market_key)
        req(nrow(rows) > 0)
        write_csv(rows, file)
      }
    )
  }

  bind_dashboard_market_download("dashboard_download_spread", "spread")
  bind_dashboard_market_download("dashboard_download_straight_up", "straight_up")
  bind_dashboard_market_download("dashboard_download_total", "total")
  bind_dashboard_market_download("dashboard_download_home_implied", "home_implied")
  bind_dashboard_market_download("dashboard_download_away_implied", "away_implied")

  output$cons_summary <- renderTable({
    req(legacy_consensus_built())
    summarize_consensus_table(consensus_display_rows())
  })

  output$cons_splits <- renderTable({
    req(legacy_consensus_built())
    consensus_splits_table(consensus_display_rows(), input$cons_market %||% "spread")
  })

  output$cons_games <- renderDT({
    req(legacy_consensus_built())
    if (nrow(consensus_display_rows()) == 0) {
      return(datatable(tibble(Message = "No consensus rows for the current selections."), rownames = FALSE))
    }
    rows <- consensus_display_rows() %>%
      mutate(
        season = as.integer(season),
        week = as.integer(week),
        avg_projection = sprintf("%.1f", avg_projection),
        market_line = ifelse(is.na(market_line), NA_character_, sprintf("%.1f", market_line)),
        avg_edge = ifelse(is.na(avg_edge), NA_character_, sprintf("%.1f", avg_edge)),
        actual_result = ifelse(is.na(actual_result), NA_character_, sprintf("%.1f", actual_result)),
        agree_pct = ifelse(is.na(agree_pct), NA_character_, paste0(sprintf("%.0f", 100 * agree_pct), "%")),
        actual_side = ifelse(is.na(actual_side), NA_character_, as.character(as.integer(actual_side)))
      )
    dt <- datatable(
      rows,
      rownames = FALSE,
      filter = "top",
      options = list(
        dom = '<"top"lfrip>t<"bottom"lfrip>',
        pageLength = 25,
        lengthMenu = c(10, 25, 50, 100),
        scrollX = TRUE
      )
    )
    dt
  })

  output$cons_download <- downloadHandler(
    filename = function() paste0("projection_consensus_", Sys.Date(), ".csv"),
    content = function(file) {
      req(legacy_consensus_built())
      write_csv(consensus_rows(), file)
    }
  )

  output$cons_games_download <- downloadHandler(
    filename = function() paste0("projection_consensus_game_rows_", Sys.Date(), ".csv"),
    content = function(file) {
      req(legacy_consensus_built())
      write_csv(consensus_rows(), file)
    }
  )

  output$ng_cons_download <- downloadHandler(
    filename = function() paste0("next_gen_consensus_", Sys.Date(), ".csv"),
    content = function(file) {
      req(nextgen_consensus_built())
      write_csv(nextgen_consensus_rows(), file)
    }
  )

  output$ng_cons_games_download <- downloadHandler(
    filename = function() paste0("next_gen_consensus_game_rows_", Sys.Date(), ".csv"),
    content = function(file) {
      req(nextgen_consensus_built())
      write_csv(nextgen_consensus_rows(), file)
    }
  )
}

shinyApp(ui, server)
