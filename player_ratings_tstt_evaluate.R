#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(dplyr)
  library(tidyr)
})

source("R/ratings_config.R")
source("R/ratings_extract.R")
source("R/ratings_normalize.R")
source("R/ratings_model.R")
source("R/ratings_evaluate.R")

# This is the script intended to be run from RStudio.
DB_PATH <- file.path("../data", "longshanks.db")
START_DATE <- "2024-01-17"
TRAIN_STOP_DATE <- "2025-06-30"
TEST_STOP_DATE <- "2026-01-21"
BETA <- 3.0
GAMMA <- 0.1
ELO_K <- 20
ELO_INITIAL_RATING <- 1500
CALIBRATION_PLOT_PATH <- file.path("artifacts", "tstt_vs_elo_calibration.png")

start_date <- parse_optional_date(START_DATE)
train_stop_date <- parse_optional_date(TRAIN_STOP_DATE)
test_stop_date <- parse_optional_date(TEST_STOP_DATE)
validate_inputs(DB_PATH, start_date, test_stop_date)

if (!is.na(start_date) && !is.na(train_stop_date) && start_date > train_stop_date) {
  stop("START_DATE must be on or before TRAIN_STOP_DATE.", call. = FALSE)
}

if (!is.na(train_stop_date) && !is.na(test_stop_date) && train_stop_date > test_stop_date) {
  stop("TRAIN_STOP_DATE must be on or before TEST_STOP_DATE.", call. = FALSE)
}

cat(sprintf("Database: %s\n", DB_PATH))
cat(sprintf("Start date: %s\n", ifelse(is.na(start_date), "NULL", as.character(start_date))))
cat(sprintf("Train stop date: %s\n", ifelse(is.na(train_stop_date), "NULL", as.character(train_stop_date))))
cat(sprintf("Test stop date: %s\n", ifelse(is.na(test_stop_date), "NULL", as.character(test_stop_date))))
cat(sprintf("Beta: %.4f\n", BETA))
cat(sprintf("Gamma: %.4f\n", GAMMA))
cat(sprintf("Elo K: %.2f\n", ELO_K))
cat(sprintf("Elo initial rating: %.2f\n\n", ELO_INITIAL_RATING))

con <- DBI::dbConnect(RSQLite::SQLite(), DB_PATH)
on.exit(DBI::dbDisconnect(con), add = TRUE)

raw_games <- fetch_raw_games(
  con = con,
  start_date = start_date,
  stop_date = test_stop_date,
  exclude_events = EXCLUDE_EVENTS
)

normalized_matches <- normalize_matches(raw_games)
split_data <- split_matches_for_evaluation(
  normalized_matches = normalized_matches,
  train_stop_date = train_stop_date,
  test_stop_date = test_stop_date
)

model_results <- run_tstt_model(
  normalized_matches = split_data$train_matches,
  beta = BETA,
  gamma = GAMMA,
  run_model = TRUE
)

train_player_metadata <- build_player_snapshot_metadata(split_data$train_matches)

tstt_predictions <- build_prediction_frame(
  test_matches = split_data$test_matches,
  ratings = model_results$ratings,
  player_metadata = train_player_metadata,
  beta = BETA,
  gamma = GAMMA
)

baseline_5050_predictions <- build_baseline_5050_predictions(split_data$test_matches)

elo_ratings <- run_elo_training(
  train_matches = split_data$train_matches,
  k_factor = ELO_K,
  initial_rating = ELO_INITIAL_RATING
)

elo_predictions <- build_elo_predictions(
  test_matches = split_data$test_matches,
  elo_ratings = elo_ratings,
  initial_rating = ELO_INITIAL_RATING
)

predictions <- bind_rows(
  tstt_predictions,
  baseline_5050_predictions,
  elo_predictions
)

evaluation_metrics <- summarize_prediction_metrics(predictions)
calibration_table <- build_calibration_table(predictions)
gap_table <- build_gap_performance_table(predictions)
seen_group_table <- build_seen_group_table(predictions)
calibration_plot_path <- write_calibration_plot(
  calibration_table = calibration_table,
  output_path = CALIBRATION_PLOT_PATH,
  include_models = c("tstt", "baseline_elo")
)

print_evaluation_summary(
  train_matches = split_data$train_matches,
  test_matches = split_data$test_matches,
  metrics = evaluation_metrics,
  calibration_table = calibration_table,
  gap_table = gap_table,
  predictions = predictions,
  seen_group_table = seen_group_table
)

cat(sprintf("\nCalibration plot written to: %s\n", calibration_plot_path))

results <- list(
  raw_games = raw_games,
  normalized_matches = normalized_matches,
  train_matches = split_data$train_matches,
  test_matches = split_data$test_matches,
  model_results = model_results,
  train_player_metadata = train_player_metadata,
  elo_ratings = elo_ratings,
  predictions = predictions,
  evaluation_metrics = evaluation_metrics,
  calibration_table = calibration_table,
  gap_table = gap_table,
  seen_group_table = seen_group_table,
  calibration_plot_path = calibration_plot_path
)
