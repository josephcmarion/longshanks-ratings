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
source("R/ratings_tune.R")

DB_PATH <- file.path("../data", "longshanks.db")
START_DATE <- "2024-01-17"
TRAIN_STOP_DATE <- "2025-06-30"
TEST_STOP_DATE <- "2026-01-21"
BETA_VALUES <- c(3.0, 5.0, 8.0)
GAMMA_VALUES <- c(0.1, 0.2, 0.3)
ACCURACY_HEATMAP_PATH <- file.path("artifacts", "tstt_grid_accuracy.png")
BRIER_HEATMAP_PATH <- file.path("artifacts", "tstt_grid_brier.png")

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
cat(sprintf("Beta values: %s\n", paste(BETA_VALUES, collapse = ", ")))
cat(sprintf("Gamma values: %s\n\n", paste(GAMMA_VALUES, collapse = ", ")))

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

grid_results <- run_tstt_grid_search(
  train_matches = split_data$train_matches,
  test_matches = split_data$test_matches,
  beta_values = BETA_VALUES,
  gamma_values = GAMMA_VALUES
)

accuracy_heatmap_path <- write_metric_heatmap(
  grid_results = grid_results,
  metric_col = "accuracy",
  output_path = ACCURACY_HEATMAP_PATH,
  title = "TSTT Accuracy by beta and gamma"
)

brier_heatmap_path <- write_metric_heatmap(
  grid_results = grid_results,
  metric_col = "brier_score",
  output_path = BRIER_HEATMAP_PATH,
  title = "TSTT Brier Score by beta and gamma",
  low_color = "#fff5f0",
  high_color = "#67000d"
)

cat("Grid search results:\n")
print(grid_results)
cat(sprintf("\nAccuracy heatmap written to: %s\n", accuracy_heatmap_path))
cat(sprintf("Brier heatmap written to: %s\n", brier_heatmap_path))

results <- list(
  raw_games = raw_games,
  normalized_matches = normalized_matches,
  train_matches = split_data$train_matches,
  test_matches = split_data$test_matches,
  grid_results = grid_results,
  accuracy_heatmap_path = accuracy_heatmap_path,
  brier_heatmap_path = brier_heatmap_path
)
