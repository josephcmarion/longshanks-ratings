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

DB_PATH <- file.path("../data", "longshanks.db")
START_DATE <- "2024-01-17"
TRAIN_STOP_DATE <- "2026-01-21"
HOLDOUT_STOP_DATE <- "2026-04-01"
ELO_K <- 20
ELO_INITIAL_RATING <- 1500

TSTT_CANDIDATES <- tibble::tribble(
  ~candidate_label, ~beta, ~gamma,
  "tstt_beta1_gamma0.05", 1.0, 0.05,
  "tstt_beta3_gamma0.1", 3.0, 0.1
)

start_date <- parse_optional_date(START_DATE)
train_stop_date <- parse_optional_date(TRAIN_STOP_DATE)
holdout_stop_date <- parse_optional_date(HOLDOUT_STOP_DATE)
validate_inputs(DB_PATH, start_date, holdout_stop_date)

if (!is.na(start_date) && !is.na(train_stop_date) && start_date > train_stop_date) {
  stop("START_DATE must be on or before TRAIN_STOP_DATE.", call. = FALSE)
}

if (!is.na(train_stop_date) && !is.na(holdout_stop_date) && train_stop_date > holdout_stop_date) {
  stop("TRAIN_STOP_DATE must be on or before HOLDOUT_STOP_DATE.", call. = FALSE)
}

cat(sprintf("Database: %s\n", DB_PATH))
cat(sprintf("Start date: %s\n", ifelse(is.na(start_date), "NULL", as.character(start_date))))
cat(sprintf("Train stop date: %s\n", ifelse(is.na(train_stop_date), "NULL", as.character(train_stop_date))))
cat(sprintf("Holdout stop date: %s\n", ifelse(is.na(holdout_stop_date), "NULL", as.character(holdout_stop_date))))
cat(sprintf("Elo K: %.2f\n", ELO_K))
cat(sprintf("Elo initial rating: %.2f\n\n", ELO_INITIAL_RATING))

con <- DBI::dbConnect(RSQLite::SQLite(), DB_PATH)
on.exit(DBI::dbDisconnect(con), add = TRUE)

raw_games <- fetch_raw_games(
  con = con,
  start_date = start_date,
  stop_date = holdout_stop_date,
  exclude_events = EXCLUDE_EVENTS
)

normalized_matches <- normalize_matches(raw_games)
split_data <- split_matches_for_evaluation(
  normalized_matches = normalized_matches,
  train_stop_date = train_stop_date,
  test_stop_date = holdout_stop_date
)

train_player_metadata <- build_player_snapshot_metadata(split_data$train_matches)

tstt_predictions_list <- vector("list", nrow(TSTT_CANDIDATES))

for (i in seq_len(nrow(TSTT_CANDIDATES))) {
  candidate <- TSTT_CANDIDATES[i, ]
  cat(
    sprintf(
      "Running %s with beta=%.2f gamma=%.2f\n",
      candidate$candidate_label[[1]],
      candidate$beta[[1]],
      candidate$gamma[[1]]
    )
  )

  model_results <- run_tstt_model(
    normalized_matches = split_data$train_matches,
    beta = candidate$beta[[1]],
    gamma = candidate$gamma[[1]],
    run_model = TRUE
  )

  tstt_predictions_list[[i]] <- build_prediction_frame(
    test_matches = split_data$test_matches,
    ratings = model_results$ratings,
    player_metadata = train_player_metadata,
    beta = candidate$beta[[1]],
    gamma = candidate$gamma[[1]]
  ) %>%
    mutate(
      model = candidate$candidate_label[[1]],
      beta = candidate$beta[[1]],
      gamma = candidate$gamma[[1]]
    )
}

elo_ratings <- run_elo_training(
  train_matches = split_data$train_matches,
  k_factor = ELO_K,
  initial_rating = ELO_INITIAL_RATING
)

elo_predictions <- build_elo_predictions(
  test_matches = split_data$test_matches,
  elo_ratings = elo_ratings,
  initial_rating = ELO_INITIAL_RATING
) %>%
  mutate(beta = NA_real_, gamma = NA_real_)

predictions <- bind_rows(
  bind_rows(tstt_predictions_list),
  elo_predictions
)

holdout_metrics <- summarize_prediction_metrics(predictions) %>%
  left_join(
    bind_rows(
      TSTT_CANDIDATES %>% rename(model = candidate_label),
      tibble(model = "baseline_elo", beta = NA_real_, gamma = NA_real_)
    ),
    by = "model"
  ) %>%
  select(model, beta, gamma, seen_group, test_matches, log_loss, brier_score, accuracy, player_a_win_rate) %>%
  arrange(model, factor(seen_group, levels = c("all_matches", "both_seen", "any_unseen")))

seen_group_table <- build_seen_group_table(predictions)

cat(sprintf("\nTraining matches: %d\n", nrow(split_data$train_matches)))
cat(sprintf("Holdout matches: %d\n", nrow(split_data$test_matches)))
cat("\nHoldout metrics:\n")
print(holdout_metrics)

cat("\nSeen/unseen counts:\n")
print(seen_group_table)

results <- list(
  raw_games = raw_games,
  normalized_matches = normalized_matches,
  train_matches = split_data$train_matches,
  holdout_matches = split_data$test_matches,
  train_player_metadata = train_player_metadata,
  elo_ratings = elo_ratings,
  predictions = predictions,
  holdout_metrics = holdout_metrics,
  seen_group_table = seen_group_table
)
