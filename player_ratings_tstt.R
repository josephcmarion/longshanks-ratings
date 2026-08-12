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
source("R/ratings_checks.R")
source("R/ratings_model.R")
source("R/ratings_output.R")

# This is the script intended to be run from RStudio.
DB_PATH <- file.path("../data", "longshanks.db")
START_DATE <- "2024-01-17"
STOP_DATE <- "2026-01-21"
BETA <- 3.0
GAMMA <- 0.1
RUN_MODEL <- TRUE

start_date <- parse_optional_date(START_DATE)
stop_date <- parse_optional_date(STOP_DATE)
validate_inputs(DB_PATH, start_date, stop_date)

cat(sprintf("Database: %s\n", DB_PATH))
cat(sprintf("Start date: %s\n", ifelse(is.na(start_date), "NULL", as.character(start_date))))
cat(sprintf("Stop date: %s\n", ifelse(is.na(stop_date), "NULL", as.character(stop_date))))
cat(sprintf("Beta: %.4f\n", BETA))
cat(sprintf("Gamma: %.4f\n", GAMMA))
cat(sprintf("Model: %s (%s)\n\n", MODEL_NAME, MODEL_VERSION))

con <- DBI::dbConnect(RSQLite::SQLite(), DB_PATH)
on.exit(DBI::dbDisconnect(con), add = TRUE)

raw_games <- fetch_raw_games(
  con = con,
  start_date = start_date,
  stop_date = stop_date,
  exclude_events = EXCLUDE_EVENTS
)

normalized_matches <- normalize_matches(raw_games)
player_metadata <- build_player_snapshot_metadata(normalized_matches)

print_extraction_summary(raw_games, normalized_matches, player_metadata)
print_player_metadata_checks(player_metadata)

model_results <- run_tstt_model(
  normalized_matches = normalized_matches,
  beta = BETA,
  gamma = GAMMA,
  run_model = RUN_MODEL
)





rating_snapshot <- build_rating_snapshot(
  model_results = model_results,
  player_metadata = player_metadata,
  start_date = start_date,
  stop_date = stop_date,
  beta = BETA,
  gamma = GAMMA
)



write_rating_snapshot(con, rating_snapshot)
print_rating_projection_summary(rating_snapshot)

results <- list(
  raw_games = raw_games,
  normalized_matches = normalized_matches,
  player_metadata = player_metadata,
  model_results = model_results,
  rating_snapshot = rating_snapshot
)


df = rating_snapshot %>%
  mutate(skill = mu - 2*sigma) %>%
  left_join(raw_games %>% group_by(player_id) %>% summarise(games = n(), wpct = mean(result=='win'))) %>%
  select(player_name_latest, skill, games, wpct, mu, sigma) %>%
  arrange(-skill) %>%
  mutate(rank = row_number(), joe = pnorm(0, mu-mu[player_name_latest=='Joe Marion'], sqrt(BETA**2 + sigma**2 + sigma[player_name_latest=='Joe Marion']**2), lower.tail=FALSE))


df %>% filter(player_name_latest=='Joe Marion')
View()

df %>% 
  mutate(win_pct = round(wpct, 2), skill = round(skill, 2)) %>%
  select(player_name_latest, games, win_pct, skill)


rating_snapshot %>%
  mutate(elo = mu - 2*sigma) %>%
  select(player_id, player_name_latest, elo) %>%
  arrange(-elo) %>%
  mutate(rank = row_number()) %>%
  write.csv('../../mk4_meta/data/player_elo_2026_06_22.csv', row.names = FALSE)
