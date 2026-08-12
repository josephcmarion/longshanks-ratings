split_matches_for_evaluation <- function(normalized_matches, train_stop_date, test_stop_date = as.Date(NA)) {
  train_matches <- normalized_matches %>%
    filter(event_date <= train_stop_date)

  test_matches <- normalized_matches %>%
    filter(event_date > train_stop_date)

  if (!is.na(test_stop_date)) {
    test_matches <- test_matches %>% filter(event_date <= test_stop_date)
  }

  list(
    train_matches = train_matches,
    test_matches = test_matches
  )
}

build_baseline_5050_predictions <- function(test_matches) {
  test_matches %>%
    mutate(
      model = "baseline_5050",
      predicted_player_a_win = 0.5,
      predicted_winner_id = player_a_id,
      actual_player_a_win = player_a_won,
      abs_mu_gap = 0,
      used_default_a = FALSE,
      used_default_b = FALSE
    )
}

run_elo_training <- function(train_matches, k_factor = 20, initial_rating = 1500) {
  ratings <- new.env(parent = emptyenv())

  get_rating <- function(player_id) {
    key <- as.character(player_id)
    if (!exists(key, envir = ratings, inherits = FALSE)) {
      assign(key, initial_rating, envir = ratings)
    }
    get(key, envir = ratings, inherits = FALSE)
  }

  set_rating <- function(player_id, value) {
    assign(as.character(player_id), value, envir = ratings)
  }

  if (nrow(train_matches) == 0L) {
    return(tibble(player_id = integer(), elo_rating = numeric()))
  }

  for (i in seq_len(nrow(train_matches))) {
    match_row <- train_matches[i, ]
    rating_a <- get_rating(match_row$player_a_id)
    rating_b <- get_rating(match_row$player_b_id)

    expected_a <- 1 / (1 + 10^((rating_b - rating_a) / 400))
    score_a <- match_row$player_a_won
    score_b <- 1 - score_a
    expected_b <- 1 - expected_a

    set_rating(match_row$player_a_id, rating_a + k_factor * (score_a - expected_a))
    set_rating(match_row$player_b_id, rating_b + k_factor * (score_b - expected_b))
  }

  player_ids <- ls(envir = ratings)
  tibble(
    player_id = as.integer(player_ids),
    elo_rating = vapply(player_ids, function(id) get(id, envir = ratings, inherits = FALSE), numeric(1))
  )
}

build_elo_predictions <- function(test_matches, elo_ratings, initial_rating = 1500) {
  elo_a <- elo_ratings %>%
    rename(player_a_id = player_id, player_a_elo = elo_rating)

  elo_b <- elo_ratings %>%
    rename(player_b_id = player_id, player_b_elo = elo_rating)

  test_matches %>%
    left_join(elo_a, by = "player_a_id") %>%
    left_join(elo_b, by = "player_b_id") %>%
    mutate(
      player_a_elo = coalesce(player_a_elo, initial_rating),
      player_b_elo = coalesce(player_b_elo, initial_rating),
      model = "baseline_elo",
      predicted_player_a_win = 1 / (1 + 10^((player_b_elo - player_a_elo) / 400)),
      predicted_player_a_win = pmin(pmax(predicted_player_a_win, 1e-15), 1 - 1e-15),
      predicted_winner_id = if_else(predicted_player_a_win >= 0.5, player_a_id, player_b_id),
      actual_player_a_win = player_a_won,
      abs_mu_gap = abs(player_a_elo - player_b_elo),
      used_default_a = is.na(match(player_a_id, elo_ratings$player_id)),
      used_default_b = is.na(match(player_b_id, elo_ratings$player_id))
    )
}

project_sigma_forward <- function(sigma, gamma, days_forward) {
  sqrt(sigma^2 + days_forward * gamma^2)
}

build_prediction_frame <- function(
  test_matches,
  ratings,
  player_metadata,
  beta,
  gamma,
  prior_mu = PRIOR_MU,
  prior_sigma = PRIOR_SIGMA
) {
  rating_lookup <- ratings %>%
    rename(
      player_a_id = player_id,
      mu_a = mu,
      sigma_a = sigma
    )

  player_lookup_a <- player_metadata %>%
    select(player_id, last_game_date) %>%
    rename(
      player_a_id = player_id,
      player_a_last_game_date = last_game_date
    )

  predictions <- test_matches %>%
    left_join(rating_lookup, by = "player_a_id") %>%
    left_join(player_lookup_a, by = "player_a_id") %>%
    rename(
      player_a_mu = mu_a,
      player_a_sigma = sigma_a
    )

  rating_lookup_b <- ratings %>%
    rename(
      player_b_id = player_id,
      mu_b = mu,
      sigma_b = sigma
    )

  player_lookup_b <- player_metadata %>%
    select(player_id, last_game_date) %>%
    rename(
      player_b_id = player_id,
      player_b_last_game_date = last_game_date
    )

  predictions <- predictions %>%
    left_join(rating_lookup_b, by = "player_b_id") %>%
    left_join(player_lookup_b, by = "player_b_id") %>%
    rename(
      player_b_mu = mu_b,
      player_b_sigma = sigma_b
    ) %>%
    mutate(
      player_a_days_forward = pmax(0, as.numeric(event_date - player_a_last_game_date)),
      player_b_days_forward = pmax(0, as.numeric(event_date - player_b_last_game_date)),
      player_a_mu = coalesce(player_a_mu, prior_mu),
      player_b_mu = coalesce(player_b_mu, prior_mu),
      player_a_sigma = if_else(
        is.na(player_a_sigma),
        prior_sigma,
        project_sigma_forward(player_a_sigma, gamma = gamma, days_forward = player_a_days_forward)
      ),
      player_b_sigma = if_else(
        is.na(player_b_sigma),
        prior_sigma,
        project_sigma_forward(player_b_sigma, gamma = gamma, days_forward = player_b_days_forward)
      ),
      model = "tstt",
      predicted_player_a_win = pnorm(
        (player_a_mu - player_b_mu) /
          sqrt(2 * beta^2 + player_a_sigma^2 + player_b_sigma^2)
      ),
      predicted_player_a_win = pmin(pmax(predicted_player_a_win, 1e-15), 1 - 1e-15),
      predicted_winner_id = if_else(predicted_player_a_win >= 0.5, player_a_id, player_b_id),
      actual_player_a_win = player_a_won,
      abs_mu_gap = abs(player_a_mu - player_b_mu),
      used_default_a = is.na(match(player_a_id, ratings$player_id)),
      used_default_b = is.na(match(player_b_id, ratings$player_id))
    )

  predictions
}

summarize_prediction_metrics <- function(predictions) {
  if (nrow(predictions) == 0L) {
    return(tibble(
      model = character(),
      seen_group = character(),
      test_matches = integer(),
      log_loss = numeric(),
      brier_score = numeric(),
      accuracy = numeric(),
      player_a_win_rate = numeric()
    ))
  }

  predictions %>%
    mutate(
      seen_group = if_else(used_default_a | used_default_b, "any_unseen", "both_seen")
    ) %>%
    group_by(model) %>%
    summarise(
      test_matches = n(),
      log_loss = -mean(
        actual_player_a_win * log(predicted_player_a_win) +
          (1 - actual_player_a_win) * log(1 - predicted_player_a_win)
      ),
      brier_score = mean((predicted_player_a_win - actual_player_a_win)^2),
      accuracy = mean((predicted_player_a_win >= 0.5) == (actual_player_a_win == 1L)),
      player_a_win_rate = mean(actual_player_a_win),
      .groups = "drop"
    ) %>%
    bind_rows(
      predictions %>%
        mutate(
          seen_group = if_else(used_default_a | used_default_b, "any_unseen", "both_seen")
        ) %>%
        group_by(model, seen_group) %>%
        summarise(
          test_matches = n(),
          log_loss = -mean(
            actual_player_a_win * log(predicted_player_a_win) +
              (1 - actual_player_a_win) * log(1 - predicted_player_a_win)
          ),
          brier_score = mean((predicted_player_a_win - actual_player_a_win)^2),
          accuracy = mean((predicted_player_a_win >= 0.5) == (actual_player_a_win == 1L)),
          player_a_win_rate = mean(actual_player_a_win),
          .groups = "drop"
        )
    ) %>%
    mutate(seen_group = coalesce(seen_group, "all_matches"))
}

build_seen_group_table <- function(predictions) {
  if (nrow(predictions) == 0L) {
    return(tibble(
      model = character(),
      seen_group = character(),
      matches = integer(),
      player_a_unseen = integer(),
      player_b_unseen = integer(),
      either_unseen = integer()
    ))
  }

  predictions %>%
    mutate(
      seen_group = if_else(used_default_a | used_default_b, "any_unseen", "both_seen")
    ) %>%
    group_by(model, seen_group) %>%
    summarise(
      matches = n(),
      player_a_unseen = sum(used_default_a),
      player_b_unseen = sum(used_default_b),
      either_unseen = sum(used_default_a | used_default_b),
      .groups = "drop"
    )
}

build_calibration_table <- function(predictions, bins = 10L) {
  if (nrow(predictions) == 0L) {
    return(tibble(
      bin = character(),
      matches = integer(),
      mean_predicted_player_a_win = numeric(),
      observed_player_a_win_rate = numeric()
    ))
  }

  predictions %>%
    mutate(
      bin = cut(
        predicted_player_a_win,
        breaks = seq(0, 1, length.out = bins + 1L),
        include.lowest = TRUE,
        ordered_result = TRUE
      )
    ) %>%
    group_by(model, bin) %>%
    summarise(
      matches = n(),
      mean_predicted_player_a_win = mean(predicted_player_a_win),
      observed_player_a_win_rate = mean(actual_player_a_win),
      .groups = "drop"
    ) %>%
    filter(matches > 0L)
}

write_calibration_plot <- function(
  calibration_table,
  output_path,
  include_models = c("tstt", "baseline_elo")
) {
  plot_data <- calibration_table %>%
    filter(model %in% include_models)

  if (nrow(plot_data) == 0L) {
    message("No calibration data available for plotting.")
    return(invisible(NULL))
  }

  output_dir <- dirname(output_path)
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }

  colors <- c(
    tstt = "#1b9e77",
    baseline_elo = "#d95f02",
    baseline_5050 = "#7570b3"
  )

  x_range <- c(0, 1)
  y_range <- c(0, 1)

  grDevices::png(filename = output_path, width = 900, height = 700, res = 120)
  on.exit(grDevices::dev.off(), add = TRUE)

  graphics::plot(
    x = c(0, 1),
    y = c(0, 1),
    type = "n",
    xlim = x_range,
    ylim = y_range,
    xlab = "Mean Predicted Player A Win Probability",
    ylab = "Observed Player A Win Rate",
    main = "Calibration Plot: TSTT vs Elo"
  )

  graphics::abline(a = 0, b = 1, lty = 2, col = "gray50")

  for (model_name in include_models) {
    model_data <- plot_data %>% filter(model == model_name)
    if (nrow(model_data) == 0L) {
      next
    }

    point_cex <- pmax(0.8, sqrt(model_data$matches) / 10)
    graphics::lines(
      model_data$mean_predicted_player_a_win,
      model_data$observed_player_a_win_rate,
      type = "b",
      lwd = 2,
      pch = 16,
      col = colors[[model_name]]
    )
    graphics::points(
      model_data$mean_predicted_player_a_win,
      model_data$observed_player_a_win_rate,
      pch = 16,
      col = colors[[model_name]],
      cex = point_cex
    )
  }

  graphics::legend(
    "topleft",
    legend = c("Perfect calibration", "TSTT", "Elo"),
    col = c("gray50", colors[["tstt"]], colors[["baseline_elo"]]),
    lty = c(2, 1, 1),
    pch = c(NA, 16, 16),
    lwd = c(1, 2, 2),
    bty = "n"
  )

  invisible(output_path)
}

build_gap_performance_table <- function(predictions, buckets = 5L) {
  if (nrow(predictions) == 0L) {
    return(tibble(
      gap_bucket = character(),
      matches = integer(),
      log_loss = numeric(),
      brier_score = numeric(),
      accuracy = numeric(),
      mean_abs_mu_gap = numeric()
    ))
  }

  predictions %>%
    group_by(model) %>%
    mutate(gap_bucket = dplyr::ntile(abs_mu_gap, buckets)) %>%
    ungroup() %>%
    group_by(model, gap_bucket) %>%
    summarise(
      matches = n(),
      log_loss = -mean(
        actual_player_a_win * log(predicted_player_a_win) +
          (1 - actual_player_a_win) * log(1 - predicted_player_a_win)
      ),
      brier_score = mean((predicted_player_a_win - actual_player_a_win)^2),
      accuracy = mean((predicted_player_a_win >= 0.5) == (actual_player_a_win == 1L)),
      mean_abs_mu_gap = mean(abs_mu_gap),
      .groups = "drop"
    ) %>%
    arrange(model, gap_bucket)
}

print_evaluation_summary <- function(train_matches, test_matches, metrics, calibration_table, gap_table, predictions, seen_group_table) {
  cat(sprintf("Training matches: %d\n", nrow(train_matches)))
  cat(sprintf("Test matches: %d\n", nrow(test_matches)))

  if (nrow(metrics) == 0L) {
    cat("No test matches available for evaluation.\n")
    return(invisible(NULL))
  }

  cat("\nOverall metrics:\n")
  print(metrics)

  cat("\nCalibration table:\n")
  print(calibration_table)

  cat("\nPerformance by abs(mu gap) bucket:\n")
  print(gap_table)

  cat("\nMatches with fallback priors in test set:\n")
  print(seen_group_table)
}
