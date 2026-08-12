build_tstt_composition <- function(normalized_matches) {
  lapply(
    seq_len(nrow(normalized_matches)),
    function(i) {
      match_row <- normalized_matches[i, ]
      list(
        list(as.character(match_row$player_a_id)),
        list(as.character(match_row$player_b_id))
      )
    }
  )
}

build_tstt_results <- function(normalized_matches) {
  lapply(
    normalized_matches$player_a_won,
    function(player_a_won) {
      if (isTRUE(player_a_won == 1L)) {
        c(2, 1)
      } else {
        c(1, 2)
      }
    }
  )
}

build_tstt_times <- function(normalized_matches) {
  if (nrow(normalized_matches) == 0L) {
    return(numeric())
  }

  event_dates <- as.Date(normalized_matches$event_date)
  min_date <- min(event_dates, na.rm = TRUE)

  as.numeric(event_dates - min_date) + 1
}

extract_tstt_posteriors <- function(history) {
  learning_curves <- history$learning_curves()
  player_ids <- ls(learning_curves)

  if (length(player_ids) == 0L) {
    return(tibble(
      player_id = integer(),
      mu = numeric(),
      sigma = numeric()
    ))
  }

  posterior_rows <- lapply(
    player_ids,
    function(player_id_chr) {
      player_curve <- learning_curves[[player_id_chr]]
      final_point <- player_curve[[length(player_curve)]]
      gaussian <- final_point$N

      tibble(
        player_id = as.integer(player_id_chr),
        mu = methods::slot(gaussian, "mu"),
        sigma = methods::slot(gaussian, "sigma")
      )
    }
  )

  bind_rows(posterior_rows) %>%
    arrange(desc(mu), player_id)
}

project_posteriors_to_date <- function(ratings, player_metadata, as_of_date, gamma) {
  if (nrow(ratings) == 0L) {
    return(ratings)
  }

  if (is.na(as_of_date)) {
    return(ratings)
  }

  ratings %>%
    left_join(
      player_metadata %>% select(player_id, last_game_date),
      by = "player_id"
    ) %>%
    mutate(
      projection_days = pmax(0, as.numeric(as_of_date - last_game_date)),
      sigma = vapply(
        seq_len(n()),
        function(i) {
          gaussian <- TrueSkillThroughTime::Gaussian(mu = mu[[i]], sigma = sigma[[i]])
          projected <- TrueSkillThroughTime::forget(gaussian, gamma = gamma, t = projection_days[[i]])
          methods::slot(projected, "sigma")
        },
        numeric(1)
      )
    ) %>%
    select(player_id, mu, sigma)
}

run_tstt_model <- function(normalized_matches, beta, gamma, run_model = FALSE) {
  if (!run_model) {
    message("RUN_MODEL is FALSE. Skipping TrueSkillThroughTime execution.")
    return(NULL)
  }

  if (!requireNamespace("TrueSkillThroughTime", quietly = TRUE)) {
    stop(
      paste(
        "The TrueSkillThroughTime package is not installed or not available",
        "to this R session. Install/load it and then implement the exact API call",
        "inside run_tstt_model()."
      ),
      call. = FALSE
    )
  }

  if (!requireNamespace("hash", quietly = TRUE)) {
    stop("The hash package is required by the TrueSkillThroughTime workflow.", call. = FALSE)
  }

  if (nrow(normalized_matches) == 0L) {
    message("No normalized matches available. Skipping TrueSkillThroughTime execution.")
    return(
      list(
        history = NULL,
        ratings = tibble(
          player_id = integer(),
          mu = numeric(),
          sigma = numeric()
        )
      )
    )
  }

  composition <- build_tstt_composition(normalized_matches)
  results <- build_tstt_results(normalized_matches)
  times <- build_tstt_times(normalized_matches)

  history <- TrueSkillThroughTime::History(
    composition = composition,
    results = results,
    times = times,
    priors = hash::hash(),
    beta = beta,
    gamma = gamma
  )

  ratings <- extract_tstt_posteriors(history)

  list(
    history = history,
    ratings = ratings
  )
}

build_rating_snapshot <- function(model_results, player_metadata, start_date, stop_date, beta, gamma) {
  if (is.null(model_results)) {
    return(NULL)
  }

  raw_ratings <- model_results$ratings %>%
    rename(
      raw_mu = mu,
      raw_sigma = sigma
    )

  projected_ratings <- project_posteriors_to_date(
    ratings = model_results$ratings,
    player_metadata = player_metadata,
    as_of_date = stop_date,
    gamma = gamma
  ) %>%
    rename(
      projected_mu = mu,
      projected_sigma = sigma
    )

  projection_days_value <- if (is.na(stop_date)) {
    rep(NA_real_, nrow(player_metadata))
  } else {
    pmax(0, as.numeric(stop_date - player_metadata$last_game_date))
  }

  rating_snapshot <- player_metadata %>%
    left_join(raw_ratings, by = "player_id") %>%
    left_join(projected_ratings, by = "player_id") %>%
    mutate(
      projection_days = projection_days_value,
      sigma_inflation = projected_sigma - raw_sigma,
      mu = projected_mu,
      sigma = projected_sigma,
      conservative_rating = mu - 3 * sigma,
      start_date = ifelse(is.na(start_date), NA_character_, as.character(start_date)),
      stop_date = ifelse(is.na(stop_date), NA_character_, as.character(stop_date)),
      beta = beta,
      gamma = gamma,
      model_name = MODEL_NAME,
      model_version = MODEL_VERSION,
      model_run_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    ) %>%
    select(
      player_id,
      player_name_latest,
      mu,
      sigma,
      conservative_rating,
      raw_mu,
      raw_sigma,
      projected_mu,
      projected_sigma,
      projection_days,
      sigma_inflation,
      games_played,
      first_game_date,
      last_game_date,
      last_event_id,
      last_event_name,
      start_date,
      stop_date,
      beta,
      gamma,
      model_name,
      model_version,
      model_run_at
    ) %>%
    arrange(desc(conservative_rating), desc(mu), player_id)

  rating_snapshot
}

print_rating_projection_summary <- function(rating_snapshot, top_n = 10L) {
  if (is.null(rating_snapshot) || nrow(rating_snapshot) == 0L) {
    cat("No projected rating snapshot available.\n")
    return(invisible(NULL))
  }

  cat("\nProjected snapshot note:\n")
  cat("`raw_mu` / `raw_sigma` are the posteriors at the player's last observed match.\n")
  cat("`projected_mu` / `projected_sigma` are advanced to STOP_DATE using gamma-based uncertainty inflation.\n")
  cat("`mu` / `sigma` in the snapshot are the projected values used for ranking.\n")

  cat("\nLargest sigma inflation through STOP_DATE:\n")
  print(
    rating_snapshot %>%
      select(
        player_id,
        player_name_latest,
        last_game_date,
        projection_days,
        raw_sigma,
        projected_sigma,
        sigma_inflation
      ) %>%
      arrange(desc(sigma_inflation), player_id) %>%
      slice_head(n = top_n)
  )
}
