build_valid_match_keys <- function(raw_games) {
  raw_games %>%
    group_by(event_id, event_name, event_date, round_id, match_id) %>%
    summarise(
      row_count = n(),
      win_rows = sum(result == "win"),
      loss_rows = sum(result == "loss"),
      any_missing_player = any(is.na(player_id)),
      .groups = "drop"
    ) %>%
    filter(
      row_count == 2L,
      win_rows == 1L,
      loss_rows == 1L,
      !any_missing_player
    ) %>%
    dplyr::select(event_id, round_id, match_id)
}

normalize_matches <- function(raw_games) {
  valid_match_keys <- build_valid_match_keys(raw_games)

  valid_rows <- raw_games %>%
    inner_join(valid_match_keys, by = c("event_id", "round_id", "match_id")) %>%
    group_by(event_id, event_name, event_date, round_id, match_id) %>%
    arrange(player_id, .by_group = TRUE) %>%
    mutate(player_slot = row_number()) %>%
    ungroup()

  if (nrow(valid_rows) == 0L) {
    return(tibble(
      event_id = integer(),
      event_name = character(),
      event_date = as.Date(character()),
      round_id = integer(),
      match_id = integer(),
      player_a_id = integer(),
      player_a_name = character(),
      player_b_id = integer(),
      player_b_name = character(),
      winner_id = integer(),
      loser_id = integer(),
      player_a_won = integer()
    ))
  }

  player_a <- valid_rows %>%
    filter(player_slot == 1L) %>%
    transmute(
      event_id,
      round_id,
      match_id,
      player_a_id = player_id,
      player_a_name = player_name
    )

  player_b <- valid_rows %>%
    filter(player_slot == 2L) %>%
    transmute(
      event_id,
      round_id,
      match_id,
      player_b_id = player_id,
      player_b_name = player_name
    )

  winners <- valid_rows %>%
    filter(result == "win") %>%
    transmute(
      event_id,
      round_id,
      match_id,
      winner_id = player_id
    )

  losers <- valid_rows %>%
    filter(result == "loss") %>%
    transmute(
      event_id,
      round_id,
      match_id,
      loser_id = player_id
    )

  valid_rows %>%
    distinct(event_id, event_name, event_date, round_id, match_id) %>%
    left_join(player_a, by = c("event_id", "round_id", "match_id")) %>%
    left_join(player_b, by = c("event_id", "round_id", "match_id")) %>%
    left_join(winners, by = c("event_id", "round_id", "match_id")) %>%
    left_join(losers, by = c("event_id", "round_id", "match_id")) %>%
    mutate(player_a_won = as.integer(player_a_id == winner_id)) %>%
    arrange(event_date, event_id, round_id, match_id)
}

build_player_match_log <- function(normalized_matches) {
  bind_rows(
    normalized_matches %>%
      transmute(
        player_id = player_a_id,
        player_name = player_a_name,
        event_id,
        event_name,
        event_date,
        round_id,
        match_id
      ),
    normalized_matches %>%
      transmute(
        player_id = player_b_id,
        player_name = player_b_name,
        event_id,
        event_name,
        event_date,
        round_id,
        match_id
      )
  ) %>%
    arrange(player_id, event_date, event_id, round_id, match_id)
}

build_player_snapshot_metadata <- function(normalized_matches) {
  player_log <- build_player_match_log(normalized_matches)

  if (nrow(player_log) == 0L) {
    return(tibble(
      player_id = integer(),
      player_name_latest = character(),
      games_played = integer(),
      first_game_date = as.Date(character()),
      last_game_date = as.Date(character()),
      last_event_id = integer(),
      last_event_name = character()
    ))
  }

  latest_names <- player_log %>%
    group_by(player_id) %>%
    arrange(event_date, event_id, round_id, match_id, .by_group = TRUE) %>%
    summarise(
      player_name_latest = dplyr::last(player_name),
      last_event_id = dplyr::last(event_id),
      last_event_name = dplyr::last(event_name),
      .groups = "drop"
    )

  player_log %>%
    group_by(player_id) %>%
    summarise(
      games_played = n(),
      first_game_date = min(event_date),
      last_game_date = max(event_date),
      .groups = "drop"
    ) %>%
    left_join(latest_names, by = "player_id") %>%
    arrange(desc(games_played), player_id)
}
