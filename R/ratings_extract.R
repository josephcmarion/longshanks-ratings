fetch_raw_games <- function(con, start_date, stop_date, exclude_events = integer()) {
  games <- DBI::dbReadTable(con, "games")
  events <- DBI::dbReadTable(con, "event_scan") %>%
    dplyr::select(event_id, event_name, event_date)

  raw_games <- games %>%
    left_join(events, by = join_by(event_id)) %>%
    mutate(
      event_id = as.integer(event_id),
      round_id = as.integer(round_id),
      match_id = as.integer(match_id),
      player_id = as.integer(player_id),
      event_date = as.Date(event_date),
      result = tolower(result)
    ) %>%
    filter(
      !is.na(event_date),
      result %in% c("win", "loss")
    )

  if (length(exclude_events) > 0L) {
    raw_games <- raw_games %>% filter(!(event_id %in% exclude_events))
  }

  if (!is.na(start_date)) {
    raw_games <- raw_games %>% filter(event_date >= start_date)
  }

  if (!is.na(stop_date)) {
    raw_games <- raw_games %>% filter(event_date <= stop_date)
  }

  raw_games %>%
    group_by(event_id, round_id, match_id) %>%
    filter(!any(is.na(player_id))) %>%
    ungroup() %>%
    arrange(event_date, event_id, round_id, match_id, player_id) %>%
    dplyr::select(
      event_id,
      event_name,
      event_date,
      round_id,
      match_id,
      player_id,
      player_name,
      result
    )
}
