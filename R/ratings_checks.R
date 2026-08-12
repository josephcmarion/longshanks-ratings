print_extraction_summary <- function(raw_games, normalized_matches, player_metadata) {
  cat(sprintf("Raw game-side rows in date window: %d\n", nrow(raw_games)))
  cat(sprintf("Valid normalized matches: %d\n", nrow(normalized_matches)))
  cat(sprintf("Unique rated players: %d\n", nrow(player_metadata)))

  if (nrow(normalized_matches) > 0L) {
    cat(
      sprintf(
        "Match date range used: %s to %s\n",
        min(normalized_matches$event_date),
        max(normalized_matches$event_date)
      )
    )
  } else {
    cat("Match date range used: none\n")
  }
}

print_player_metadata_checks <- function(player_metadata, top_n = 10L) {
  if (nrow(player_metadata) == 0L) {
    cat("No valid players were found after match normalization.\n")
    return(invisible(NULL))
  }

  cat("\nTop players by games played:\n")
  print(player_metadata %>% slice_head(n = top_n))

  cat("\nMost recent player names in selected window:\n")
  print(
    player_metadata %>%
      select(player_id, player_name_latest, last_game_date, last_event_name) %>%
      slice_head(n = top_n)
  )
}
