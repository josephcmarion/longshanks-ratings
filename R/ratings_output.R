write_rating_snapshot <- function(con, rating_snapshot) {
  if (is.null(rating_snapshot)) {
    message("No rating snapshot produced. Database write skipped.")
    return(invisible(NULL))
  }

  DBI::dbWriteTable(
    con,
    "player_ratings_current",
    rating_snapshot,
    overwrite = TRUE
  )
}
