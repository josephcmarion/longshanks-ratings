MODEL_NAME <- "TrueSkillThroughTime"
MODEL_VERSION <- "v1-skeleton"
PRIOR_MU <- 0
PRIOR_SIGMA <- 6

# Keep this separate from the spec'd extraction rules so it is easy to remove later.
EXCLUDE_EVENTS <- c(
  10744,
  12635,
  12928,
  13827,
  14334,
  16156,
  16350,
  19165,
  19296,
  20429,
  22176,
  25101,
  30050
)

parse_optional_date <- function(x) {
  if (is.null(x) || length(x) == 0L || is.na(x) || identical(x, "NULL")) {
    return(as.Date(NA))
  }

  parsed <- as.Date(x)
  if (is.na(parsed)) {
    stop(sprintf("Invalid date: %s", x), call. = FALSE)
  }

  parsed
}

validate_inputs <- function(db_path, start_date, stop_date) {
  if (!file.exists(db_path)) {
    stop(sprintf("Database file does not exist: %s", db_path), call. = FALSE)
  }

  if (!is.na(start_date) && !is.na(stop_date) && start_date > stop_date) {
    stop("START_DATE must be on or before STOP_DATE.", call. = FALSE)
  }
}
