run_tstt_grid_search <- function(
  train_matches,
  test_matches,
  beta_values,
  gamma_values
) {
  train_player_metadata <- build_player_snapshot_metadata(train_matches)

  grid <- expand.grid(
    beta = beta_values,
    gamma = gamma_values,
    stringsAsFactors = FALSE
  ) %>%
    as_tibble() %>%
    arrange(beta, gamma)

  results <- vector("list", nrow(grid))

  for (i in seq_len(nrow(grid))) {
    beta <- grid$beta[[i]]
    gamma <- grid$gamma[[i]]

    message(sprintf("Running grid point %d/%d: beta=%.4f gamma=%.4f", i, nrow(grid), beta, gamma))

    model_results <- run_tstt_model(
      normalized_matches = train_matches,
      beta = beta,
      gamma = gamma,
      run_model = TRUE
    )

    predictions <- build_prediction_frame(
      test_matches = test_matches,
      ratings = model_results$ratings,
      player_metadata = train_player_metadata,
      beta = beta,
      gamma = gamma
    ) %>%
      mutate(beta = beta, gamma = gamma)

    metrics <- summarize_prediction_metrics(predictions) %>%
      filter(model == "tstt", seen_group == "all_matches") %>%
      mutate(beta = beta, gamma = gamma)

    results[[i]] <- metrics
  }

  bind_rows(results) %>%
    select(beta, gamma, test_matches, log_loss, brier_score, accuracy, player_a_win_rate)
}

write_metric_heatmap <- function(
  grid_results,
  metric_col,
  output_path,
  title,
  low_color = "#f7fbff",
  high_color = "#08306b",
  digits = 3
) {
  plot_data <- grid_results %>%
    arrange(beta, gamma)

  beta_values <- sort(unique(plot_data$beta))
  gamma_values <- sort(unique(plot_data$gamma))

  value_matrix <- matrix(
    NA_real_,
    nrow = length(gamma_values),
    ncol = length(beta_values),
    dimnames = list(as.character(gamma_values), as.character(beta_values))
  )

  for (i in seq_len(nrow(plot_data))) {
    beta_idx <- match(plot_data$beta[[i]], beta_values)
    gamma_idx <- match(plot_data$gamma[[i]], gamma_values)
    value_matrix[gamma_idx, beta_idx] <- plot_data[[metric_col]][[i]]
  }

  finite_values <- as.vector(value_matrix)
  finite_values <- finite_values[is.finite(finite_values)]

  if (length(finite_values) == 0L) {
    message(sprintf("No values available for %s heatmap.", metric_col))
    return(invisible(NULL))
  }

  output_dir <- dirname(output_path)
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }

  palette_fn <- grDevices::colorRampPalette(c(low_color, high_color))
  palette_values <- palette_fn(100)

  min_value <- min(finite_values)
  max_value <- max(finite_values)
  if (identical(min_value, max_value)) {
    max_value <- min_value + 1e-9
  }

  grDevices::png(filename = output_path, width = 900, height = 700, res = 120)
  on.exit(grDevices::dev.off(), add = TRUE)

  graphics::par(mar = c(6, 6, 4, 2) + 0.1)
  graphics::plot(
    x = c(0.5, length(beta_values) + 0.5),
    y = c(0.5, length(gamma_values) + 0.5),
    type = "n",
    xaxt = "n",
    yaxt = "n",
    xlab = "beta",
    ylab = "gamma",
    main = title
  )

  for (row in seq_along(gamma_values)) {
    for (col in seq_along(beta_values)) {
      value <- value_matrix[row, col]
      color_idx <- round((value - min_value) / (max_value - min_value) * 99) + 1
      color_idx <- min(max(color_idx, 1), 100)
      fill_color <- palette_values[[color_idx]]

      graphics::rect(
        xleft = col - 0.5,
        ybottom = row - 0.5,
        xright = col + 0.5,
        ytop = row + 0.5,
        col = fill_color,
        border = "white",
        lwd = 2
      )

      label <- format(round(value, digits), nsmall = digits)
      text_color <- if (color_idx > 65) "white" else "black"
      graphics::text(col, row, labels = label, cex = 1.1, col = text_color)
    }
  }

  graphics::axis(1, at = seq_along(beta_values), labels = beta_values)
  graphics::axis(2, at = seq_along(gamma_values), labels = gamma_values, las = 1)
  graphics::box()

  invisible(output_path)
}
