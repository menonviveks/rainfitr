#' Probability plot for one fitted calendar period
#'
#' @param fit_object A `rainfitr_multiple` object.
#' @param level Confidence level.
#' @param n_boot Number of bootstrap replicates.
#' @param seed Random seed.
#' @param x_lab X-axis label.
#' @param y_lab Y-axis label.
#'
#' @return A `ggplot` object.
#' @export
plot_probability <- function(fit_object,
                             level = 0.95,
                             n_boot = 2000,
                             seed = 123,
                             x_lab = "Rainfall (mm)",
                             y_lab = "Non-exceedance probability") {

  best <- select_best_distribution(fit_object, "composite")
  dist <- get_distribution(best)
  fit <- fit_object$fits[[best]]

  x <- sort(fit$data)
  n <- length(x)

  p_emp <- (seq_len(n) - 0.5) / n
  p_fit <- dist$pdist(x, fit$estimate)

  set.seed(seed)

  boot_curves <- purrr::map_dfr(seq_len(n_boot), function(b) {
    xb <- sample(x, size = n, replace = TRUE)

    refit <- tryCatch(
      fit_one_distribution(xb, best, fit$method),
      error = function(e) NULL
    )

    if (is.null(refit)) {
      return(NULL)
    }

    dplyr::tibble(
      rainfall_mm = x,
      probability = dist$pdist(x, refit$estimate),
      boot = b
    )
  })

  alpha <- 1 - level

  band <- boot_curves |>
    dplyr::group_by(.data$rainfall_mm) |>
    dplyr::summarise(
      lower = stats::quantile(.data$probability, alpha / 2, na.rm = TRUE),
      upper = stats::quantile(.data$probability, 1 - alpha / 2, na.rm = TRUE),
      .groups = "drop"
    )

  ggplot2::ggplot() +
    ggplot2::geom_ribbon(
      data = band,
      ggplot2::aes(
        x = .data$rainfall_mm,
        ymin = .data$lower,
        ymax = .data$upper
      ),
      fill = "steelblue",
      alpha = 0.20
    ) +
    ggplot2::geom_point(
      ggplot2::aes(x = x, y = p_emp),
      colour = "black",
      size = 1.3
    ) +
    ggplot2::geom_line(
      ggplot2::aes(x = x, y = p_fit),
      colour = "red",
      linewidth = 1
    ) +
    ggplot2::scale_y_continuous(
      labels = function(p) paste0(100 * p, "%"),
      limits = c(0, 1)
    ) +
    ggplot2::labs(
      x = x_lab,
      y = y_lab
    ) +
    ggplot2::theme_minimal()
}

#' Probability plot for one calendar period
#'
#' @param period_fit A `rainfitr_period` object.
#' @param ... Values identifying the required period.
#' @param level Confidence level.
#' @param n_boot Number of bootstrap replicates.
#' @param seed Random seed.
#'
#' @return A `ggplot` object.
#' @export
plot_period_probability <- function(period_fit,
                                    ...,
                                    level = 0.95,
                                    n_boot = 2000,
                                    seed = 123) {

  requested <- dplyr::tibble(...)

  missing <- setdiff(period_fit$group_vars, names(requested))

  if (length(missing) > 0) {
    stop(
      "Specify values for: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  key <- paste(
    vapply(period_fit$group_vars, function(v) {
      as.character(requested[[v]][1])
    }, character(1)),
    collapse = "__"
  )

  if (!key %in% names(period_fit$fits)) {
    stop(
      "No fitted distributions found for group key: ",
      key,
      call. = FALSE
    )
  }

  plot_probability(
    period_fit$fits[[key]],
    level = level,
    n_boot = n_boot,
    seed = seed,
    x_lab = paste0(period_fit$value_var, " (original units)")
  )
}

#' Save a probability plot with an informative filename
#'
#' @param period_fit A `rainfitr_period` object.
#' @param ... Values identifying the required period.
#' @param output_dir Directory where the PNG will be saved.
#' @param level Confidence level.
#' @param n_boot Number of bootstrap replicates.
#' @param seed Random seed.
#' @param width Plot width in inches.
#' @param height Plot height in inches.
#' @param dpi Plot resolution.
#'
#' @return Invisibly returns the saved file path.
#' @export
save_probability_plot <- function(period_fit,
                                  ...,
                                  output_dir = ".",
                                  level = 0.95,
                                  n_boot = 2000,
                                  seed = 123,
                                  width = 7,
                                  height = 5,
                                  dpi = 300) {

  requested <- dplyr::tibble(...)

  missing <- setdiff(period_fit$group_vars, names(requested))

  if (length(missing) > 0) {
    stop(
      "Specify values for: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  key <- paste(
    vapply(period_fit$group_vars, function(v) {
      as.character(requested[[v]][1])
    }, character(1)),
    collapse = "__"
  )

  if (!key %in% names(period_fit$fits)) {
    stop(
      "No fitted distributions found for group key: ",
      key,
      call. = FALSE
    )
  }

  fit_object <- period_fit$fits[[key]]
  best <- select_best_distribution(fit_object, "composite")

  # Build filename from district, period, and best distribution
  filename_parts <- c(
    period_fit$group_vars,
    best
  )

  filename <- paste0(
    "probability_",
    paste(filename_parts, collapse = "_"),
    ".png"
  )

  # Sanitize filename (replace problematic characters)
  filename <- gsub("[^A-Za-z0-9._-]", "_", filename)

  file_path <- file.path(output_dir, filename)

  p <- plot_probability(
    fit_object,
    level = level,
    n_boot = n_boot,
    seed = seed,
    x_lab = paste0(period_fit$value_var, " (original units)")
  )

  ggplot2::ggsave(
    filename = file_path,
    plot = p,
    width = width,
    height = height,
    dpi = dpi
  )

  invisible(file_path)
}
