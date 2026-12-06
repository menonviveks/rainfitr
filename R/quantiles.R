#' Estimate rainfall values at specified probabilities
#'
#' @param fit_object A `rainfitr_multiple` object.
#' @param probabilities Probabilities between 0 and 1.
#' @param ci Calculate bootstrap confidence intervals?
#' @param level Confidence level.
#' @param n_boot Number of bootstrap replicates.
#' @param seed Random seed.
#'
#' @return A data frame.
#' @export
period_quantiles_one <- function(fit_object,
                                 probabilities = seq(0.1, 0.9, by = 0.1),
                                 ci = TRUE,
                                 level = 0.95,
                                 n_boot = 2000,
                                 seed = 123) {

  stopifnot(
    is.numeric(probabilities),
    all(probabilities > 0 & probabilities < 1)
  )

  best <- select_best_distribution(fit_object, "composite")
  dist <- get_distribution(best)
  fit <- fit_object$fits[[best]]

  q_hat <- dist$qdist(probabilities, fit$estimate)

  if (!ci) {
    return(
      dplyr::tibble(
        distribution = best,
        probability = probabilities,
        rainfall_mm = q_hat
      )
    )
  }

  set.seed(seed)
  n <- length(fit$data)

  boot_matrix <- matrix(
    NA_real_,
    nrow = n_boot,
    ncol = length(probabilities)
  )

  for (b in seq_len(n_boot)) {
    xb <- sample(fit$data, size = n, replace = TRUE)

    refit <- tryCatch(
      fit_one_distribution(xb, best, fit$method),
      error = function(e) NULL
    )

    if (is.null(refit)) {
      next
    }

    boot_matrix[b, ] <- dist$qdist(probabilities, refit$estimate)
  }

  alpha <- 1 - level

  dplyr::tibble(
    distribution = best,
    probability = probabilities,
    rainfall_mm = q_hat,
    ci_lower = apply(
      boot_matrix, 2, stats::quantile,
      probs = alpha / 2, na.rm = TRUE
    ),
    ci_upper = apply(
      boot_matrix, 2, stats::quantile,
      probs = 1 - alpha / 2, na.rm = TRUE
    )
  )
}

#' Estimate rainfall quantiles for all calendar periods
#'
#' @param period_fit A `rainfitr_period` object.
#' @param probabilities Probabilities between 0 and 1.
#' @param level Confidence level.
#' @param n_boot Number of bootstrap replicates.
#' @param seed Random seed.
#'
#' @return A data frame.
#' @export
period_quantiles <- function(period_fit,
                             probabilities = seq(0.1, 0.9, by = 0.1),
                             level = 0.95,
                             n_boot = 2000,
                             seed = 123) {

  purrr::imap_dfr(period_fit$fits, function(fit, key) {

    parts <- strsplit(key, "__", fixed = TRUE)[[1]]

    group_values <- as.data.frame(
      setNames(as.list(parts), period_fit$group_vars)
    )

    period_quantiles_one(
      fit,
      probabilities = probabilities,
      ci = TRUE,
      level = level,
      n_boot = n_boot,
      seed = seed
    ) |>
      dplyr::bind_cols(group_values) |>
      dplyr::relocate(
        dplyr::all_of(period_fit$group_vars),
        .before = 1
      )
  })
}
