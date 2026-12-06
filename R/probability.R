#' @importFrom rlang .data
NULL

# Internal helpers ---------------------------------------------------------

.get_fit_object <- function(fit) {

  if (inherits(fit, "rainfitr_fit")) {
    return(fit)
  }

  if (!is.null(fit$best)) {
    best_name <- fit$best
  } else if (!is.null(fit$results) && nrow(best_table(fit)) > 0) {
    best_name <- best_table(fit)$distribution[1]
  } else {
    stop(
      "Could not identify the best fitted distribution.",
      call. = FALSE
    )
  }

  selected <- Filter(
    function(z) {
      inherits(z, "rainfitr_fit") &&
        identical(z$distribution, best_name)
    },
    fit$results
  )

  if (length(selected) == 0) {
    stop(
      "No successful fit was found for distribution '",
      best_name,
      "'.",
      call. = FALSE
    )
  }

  selected[[1]]
}


.get_parameter_vector <- function(fit_object) {

  dist <- get_distribution(fit_object$distribution)

  if (is.null(dist$start)) {
    stop(
      "Distribution '",
      fit_object$distribution,
      "' does not provide starting values, so its parameter order ",
      "cannot be determined.",
      call. = FALSE
    )
  }

  start_values <- dist$start(fit_object$data)
  parameter_names <- names(start_values)

  if (is.null(parameter_names) || any(!nzchar(parameter_names))) {
    stop(
      "Starting values for distribution '",
      fit_object$distribution,
      "' must be a named vector.",
      call. = FALSE
    )
  }

  estimates <- fit_object$fit$estimate

  missing_parameters <- setdiff(parameter_names, names(estimates))

  if (length(missing_parameters) > 0) {
    stop(
      "The fitted parameters for distribution '",
      fit_object$distribution,
      "' do not include: ",
      paste(missing_parameters, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  unname(estimates[parameter_names])
}


.bootstrap_fit_parameters <- function(fit_object, n_boot) {

  dist <- get_distribution(fit_object$distribution)
  x <- fit_object$data

  .attach_distribution_package(fit_object$distribution)

  bootstrap_parameters <- vector(
    mode = "list",
    length = n_boot
  )

  last_error <- NULL

  for (b in seq_len(n_boot)) {

    xb <- sample(
      x = x,
      size = length(x),
      replace = TRUE
    )

    start_values <- as.list(dist$start(xb))

    bootstrap_fit <- tryCatch(
      .quiet_nan_check(
        fitdistrplus::fitdist(
          data = xb,
          distr = fit_object$distribution,
          start = start_values,
          fix.arg = dist$fixed,
          lower = dist$lower,
          upper = dist$upper
        )
      ),
      error = function(e) {
        last_error <<- conditionMessage(e)
        NULL
      }
    )

    if (!is.null(bootstrap_fit)) {
      bootstrap_parameters[[b]] <- bootstrap_fit$estimate
    }
  }

  bootstrap_parameters <- Filter(
    function(z) !is.null(z),
    bootstrap_parameters
  )

  if (length(bootstrap_parameters) == 0) {
    stop(
      "Bootstrap fitting failed for all resamples.",
      if (!is.null(last_error)) paste0(" Last error: ", last_error) else "",
      call. = FALSE
    )
  }

  bootstrap_parameters
}


.check_probability_type <- function(probability_type) {

  probability_type <- tolower(trimws(probability_type))

  if (!probability_type %in% c(
    "non-exceedance",
    "exceedance"
  )) {
    stop(
      "probability_type must be either ",
      "'non-exceedance' or 'exceedance'.",
      call. = FALSE
    )
  }

  probability_type
}


.convert_probabilities <- function(probs,
                                   probability_type) {

  if (probability_type == "non-exceedance") {
    return(probs)
  }

  1 - probs
}


.quiet_nan_check <- function(expr) {

  withCallingHandlers(
    expr,
    warning = function(w) {
      if (grepl(
        "should return a vector of with NaN values",
        conditionMessage(w),
        fixed = TRUE
      )) {
        invokeRestart("muffleWarning")
      }
    }
  )
}


# Rainfall values at probabilities -----------------------------------------

#' Rainfall values for probabilities with bootstrap confidence intervals
#'
#' Calculates the rainfall amount corresponding to one or more
#' non-exceedance or exceedance probabilities.
#'
#' For `probability_type = "non-exceedance"`, a probability of 0.95 gives
#' the rainfall amount exceeded with 5% probability.
#'
#' For `probability_type = "exceedance"`, a probability of 0.05 gives the
#' rainfall amount exceeded with 5% probability.
#'
#' @param fit A `rainfitr_fit` object or a `rainfitr_multiple` object.
#' @param probs A single probability or a numeric vector/range of
#'   probabilities between 0 and 1.
#' @param probability_type Either `"non-exceedance"` or `"exceedance"`.
#' @param n_boot Number of bootstrap resamples.
#' @param ci_level Confidence level for the bootstrap intervals.
#'
#' @return A data frame with columns `probability_type`, `probability`,
#'   `non_exceedance_probability`, `rainfall_mm`, `ci_lower`, and
#'   `ci_upper`.
#'
#' @export
rainfall_at_probability <- function(fit,
                                    probs = c(0.50, 0.75, 0.80, 0.90, 0.95, 0.99),
                                    probability_type = "non-exceedance",
                                    n_boot = 2000,
                                    ci_level = 0.95) {

  probability_type <- .check_probability_type(probability_type)

  stopifnot(
    is.numeric(probs),
    all(probs > 0 & probs < 1),
    is.numeric(n_boot),
    length(n_boot) == 1,
    n_boot >= 1,
    is.numeric(ci_level),
    length(ci_level) == 1,
    ci_level > 0,
    ci_level < 1
  )

  probs <- sort(unique(probs))
  non_exceedance_probs <- .convert_probabilities(
    probs = probs,
    probability_type = probability_type
  )

  fit_object <- .get_fit_object(fit)

  dist <- get_distribution(fit_object$distribution)
  par <- .get_parameter_vector(fit_object)

  rainfall_values <- dist$qdist(
    p = non_exceedance_probs,
    par = par
  )

  bootstrap_parameters <- .bootstrap_fit_parameters(
    fit_object = fit_object,
    n_boot = n_boot
  )

  bootstrap_rainfall <- do.call(
    rbind,
    lapply(
      X = bootstrap_parameters,
      FUN = function(par_b) {
        as.numeric(
          dist$qdist(
            p = non_exceedance_probs,
            par = unname(par_b)
          )
        )
      }
    )
  )

  alpha <- 1 - ci_level
  lower_prob <- alpha / 2
  upper_prob <- 1 - alpha / 2

  ci_lower <- apply(
    bootstrap_rainfall,
    2,
    stats::quantile,
    probs = lower_prob,
    na.rm = TRUE
  )

  ci_upper <- apply(
    bootstrap_rainfall,
    2,
    stats::quantile,
    probs = upper_prob,
    na.rm = TRUE
  )

  data.frame(
    probability_type = probability_type,
    probability = probs,
    non_exceedance_probability = non_exceedance_probs,
    rainfall_mm = as.numeric(rainfall_values),
    ci_lower = as.numeric(ci_lower),
    ci_upper = as.numeric(ci_upper),
    stringsAsFactors = FALSE
  )
}


#' Rainfall values for probabilities with bootstrap confidence intervals
#'
#' Alias for [rainfall_at_probability()].
#'
#' @inheritParams rainfall_at_probability
#'
#' @return A data frame of probability, rainfall amount, and bootstrap
#'   confidence-interval limits.
#'
#' @export
quantile_table <- function(fit,
                           probs = c(0.50, 0.75, 0.80, 0.90, 0.95, 0.99),
                           probability_type = "non-exceedance",
                           n_boot = 2000,
                           ci_level = 0.95) {

  rainfall_at_probability(
    fit = fit,
    probs = probs,
    probability_type = probability_type,
    n_boot = n_boot,
    ci_level = ci_level
  )
}


# Probability plot with CI points ------------------------------------------

#' Plot rainfall values for probabilities with confidence intervals
#'
#' Creates a plot of probability against rainfall amount. Each probability
#' is shown as a point, with a vertical bootstrap confidence interval for
#' the rainfall amount.
#'
#' @param fit A `rainfitr_fit` object or a `rainfitr_multiple` object.
#' @param probs A single probability or a numeric vector/range of
#'   probabilities between 0 and 1.
#' @param probability_type Either `"non-exceedance"` or `"exceedance"`.
#' @param n_boot Number of bootstrap resamples.
#' @param ci_level Confidence level for the bootstrap intervals.
#'
#' @return A `ggplot` object.
#'
#' @export
plot_probability_points <- function(fit,
                                    probs = c(0.50, 0.75, 0.80, 0.90, 0.95, 0.99),
                                    probability_type = "non-exceedance",
                                    n_boot = 2000,
                                    ci_level = 0.95) {

  probability_data <- rainfall_at_probability(
    fit = fit,
    probs = probs,
    probability_type = probability_type,
    n_boot = n_boot,
    ci_level = ci_level
  )

  probability_label <- ifelse(
    probability_type == "non-exceedance",
    "Non-exceedance probability",
    "Exceedance probability"
  )

  ggplot2::ggplot(
    data = probability_data,
    mapping = ggplot2::aes(
      x = .data$probability,
      y = .data$rainfall_mm
    )
  ) +
    ggplot2::geom_pointrange(
      mapping = ggplot2::aes(
        ymin = .data$ci_lower,
        ymax = .data$ci_upper
      ),
      colour = "steelblue",
      linewidth = 0.8,
      size = 0.7
    ) +
    ggplot2::scale_x_continuous(
      labels = scales::percent,
      limits = c(0, 1)
    ) +
    ggplot2::labs(
      x = probability_label,
      y = "Rainfall (mm)",
      caption = paste0(
        n_boot,
        " bootstrap resamples; ",
        scales::percent(ci_level),
        " percentile confidence intervals"
      )
    ) +
    ggplot2::theme_minimal()
}


# Probability plot with shaded CI band -------------------------------------

#' Probability plot with shaded rainfall confidence band
#'
#' Creates a probability plot showing observed rainfall points, the fitted
#' distribution curve, and a shaded bootstrap confidence band. Rainfall is
#' shown on the x-axis and probability on the y-axis.
#'
#' @param fit A `rainfitr_fit` object or a `rainfitr_multiple` object.
#' @param probability_type Either `"non-exceedance"` or `"exceedance"`.
#' @param n_points Number of probabilities used to draw the fitted curve
#'   and confidence band.
#' @param n_boot Number of bootstrap resamples.
#' @param ci_level Confidence level for the shaded band.
#' @param show_data Logical. If `TRUE`, show observed rainfall points.
#'
#' @return A `ggplot` object.
#'
#' @export
plot_probability_band <- function(fit,
                                  probability_type = "non-exceedance",
                                  n_points = 101,
                                  n_boot = 2000,
                                  ci_level = 0.90,
                                  show_data = TRUE) {

  probability_type <- .check_probability_type(probability_type)

  stopifnot(
    is.numeric(n_points),
    length(n_points) == 1,
    n_points >= 3,
    is.numeric(n_boot),
    length(n_boot) == 1,
    n_boot >= 1,
    is.numeric(ci_level),
    length(ci_level) == 1,
    ci_level > 0,
    ci_level < 1,
    is.logical(show_data),
    length(show_data) == 1
  )

  # Fit and bootstrap -------------------------------------------------------

  fit_object <- .get_fit_object(fit)

  dist <- get_distribution(fit_object$distribution)
  par <- .get_parameter_vector(fit_object)

  plot_probabilities <- seq(
    from = 0.01,
    to = 0.99,
    length.out = n_points
  )

  non_exceedance_probs <- .convert_probabilities(
    probs = plot_probabilities,
    probability_type = probability_type
  )

  fitted_rainfall <- dist$qdist(
    p = non_exceedance_probs,
    par = par
  )

  bootstrap_parameters <- .bootstrap_fit_parameters(
    fit_object = fit_object,
    n_boot = n_boot
  )

  bootstrap_rainfall <- do.call(
    rbind,
    lapply(
      X = bootstrap_parameters,
      FUN = function(par_b) {
        as.numeric(
          dist$qdist(
            p = non_exceedance_probs,
            par = unname(par_b)
          )
        )
      }
    )
  )

  alpha <- 1 - ci_level
  lower_prob <- alpha / 2
  upper_prob <- 1 - alpha / 2

  ci_lower <- apply(
    bootstrap_rainfall, 2, stats::quantile,
    probs = lower_prob, na.rm = TRUE
  )

  ci_upper <- apply(
    bootstrap_rainfall, 2, stats::quantile,
    probs = upper_prob, na.rm = TRUE
  )

  # Plot data ---------------------------------------------------------------

  fitted_data <- data.frame(
    probability = plot_probabilities,
    fitted_rainfall = as.numeric(fitted_rainfall),
    ci_lower = as.numeric(ci_lower),
    ci_upper = as.numeric(ci_upper),
    stringsAsFactors = FALSE
  )

  x_observed <- sort(fit_object$data)
  n_observed <- length(x_observed)
  observed_non_exceedance <- seq_len(n_observed) / (n_observed + 1)

  observed_data <- data.frame(
    observed_rainfall = x_observed,
    probability = if (probability_type == "non-exceedance") {
      observed_non_exceedance
    } else {
      1 - observed_non_exceedance
    },
    stringsAsFactors = FALSE
  )

  probability_label <- if (probability_type == "non-exceedance") {
    "Non-exceedance probability"
  } else {
    "Exceedance probability"
  }

  band_label <- paste0(scales::percent(ci_level), " confidence band")

  observed_key <- "Observed rainfall"
  fitted_key <- "Fitted distribution"
  limits_key <- "Confidence limits"

  # Layers ------------------------------------------------------------------

  p <- ggplot2::ggplot() +
    ggplot2::geom_ribbon(
      data = fitted_data,
      mapping = ggplot2::aes(
        y = .data$probability,
        xmin = .data$ci_lower,
        xmax = .data$ci_upper,
        fill = band_label
      ),
      alpha = 0.45,
      colour = NA
    ) +
    ggplot2::geom_path(
      data = fitted_data,
      mapping = ggplot2::aes(
        x = .data$ci_lower,
        y = .data$probability,
        colour = limits_key,
        linetype = limits_key
      ),
      linewidth = 0.8
    ) +
    ggplot2::geom_path(
      data = fitted_data,
      mapping = ggplot2::aes(
        x = .data$ci_upper,
        y = .data$probability,
        colour = limits_key,
        linetype = limits_key
      ),
      linewidth = 0.8
    ) +
    ggplot2::geom_path(
      data = fitted_data,
      mapping = ggplot2::aes(
        x = .data$fitted_rainfall,
        y = .data$probability,
        colour = fitted_key,
        linetype = fitted_key
      ),
      linewidth = 1.3
    )

  if (show_data) {
    p <- p +
      ggplot2::geom_point(
        data = observed_data,
        mapping = ggplot2::aes(
          x = .data$observed_rainfall,
          y = .data$probability,
          colour = observed_key
        ),
        shape = 16,
        size = 2.8,
        alpha = 0.85
      )

    breaks <- c(observed_key, fitted_key, limits_key)
    colours <- c("#d1495b", "#111111", "#1f5f8b")
    linetypes <- c("blank", "solid", "dashed")
    key_shape <- c(16, NA, NA)
    key_width <- c(0, 1.3, 0.8)
  } else {
    breaks <- c(fitted_key, limits_key)
    colours <- c("#111111", "#1f5f8b")
    linetypes <- c("solid", "dashed")
    key_shape <- c(NA, NA)
    key_width <- c(1.3, 0.8)
  }

  # Scales, labels and theme ------------------------------------------------

  p +
    ggplot2::scale_fill_manual(
      name = NULL,
      values = stats::setNames("#6baed6", band_label)
    ) +
    ggplot2::scale_colour_manual(
      name = NULL,
      values = stats::setNames(colours, breaks),
      breaks = breaks,
      limits = breaks
    ) +
    ggplot2::scale_linetype_manual(
      name = NULL,
      values = stats::setNames(linetypes, breaks),
      breaks = breaks,
      limits = breaks
    ) +
    ggplot2::guides(
      colour = ggplot2::guide_legend(
        order = 1,
        override.aes = list(shape = key_shape, linewidth = key_width)
      ),
      fill = ggplot2::guide_legend(order = 2)
    ) +
    ggplot2::scale_y_continuous(
      labels = scales::percent,
      limits = c(0, 1),
      expand = ggplot2::expansion(mult = c(0.01, 0.02))
    ) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = c(0.02, 0.03))
    ) +
    ggplot2::labs(
      x = "Weekly rainfall (mm)",
      y = probability_label,
      caption = paste0(n_boot, " bootstrap resamples")
    ) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      plot.caption = ggplot2::element_text(colour = "grey45"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "grey90"),
      legend.position = "bottom",
      legend.box = "horizontal",
      axis.title = ggplot2::element_text(colour = "grey20")
    )
}
