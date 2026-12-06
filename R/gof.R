# Goodness-of-fit statistics ----------------------------------------------

#' Compute goodness-of-fit statistics for one fitted distribution
#'
#' @param fit A `rainfitr_fit` object or a `fitdist` object.
#' @param x Numeric vector of observations.
#'
#' @return A named list containing KS, AD, and CvM statistics.
#'
#' @keywords internal
gof_one_fit <- function(fit, x) {

  if (inherits(fit, "rainfitr_fit")) {
    fitdist_object <- fit$fit
    distribution <- fit$distribution
  } else {
    fitdist_object <- fit
    distribution <- fitdist_object$distname
  }

  stopifnot(
    inherits(fitdist_object, "fitdist"),
    is.numeric(x)
  )

  x <- sort(x[is.finite(x)])

  gof <- tryCatch(
    fitdistrplus::gofstat(
      fitdist_object,
      chisq = FALSE
    ),
    error = function(e) e
  )

  if (!inherits(gof, "error")) {
    return(
      list(
        ks = unname(gof$ks),
        ad = unname(gof$ad),
        cvm = unname(gof$cvm)
      )
    )
  }

  # Fallback: compute KS, AD and CvM directly from the fitted CDF.
  package_name <- distribution_packages[[distribution]]

  if (is.null(package_name) || package_name == "stats") {
    package_name <- "stats"
  }

  cdf_function <- getExportedValue(
    package_name,
    paste0("p", distribution)
  )

  u <- do.call(
    cdf_function,
    c(
      list(q = x),
      as.list(fitdist_object$estimate)
    )
  )

  n <- length(x)
  i <- seq_len(n)

  ks <- max(
    abs(u - i / n),
    abs(u - (i - 1) / n)
  )

  ad <- -n - mean(
    (2 * i - 1) *
      (log(u) + log(1 - rev(u)))
  )

  cvm <- 1 / (12 * n) + sum(
    ((2 * i - 1) / (2 * n) - u)^2
  )

  list(
    ks = unname(ks),
    ad = unname(ad),
    cvm = unname(cvm)
  )
}


# Internal metric utilities -----------------------------------------------

validate_metrics <- function(metrics) {

  match.arg(
    arg = metrics,
    choices = c("ks", "ad", "cvm", "aic", "bic"),
    several.ok = TRUE
  )
}

metric_column_names <- function(metrics) {

  metric_columns <- c(
    ks = "ks_statistic",
    ad = "ad_statistic",
    cvm = "cvm_statistic",
    aic = "aic",
    bic = "bic"
  )

  unname(metric_columns[metrics])
}


# Goodness-of-fit table ----------------------------------------------------

#' Create a goodness-of-fit table for fitted distributions
#'
#' @param fit A `rainfitr_fit` or `rainfitr_multiple` object.
#' @param metrics Character vector of metrics to include.
#'
#' @return A `data.frame` of goodness-of-fit results.
#'
#' @export
gof_table <- function(fit,
                      metrics = c("ks", "ad", "cvm", "aic", "bic")) {

  metrics <- validate_metrics(metrics)

  if (inherits(fit, "rainfitr_multiple")) {
    results <- fit$successful_results
  } else if (inherits(fit, "rainfitr_fit")) {
    results <- list(fit)
    names(results) <- fit$distribution
  } else {
    stop(
      "`fit` must be a `rainfitr_fit` or `rainfitr_multiple` object.",
      call. = FALSE
    )
  }

  if (length(results) == 0) {
    stop("No successful distribution fits are available.", call. = FALSE)
  }

  rows <- lapply(
    names(results),
    function(distribution) {

      one_fit <- results[[distribution]]
      gof <- one_fit$gof

      row <- data.frame(
        distribution = distribution,
        stringsAsFactors = FALSE
      )

      if ("ks" %in% metrics) {
        row$ks_statistic <- gof$ks
      }

      if ("ad" %in% metrics) {
        row$ad_statistic <- gof$ad
      }

      if ("cvm" %in% metrics) {
        row$cvm_statistic <- gof$cvm
      }

      if ("aic" %in% metrics) {
        row$aic <- one_fit$aic
      }

      if ("bic" %in% metrics) {
        row$bic <- one_fit$bic
      }

      row
    }
  )

  out <- do.call(rbind, rows)

  # Sort by the first requested metric, smallest is best.
  sort_column <- metric_column_names(metrics[1])

  out <- out[order(out[[sort_column]]), , drop = FALSE]
  rownames(out) <- NULL

  out
}
