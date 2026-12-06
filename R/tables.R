# Internal helper ----------------------------------------------------------

.gof_value <- function(gof, name) {
  value <- gof[[name]]
  if (is.null(value)) {
    return(NA_real_)
  }
  unname(value)
}


# Goodness-of-fit tables --------------------------------------------------

#' Goodness-of-fit table
#'
#' Create a table of goodness-of-fit statistics and information criteria
#' for fitted rainfall distributions.
#'
#' @param fit A `rainfitr_multiple` or `rainfitr_period` object returned by
#'   [fit_distributions()] or [fit_period_distributions()].
#' @param metrics Character vector specifying the metrics to display.
#'   Possible values are `"ks"`, `"ad"`, `"cvm"`, `"aic"`, and `"bic"`.
#' @param ... Additional arguments passed to methods.
#'
#' @return A data frame with goodness-of-fit results.
#'
#' @export
gof_table <- function(
    fit,
    metrics = c("ks", "ad", "cvm", "aic", "bic"),
    ...
) {
  UseMethod("gof_table", fit)
}


#' Goodness-of-fit table for multiple distributions
#'
#' @param fit A `rainfitr_multiple` object.
#' @param metrics Character vector of metrics to display.
#' @param ... Additional arguments. Currently unused.
#'
#' @return A data frame with one row per fitted distribution.
#'
#' @export
gof_table.rainfitr_multiple <- function(
    fit,
    metrics = c("ks", "ad", "cvm", "aic", "bic"),
    ...
) {

  metrics <- validate_metrics(metrics)
  metric_columns <- metric_column_names(metrics)

  results <- fit$results

  if (length(results) == 0) {
    rlang::abort("No fitted distributions are available.")
  }

  out <- purrr::map_dfr(
    .x = results,
    .f = function(res) {

      if (is.null(res)) {
        return(NULL)
      }

      if (inherits(res, "rainfitr_fit_error")) {
        return(
          data.frame(
            distribution = res$distribution,
            n = length(res$data),
            loglik = NA_real_,
            aic = NA_real_,
            bic = NA_real_,
            ks_statistic = NA_real_,
            ad_statistic = NA_real_,
            cvm_statistic = NA_real_,
            parameters = NA_character_,
            error = res$error,
            stringsAsFactors = FALSE
          )
        )
      }

      gof <- res$gof

      data.frame(
        distribution = res$distribution,
        n = length(res$data),
        loglik = res$loglik,
        aic = res$aic,
        bic = res$bic,
        ks_statistic = .gof_value(gof, "ks"),
        ad_statistic = .gof_value(gof, "ad"),
        cvm_statistic = .gof_value(gof, "cvm"),
        parameters = res$parameters_text,
        error = NA_character_,
        stringsAsFactors = FALSE
      )
    }
  )

  if (nrow(out) == 0) {
    rlang::abort("No fitted distributions are available.")
  }

  selected_columns <- c(
    "distribution",
    "n",
    "loglik",
    metric_columns,
    "parameters"
  )

  if (any(!is.na(out$error))) {
    selected_columns <- c(selected_columns, "error")
  }

  dplyr::select(
    out,
    dplyr::all_of(selected_columns)
  )
}


#' Goodness-of-fit table for period-based fits
#'
#' @param fit A `rainfitr_period` object.
#' @param metrics Character vector of metrics to display.
#' @param ... Additional arguments. Currently unused.
#'
#' @return A data frame with one row per period and distribution.
#'
#' @export
gof_table.rainfitr_period <- function(
    fit,
    metrics = c("ks", "ad", "cvm", "aic", "bic"),
    ...
) {

  metrics <- validate_metrics(metrics)

  results <- fit$results

  if (length(results) == 0) {
    rlang::abort("No fitted distributions are available.")
  }

  out <- purrr::map_dfr(
    .x = seq_along(results),
    .f = function(i) {

      period_fit <- results[[i]]

      if (is.null(period_fit)) {
        return(NULL)
      }

      period_table <- gof_table(
        period_fit,
        metrics = metrics
      )

      period_columns <- data.frame(
        period = names(results)[i],
        stringsAsFactors = FALSE
      )

      if (!is.null(fit$district)) {
        period_columns$district <- fit$district
      }

      dplyr::bind_cols(
        period_columns,
        period_table
      )
    }
  )

  out
}


# Best-fitting distribution table -----------------------------------------

#' Best-fitting distribution table
#'
#' Identify the best-fitting distribution for each rainfall period using
#' a composite rank across selected goodness-of-fit and information criteria.
#'
#' @param fit A `rainfitr_multiple` or `rainfitr_period` object returned by
#'   [fit_distributions()] or [fit_period_distributions()].
#' @param selection_metrics Character vector specifying the metrics used
#'   to select the best distribution. Possible values are `"ks"`, `"ad"`,
#'   `"cvm"`, `"aic"`, and `"bic"`.
#' @param ... Additional arguments passed to methods.
#'
#' @return A data frame with the best-fitting distribution and parameters.
#'
#' @export
best_table <- function(
    fit,
    selection_metrics = c("ks", "ad", "cvm", "aic", "bic"),
    ...
) {
  UseMethod("best_table", fit)
}


#' Best-fitting distribution table for multiple distributions
#'
#' @param fit A `rainfitr_multiple` object.
#' @param selection_metrics Character vector of selection metrics.
#' @param ... Additional arguments. Currently unused.
#'
#' @return A one-row data frame with the best distribution and parameters.
#'
#' @export
best_table.rainfitr_multiple <- function(
    fit,
    selection_metrics = c("ks", "ad", "cvm", "aic", "bic"),
    ...
) {

  selection_metrics <- validate_metrics(selection_metrics)
  metric_columns <- metric_column_names(selection_metrics)

  results <- fit$results

  if (length(results) == 0) {
    rlang::abort("No fitted distributions are available.")
  }

  out <- purrr::map_dfr(
    .x = results,
    .f = function(res) {

      if (is.null(res) || inherits(res, "rainfitr_fit_error")) {
        return(NULL)
      }

      gof <- res$gof

      data.frame(
        distribution = res$distribution,
        n = length(res$data),
        loglik = res$loglik,
        aic = res$aic,
        bic = res$bic,
        ks_statistic = .gof_value(gof, "ks"),
        ad_statistic = .gof_value(gof, "ad"),
        cvm_statistic = .gof_value(gof, "cvm"),
        parameters = res$parameters_text,
        stringsAsFactors = FALSE
      )
    }
  )

  if (nrow(out) == 0) {
    rlang::abort("No distributions could be fitted.")
  }

  rank_columns <- paste0(
    selection_metrics,
    "_rank"
  )

  for (i in seq_along(selection_metrics)) {

    metric <- selection_metrics[i]
    metric_column <- metric_columns[i]
    rank_column <- rank_columns[i]

    out[[rank_column]] <- rank(
      out[[metric_column]],
      ties.method = "min",
      na.last = "keep"
    )
  }

  out$composite_rank <- rowSums(
    out[rank_columns],
    na.rm = TRUE
  )

  out <- dplyr::arrange(
    out,
    .data$composite_rank,
    .data$distribution
  )

  best <- out[1, ]

  best_distribution <- best$distribution

  best_result <- purrr::pluck(
    results,
    best_distribution
  )

  if (is.null(best_result)) {
    rlang::abort(
      sprintf(
        "The selected distribution '%s' could not be found.",
        best_distribution
      )
    )
  }

  parameter_names <- names(best_result$estimate)
  parameter_values <- unname(best_result$estimate)

  best$parameter_names <- paste(
    parameter_names,
    collapse = "; "
  )

  best$parameter_values <- paste(
    format(parameter_values, digits = 7),
    collapse = "; "
  )

  parameter_columns <- paste0(
    "par_",
    parameter_names
  )

  for (i in seq_along(parameter_names)) {
    best[[parameter_columns[i]]] <- parameter_values[i]
  }

  selected_columns <- c(
    "distribution",
    "n",
    "loglik",
    metric_columns,
    rank_columns,
    "composite_rank",
    "parameters",
    parameter_columns,
    "parameter_names",
    "parameter_values"
  )

  dplyr::select(
    best,
    dplyr::all_of(selected_columns)
  )
}


#' Best-fitting distribution table for period-based fits
#'
#' @param fit A `rainfitr_period` object.
#' @param selection_metrics Character vector of selection metrics.
#' @param ... Additional arguments. Currently unused.
#'
#' @return A one-row data frame with the best distribution and parameters.
#'
#' @export
best_table.rainfitr_period <- function(
    fit,
    selection_metrics = c("ks", "ad", "cvm", "aic", "bic"),
    ...
) {

  results <- fit$results

  if (length(results) == 0) {
    rlang::abort("No fitted distributions are available.")
  }

  out <- purrr::map_dfr(
    .x = seq_along(results),
    .f = function(i) {

      period_fit <- results[[i]]

      if (is.null(period_fit)) {
        return(NULL)
      }

      period_best <- best_table(
        period_fit,
        selection_metrics = selection_metrics
      )

      period_columns <- data.frame(
        period = names(results)[i],
        stringsAsFactors = FALSE
      )

      if (!is.null(fit$district)) {
        period_columns$district <- fit$district
      }

      dplyr::bind_cols(
        period_columns,
        period_best
      )
    }
  )

  out
}


# CSV export functions ----------------------------------------------------

#' Write a goodness-of-fit table to CSV
#'
#' @param fit A `rainfitr_multiple` or `rainfitr_period` object.
#' @param path Output CSV file path.
#' @param metrics Character vector of metrics to display.
#'
#' @return Invisibly returns the input `fit` object.
#'
#' @export
write_gof_table <- function(
    fit,
    path,
    metrics = c("ks", "ad", "cvm", "aic", "bic")
) {

  table <- gof_table(
    fit,
    metrics = metrics
  )

  readr::write_csv(table, path)

  invisible(fit)
}


#' Write a best-fitting distribution table to CSV
#'
#' @param fit A `rainfitr_multiple` or `rainfitr_period` object.
#' @param path Output CSV file path.
#' @param selection_metrics Character vector of selection metrics.
#'
#' @return Invisibly returns the input `fit` object.
#'
#' @export
write_best_table <- function(
    fit,
    path,
    selection_metrics = c("ks", "ad", "cvm", "aic", "bic")
) {

  table <- best_table(
    fit,
    selection_metrics = selection_metrics
  )

  readr::write_csv(table, path)

  invisible(fit)
}
