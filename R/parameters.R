#' Extract fitted parameters as separate columns
#'
#' Converts the estimated parameters of a fitted distribution into separate
#' columns. For example, a gamma fit with parameters `shape` and `scale`
#' produces columns named `par_shape` and `par_scale`.
#'
#' @param fit A `rainfitr_fit` object.
#'
#' @return A one-row data frame containing parameter estimates.
#' @export
extract_parameters <- function(fit) {

  estimates <- fit$estimate

  if (length(estimates) == 0) {
    return(
      dplyr::tibble(
        parameter_names = NA_character_,
        parameter_values = NA_character_
      )
    )
  }

  parameter_names <- names(estimates)
  parameter_values <- unname(estimates)

  out <- as.data.frame(
    setNames(
      as.list(parameter_values),
      paste0("par_", parameter_names)
    )
  )

  out$parameter_names <- paste(parameter_names, collapse = "; ")
  out$parameter_values <- paste(
    format(parameter_values, digits = 8),
    collapse = "; "
  )

  dplyr::as_tibble(out)
}

#' Extract parameters for all fitted distributions
#'
#' @param fit_object A `rainfitr_multiple` or `rainfitr_period` object.
#'
#' @return A data frame with one row per fitted distribution.
#' @export
parameters_table <- function(fit_object) {
  UseMethod("parameters_table")
}

#' @export
parameters_table.rainfitr_multiple <- function(fit_object) {

  extract_parameters(fit_object$fits[[fit_object$best]]) |>
    dplyr::mutate(
      distribution = fit_object$best,
      .before = 1
    )
}

#' @export
parameters_table.rainfitr_period <- function(fit_object) {

  purrr::imap_dfr(fit_object$fits, function(fit, key) {

    parts <- strsplit(key, "__", fixed = TRUE)[[1]]

    group_values <- as.data.frame(
      setNames(as.list(parts), fit_object$group_vars)
    )

    best <- select_best_distribution(fit, "composite")
    best_fit <- fit$fits[[best]]

    extract_parameters(best_fit) |>
      dplyr::mutate(
        distribution = best,
        .before = 1
      ) |>
      dplyr::bind_cols(group_values) |>
      dplyr::relocate(
        dplyr::all_of(fit_object$group_vars),
        .before = 1
      )
  })
}
