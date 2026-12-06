#' Fit distributions to rainfall calendar periods across years
#'
#' @param data A data frame.
#' @param period_var Calendar period column.
#' @param value_var Numeric rainfall column.
#' @param district_var Optional district or station column.
#' @param year_var Year column, used only for diagnostics.
#' @param distributions Candidate distributions.
#' @param method Estimation method.
#' @param min_n Minimum observations per period.
#' @param keep_fits Retain fitted objects?
#'
#' @return A `rainfitr_period` object.
#' @export
fit_period_distributions <- function(data,
                                     period_var,
                                     value_var,
                                     district_var = NULL,
                                     year_var = "year",
                                     distributions = list_distributions(),
                                     method = "mle",
                                     min_n = 20,
                                     keep_fits = TRUE) {

  validate_period_inputs(
    data, period_var, value_var, district_var, year_var
  )

  if (!is.null(district_var)) {
    group_vars <- c(district_var, period_var)
  } else {
    group_vars <- period_var
  }

  if (!is.null(year_var) && year_var %in% names(data)) {
    if (year_var %in% group_vars) {
      stop(
        "`year_var` must not be included in the fitting groups. ",
        "Observations are pooled across years within each calendar period.",
        call. = FALSE
      )
    }
  }

  grouped <- data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_vars))) |>
    dplyr::group_split()

  keys <- vapply(
    grouped,
    function(df) make_group_key(df, group_vars),
    character(1)
  )

  fits <- purrr::map(grouped, function(one_period) {
    x <- one_period[[value_var]]
    x <- x[is.finite(x)]

    if (length(x) < min_n) {
      return(NULL)
    }

    tryCatch(
      fit_distributions(x, distributions, method),
      error = function(e) NULL
    )
  })

  names(fits) <- keys
  fits <- purrr::compact(fits)

  if (length(fits) == 0) {
    stop(
      "No calendar period had enough observations for fitting.",
      call. = FALSE
    )
  }

  n_years <- if (!is.null(year_var) && year_var %in% names(data)) {
    length(unique(data[[year_var]]))
  } else {
    NA_integer_
  }

  gof <- purrr::imap_dfr(fits, function(fit, key) {
    parts <- strsplit(key, "__", fixed = TRUE)[[1]]

    group_values <- as.data.frame(
      setNames(as.list(parts), group_vars)
    )

    gof_one_fit(fit) |>
      dplyr::bind_cols(group_values) |>
      dplyr::mutate(n_years = n_years) |>
      dplyr::relocate(
        dplyr::all_of(group_vars), n_years, .before = 1
      )
  })

  best <- gof |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_vars))) |>
    dplyr::slice_min(.data$composite_rank, n = 1, with_ties = FALSE) |>
    dplyr::ungroup()

  structure(
    list(
      data = data,
      period_var = period_var,
      district_var = district_var,
      value_var = value_var,
      group_vars = group_vars,
      distributions = distributions,
      method = method,
      min_n = min_n,
      fits = if (keep_fits) fits else NULL,
      gof = gof,
      best = best
    ),
    class = "rainfitr_period"
  )
}
