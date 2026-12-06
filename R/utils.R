validate_period_inputs <- function(data,
                                   period_var,
                                   value_var,
                                   district_var = NULL,
                                   year_var = "year") {

  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }

  required <- c(period_var, value_var)

  if (!is.null(district_var)) {
    required <- c(required, district_var)
  }

  missing <- setdiff(required, names(data))

  if (length(missing) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  if (!is.numeric(data[[value_var]])) {
    stop("`value_var` must refer to a numeric column.", call. = FALSE)
  }

  if (!is.null(year_var) && year_var %in% names(data)) {
    if (year_var == period_var) {
      stop("`year_var` cannot be the same as `period_var`.", call. = FALSE)
    }
  }

  invisible(TRUE)
}

make_group_key <- function(df, group_vars) {
  paste(
    vapply(df[group_vars], function(x) as.character(x[1]), character(1)),
    collapse = "__"
  )
}

q_from_cdf <- function(p, par, pdist, lower = 0, upper = 1e6) {
  stats::uniroot(
    f = function(x) pdist(x, par) - p,
    interval = c(lower, upper),
    tol = 1e-10
  )$root
}
