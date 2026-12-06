# Internal helper ----------------------------------------------------------

# Attach the package that supplies a distribution's d/p/q functions so it
# masks same-named functions from other attached packages
# (e.g. actuar::dgumbel masking evd::dgumbel).
.attach_distribution_package <- function(distribution) {

  required_package <- distribution_packages[[distribution]]

  if (is.null(required_package) || required_package == "stats") {
    return(invisible(NULL))
  }

  if (!requireNamespace(required_package, quietly = TRUE)) {
    stop(
      "Package '", required_package,
      "' is required for distribution '", distribution, "'.",
      call. = FALSE
    )
  }

  pkg_name <- paste0("package:", required_package)

  if (pkg_name %in% search()) {
    suppressWarnings(
      detach(pkg_name, character.only = TRUE, unload = FALSE)
    )
  }

  suppressPackageStartupMessages(
    do.call(
      library,
      list(package = required_package, character.only = TRUE)
    )
  )

  invisible(NULL)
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


# Fit one probability distribution ----------------------------------------

#' Fit one probability distribution
#'
#' @param x Numeric vector of rainfall observations.
#' @param distribution Registered distribution name.
#' @param method Estimation method.
#'
#' @return A `rainfitr_fit` object.
#' @export
fit_one_distribution <- function(x,
                                 distribution,
                                 method = "mle") {

  stopifnot(is.numeric(x))
  x <- x[is.finite(x)]

  if (length(x) < 3) {
    stop(
      "At least three non-missing observations are required.",
      call. = FALSE
    )
  }

  dist <- get_distribution(distribution)

  .attach_distribution_package(distribution)

  start <- if (!is.null(dist$start)) {
    as.list(dist$start(x))
  } else {
    NULL
  }

  fixed <- if (!is.null(dist$fixed)) {
    as.list(dist$fixed)
  } else {
    NULL
  }

  fit <- tryCatch(
    .quiet_nan_check(
      fitdistrplus::fitdist(
        data = x,
        distr = distribution,
        method = method,
        start = start,
        fix.arg = fixed,
        lower = dist$lower,
        upper = dist$upper
      )
    ),
    error = function(e) e
  )

  if (inherits(fit, "error")) {
    return(
      structure(
        list(
          data = x,
          distribution = distribution,
          method = method,
          error = conditionMessage(fit)
        ),
        class = c("rainfitr_fit_error", "rainfitr_fit")
      )
    )
  }

  gof <- gof_one_fit(fit, x)

  parameter_names <- names(fit$estimate)
  parameter_values <- unname(fit$estimate)

  parameters_text <- paste0(
    parameter_names,
    "=",
    format(parameter_values, digits = 7),
    collapse = "; "
  )

  structure(
    list(
      data = x,
      distribution = distribution,
      method = method,
      estimate = fit$estimate,
      loglik = fit$loglik,
      aic = fit$aic,
      bic = fit$bic,
      gof = gof,
      parameters_text = parameters_text,
      fit = fit
    ),
    class = "rainfitr_fit"
  )
}


# Fit multiple distributions ----------------------------------------------

#' Fit multiple distributions to one sample
#'
#' @param x Numeric vector.
#' @param distributions Character vector of distributions.
#' @param method Estimation method.
#'
#' @return A `rainfitr_multiple` object.
#' @export
fit_distributions <- function(x,
                              distributions = list_distributions(),
                              method = "mle") {

  stopifnot(is.numeric(x))
  x <- x[is.finite(x)]

  if (length(x) < 3) {
    stop(
      "At least three non-missing observations are required.",
      call. = FALSE
    )
  }

  results <- purrr::map(
    .x = distributions,
    .f = function(distribution) {
      tryCatch(
        fit_one_distribution(x, distribution, method),
        error = function(e) {
          structure(
            list(
              data = x,
              distribution = distribution,
              method = method,
              error = conditionMessage(e)
            ),
            class = c("rainfitr_fit_error", "rainfitr_fit")
          )
        }
      )
    }
  )

  names(results) <- distributions

  successful_results <- purrr::keep(
    .x = results,
    .p = function(res) {
      !inherits(res, "rainfitr_fit_error")
    }
  )

  if (length(successful_results) == 0) {
    stop("No candidate distribution could be fitted.", call. = FALSE)
  }

  fit_object <- structure(
    list(
      data = x,
      distributions = distributions,
      results = results,
      successful_results = successful_results
    ),
    class = "rainfitr_multiple"
  )

  fit_object$best <- best_table(fit_object)$distribution

  fit_object
}
