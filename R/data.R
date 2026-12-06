#' Weekly rainfall example data
#'
#' Simulated weekly rainfall totals for two districts during the monsoon
#' season. The data are used in the package examples and vignettes to
#' show how to fit, compare and plot probability distributions.
#'
#' Weekly totals are drawn from a gamma distribution whose mean follows a
#' seasonal curve peaking in week 31. All values are strictly positive
#' (at least 1 mm), so every distribution registered in the package can be
#' fitted without special handling of zeros.
#'
#' @format A data frame with 1,232 rows and 4 columns:
#' \describe{
#'   \item{district}{District name: `"Bankura"` or `"Purulia"`.}
#'   \item{week}{Week number of the year, from 26 to 36.}
#'   \item{year}{Calendar year, from 1970 to 2025.}
#'   \item{rain_mm}{Weekly rainfall total in millimetres (at least 1 mm).}
#' }
#'
#' @source Simulated data. The generating script is in
#'   `data-raw/weekly_rainfall.R`.
#'
#' @examples
#' head(weekly_rainfall)
#'
#' # Rainfall for one district and week
#' x <- weekly_rainfall$rain_mm[
#'   weekly_rainfall$district == "Bankura" & weekly_rainfall$week == 31
#' ]
#'
#' fit <- fit_distributions(
#'   x,
#'   distributions = c("gamma", "lnorm", "weibull", "gev", "gumbel", "llogis")
#' )
#'
#' best_table(fit)
"weekly_rainfall"
