#' Select the best-fitting distribution
#'
#' @param fit_object A `rainfitr_multiple` object.
#' @param criterion Selection criterion.
#'
#' @return Character name of the best distribution.
#' @export
select_best_distribution <- function(fit_object,
                                     criterion = c(
                                       "composite", "ad", "ks",
                                       "cvm", "aic", "bic"
                                     )) {

  criterion <- match.arg(criterion)

  if (criterion == "composite") {
    return(fit_object$gof$distribution[1])
  }

  stat <- paste0(criterion, "_statistic")
  fit_object$gof$distribution[which.min(fit_object$gof[[stat]])]
}
