# Shared test data: Bankura, week 31 from the example dataset.
test_x <- function() {
  weekly_rainfall$rain_mm[
    weekly_rainfall$district == "Bankura" & weekly_rainfall$week == 31
  ]
}

test_distributions <- c("gamma", "lnorm", "weibull", "gev", "gumbel", "llogis")

# Removes a custom distribution from the registry after a test.
unregister_test_distribution <- function(name) {
  key <- paste0(".rainfitr_dist_", name)
  if (exists(key, envir = .rainfitr_distributions)) {
    rm(list = key, envir = .rainfitr_distributions)
  }
}
