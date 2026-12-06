# data-raw/weekly_rainfall.R
# ------------------------------------------------------------------
# Simulates the example dataset `weekly_rainfall`.
#
# Design goals: a clean demo dataset where every candidate distribution
# (gamma, lnorm, weibull, gev, gumbel, llogis) fits without errors.
#   - Monsoon weeks only (26-36), where rainfall is reliably positive.
#   - Strictly positive values (>= 1 mm): no zeros, no dry weeks.
#   - Gamma-distributed weekly totals with moderate skew.
#
# Run from the package root:
#   source("data-raw/weekly_rainfall.R")
# ------------------------------------------------------------------

library(dplyr)
library(tidyr)

set.seed(2026)

# Settings ----------------------------------------------------------

districts <- c("Bankura", "Purulia")
weeks     <- 26:36
years     <- 1970:2025

district_settings <- tibble::tribble(
  ~district,  ~mean_factor, ~shape,
  "Bankura",  1.00,         2.5,
  "Purulia",  0.85,         2.2
)

peak_week     <- 31     # week of maximum mean rainfall
base_mean_mm  <- 35     # baseline mean rainfall (mm)
peak_mean_mm  <- 55     # extra mean rainfall at the peak (mm)
season_width  <- 4      # spread of the monsoon peak (weeks)
min_rain_mm   <- 1      # floor: keeps every value strictly positive

# Simulate ----------------------------------------------------------

weekly_rainfall <- expand_grid(
  district = districts,
  week     = weeks,
  year     = years
) |>
  left_join(district_settings, by = "district") |>
  mutate(
    seasonal_mean = base_mean_mm +
      peak_mean_mm * exp(-((week - peak_week)^2) / (2 * season_width^2)),
    mean_mm = seasonal_mean * mean_factor,
    rain_mm = rgamma(n(), shape = shape, scale = mean_mm / shape),
    rain_mm = round(pmax(rain_mm, min_rain_mm), 2)
  ) |>
  select(district, week, year, rain_mm) |>
  arrange(district, week, year)

# Basic checks ------------------------------------------------------

stopifnot(
  nrow(weekly_rainfall) == length(districts) * length(weeks) * length(years),
  !anyNA(weekly_rainfall),
  all(weekly_rainfall$rain_mm >= min_rain_mm),
  !anyDuplicated(weekly_rainfall[c("district", "week", "year")])
)

weekly_rainfall |>
  group_by(district) |>
  summarise(
    n       = n(),
    min_mm  = min(rain_mm),
    mean_mm = round(mean(rain_mm), 1),
    max_mm  = max(rain_mm),
    .groups = "drop"
  ) |>
  print()

# Fit check (requires the package code) -----------------------------
# Confirms all six distributions fit every district-week with finite
# loglik, AIC, BIC and AD statistics. Change the seed above if it fails.

pkgload::load_all(quiet = TRUE)

candidate_distributions <- c("gamma", "lnorm", "weibull", "gev", "gumbel", "llogis")

fit_check <- weekly_rainfall |>
  group_by(district, week) |>
  group_map(function(d, key) {
    fit <- fit_distributions(d$rain_mm, candidate_distributions)
    tab <- gof_table(fit)
    tibble::tibble(
      district = key$district,
      week     = key$week,
      n_fitted = sum(is.finite(tab$loglik) & is.finite(tab$ad_statistic)),
      expected = length(candidate_distributions)
    )
  }) |>
  bind_rows()

problems <- filter(fit_check, n_fitted < expected)

if (nrow(problems) > 0) {
  print(problems)
  stop("Some district-weeks did not fit all distributions. Try another seed.")
}

message("All distributions fitted for all ", nrow(fit_check), " district-weeks.")

# Save --------------------------------------------------------------

usethis::use_data(weekly_rainfall, overwrite = TRUE, compress = "xz")
