# Load package and data ---------------------------------------------------

setwd("V:/rainfitr")
devtools::load_all()

rain <- readr::read_csv(
  "C:/Users/USER/weekly_rainfall_50yrs2.csv",
  show_col_types = FALSE
)

# Helper to extract positive rainfall for one district-week --------------

get_series <- function(data, district, week, min_rain = 0) {
  x <- data$rain_mm[data$district == district & data$week == week]
  x <- x[!is.na(x)]
  x[x > min_rain]
}

# Settings ----------------------------------------------------------------

candidates <- c("gamma", "lnorm", "weibull", "gev", "gumbel", "llogis")
probs <- c(0.50, 0.75, 0.80, 0.90, 0.95, 0.99)
n_boot <- 500
ci_level <- 0.90
min_n <- 20

combos <- unique(rain[, c("district", "week")])
combos <- combos[order(combos$district, combos$week), ]

# Loop over all district-weeks --------------------------------------------

for (i in seq_len(nrow(combos))) {

  d <- combos$district[i]
  w <- combos$week[i]
  key <- paste(d, "week", w, sep = "_")

  x <- get_series(rain, d, w)

  if (length(x) < min_n) {
    message("Skipping ", key, ": only ", length(x), " positive values")
    next
  }

  cat("\n=============================================\n")
  cat("District:", d, "| Week:", w, "| n =", length(x), "\n")
  cat("=============================================\n\n")

  # Fit all candidate distributions
  fit <- fit_distributions(x = x, distributions = candidates)

  # Goodness-of-fit table
  cat("---- Goodness-of-fit table ----\n")
  print(gof_table(fit))

  # Best-fitting distribution table
  cat("\n---- Best-fitting distribution ----\n")
  print(best_table(fit))

  # Probability tables (both types)
  cat("\n---- Non-exceedance probabilities ----\n")
  print(rainfall_at_probability(
    fit,
    probs = probs,
    probability_type = "non-exceedance",
    n_boot = n_boot,
    ci_level = ci_level
  ))

  cat("\n---- Exceedance probabilities ----\n")
  print(rainfall_at_probability(
    fit,
    probs = probs,
    probability_type = "exceedance",
    n_boot = n_boot,
    ci_level = ci_level
  ))

  # Plots (both types)
  p_ne <- plot_probability_band(
    fit,
    probability_type = "non-exceedance",
    n_boot = n_boot,
    ci_level = ci_level
  )
  print(p_ne)

  p_ex <- plot_probability_band(
    fit,
    probability_type = "exceedance",
    n_boot = n_boot,
    ci_level = ci_level
  )
  print(p_ex)
}

