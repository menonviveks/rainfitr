test_that("rainfall_at_probability returns the expected columns", {
  set.seed(1)
  fit <- fit_one_distribution(test_x(), "gamma")
  out <- rainfall_at_probability(fit, probs = c(0.5, 0.9), n_boot = 30)

  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 2)
  expect_named(out, c(
    "probability_type", "probability", "non_exceedance_probability",
    "rainfall_mm", "ci_lower", "ci_upper"
  ))
  expect_true(all(out$ci_lower <= out$ci_upper))
})

test_that("rainfall increases with non-exceedance probability", {
  set.seed(1)
  fit <- fit_one_distribution(test_x(), "gamma")
  out <- rainfall_at_probability(fit, probs = c(0.1, 0.5, 0.9, 0.99), n_boot = 20)

  expect_false(is.unsorted(out$rainfall_mm))
})

test_that("exceedance and non-exceedance probabilities are consistent", {
  set.seed(1)
  fit <- fit_one_distribution(test_x(), "gamma")

  non_exc <- rainfall_at_probability(
    fit, probs = 0.95, probability_type = "non-exceedance", n_boot = 20
  )
  exc <- rainfall_at_probability(
    fit, probs = 0.05, probability_type = "exceedance", n_boot = 20
  )

  expect_equal(non_exc$rainfall_mm, exc$rainfall_mm)
  expect_equal(exc$non_exceedance_probability, 0.95)
})

test_that("rainfall_at_probability accepts a rainfitr_multiple object", {
  set.seed(1)
  fit <- fit_distributions(test_x(), c("gamma", "weibull"))
  out <- rainfall_at_probability(fit, probs = 0.9, n_boot = 20)

  expect_equal(nrow(out), 1)
})

test_that("quantile_table matches rainfall_at_probability", {
  fit <- fit_one_distribution(test_x(), "gamma")

  set.seed(1)
  a <- rainfall_at_probability(fit, probs = c(0.5, 0.9), n_boot = 20)
  set.seed(1)
  b <- quantile_table(fit, probs = c(0.5, 0.9), n_boot = 20)

  expect_equal(a, b)
})

test_that("invalid inputs are rejected", {
  fit <- fit_one_distribution(test_x(), "gamma")

  expect_error(rainfall_at_probability(fit, probs = 1.5, n_boot = 5))
  expect_error(rainfall_at_probability(fit, probs = 0, n_boot = 5))
  expect_error(
    rainfall_at_probability(fit, probs = 0.5, probability_type = "other", n_boot = 5),
    "probability_type must be"
  )
  expect_error(rainfall_at_probability(fit, probs = 0.5, ci_level = 1.2, n_boot = 5))
})

test_that("bootstrap works for gumbel when actuar masks evd", {
  skip_if_not_installed("evd")
  skip_if_not_installed("actuar")

  suppressPackageStartupMessages({
    library(evd)
    library(actuar)
  })

  set.seed(1)
  fit <- fit_one_distribution(test_x(), "gumbel")
  out <- rainfall_at_probability(fit, probs = c(0.5, 0.9), n_boot = 20)

  expect_equal(nrow(out), 2)
  expect_true(all(is.finite(out$ci_lower)))
})

test_that("plot_probability_band returns a ggplot without a title", {
  set.seed(1)
  fit <- fit_one_distribution(test_x(), "gamma")
  p <- plot_probability_band(fit, n_boot = 20, n_points = 21)

  expect_s3_class(p, "ggplot")
  expect_null(p$labels$title)
  expect_null(p$labels$subtitle)
})

test_that("plot_probability_band supports both probability types", {
  set.seed(1)
  fit <- fit_one_distribution(test_x(), "gamma")

  p1 <- plot_probability_band(fit, probability_type = "exceedance",
                              n_boot = 20, n_points = 21)
  p2 <- plot_probability_band(fit, probability_type = "non-exceedance",
                              n_boot = 20, n_points = 21, show_data = FALSE)

  expect_s3_class(p1, "ggplot")
  expect_s3_class(p2, "ggplot")
  expect_equal(p1$labels$y, "Exceedance probability")
  expect_equal(p2$labels$y, "Non-exceedance probability")
})

test_that("plot_probability_band validates its inputs", {
  fit <- fit_one_distribution(test_x(), "gamma")

  expect_error(plot_probability_band(fit, n_points = 2))
  expect_error(plot_probability_band(fit, ci_level = 2))
  expect_error(plot_probability_band(fit, probability_type = "other"))
})

test_that("plot_probability_points returns a ggplot without a title", {
  set.seed(1)
  fit <- fit_one_distribution(test_x(), "gamma")
  p <- plot_probability_points(fit, probs = c(0.5, 0.9), n_boot = 20)

  expect_s3_class(p, "ggplot")
  expect_null(p$labels$title)
})
