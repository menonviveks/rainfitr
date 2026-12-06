test_that("gof_table returns one row per distribution", {
  fit <- fit_distributions(test_x(), c("gamma", "lnorm", "weibull"))
  tab <- gof_table(fit)

  expect_s3_class(tab, "data.frame")
  expect_equal(tab$distribution, c("gamma", "lnorm", "weibull"))
  expect_true(all(c(
    "n", "loglik", "ks_statistic", "ad_statistic",
    "cvm_statistic", "aic", "bic", "parameters"
  ) %in% names(tab)))
  expect_false("error" %in% names(tab))
})

test_that("gof_table respects the metrics argument", {
  fit <- fit_distributions(test_x(), c("gamma", "weibull"))
  tab <- gof_table(fit, metrics = c("aic", "bic"))

  expect_true(all(c("aic", "bic") %in% names(tab)))
  expect_false("ks_statistic" %in% names(tab))
})

test_that("gof_table shows failed fits with a clean error message", {
  on.exit(unregister_test_distribution("badfit"))
  register_distribution(name = "badfit", pdist = function(q, par) q)

  fit <- fit_distributions(test_x(), c("gamma", "badfit"))
  tab <- gof_table(fit)

  expect_equal(nrow(tab), 2)
  expect_true("error" %in% names(tab))

  bad_row <- tab[tab$distribution == "badfit", ]
  expect_equal(nrow(bad_row), 1)
  expect_true(is.na(bad_row$loglik))
  expect_true(is.character(bad_row$error))
  expect_length(bad_row$error, 1)
})

test_that("best_table returns a single ranked row", {
  fit <- fit_distributions(test_x(), c("gamma", "lnorm", "weibull"))
  best <- best_table(fit)

  expect_equal(nrow(best), 1)
  expect_true(best$distribution %in% c("gamma", "lnorm", "weibull"))
  expect_true("composite_rank" %in% names(best))
  expect_true(all(c("parameter_names", "parameter_values") %in% names(best)))
  expect_equal(best$distribution, fit$best)
})

test_that("best_table skips failed fits", {
  on.exit(unregister_test_distribution("badfit"))
  register_distribution(name = "badfit", pdist = function(q, par) q)

  fit <- fit_distributions(test_x(), c("badfit", "gamma"))
  expect_equal(best_table(fit)$distribution, "gamma")
})

test_that("best_table creates one parameter column per parameter", {
  fit <- fit_distributions(test_x(), "gamma")
  best <- best_table(fit)

  expect_true(all(c("par_shape", "par_scale") %in% names(best)))
})

test_that("invalid metrics are rejected", {
  fit <- fit_distributions(test_x(), "gamma")
  expect_error(gof_table(fit, metrics = "not_a_metric"))
  expect_error(best_table(fit, selection_metrics = "not_a_metric"))
})

test_that("tables can be written to CSV", {
  fit <- fit_distributions(test_x(), c("gamma", "weibull"))

  gof_path  <- tempfile(fileext = ".csv")
  best_path <- tempfile(fileext = ".csv")
  on.exit(unlink(c(gof_path, best_path)))

  write_gof_table(fit, gof_path)
  write_best_table(fit, best_path)

  expect_true(file.exists(gof_path))
  expect_true(file.exists(best_path))
  expect_equal(nrow(readr::read_csv(gof_path, show_col_types = FALSE)), 2)
  expect_equal(nrow(readr::read_csv(best_path, show_col_types = FALSE)), 1)
})
