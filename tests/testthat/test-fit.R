test_that("fit_one_distribution returns a rainfitr_fit", {
  fit <- fit_one_distribution(test_x(), "gamma")

  expect_s3_class(fit, "rainfitr_fit")
  expect_false(inherits(fit, "rainfitr_fit_error"))
  expect_named(fit$estimate, c("shape", "scale"))
  expect_true(is.finite(fit$loglik))
  expect_true(is.finite(fit$aic))
  expect_true(is.finite(fit$bic))
  expect_true(is.character(fit$parameters_text))
})

test_that("fit_one_distribution validates the data", {
  expect_error(fit_one_distribution("a", "gamma"))
  expect_error(fit_one_distribution(c(1, 2), "gamma"), "At least three")
  expect_error(fit_one_distribution(test_x(), "not_a_distribution"), "not registered")
})

test_that("non-finite values are dropped before fitting", {
  x <- c(test_x(), NA, Inf)
  fit <- fit_one_distribution(x, "gamma")
  expect_equal(length(fit$data), length(test_x()))
})

test_that("a failed fit returns a rainfitr_fit_error", {
  on.exit(unregister_test_distribution("badfit"))

  # No dbadfit() function exists, so fitdist() must fail.
  register_distribution(
    name = "badfit",
    pdist = function(q, par) q
  )

  res <- fit_one_distribution(test_x(), "badfit")

  expect_s3_class(res, "rainfitr_fit_error")
  expect_true(is.character(res$error))
  expect_equal(res$distribution, "badfit")
})

test_that("gumbel fits even when actuar is attached after evd", {
  skip_if_not_installed("evd")
  skip_if_not_installed("actuar")

  suppressPackageStartupMessages({
    library(evd)
    library(actuar)   # actuar::dgumbel masks evd::dgumbel
  })

  res <- fit_one_distribution(test_x(), "gumbel")

  expect_false(inherits(res, "rainfitr_fit_error"))
  expect_named(res$estimate, c("loc", "scale"))
})

test_that("fit_distributions fits all candidates", {
  skip_if_not_installed("evd")
  skip_if_not_installed("actuar")

  fit <- fit_distributions(test_x(), test_distributions)

  expect_s3_class(fit, "rainfitr_multiple")
  expect_named(fit$results, test_distributions)
  expect_true(all(vapply(
    fit$results,
    function(r) !inherits(r, "rainfitr_fit_error"),
    logical(1)
  )))
  expect_true(fit$best %in% test_distributions)
})

test_that("fit_distributions keeps going when one distribution fails", {
  on.exit(unregister_test_distribution("badfit"))
  register_distribution(name = "badfit", pdist = function(q, par) q)

  fit <- fit_distributions(test_x(), c("gamma", "badfit"))

  expect_s3_class(fit$results$badfit, "rainfitr_fit_error")
  expect_s3_class(fit$results$gamma, "rainfitr_fit")
  expect_equal(fit$best, "gamma")
})

test_that("fit_distributions errors when nothing can be fitted", {
  on.exit(unregister_test_distribution("badfit"))
  register_distribution(name = "badfit", pdist = function(q, par) q)

  expect_error(
    fit_distributions(test_x(), "badfit"),
    "No candidate distribution"
  )
})
