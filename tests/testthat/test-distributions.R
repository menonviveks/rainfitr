test_that("built-in distributions are registered", {
  expect_true(
    all(c("norm", "gamma", "weibull", "gumbel", "gev") %in% list_distributions())
  )
})

test_that("get_distribution returns a rainfitr_distribution", {
  dist <- get_distribution("gamma")
  expect_s3_class(dist, "rainfitr_distribution")
  expect_true(is.function(dist$pdist))
  expect_true(is.function(dist$qdist))
})

test_that("get_distribution errors for unknown names", {
  expect_error(get_distribution("not_a_distribution"), "not registered")
})

test_that("start functions return named lists", {
  x <- test_x()
  for (name in c("gamma", "lnorm", "weibull", "gumbel", "gev")) {
    start <- get_distribution(name)$start(x)
    expect_true(is.list(start), info = name)
    expect_false(is.null(names(start)), info = name)
    expect_true(all(is.finite(unlist(start))), info = name)
  }
})

test_that("gumbel start names match the evd density arguments", {
  skip_if_not_installed("evd")
  start_names <- names(get_distribution("gumbel")$start(test_x()))
  expect_true(all(start_names %in% names(formals(evd::dgumbel))))
})

test_that("pdist and qdist are inverses", {
  par_gamma <- c(2, 30)
  dist <- get_distribution("gamma")
  p <- c(0.1, 0.5, 0.9)
  expect_equal(dist$pdist(dist$qdist(p, par_gamma), par_gamma), p)
})

test_that("register_distribution adds a distribution and protects duplicates", {
  on.exit(unregister_test_distribution("test_dist"))

  register_distribution(
    name = "test_dist",
    pdist = function(q, par) stats::pexp(q, rate = par[1])
  )

  expect_true("test_dist" %in% list_distributions())

  expect_error(
    register_distribution(
      name = "test_dist",
      pdist = function(q, par) stats::pexp(q, rate = par[1])
    ),
    "already registered"
  )

  expect_no_error(
    register_distribution(
      name = "test_dist",
      pdist = function(q, par) stats::pexp(q, rate = par[1]),
      overwrite = TRUE
    )
  )
})

test_that("new_distribution validates its inputs", {
  expect_error(new_distribution(name = "", pdist = function(q, par) q))
  expect_error(new_distribution(name = "x", pdist = "not a function"))
})
