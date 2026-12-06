# Distribution registry ---------------------------------------------------

distribution_packages <- list(
  norm = "stats",
  lnorm = "stats",
  gamma = "stats",
  weibull = "stats",
  logis = "stats",
  exp = "stats",
  gumbel = "evd",
  gev = "evd",
  gpd = "evd",
  pearson3 = "PearsonDS",
  llogis = "actuar",
  invgamma = "actuar",
  burr = "actuar",
  ggamma = "ggamma",
  gnorm = "gnorm",
  glogis = "glogis"
)


# Internal registry environment -------------------------------------------

.rainfitr_distributions <- new.env(parent = emptyenv())


# Distribution object ------------------------------------------------------

#' Create a custom probability distribution
#'
#' @param name Distribution name.
#' @param pdist Cumulative distribution function.
#' @param qdist Optional quantile function.
#' @param ddist Optional probability density function.
#' @param start Optional function returning starting values.
#' @param fixed Optional fixed parameters.
#' @param lower Optional lower parameter bounds.
#' @param upper Optional upper parameter bounds.
#'
#' @return A `rainfitr_distribution` object.
#'
#' @keywords internal
new_distribution <- function(name,
                             pdist,
                             qdist = NULL,
                             ddist = NULL,
                             start = NULL,
                             fixed = NULL,
                             lower = NULL,
                             upper = NULL) {

  stopifnot(
    is.character(name),
    length(name) == 1,
    nzchar(name),
    is.function(pdist)
  )

  structure(
    list(
      name = name,
      pdist = pdist,
      qdist = qdist,
      ddist = ddist,
      start = start,
      fixed = fixed,
      lower = lower,
      upper = upper
    ),
    class = "rainfitr_distribution"
  )
}


# Public registry functions ------------------------------------------------

#' Register a custom probability distribution
#'
#' @param name Distribution name.
#' @param pdist Cumulative distribution function.
#' @param qdist Optional quantile function.
#' @param ddist Optional probability density function.
#' @param start Optional function returning starting values.
#' @param fixed Optional fixed parameters.
#' @param lower Optional lower parameter bounds.
#' @param upper Optional upper parameter bounds.
#' @param overwrite Logical. If `TRUE`, replace an existing distribution
#'   with the same name.
#'
#' @return Invisibly returns the distribution object.
#'
#' @export
register_distribution <- function(name,
                                  pdist,
                                  qdist = NULL,
                                  ddist = NULL,
                                  start = NULL,
                                  fixed = NULL,
                                  lower = NULL,
                                  upper = NULL,
                                  overwrite = FALSE) {

  dist <- new_distribution(
    name = name,
    pdist = pdist,
    qdist = qdist,
    ddist = ddist,
    start = start,
    fixed = fixed,
    lower = lower,
    upper = upper
  )

  key <- paste0(".rainfitr_dist_", name)

  if (!overwrite && exists(key, envir = .rainfitr_distributions)) {
    stop(
      "Distribution '", name, "' is already registered. ",
      "Use overwrite = TRUE to replace it.",
      call. = FALSE
    )
  }

  assign(
    x = key,
    value = dist,
    envir = .rainfitr_distributions
  )

  invisible(dist)
}


#' Retrieve a registered distribution
#'
#' @param name Registered distribution name.
#'
#' @return A `rainfitr_distribution` object.
#'
#' @keywords internal
get_distribution <- function(name) {

  stopifnot(
    is.character(name),
    length(name) == 1,
    nzchar(name)
  )

  key <- paste0(".rainfitr_dist_", name)

  if (!exists(key, envir = .rainfitr_distributions)) {
    stop(
      "Distribution '", name, "' is not registered.",
      call. = FALSE
    )
  }

  get(key, envir = .rainfitr_distributions)
}


#' List registered distributions
#'
#' @return Character vector of registered distribution names.
#'
#' @export
list_distributions <- function() {

  objects <- ls(
    envir = .rainfitr_distributions,
    all.names = TRUE
  )

  matches <- grepl(
    pattern = "^\\.rainfitr_dist_",
    x = objects
  )

  sort(
    sub(
      pattern = "^\\.rainfitr_dist_",
      replacement = "",
      x = objects[matches]
    )
  )
}


# Package startup ----------------------------------------------------------

.onLoad <- function(libname, pkgname) {

  # Clear and re-register built-ins on every package load to avoid
  # duplicate-registration errors during development.
  rm(
    list = ls(envir = .rainfitr_distributions, all.names = TRUE),
    envir = .rainfitr_distributions
  )

  register_builtin_distributions()

  invisible(NULL)
}


# Built-in distributions ---------------------------------------------------

register_builtin_distributions <- function() {

  # ------------------------------------------------------------------
  # Normal distribution
  # ------------------------------------------------------------------
  register_distribution(
    name = "norm",
    pdist = function(q, par) {
      stats::pnorm(q, mean = par[1], sd = par[2])
    },
    qdist = function(p, par) {
      stats::qnorm(p, mean = par[1], sd = par[2])
    },
    ddist = function(x, par) {
      stats::dnorm(x, mean = par[1], sd = par[2])
    },
    start = function(x) {
      list(
        mean = mean(x),
        sd = stats::sd(x)
      )
    },
    lower = c(-Inf, 1e-8),
    upper = c(Inf, Inf)
  )

  # ------------------------------------------------------------------
  # Log-normal distribution
  # Requires strictly positive rainfall values.
  # ------------------------------------------------------------------
  register_distribution(
    name = "lnorm",
    pdist = function(q, par) {
      stats::plnorm(q, meanlog = par[1], sdlog = par[2])
    },
    qdist = function(p, par) {
      stats::qlnorm(p, meanlog = par[1], sdlog = par[2])
    },
    ddist = function(x, par) {
      stats::dlnorm(x, meanlog = par[1], sdlog = par[2])
    },
    start = function(x) {
      lx <- log(pmax(x, .Machine$double.eps))
      list(
        meanlog = mean(lx),
        sdlog = stats::sd(lx)
      )
    },
    lower = c(-Inf, 1e-8),
    upper = c(Inf, Inf)
  )

  # ------------------------------------------------------------------
  # Gamma distribution
  # Suitable for positive, right-skewed rainfall totals.
  # ------------------------------------------------------------------
  register_distribution(
    name = "gamma",
    pdist = function(q, par) {
      stats::pgamma(q, shape = par[1], scale = par[2])
    },
    qdist = function(p, par) {
      stats::qgamma(p, shape = par[1], scale = par[2])
    },
    ddist = function(x, par) {
      stats::dgamma(x, shape = par[1], scale = par[2])
    },
    start = function(x) {
      m <- mean(x)
      v <- stats::var(x)

      list(
        shape = max(m^2 / v, 1e-4),
        scale = max(v / m, 1e-4)
      )
    },
    lower = c(1e-8, 1e-8),
    upper = c(Inf, Inf)
  )

  # ------------------------------------------------------------------
  # Weibull distribution
  # ------------------------------------------------------------------
  register_distribution(
    name = "weibull",
    pdist = function(q, par) {
      stats::pweibull(q, shape = par[1], scale = par[2])
    },
    qdist = function(p, par) {
      stats::qweibull(p, shape = par[1], scale = par[2])
    },
    ddist = function(x, par) {
      stats::dweibull(x, shape = par[1], scale = par[2])
    },
    start = function(x) {
      list(
        shape = 1,
        scale = mean(x)
      )
    },
    lower = c(1e-8, 1e-8),
    upper = c(Inf, Inf)
  )

  # ------------------------------------------------------------------
  # Logistic distribution
  # ------------------------------------------------------------------
  register_distribution(
    name = "logis",
    pdist = function(q, par) {
      stats::plogis(q, location = par[1], scale = par[2])
    },
    qdist = function(p, par) {
      stats::qlogis(p, location = par[1], scale = par[2])
    },
    ddist = function(x, par) {
      stats::dlogis(x, location = par[1], scale = par[2])
    },
    start = function(x) {
      list(
        location = stats::median(x),
        scale = stats::sd(x) / sqrt(3)
      )
    },
    lower = c(-Inf, 1e-8),
    upper = c(Inf, Inf)
  )

  # ------------------------------------------------------------------
  # Exponential distribution
  # ------------------------------------------------------------------
  register_distribution(
    name = "exp",
    pdist = function(q, par) {
      stats::pexp(q, rate = par[1])
    },
    qdist = function(p, par) {
      stats::qexp(p, rate = par[1])
    },
    ddist = function(x, par) {
      stats::dexp(x, rate = par[1])
    },
    start = function(x) {
      list(rate = 1 / mean(x))
    },
    lower = c(1e-8),
    upper = c(Inf)
  )

  # ------------------------------------------------------------------
  # Gumbel distribution
  # Useful for annual or seasonal rainfall maxima.
  # ------------------------------------------------------------------
  register_distribution(
    name = "gumbel",
    pdist = function(q, par) {
      evd::pgumbel(q, loc = par[1], scale = par[2])
    },
    qdist = function(p, par) {
      evd::qgumbel(p, loc = par[1], scale = par[2])
    },
    ddist = function(x, par) {
      evd::dgumbel(x, loc = par[1], scale = par[2])
    },
    start = function(x) {
      list(
        loc = stats::median(x) - 0.5772 * stats::sd(x) / sqrt(6),
        scale = stats::sd(x) * sqrt(6) / pi
      )
    },
    lower = c(-Inf, 1e-8),
    upper = c(Inf, Inf)
  )

  # ------------------------------------------------------------------
  # Generalised extreme value distribution
  # Suitable for extreme rainfall and block maxima.
  # ------------------------------------------------------------------
  register_distribution(
    name = "gev",
    pdist = function(q, par) {
      evd::pgev(
        q,
        loc = par[1],
        scale = par[2],
        shape = par[3]
      )
    },
    qdist = function(p, par) {
      evd::qgev(
        p,
        loc = par[1],
        scale = par[2],
        shape = par[3]
      )
    },
    ddist = function(x, par) {
      evd::dgev(
        x,
        loc = par[1],
        scale = par[2],
        shape = par[3]
      )
    },
    start = function(x) {
      list(
        loc = stats::median(x),
        scale = stats::sd(x) * sqrt(6) / pi,
        shape = 0.1
      )
    },
    lower = c(-Inf, 1e-8, -5),
    upper = c(Inf, Inf, 5)
  )

  # ------------------------------------------------------------------
  # Generalised Pareto distribution
  # Suitable for rainfall exceedances above a threshold.
  # ------------------------------------------------------------------
  register_distribution(
    name = "gpd",
    pdist = function(q, par) {
      evd::pgpd(
        q,
        loc = par[1],
        scale = par[2],
        shape = par[3]
      )
    },
    qdist = function(p, par) {
      evd::qgpd(
        p,
        loc = par[1],
        scale = par[2],
        shape = par[3]
      )
    },
    ddist = function(x, par) {
      evd::dgpd(
        x,
        loc = par[1],
        scale = par[2],
        shape = par[3]
      )
    },
    start = function(x) {
      list(
        loc = stats::quantile(x, 0.8),
        scale = stats::sd(x) / 2,
        shape = 0.1
      )
    },
    lower = c(-Inf, 1e-8, -5),
    upper = c(Inf, Inf, 5)
  )

  # ------------------------------------------------------------------
  # Pearson Type III distribution
  # A three-parameter gamma distribution with location parameter.
  # ------------------------------------------------------------------
  register_distribution(
    name = "pearson3",
    pdist = function(q, par) {
      PearsonDS::ppearsonIII(
        q,
        shape = par[1],
        location = par[2],
        scale = par[3]
      )
    },
    qdist = function(p, par) {
      PearsonDS::qpearsonIII(
        p,
        shape = par[1],
        location = par[2],
        scale = par[3]
      )
    },
    ddist = function(x, par) {
      PearsonDS::dpearsonIII(
        x,
        shape = par[1],
        location = par[2],
        scale = par[3]
      )
    },
    start = function(x) {
      m <- mean(x)
      s <- stats::sd(x)

      skew <- if (s > 0) {
        mean((x - m)^3) / s^3
      } else {
        0
      }

      list(
        shape = ifelse(abs(skew) < 1e-6, 1, 4 / skew^2),
        location = m - sqrt(4 / max(abs(skew), 1e-6)) * s,
        scale = s
      )
    },
    lower = c(1e-8, -Inf, 1e-8),
    upper = c(Inf, Inf, Inf)
  )

  # ------------------------------------------------------------------
  # Log-logistic distribution
  # Requires strictly positive rainfall values.
  # ------------------------------------------------------------------
  register_distribution(
    name = "llogis",
    pdist = function(q, par) {
      actuar::pllogis(q, shape = par[1], scale = par[2])
    },
    qdist = function(p, par) {
      actuar::qllogis(p, shape = par[1], scale = par[2])
    },
    ddist = function(x, par) {
      actuar::dllogis(x, shape = par[1], scale = par[2])
    },
    start = function(x) {
      list(
        shape = 1,
        scale = stats::median(x)
      )
    },
    lower = c(1e-8, 1e-8),
    upper = c(Inf, Inf)
  )

  # ------------------------------------------------------------------
  # Inverse gamma distribution
  # ------------------------------------------------------------------
  register_distribution(
    name = "invgamma",
    pdist = function(q, par) {
      actuar::pinvgamma(q, shape = par[1], scale = par[2])
    },
    qdist = function(p, par) {
      actuar::qinvgamma(p, shape = par[1], scale = par[2])
    },
    ddist = function(x, par) {
      actuar::dinvgamma(x, shape = par[1], scale = par[2])
    },
    start = function(x) {
      list(
        shape = 2,
        scale = mean(x)
      )
    },
    lower = c(1e-8, 1e-8),
    upper = c(Inf, Inf)
  )

  # ------------------------------------------------------------------
  # Burr distribution
  # Flexible heavy-tailed distribution for positive rainfall.
  # ------------------------------------------------------------------
  register_distribution(
    name = "burr",
    pdist = function(q, par) {
      actuar::pburr(
        q,
        shape1 = par[1],
        shape2 = par[2],
        scale = par[3]
      )
    },
    qdist = function(p, par) {
      actuar::qburr(
        p,
        shape1 = par[1],
        shape2 = par[2],
        scale = par[3]
      )
    },
    ddist = function(x, par) {
      actuar::dburr(
        x,
        shape1 = par[1],
        shape2 = par[2],
        scale = par[3]
      )
    },
    start = function(x) {
      list(
        shape1 = 1,
        shape2 = 1,
        scale = stats::median(x)
      )
    },
    lower = c(1e-8, 1e-8, 1e-8),
    upper = c(Inf, Inf, Inf)
  )

  # ------------------------------------------------------------------
  # Generalised gamma distribution
  # Suitable for positive, skewed rainfall totals.
  # ------------------------------------------------------------------
  register_distribution(
    name = "ggamma",
    pdist = function(q, par) {
      ggamma::pggamma(
        q,
        a = par[1],
        b = par[2],
        k = par[3]
      )
    },
    qdist = function(p, par) {
      ggamma::qggamma(
        p,
        a = par[1],
        b = par[2],
        k = par[3]
      )
    },
    ddist = function(x, par) {
      ggamma::dggamma(
        x,
        a = par[1],
        b = par[2],
        k = par[3]
      )
    },
    start = function(x) {
      m <- mean(x)
      v <- stats::var(x)

      list(
        a = max(m, 1e-4),
        b = 1,
        k = max(m^2 / v, 1e-4)
      )
    },
    lower = c(1e-8, 1e-8, 1e-8),
    upper = c(Inf, Inf, Inf)
  )

  # ------------------------------------------------------------------
  # Generalised normal distribution
  # Also called the exponential power distribution.
  # Use only when rainfall can reasonably be treated as symmetric.
  # ------------------------------------------------------------------
  register_distribution(
    name = "gnorm",
    pdist = function(q, par) {
      gnorm::pgnorm(
        q,
        mu = par[1],
        alpha = par[2],
        beta = par[3]
      )
    },
    qdist = function(p, par) {
      gnorm::qgnorm(
        p,
        mu = par[1],
        alpha = par[2],
        beta = par[3]
      )
    },
    ddist = function(x, par) {
      gnorm::dgnorm(
        x,
        mu = par[1],
        alpha = par[2],
        beta = par[3]
      )
    },
    start = function(x) {
      list(
        mu = mean(x),
        alpha = stats::sd(x),
        beta = 1
      )
    },
    lower = c(-Inf, 1e-8, 1e-8),
    upper = c(Inf, Inf, Inf)
  )

  # ------------------------------------------------------------------
  # Generalised logistic distribution
  # Type-I skew-logistic distribution.
  # ------------------------------------------------------------------
  register_distribution(
    name = "glogis",
    pdist = function(q, par) {
      glogis::pglogis(
        q,
        location = par[1],
        scale = par[2],
        shape = par[3]
      )
    },
    qdist = function(p, par) {
      glogis::qglogis(
        p,
        location = par[1],
        scale = par[2],
        shape = par[3]
      )
    },
    ddist = function(x, par) {
      glogis::dglogis(
        x,
        location = par[1],
        scale = par[2],
        shape = par[3]
      )
    },
    start = function(x) {
      list(
        location = stats::median(x),
        scale = stats::sd(x) / sqrt(3),
        shape = 1
      )
    },
    lower = c(-Inf, 1e-8, 1e-8),
    upper = c(Inf, Inf, Inf)
  )
}
