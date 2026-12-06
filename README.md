---
output: github_document
---

<!-- README.md is generated from README.Rmd. Please edit that file -->

```{r, include = FALSE}
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.path = "man/figures/README-",
  out.width = "100%"
)
```

# rainfitr

<!-- badges: start -->
<!-- badges: end -->

`rainfitr` fits univariate probability distributions to rainfall observations
pooled across years for user-defined calendar periods, including weeks, months,
seasons, and dekads.

The package compares candidate distributions using goodness-of-fit statistics
and information criteria, identifies a best-fitting distribution, estimates
rainfall amounts at specified probabilities, and produces probability plots
with bootstrap confidence intervals.

## Features

- Fit one or many probability distributions to a rainfall sample.
- Compare fits using Kolmogorov-Smirnov, Anderson-Darling, and
  Cramer-von Mises statistics, as well as AIC and BIC.
- Identify the best-fitting distribution using a composite ranking.
- Estimate rainfall amounts at non-exceedance or exceedance probabilities.
- Calculate bootstrap confidence intervals for probability estimates.
- Produce probability plots with confidence intervals or shaded confidence
  bands.
- Register custom probability distributions.

## Installation

You can install the development version of `rainfitr` from GitHub with:

```r
# install.packages("pak")
pak::pak("menonviveks/rainfitr")
```

## Quick start

This example uses the simulated `weekly_rainfall` dataset included with the
package. It selects weekly rainfall observations for Bankura in week 31,
pooled across all available years.

```{r example}
library(rainfitr)

x <- weekly_rainfall$rain_mm[
  weekly_rainfall$district == "Bankura" &
    weekly_rainfall$week == 31
]

fit <- fit_distributions(
  x,
  distributions = c("gamma", "lnorm", "weibull", "gumbel")
)

fit
```

## Compare distributions

`gof_table()` returns goodness-of-fit statistics and information criteria for
every successfully fitted distribution.

```{r gof}
gof_table(fit)
```

`best_table()` returns the best-fitting distribution according to a composite
ranking of the selected metrics.

```{r best}
best_table(fit)
```

## Estimate rainfall probabilities

`rainfall_at_probability()` estimates the rainfall amount associated with one
or more probabilities. It also provides bootstrap confidence intervals.

For a non-exceedance probability of 0.90, the estimate is the rainfall amount
exceeded with 10% probability.

```{r probability}
set.seed(1)

rainfall_at_probability(
  fit,
  probs = c(0.50, 0.75, 0.90, 0.95),
  n_boot = 200
)
```

For exceedance probabilities, a probability of 0.05 corresponds to the
rainfall amount exceeded with 5% probability.

```{r exceedance}
set.seed(1)

rainfall_at_probability(
  fit,
  probs = 0.05,
  probability_type = "exceedance",
  n_boot = 200
)
```

## Probability plot

`plot_probability_band()` shows observed rainfall, the fitted distribution
curve, and a shaded bootstrap confidence band.

```{r plot, fig.width = 7, fig.height = 5}
set.seed(1)

plot_probability_band(
  fit,
  probability_type = "non-exceedance",
  n_boot = 200,
  n_points = 51
)
```

## Custom distributions

You can register a custom distribution by supplying its cumulative
distribution function. The package uses `fitdistrplus::fitdist()` internally,
so the distribution must also have matching density, quantile, and random
generation functions available in the search path.

```r
register_distribution(
  name = "my_distribution",
  pdist = function(q, par) {
    # cumulative distribution function
  }
)
```

## Package structure

| Function | Purpose |
|---|---|
| `fit_one_distribution()` | Fit a single probability distribution |
| `fit_distributions()` | Fit several candidate distributions |
| `gof_table()` | Create a goodness-of-fit comparison table |
| `best_table()` | Identify the best-fitting distribution |
| `rainfall_at_probability()` | Estimate rainfall at specified probabilities |
| `quantile_table()` | Alias for `rainfall_at_probability()` |
| `plot_probability_points()` | Plot probability estimates with confidence intervals |
| `plot_probability_band()` | Plot the fitted curve with a confidence band |
| `register_distribution()` | Register a custom distribution |
| `list_distributions()` | List available distributions |

## Code of Conduct

Please note that the `rainfitr` project is released with a
[Contributor Code of Conduct](https://contributor-covenant.org/version/2/1/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.
