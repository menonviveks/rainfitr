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

# rainfitr <img src='man/figures/logo.png' align='right' height='139' />

<!-- badges: start -->
<!-- badges: end -->

`rainfitr` helps you fit probability distributions to rainfall observations
for a chosen calendar period, such as a week, month, season, or dekad.

It compares several candidate distributions, identifies the best-fitting one,
estimates rainfall amounts at specified probabilities, and creates probability
plots with bootstrap confidence intervals.

## Why use rainfitr?

Rainfall analysis often requires fitting a distribution to observations pooled
across many years. For example, you may want to estimate the rainfall amount
that is exceeded only 5% of the time during a particular week.

`rainfitr` makes this workflow simple:

1. Select rainfall observations for a calendar period.
2. Fit several candidate distributions.
3. Compare their goodness of fit.
4. Choose the best-fitting distribution.
5. Estimate rainfall values at chosen probabilities.
6. Visualise the fitted distribution and its uncertainty.

## Installation

Install the development version from GitHub:

```r
# install.packages("pak")
pak::pak("menonviveks/rainfitr")
```

## Quick example

This small example uses the simulated `weekly_rainfall` dataset included with
the package. It selects rainfall observations for Bankura during week 31,
pooled across all years.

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

## Step-by-step workflow

### 1. Select rainfall observations

Choose the rainfall values for the calendar period you want to analyse.

```{r select}
x <- weekly_rainfall$rain_mm[
  weekly_rainfall$district == "Bankura" &
    weekly_rainfall$week == 31
]

head(x)
```

### 2. Fit candidate distributions

Fit several distributions at once.

```{r fit}
fit <- fit_distributions(
  x,
  distributions = c("gamma", "lnorm", "weibull", "gumbel")
)
```

### 3. Compare the fits

Use `gof_table()` to compare goodness-of-fit statistics and information
criteria.

```{r gof}
gof_table(fit)
```

### 4. Identify the best fit

Use `best_table()` to identify the best-fitting distribution.

```{r best}
best_table(fit)
```

### 5. Estimate rainfall probabilities

Estimate the rainfall amount at a 90% non-exceedance probability, with a
bootstrap confidence interval.

```{r probability}
set.seed(1)

rainfall_at_probability(
  fit,
  probs = 0.90,
  n_boot = 200
)
```

### 6. Plot the fitted distribution

Create a probability plot with a shaded bootstrap confidence band.

```{r plot, fig.width = 7, fig.height = 5}
set.seed(1)

plot_probability_band(
  fit,
  probability_type = "non-exceedance",
  n_boot = 200,
  n_points = 51
)
```

## Probability types

`rainfitr` supports two probability types.

| Probability type | Meaning |
|---|---|
| `non-exceedance` | Probability that rainfall is less than or equal to a value |
| `exceedance` | Probability that rainfall is greater than a value |

For example, a 95% non-exceedance probability corresponds to a 5% exceedance
probability.

## Available functions

| Function | Purpose |
|---|---|
| `fit_one_distribution()` | Fit a single probability distribution |
| `fit_distributions()` | Fit several candidate distributions |
| `gof_table()` | Compare goodness of fit |
| `best_table()` | Identify the best-fitting distribution |
| `rainfall_at_probability()` | Estimate rainfall at specified probabilities |
| `quantile_table()` | Alias for `rainfall_at_probability()` |
| `plot_probability_points()` | Plot probability estimates with confidence intervals |
| `plot_probability_band()` | Plot the fitted curve with a confidence band |
| `register_distribution()` | Register a custom distribution |
| `list_distributions()` | List available distributions |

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

## Code of Conduct

Please note that the `rainfitr` project is released with a
[Contributor Code of Conduct](https://contributor-covenant.org/version/2/1/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.
