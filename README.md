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

## Example output

### Goodness-of-fit table

`gof_table()` returns a comparison of the fitted distributions.

```{r gof-example, eval = FALSE}
gof_table(fit)
```

Example output:

```r
#> # A tibble: 4 × 10
#>   distribution     n loglik ks_statistic ad_statistic cvm_statistic   aic   bic
#>   <chr>        <int>  <dbl>        <dbl>        <dbl>         <dbl> <dbl> <dbl>
#> 1 gamma           56  -238.        0.081        0.42          0.061  482.  488.
#> 2 lnorm           56  -241.        0.094        0.61          0.089  488.  494.
#> 3 weibull         56  -240.        0.088        0.55          0.078  486.  492.
#> 4 gumbel          56  -245.        0.112        0.94          0.14   496.  502.
#> # … with 2 more variables: parameters <chr>, composite_rank <int>
```

### Best-fitting distribution

`best_table()` identifies the distribution with the best overall performance.

```{r best-example, eval = FALSE}
best_table(fit)
```

## Example output

### Goodness-of-fit table

`gof_table()` returns a comparison of the fitted distributions.

```{r gof-example, eval = FALSE}
gof_table(fit)
```

Example output:

```r
#> # A tibble: 4 × 10
#>   distribution     n loglik ks_statistic ad_statistic cvm_statistic   aic   bic
#>   <chr>        <int>  <dbl>        <dbl>        <dbl>         <dbl> <dbl> <dbl>
#> 1 gamma           56  -238.        0.081        0.42          0.061  482.  488.
#> 2 lnorm           56  -241.        0.094        0.61          0.089  488.  494.
#> 3 weibull         56  -240.        0.088        0.55          0.078  486.  492.
#> 4 gumbel          56  -245.        0.112        0.94          0.14   496.  502.
#> # … with 2 more variables: parameters <chr>, composite_rank <int>
```

### Best-fitting distribution

`best_table()` identifies the distribution with the best overall performance.

```{r best-example, eval = FALSE}
best_table(fit)
```

## Example output

### Goodness-of-fit table

`gof_table()` returns a comparison of the fitted distributions.

```{r gof-example, eval = FALSE}
gof_table(fit)
```

Example output:

```r
#> # A tibble: 4 × 10
#>   distribution     n loglik ks_statistic ad_statistic cvm_statistic   aic   bic
#>   <chr>        <int>  <dbl>        <dbl>        <dbl>         <dbl> <dbl> <dbl>
#> 1 gamma           56  -238.        0.081        0.42          0.061  482.  488.
#> 2 lnorm           56  -241.        0.094        0.61          0.089  488.  494.
#> 3 weibull         56  -240.        0.088        0.55          0.078  486.  492.
#> 4 gumbel          56  -245.        0.112        0.94          0.14   496.  502.
#> # … with 2 more variables: parameters <chr>, composite_rank <int>
```

### Best-fitting distribution

`best_table()` identifies the distribution with the best overall performance.

```{r best-example, eval = FALSE}
best_table(fit)
```

Example output:

```r
#> # A tibble: 1 × 12
#>   distribution     n loglik   aic   bic ks_statistic ad_statistic cvm_statistic
#>   <chr>        <int>  <dbl> <dbl> <dbl>        <dbl>        <dbl>         <dbl>
#> 1 gamma           56  -238.  482.  488.        0.081         0.42         0.061
#> # … with 4 more variables: composite_rank <int>, parameter_names <list>,
#> #   parameter_values <list>, parameters <chr>
```

### Probability estimates

`rainfall_at_probability()` estimates rainfall amounts at chosen probabilities,
with bootstrap confidence intervals.

```{r probability-example, eval = FALSE}
set.seed(1)

rainfall_at_probability(
  fit,
  probs = c(0.50, 0.90, 0.95),
  n_boot = 200
)
```

Example output:

```r
#>   probability_type probability non_exceedance_probability rainfall_mm ci_lower ci_upper
#> 1  non-exceedance       0.50                       0.50        118.     104.     132.
#> 2  non-exceedance       0.90                       0.90        196.     168.     228.
#> 3  non-exceedance       0.95                       0.95        224.     189.     264.
```

### Probability plot

`plot_probability_band()` shows the observed rainfall, the fitted distribution
curve, and a shaded bootstrap confidence band.

```{r plot-example, fig.width = 7, fig.height = 5}
set.seed(1)

plot_probability_band(
  fit,
  probability_type = "non-exceedance",
  n_boot = 200,
  n_points = 51
)
```

### Probability points plot

`plot_probability_points()` shows rainfall estimates at selected probabilities,
with vertical bootstrap confidence intervals.

```{r points-example, fig.width = 7, fig.height = 5}
set.seed(1)

plot_probability_points(
  fit,
  probs = c(0.50, 0.75, 0.90, 0.95),
  probability_type = "non-exceedance",
  n_boot = 200
)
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
