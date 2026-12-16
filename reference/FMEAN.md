# Functional mean model

`FMEAN()` returns an iid functional model applied to the formula's
response variable as a function of age. Standard deviations that cannot
be estimated, such as at ages with fewer than two finite residuals, are
interpolated from neighbouring ages. Simulations from
[`generate()`](https://generics.r-lib.org/reference/generate.html) with
`bootstrap = TRUE` resample whole years of residuals, so they keep the
correlation between ages. Otherwise, ages are simulated independently
from normal distributions, which understates the uncertainty of
quantities computed across ages, such as life expectancy.

## Usage

``` r
FMEAN(formula, ...)
```

## Arguments

- formula:

  Model specification.

- ...:

  Not used. An error is given if any arguments are supplied here, so
  that misspelled arguments are not silently ignored.

## Value

A model specification.

## Author

Rob J Hyndman

## Examples

``` r
fmean <- norway_mortality |>
  dplyr::filter(Sex == "Female") |>
  model(mean = FMEAN(Mortality))
report(fmean)
#> Series: Mortality 
#> Model: FMEAN 
#> 
#> # A tibble: 111 × 3
#>      Age     mean   sigma
#>    <int>    <dbl>   <dbl>
#>  1     0 0.0229   0.0212 
#>  2     1 0.00611  0.00761
#>  3     2 0.00260  0.00324
#>  4     3 0.00178  0.00214
#>  5     4 0.00143  0.00173
#>  6     5 0.00123  0.00151
#>  7     6 0.00108  0.00133
#>  8     7 0.000966 0.00118
#>  9     8 0.000900 0.00111
#> 10     9 0.000873 0.00113
#> # ℹ 101 more rows
autoplot(fmean) + ggplot2::scale_y_log10()
```
