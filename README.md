

<!-- README.md is generated from README.qmd. Please edit that file -->

# vital <img src="man/figures/vital-hex.png" align="right" width = 150 />

<!-- badges: start -->

[![R-CMD-check](https://github.com/robjhyndman/vital/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/robjhyndman/vital/actions/workflows/R-CMD-check.yaml)
[![CRAN
status](https://www.r-pkg.org/badges/version/vital)](https://CRAN.R-project.org/package=vital)
[![Downloads](https://cranlogs.r-pkg.org/badges/vital)](https://cran.r-project.org/package=vital)
[![Licence](https://img.shields.io/badge/licence-GPL--3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0.en.html)
<!-- badges: end -->

The goal of vital is to allow analysis of demographic data using tidy
tools. It provides a `vital` class for mortality, fertility, births,
deaths and population data, along with life tables, smoothing, mortality
models (Lee-Carter, functional data and age-period-cohort models), and
stochastic population forecasting. It works with the
[tidyverse](https://tidyverse.org),
[tsibble](https://tsibble.tidyverts.org) and
[fable](https://fable.tidyverts.org).

## Installation

You can install the **stable** version from
[CRAN](https://cran.r-project.org/package=vital):

``` r
pak::pak("vital")
```

You can install the **development** version from
[GitHub](https://github.com/robjhyndman/vital):

``` r
pak::pak("robjhyndman/vital")
```

## Example

``` r
library(vital)
library(dplyr)
library(ggplot2)

nor <- norway_mortality |>
  filter(Sex != "Total") |>
  collapse_ages(max_age = 100)
nor
#> # A vital: 25,250 x 8 [1Y]
#> # Key:     Age x Sex [101 x 2]
#>     Year   Age OpenInterval Sex    Deaths Exposures Population Mortality
#>    <int> <int> <lgl>        <chr>   <dbl>     <dbl>      <dbl>     <dbl>
#>  1  1900     0 FALSE        Female 2376.     30550.      30070   0.0778 
#>  2  1900     1 FALSE        Female  842      29022       28960   0.0290 
#>  3  1900     2 FALSE        Female  348      28330.      28043   0.0123 
#>  4  1900     3 FALSE        Female  216.     27426.      27019   0.00786
#>  5  1900     4 FALSE        Female  168.     26856.      26854   0.00624
#>  6  1900     5 FALSE        Female  140.     26139.      25569   0.00538
#>  7  1900     6 FALSE        Female  108.     25495.      25534   0.00422
#>  8  1900     7 FALSE        Female   93.5    24876.      24314   0.00376
#>  9  1900     8 FALSE        Female   93.5    24597.      24979   0.00380
#> 10  1900     9 FALSE        Female   90      24653.      24428   0.00365
#> # ℹ 25,240 more rows
nor |>
  autoplot(Mortality) +
  scale_y_log10()
```

<img src="man/figures/README-autoplot-1.png" style="width:100.0%" />

Fit two models to each sex, and forecast 20 years ahead:

``` r
nor |>
  model(
    lee_carter = LC(log(Mortality)),
    fdm = FDM(log(Mortality))
  ) |>
  forecast(h = 20)
#> # A vital fable: 8,080 x 6 [1Y]
#> # Key:           Age x (Sex, .model) [101 x 4]
#>    Sex    .model      Year   Age          Mortality    .mean
#>    <chr>  <chr>      <int> <int>             <dist>    <dbl>
#>  1 Female lee_carter  2025     0 t(N(-6.9, 0.0092)) 0.00103 
#>  2 Female lee_carter  2026     0  t(N(-6.9, 0.019)) 0.00100 
#>  3 Female lee_carter  2027     0  t(N(-6.9, 0.028)) 0.000975
#>  4 Female lee_carter  2028     0    t(N(-7, 0.038)) 0.000946
#>  5 Female lee_carter  2029     0    t(N(-7, 0.048)) 0.000918
#>  6 Female lee_carter  2030     0  t(N(-7.1, 0.058)) 0.000891
#>  7 Female lee_carter  2031     0  t(N(-7.1, 0.068)) 0.000865
#>  8 Female lee_carter  2032     0  t(N(-7.1, 0.078)) 0.000840
#>  9 Female lee_carter  2033     0  t(N(-7.2, 0.088)) 0.000816
#> 10 Female lee_carter  2034     0  t(N(-7.2, 0.099)) 0.000792
#> # ℹ 8,070 more rows
```

## Learn more

- [Introduction to the vital
  package](https://pkg.robjhyndman.com/vital/articles/vital.html)
- [Stochastic population
  forecasting](https://pkg.robjhyndman.com/vital/articles/population_forecasting.html)
