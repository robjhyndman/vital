# Functional data model

Functional data model of mortality or fertility rates as a function of
age. `FDM()` returns a functional data model applied to the formula's
response variable as a function of age.

## Usage

``` r
FDM(
  formula,
  order = 6,
  ts_model_fn = fable::ARIMA,
  coherent = FALSE,
  coherent_ts_model_fn = fable::ARFIMA,
  ...
)
```

## Arguments

- formula:

  Model specification.

- order:

  Number of principal components to fit. Must be at least 1.

- ts_model_fn:

  Univariate time series modelling function for the coefficients. Any
  model that works with the fable package is ok. Default is
  [`fable::ARIMA()`](https://fable.tidyverts.org/reference/ARIMA.html).

- coherent:

  If TRUE, fitted models are stationary, other than for the case of a
  key variable taking the value `geometric_mean` or `mean`. This is
  designed to work with vitals produced using
  [`make_pr()`](https://pkg.robjhyndman.com/vital/reference/make_pr.md)
  and
  [`make_sd`](https://pkg.robjhyndman.com/vital/reference/make_sd.md).
  Default is FALSE.

- coherent_ts_model_fn:

  Time series modelling function to be used for coherent fitting.
  `ts_model_fn` will be used for the `geometric_mean` or `mean`
  variables, with the other variables being modelled using
  `coherent_ts_model_fn`. Default is
  [`fable::ARFIMA()`](https://fable.tidyverts.org/reference/ARFIMA.html).

- ...:

  Not used. An error is given if any arguments are supplied here, so
  that misspelled arguments are not silently ignored.

## Value

A model specification.

## References

Hyndman, R. J., and Ullah, S. (2007) Robust forecasting of mortality and
fertility rates: a functional data approach. *Computational Statistics &
Data Analysis*, 51, 4942-4956.
<https://robjhyndman.com/publications/funcfor/>

Hyndman, R. J., Booth, H., & Yasmeen, F. (2013). Coherent mortality
forecasting: the product-ratio method with functional time series
models. *Demography*, 50(1), 261-283.
<https://robjhyndman.com/publications/coherentfdm/>

## Author

Rob J Hyndman

## Examples

``` r
hu <- norway_mortality |>
  dplyr::filter(Sex == "Female", Year > 2010) |>
  smooth_mortality(Mortality) |>
  model(hyndman_ullah = FDM(log(.smooth)))
report(hu)
#> Series: .smooth 
#> Model: FDM 
#> Transformation: log(.smooth) 
#> 
#> Basis functions
#> # A tibble: 111 × 8
#>     Age  mean    phi1  phi2    phi3    phi4    phi5    phi6
#>   <int> <dbl>   <dbl> <dbl>   <dbl>   <dbl>   <dbl>   <dbl>
#> 1     0 -6.27 0.00497 0.107 -0.0139  0.278  -0.179   0.0959
#> 2     1 -8.68 0.284   0.365  0.117  -0.185   0.0290  0.318 
#> 3     2 -9.24 0.313   0.326  0.0350 -0.181   0.0314  0.0367
#> 4     3 -9.53 0.315   0.247 -0.0596 -0.135   0.0308 -0.171 
#> 5     4 -9.70 0.304   0.163 -0.143  -0.0846  0.0159 -0.257 
#> # ℹ 106 more rows
#> 
#> Coefficients
#> # A tsibble: 13 x 8 [1Y]
#>    Year  mean  beta1   beta2  beta3   beta4   beta5   beta6
#>   <int> <dbl>  <dbl>   <dbl>  <dbl>   <dbl>   <dbl>   <dbl>
#> 1  2011     1  1.90  -0.978   1.14   0.0799 -0.0468 -0.131 
#> 2  2012     1  1.49   0.0584 -0.572  0.622   0.210   0.199 
#> 3  2013     1  0.523  0.740   0.150  0.431  -0.176   0.0876
#> 4  2014     1 -0.606  0.453  -0.178  0.559  -0.103  -0.286 
#> 5  2015     1 -1.38   0.961   0.925 -0.0113 -0.335   0.0681
#> # ℹ 8 more rows
#> 
#> Time series models
#>    beta1 : ARIMA(0,0,0) 
#>    beta2 : ARIMA(0,0,0) 
#>    beta3 : ARIMA(0,0,0) 
#>    beta4 : ARIMA(0,1,0) 
#>    beta5 : ARIMA(0,0,0) 
#>    beta6 : ARIMA(0,0,0) 
#> 
#> Variance explained
#>   44.19 + 28.23 + 14.08 + 7.3 + 2.83 + 1.33 = 97.95%
autoplot(hu)
```
