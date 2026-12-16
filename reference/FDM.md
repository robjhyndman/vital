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
#>     Age  mean     phi1    phi2    phi3    phi4    phi5    phi6
#>   <int> <dbl>    <dbl>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>
#> 1     0 -6.27 -0.00511 -0.0959  0.0666  0.245  -0.195  -0.0404
#> 2     1 -8.64  0.302   -0.361   0.103  -0.188   0.0765  0.149 
#> 3     2 -9.20  0.336   -0.326   0.0287 -0.157   0.0588 -0.0140
#> 4     3 -9.49  0.340   -0.250  -0.0497 -0.0836  0.0364 -0.114 
#> 5     4 -9.66  0.327   -0.167  -0.117  -0.0102  0.0117 -0.137 
#> # ℹ 106 more rows
#> 
#> Coefficients
#> # A tsibble: 14 x 8 [1Y]
#>    Year  mean  beta1   beta2   beta3  beta4   beta5    beta6
#>   <int> <dbl>  <dbl>   <dbl>   <dbl>  <dbl>   <dbl>    <dbl>
#> 1  2011     1  1.68   1.16    1.28   -0.223 -0.0958 -0.109  
#> 2  2012     1  1.38   0.0667 -0.0764  0.894  0.247   0.0862 
#> 3  2013     1  0.406 -0.638   0.505   0.466 -0.149   0.150  
#> 4  2014     1 -0.696 -0.417   0.0544  0.588 -0.160  -0.260  
#> 5  2015     1 -1.49  -0.934   0.866  -0.313 -0.320  -0.00262
#> # ℹ 9 more rows
#> 
#> Time series models
#>    beta1 : ARIMA(0,0,0) 
#>    beta2 : ARIMA(0,0,0) 
#>    beta3 : ARIMA(0,1,0) 
#>    beta4 : ARIMA(0,0,0) 
#>    beta5 : ARIMA(0,0,0) 
#>    beta6 : ARIMA(0,0,0) 
#> 
#> Variance explained
#>   43.35 + 25.93 + 15.94 + 8.43 + 2.81 + 1.49 = 97.94%
autoplot(hu)
```
