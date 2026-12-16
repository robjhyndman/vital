# Generate responses from a mable

Use a fitted model to simulate future data with similar behaviour to the
response.

## Usage

``` r
# S3 method for class 'mdl_vtl_df'
generate(x, new_data = NULL, h = NULL, bootstrap = FALSE, times = 1, ...)
```

## Arguments

- x:

  A mable.

- new_data:

  Future data needed for generation (should include the time index and
  exogenous regressors)

- h:

  The simulation horizon (can be used instead of `new_data` for regular
  time series with no exogenous regressors).

- bootstrap:

  If `TRUE`, then forecast distributions are computed using simulation
  with resampled errors.

- times:

  The number of replications.

- ...:

  Additional arguments

## Value

A vital object with simulated values.

## Details

Innovations are sampled by the model's assumed error distribution. If
`bootstrap` is `TRUE`, innovations will be sampled from the model's
residuals.

## Author

Rob J Hyndman and Mitchell O'Hara-Wild

## Examples

``` r
norway_mortality |>
  model(lc = LC(log(Mortality))) |>
  generate(times = 3, bootstrap = TRUE)
#> # A vital: 1,998 x 6 [1Y]
#> # Key:     Age x (Sex, .model, .rep) [111 x 9]
#>     Year   Age Sex    .model .rep       .sim
#>    <int> <int> <chr>  <chr>  <chr>     <dbl>
#>  1  2025     0 Female lc     1     0.00116  
#>  2  2025     1 Female lc     1     0.0000662
#>  3  2025     2 Female lc     1     0.0000442
#>  4  2025     3 Female lc     1     0.0000370
#>  5  2025     4 Female lc     1     0.0000377
#>  6  2025     5 Female lc     1     0.0000308
#>  7  2025     6 Female lc     1     0.0000283
#>  8  2025     7 Female lc     1     0.0000289
#>  9  2025     8 Female lc     1     0.0000312
#> 10  2025     9 Female lc     1     0.0000274
#> # ℹ 1,988 more rows
```
