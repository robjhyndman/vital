# Extract age components from a model

For a mable with a single model column, return the model components that
are indexed by age.

## Usage

``` r
age_components(object, ...)
```

## Arguments

- object:

  A vital mable object with a single model column.

- ...:

  Not currently used.

## Value

vital object containing the age components from the model.

## Examples

``` r
norway_mortality |>
  dplyr::filter(Sex == "Female") |>
  model(lee_carter = LC(log(Mortality))) |>
  age_components()
#> # A tibble: 111 × 4
#>    Sex      Age    ax     bx
#>    <chr>  <int> <dbl>  <dbl>
#>  1 Female     0 -4.35 0.0149
#>  2 Female     1 -6.18 0.0213
#>  3 Female     2 -6.90 0.0193
#>  4 Female     3 -7.21 0.0185
#>  5 Female     4 -7.37 0.0174
#>  6 Female     5 -7.55 0.0175
#>  7 Female     6 -7.65 0.0174
#>  8 Female     7 -7.74 0.0167
#>  9 Female     8 -7.77 0.0161
#> 10 Female     9 -7.84 0.0164
#> # ℹ 101 more rows
```
