# Collapse upper ages into a single age group. Counts are summed while rates are recomputed where possible.

Collapse upper ages into a single age group. Counts are summed while
rates are recomputed where possible.

## Usage

``` r
collapse_ages(.data, max_age = 100)
```

## Arguments

- .data:

  A vital object including an age variable

- max_age:

  Maximum age to include in the collapsed age group.

## Value

A vital object with the same variables as `.data`, but with the upper
ages collapsed into a single age group.

## Details

If the object includes deaths, exposures and mortality rates, then
deaths and exposures are summed and mortality rates are recomputed as
deaths/exposures. The population variable is used if there is no
exposure variable (see
[`vital_vars()`](https://pkg.robjhyndman.com/vital/reference/vital_vars.md)).
But if the object contains mortality rates but neither exposures nor
population, then the last rate remains unchanged (and a warning is
generated). Rates are identified using the mortality and fertility
variables of the object, or by names such as `Mortality`, `mx`,
`Fertility` or `fx`. Any other numeric variables are assumed to be
counts. Fertility rates can be per woman or per 1000 women.

## Author

Rob J Hyndman

## Examples

``` r
norway_mortality |>
  dplyr::filter(Sex == "Female") |>
  collapse_ages(max_age = 85)
#> # A vital: 10,750 x 8 [1Y]
#> # Key:     Age x Sex [86 x 1]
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
#> # ℹ 10,740 more rows
```
