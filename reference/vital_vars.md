# Return vital variables

A vital object is a special case of a tsibble object with additional
attributes identifying the age, sex, deaths, births, population,
exposure, mortality rate and fertility rate variables. `vital_vars()`
returns a character vector of the names of the vital variables. The
population variable contains the population on 1 January, while the
exposure variable contains the exposure to risk used to compute rates.

## Usage

``` r
vital_vars(x)
```

## Arguments

- x:

  A tsibble object.

## Value

A character vector of the names of the vital variables.

## Examples

``` r
vital_vars(norway_mortality)
#>          age          sex       deaths   population     exposure    mortality 
#>        "Age"        "Sex"     "Deaths" "Population"  "Exposures"  "Mortality" 
```
