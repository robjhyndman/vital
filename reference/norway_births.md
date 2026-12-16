# Norwegian mortality and births data

`norway_births` is an annual `vital` object covering the years
1900-2024, from the Human Mortality Database (last modified 9 September
2025).

`norway_fertility` is an annual `vital` covering the years 1967-2024.
Fertility rates (births per woman) are from the Human Fertility Database
(last modified 9 March 2026), and `Exposures` contains the female
exposures to risk from the Human Mortality Database. Ages 12 and 55 are
open age groups (12 and under, 55 and over).

`norway_mortality` is an annual `vital` covering the years 1900-2024,
from the Human Mortality Database (last modified 9 September 2025).
`Exposures` contains the exposures to risk used to compute the mortality
rates, and is the population variable of the object (see
[`vital_vars()`](https://pkg.robjhyndman.com/vital/reference/vital_vars.md)).
`Population` contains the population on 1 January.

## Format

Time series of class `vital`

## Source

Human Mortality Database <https://mortality.org>

Human Fertility Database <https://www.humanfertility.org>

## Examples

``` r
library(ggplot2)
# Births
norway_births
#> # A vital: 375 x 3 [1Y]
#> # Key:     Sex [3]
#>     Year Sex    Births
#>    <int> <chr>   <int>
#>  1  1900 Female  32150
#>  2  1900 Male    34079
#>  3  1900 Total   66229
#>  4  1901 Female  32671
#>  5  1901 Male    34632
#>  6  1901 Total   67303
#>  7  1902 Female  32279
#>  8  1902 Male    34215
#>  9  1902 Total   66494
#> 10  1903 Female  31782
#> # ℹ 365 more rows
norway_births |>
  autoplot(Births)

# Deaths
norway_mortality
#> # A vital: 41,625 x 8 [1Y]
#> # Key:     Age x Sex [111 x 3]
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
#> # ℹ 41,615 more rows
norway_mortality |>
  dplyr::filter(Age < 85, Year < 1950, Sex != "Total") |>
  autoplot(Mortality) +
  scale_y_log10()

# Fertility
norway_fertility
#> # A vital: 2,552 x 5 [1Y]
#> # Key:     Age [44 x 1]
#>     Year   Age Fertility OpenInterval Exposures
#>    <int> <int>     <dbl> <lgl>            <dbl>
#>  1  1967    12   0.00003 TRUE            29963.
#>  2  1967    13   0       FALSE           29706.
#>  3  1967    14   0.0001  FALSE           29949.
#>  4  1967    15   0.00094 FALSE           28641.
#>  5  1967    16   0.00753 FALSE           28828.
#>  6  1967    17   0.0258  FALSE           29396.
#>  7  1967    18   0.0644  FALSE           29704.
#>  8  1967    19   0.102   FALSE           30752.
#>  9  1967    20   0.142   FALSE           32019.
#> 10  1967    21   0.166   FALSE           31503.
#> # ℹ 2,542 more rows
norway_fertility |>
  autoplot(Fertility)
```
