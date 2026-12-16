# Functions to smooth demographic data

These smoothing functions allow smoothing of a variable in a vital
object. The vital object is returned along with some additional columns
containing information about the smoothed variable: usually `.smooth`
containing the smoothed values, and `.smooth_se` containing the
corresponding standard errors.

## Usage

``` r
smooth_spline(.data, .var, age_spacing = 1, k = -1)

smooth_mortality(.data, .var, age_spacing = 1, b = 65, power = 0.4, k = 30)

smooth_fertility(.data, .var, age_spacing = 1, lambda = 1e-10)

smooth_loess(.data, .var, age_spacing = 1, span = 0.2)
```

## Arguments

- .data:

  A vital object

- .var:

  name of variable to smooth

- age_spacing:

  Spacing between ages for smoothed vital. Default is 1.

- k:

  Number of knots to use for penalized regression spline estimate. For
  `smooth_mortality()`, this is reduced if there are fewer ages than
  knots.

- b:

  Lower age for monotonicity. Above this, the smooth curve is assumed to
  be monotonically increasing.

- power:

  Power transformation for age variable before smoothing. Default is 0.4
  (for mortality data).

- lambda:

  Penalty for constrained regression spline. Only used if `.data` has no
  exposure or population variable.

- span:

  Span for loess smooth.

## Value

vital with added columns containing smoothed values and their standard
errors

## Details

`smooth_mortality()` uses penalized regression splines applied to log
mortality with a monotonicity constraint above age `b`. The methodology
is based on Wood (1994). If `.data` has an exposure or population
variable (see
[`vital_vars()`](https://pkg.robjhyndman.com/vital/reference/vital_vars.md)),
the curves maximise the penalized Poisson likelihood of the deaths (rate
times exposure), so ages with no deaths are included in the fit.
Otherwise, the log rates are smoothed directly, with rates of zero
replaced by half the smallest positive rate. `smooth_fertility()` uses
penalized regression splines applied to log fertility with a concavity
constraint, maximising the penalized Poisson likelihood of the births
(rate times exposure). Rates can be per woman or per 1000 women. If
there is neither variable, weighted regression B-splines with a
concavity constraint are used instead, based on He and Ng (1999). The
function `smooth_loess()` uses locally quadratic regression, while
`smooth_spline()` uses penalized regression splines.

## References

Hyndman, R.J., and Ullah, S. (2007) Robust forecasting of mortality and
fertility rates: a functional data approach. *Computational Statistics &
Data Analysis*, 51, 4942-4956.
<https://robjhyndman.com/publications/funcfor/>

## Author

Rob J Hyndman

## Examples

``` r
library(dplyr)
#> 
#> Attaching package: ‘dplyr’
#> The following objects are masked from ‘package:stats’:
#> 
#>     filter, lag
#> The following objects are masked from ‘package:base’:
#> 
#>     intersect, setdiff, setequal, union
norway_mortality |>
  filter(Sex == "Female", Year > 2000) |>
  smooth_mortality(Mortality)
#> # A vital: 2,664 x 10 [1Y]
#> # Key:     Age x Sex [111 x 1]
#>     Year   Age OpenInterval Sex    Deaths Exposures Population Mortality .smooth
#>    <int> <int> <lgl>        <chr>   <dbl>     <dbl>      <dbl>     <dbl>   <dbl>
#>  1  2001     0 FALSE        Female     97    28270.      28805  0.00343  3.41e-3
#>  2  2001     1 FALSE        Female      8    29155.      29090  0.000274 2.66e-4
#>  3  2001     2 FALSE        Female      2    28986.      28891  0.000069 1.54e-4
#>  4  2001     3 FALSE        Female      5    29131.      29589  0.000172 1.18e-4
#>  5  2001     4 FALSE        Female      3    30144.      30155  0.0001   1.01e-4
#>  6  2001     5 FALSE        Female      3    29886.      29874  0.0001   9.13e-5
#>  7  2001     6 FALSE        Female      5    29952.      29751  0.000167 8.56e-5
#>  8  2001     7 FALSE        Female      1    29749.      29812  0.000034 8.28e-5
#>  9  2001     8 FALSE        Female      4    29782.      29832  0.000134 8.27e-5
#> 10  2001     9 FALSE        Female      1    30080.      30410  0.000033 8.54e-5
#> # ℹ 2,654 more rows
#> # ℹ 1 more variable: .smooth_se <dbl>
norway_fertility |>
  filter(Year > 2000) |>
  smooth_fertility(Fertility)
#> # A vital: 1,056 x 7 [1Y]
#> # Key:     Age [44 x 1]
#>     Year   Age Fertility OpenInterval Exposures   .smooth .smooth_se
#>    <int> <int>     <dbl> <lgl>            <dbl>     <dbl>      <dbl>
#>  1  2001    12   0       TRUE            29127. 0.0000134 0.00000702
#>  2  2001    13   0.00004 FALSE           28352. 0.0000500 0.0000176 
#>  3  2001    14   0.00019 FALSE           26862. 0.000184  0.0000404 
#>  4  2001    15   0.00046 FALSE           26190. 0.000670  0.0000882 
#>  5  2001    16   0.00217 FALSE           25853. 0.00233   0.000185  
#>  6  2001    17   0.00752 FALSE           25665. 0.00692   0.000353  
#>  7  2001    18   0.0158  FALSE           25756. 0.0161    0.000581  
#>  8  2001    19   0.0291  FALSE           26400. 0.0286    0.000788  
#>  9  2001    20   0.0404  FALSE           26609. 0.0403    0.000937  
#> 10  2001    21   0.0502  FALSE           26608. 0.0501    0.00106   
#> # ℹ 1,046 more rows
```
