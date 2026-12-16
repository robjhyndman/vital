# Function to smooth mortality rates using MortalityLaw package

This smoothing function allows smoothing of a variable in a vital object
using the MortalityLaw package. The vital object is returned along with
some additional columns containing information about the smoothed
variable: `.smooth` containing the smoothed values, and `.smooth_se`
containing the corresponding standard errors. If `.data` has deaths and
exposure (or population) variables (see
[`vital_vars()`](https://pkg.robjhyndman.com/vital/reference/vital_vars.md)),
the law is fitted to these; otherwise it is fitted to `.var`. The
standard errors are approximate: they are the smoothed values multiplied
by the residual standard deviation of the log rates and by
\\\sqrt{p/n}\\, where \\p\\ is the number of parameters of the law and
\\n\\ is the number of ages with positive rates.

## Usage

``` r
smooth_mortality_law(.data, .var, law = "gompertz", ...)
```

## Arguments

- .data:

  A vital object

- .var:

  name of variable to smooth. This should contain mortality rates.

- law:

  name of mortality law. See
  [`availableLaws`](https://mpascariu.github.io/MortalityLaws/reference/availableLaws.html)
  for the available options. Argument ignored if a custom law supplied.

- ...:

  Additional arguments are passed to
  [`MortalityLaw`](https://mpascariu.github.io/MortalityLaws/reference/MortalityLaw.html).

## Value

vital with added columns containing smoothed values and their standard
errors

## Author

Sixian Tang and Rob J Hyndman

## Examples

``` r
norway_mortality |> smooth_mortality_law(Mortality)
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 8 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 8 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 8 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 8 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 8 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 8 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 7 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 6 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 5 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 3 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 2 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 4 age(s) with zero exposure are left out of the fit.
#> MortalityLaw: 1 age(s) with zero exposure are left out of the fit.
#> # A vital: 41,625 x 10 [1Y]
#> # Key:     Age x Sex [111 x 3]
#>     Year   Age OpenInterval Sex    Deaths Exposures Population Mortality .smooth
#>    <int> <int> <lgl>        <chr>   <dbl>     <dbl>      <dbl>     <dbl>   <dbl>
#>  1  1900     0 FALSE        Female 2376.     30550.      30070   0.0778  0.00196
#>  2  1900     1 FALSE        Female  842      29022       28960   0.0290  0.00206
#>  3  1900     2 FALSE        Female  348      28330.      28043   0.0123  0.00216
#>  4  1900     3 FALSE        Female  216.     27426.      27019   0.00786 0.00228
#>  5  1900     4 FALSE        Female  168.     26856.      26854   0.00624 0.00239
#>  6  1900     5 FALSE        Female  140.     26139.      25569   0.00538 0.00252
#>  7  1900     6 FALSE        Female  108.     25495.      25534   0.00422 0.00265
#>  8  1900     7 FALSE        Female   93.5    24876.      24314   0.00376 0.00278
#>  9  1900     8 FALSE        Female   93.5    24597.      24979   0.00380 0.00293
#> 10  1900     9 FALSE        Female   90      24653.      24428   0.00365 0.00308
#> # ℹ 41,615 more rows
#> # ℹ 1 more variable: .smooth_se <dbl>
```
