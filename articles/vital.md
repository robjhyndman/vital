# Introduction to the vital package

The goal of vital is to allow analysis of demographic data using tidy
tools. It works with other [tidyverse packages](https://tidyverse.org)
such as [dplyr](https://dplyr.tidyverse.org) and
[ggplot2](https://ggplot2.tidyverse.org). It also works with the
[tidyverts](https://tidyverts.org) packages,
[tsibble](https://tsibble.tidyverts.org) and
[fable](https://fable.tidyverts.org).

``` r

library(vital)
library(tsibble)
library(dplyr)
library(ggplot2)
```

## vital objects

The basic data object is a `vital`, which is a time-indexed tibble that
contains vital statistics such as births, deaths, population counts,
exposures, and mortality and fertility rates.

We will use Norwegian data in the following examples. First, let’s
remove the “Total” Sex category and collapse the upper ages into a final
age group of 100+.

``` r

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
```

This example contains data from 1900 to 2024. There are 101 age groups
and 2 Sex categories. A vital must have a time “index” variable, and
optionally other categorical variables known as “key” variables. Each
row must have a unique combination of the index and key variables. Some
columns are “vital” variables, such as “Age” and “Sex”.

We can use functions to see which variables are index, key or vital:

``` r

index_var(nor)
#> [1] "Year"
key_vars(nor)
#> [1] "Age" "Sex"
vital_vars(nor)
#>          age          sex       deaths   population     exposure    mortality 
#>        "Age"        "Sex"     "Deaths" "Population"  "Exposures"  "Mortality"
```

The population variable contains the population on 1 January, and is
used by
[`net_migration()`](https://pkg.robjhyndman.com/vital/reference/net_migration.md)
and
[`generate_population()`](https://pkg.robjhyndman.com/vital/reference/generate_population.md).
The exposure variable contains the exposure to risk (often approximated
by the mid-year population), and is used when computing rates,
smoothing, and fitting some models. If there is no exposure variable,
the population is used instead. When creating a vital object using
[`vital()`](https://pkg.robjhyndman.com/vital/reference/vital.md) or
[`as_vital()`](https://pkg.robjhyndman.com/vital/reference/as_vital.md),
these are specified using the `.population` and `.exposure` arguments.

## Plots

There are
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
functions for plotting `vital` objects. These produce rainbow plots
(Hyndman and Shang 2010) where each line represents data for one year,
and the variable is plotted against age.

``` r

nor |>
  autoplot(Mortality) +
  scale_y_log10()
```

![Rainbow plot of mortality rates in
Norway.](vital_files/figure-html/autoplot-1.png)

We can use standard ggplot functions to modify the plot as desired. For
example, here are population pyramids for all years.

``` r

nor |>
  mutate(Population = if_else(Sex == "Female", -Population, Population)) |>
  autoplot(Population) +
  coord_flip() +
  facet_grid(. ~ Sex, scales = "free_x")
```

![Population pyramids for
Norway.](vital_files/figure-html/pyramid-1.png)

## Life tables and life expectancy

Life tables (Chiang 1984) can be produced using the
[`life_table()`](https://pkg.robjhyndman.com/vital/reference/life_table.md)
function. It will produce life tables for each unique combination of the
index and key variables other than age.

``` r

# Life tables for males and females in Norway in 2000
nor |>
  filter(Year == 2000) |>
  life_table()
#> # A vital: 202 x 13 [?]
#> # Key:     Age x Sex [101 x 2]
#>     Year   Age Sex        mx      qx    lx      dx    Lx    Tx    ex    rx    nx
#>    <int> <int> <chr>   <dbl>   <dbl> <dbl>   <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#>  1  2000     0 Fema… 3.28e-3 3.27e-3 1     3.27e-3 0.997  81.4  81.4 0.997     1
#>  2  2000     1 Fema… 2.77e-4 2.77e-4 0.997 2.76e-4 0.997  80.4  80.6 1.000     1
#>  3  2000     2 Fema… 3.09e-4 3.09e-4 0.996 3.08e-4 0.996  79.4  79.7 1.000     1
#>  4  2000     3 Fema… 1.33e-4 1.33e-4 0.996 1.32e-4 0.996  78.4  78.7 1.000     1
#>  5  2000     4 Fema… 1.68e-4 1.68e-4 0.996 1.67e-4 0.996  77.4  77.7 1.000     1
#>  6  2000     5 Fema… 3.30e-5 3.30e-5 0.996 3.29e-5 0.996  76.4  76.7 1.000     1
#>  7  2000     6 Fema… 1.35e-4 1.35e-4 0.996 1.34e-4 0.996  75.4  75.7 1.000     1
#>  8  2000     7 Fema… 1.68e-4 1.68e-4 0.996 1.67e-4 0.996  74.4  74.7 1.000     1
#>  9  2000     8 Fema… 6.70e-5 6.70e-5 0.996 6.67e-5 0.995  73.4  73.7 1.000     1
#> 10  2000     9 Fema… 1.97e-4 1.97e-4 0.995 1.96e-4 0.995  72.4  72.7 1.000     1
#> # ℹ 192 more rows
#> # ℹ 1 more variable: ax <dbl>
```

Life expectancy ($`e_x`$ with $`x=0`$ by default) is computed using
[`life_expectancy()`](https://pkg.robjhyndman.com/vital/reference/life_expectancy.md):

``` r

# Life expectancy for males and females in Norway
nor |>
  life_expectancy() |>
  ggplot(aes(x = Year, y = ex, color = Sex)) +
  geom_line()
```

![Life expectancy at birth in Norway.](vital_files/figure-html/e0-1.png)

## Smoothing

Several smoothing functions are provided:
[`smooth_spline()`](https://pkg.robjhyndman.com/vital/reference/smooth_vital.md),
[`smooth_mortality()`](https://pkg.robjhyndman.com/vital/reference/smooth_vital.md),
[`smooth_fertility()`](https://pkg.robjhyndman.com/vital/reference/smooth_vital.md),
and
[`smooth_loess()`](https://pkg.robjhyndman.com/vital/reference/smooth_vital.md),
each smoothing across the age variable for each year. The methods used
in
[`smooth_mortality()`](https://pkg.robjhyndman.com/vital/reference/smooth_vital.md)
and
[`smooth_fertility()`](https://pkg.robjhyndman.com/vital/reference/smooth_vital.md)
are described in Hyndman and Ullah (2007). The
[`smooth_mortality_law()`](https://pkg.robjhyndman.com/vital/reference/smooth_mortality_law.md)
function instead fits a parametric mortality law (Gompertz by default)
using the MortalityLaws package.

``` r

# Smoothed data
nor |>
  filter(Year == 1967) |>
  smooth_mortality(Mortality) |>
  autoplot(Mortality) +
  geom_line(aes(y = .smooth), col = "#0072B2") +
  ylab("Mortality rate") +
  scale_y_log10()
```

![Smoothed mortality rates in Norway for
1967.](vital_files/figure-html/smoothing-1.png)

## Lee-Carter models

Lee-Carter models (Lee and Carter 1992) are estimated using the
[`LC()`](https://pkg.robjhyndman.com/vital/reference/LC.md) function
which must be called within a
[`model()`](https://fabletools.tidyverts.org/reference/model.html)
function:

``` r

# Lee-Carter model
lc <- nor |>
  model(lee_carter = LC(log(Mortality)))
lc
#> # A mable: 2 x 2
#> # Key:     Sex [2]
#>   Sex    lee_carter
#>   <chr>     <model>
#> 1 Female       <LC>
#> 2 Male         <LC>
```

Models are fitted for all combinations of key variables excluding age.
To see the details for a specific model, use the
[`report()`](https://fabletools.tidyverts.org/reference/report.html)
function.

``` r

lc |>
  filter(Sex == "Female") |>
  report()
#> Series: Mortality 
#> Model: LC 
#> Transformation: log(Mortality) 
#> 
#> Options:
#>   Adjust method: dt
#>   Jump choice: fit
#> 
#> Age functions
#> # A tibble: 101 × 3
#>     Age    ax     bx
#>   <int> <dbl>  <dbl>
#> 1     0 -4.35 0.0152
#> 2     1 -6.18 0.0217
#> 3     2 -6.90 0.0197
#> 4     3 -7.21 0.0189
#> 5     4 -7.37 0.0177
#> # ℹ 96 more rows
#> 
#> Time coefficients
#> # A tsibble: 125 x 2 [1Y]
#>    Year    kt
#>   <int> <dbl>
#> 1  1900  118.
#> 2  1901  112.
#> 3  1902  105.
#> 4  1903  112.
#> 5  1904  109.
#> # ℹ 120 more rows
#> 
#> Time series model: RW w/ drift 
#> 
#> Variance explained: 92.35%
```

The results can be plotted.

``` r

autoplot(lc)
```

![Components from Lee-Carter model.](vital_files/figure-html/lc3-1.png)

The components can be extracted.

``` r

age_components(lc)
#> # A tibble: 202 × 4
#>    Sex      Age    ax     bx
#>    <chr>  <int> <dbl>  <dbl>
#>  1 Female     0 -4.35 0.0152
#>  2 Female     1 -6.18 0.0217
#>  3 Female     2 -6.90 0.0197
#>  4 Female     3 -7.21 0.0189
#>  5 Female     4 -7.37 0.0177
#>  6 Female     5 -7.55 0.0179
#>  7 Female     6 -7.65 0.0178
#>  8 Female     7 -7.74 0.0171
#>  9 Female     8 -7.77 0.0164
#> 10 Female     9 -7.84 0.0168
#> # ℹ 192 more rows
time_components(lc)
#> # A tsibble: 250 x 3 [1Y]
#> # Key:       Sex [2]
#>    Sex     Year    kt
#>    <chr>  <int> <dbl>
#>  1 Female  1900  118.
#>  2 Female  1901  112.
#>  3 Female  1902  105.
#>  4 Female  1903  112.
#>  5 Female  1904  109.
#>  6 Female  1905  113.
#>  7 Female  1906  104.
#>  8 Female  1907  109.
#>  9 Female  1908  108.
#> 10 Female  1909  102.
#> # ℹ 240 more rows
```

Forecasts are obtained using the
[`forecast()`](https://generics.r-lib.org/reference/forecast.html)
function

``` r

# Forecasts from Lee-Carter model
lc |>
  forecast(h = 20)
#> # A vital fable: 4,040 x 6 [1Y]
#> # Key:           Age x (Sex, .model) [101 x 2]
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
#> # ℹ 4,030 more rows
```

The forecasts are returned as a distribution column (here transformed
normal because of the log transformation used in the model). The `.mean`
column gives the point forecasts equal to the mean of the distribution
column.

## Functional data models

Functional data models (Hyndman and Ullah 2007) can be estimated in a
similar way to Lee-Carter models, but with an additional smoothing step,
then modelling with `LC` replaced by `FDM`.

``` r

# FDM model
fdm <- nor |>
  smooth_mortality(Mortality) |>
  model(hu = FDM(log(.smooth)))
fc_fdm <- fdm |>
  forecast(h = 20)
autoplot(fc_fdm) +
  scale_y_log10()
```

![First few components from functional data model for mortality in
Norway.](vital_files/figure-html/fdm-1.png)

Functional data models have multiple principal components, rather than
the single factor used in Lee-Carter models.

``` r

fdm |>
  autoplot(show_order = 3)
```

![First three components from functional data model for mortality in
Norway.](vital_files/figure-html/fdmplot-1.png)

By default, six factors are estimated using
[`FDM()`](https://pkg.robjhyndman.com/vital/reference/FDM.md). Here we
have chosen to plot only the first three.

The components can be extracted.

``` r

age_components(fdm)
#> # A tibble: 202 × 9
#>    Sex      Age  mean  phi1   phi2    phi3    phi4    phi5     phi6
#>    <chr>  <int> <dbl> <dbl>  <dbl>   <dbl>   <dbl>   <dbl>    <dbl>
#>  1 Female     0 -4.35 0.131 0.223   0.135  -0.0353 -0.0421  0.0156 
#>  2 Female     1 -6.19 0.183 0.218   0.0435 -0.357  -0.136   0.00658
#>  3 Female     2 -6.84 0.171 0.222  -0.0512 -0.333  -0.0907 -0.122  
#>  4 Female     3 -7.21 0.164 0.212  -0.129  -0.276  -0.0377 -0.180  
#>  5 Female     4 -7.45 0.161 0.192  -0.189  -0.207   0.0101 -0.170  
#>  6 Female     5 -7.61 0.159 0.166  -0.227  -0.133   0.0431 -0.121  
#>  7 Female     6 -7.72 0.157 0.139  -0.249  -0.0556  0.0559 -0.0494 
#>  8 Female     7 -7.79 0.154 0.111  -0.258   0.0180  0.0533  0.0267 
#>  9 Female     8 -7.83 0.152 0.0829 -0.258   0.0805  0.0428  0.0903 
#> 10 Female     9 -7.84 0.149 0.0551 -0.251   0.129   0.0286  0.131  
#> # ℹ 192 more rows
time_components(fdm)
#> # A tsibble: 250 x 9 [1Y]
#> # Key:       Sex [2]
#>    Sex     Year  mean beta1     beta2  beta3    beta4 beta5   beta6
#>    <chr>  <int> <dbl> <dbl>     <dbl>  <dbl>    <dbl> <dbl>   <dbl>
#>  1 Female  1900     1  14.0 -0.000958 -0.400  0.0523  0.297 -0.0537
#>  2 Female  1901     1  13.3 -0.164    -0.657 -0.0221  0.328 -0.0916
#>  3 Female  1902     1  13.0 -0.501    -0.487 -0.0899  0.450 -0.249 
#>  4 Female  1903     1  13.7 -0.404    -0.651 -0.0316  0.207  0.0699
#>  5 Female  1904     1  13.4 -0.489    -0.463  0.0984  0.461 -0.0426
#>  6 Female  1905     1  13.8 -0.401    -0.543 -0.0281  0.123  0.154 
#>  7 Female  1906     1  13.3 -0.842    -0.804  0.00702 0.301  0.0771
#>  8 Female  1907     1  13.4 -0.528    -0.265  0.295   0.204  0.255 
#>  9 Female  1908     1  13.2 -0.408    -0.549  0.0692  0.235  0.0459
#> 10 Female  1909     1  12.6 -0.314    -0.672 -0.00155 0.355 -0.0893
#> # ℹ 240 more rows
```

## Coherent functional data models

A coherent functional data model (Hyndman et al. 2013), is obtained by
first computing the sex-products and sex-ratios of the smoothed
mortality data. Then a functional data model is fitted to the smoothed
data, forecasts are obtained, and the product/ratio transformation is
reversed. The following code shows the steps.

``` r

fdm_coherent <- nor |>
  smooth_mortality(Mortality) |>
  make_pr(.smooth) |>
  model(hby = FDM(log(.smooth), coherent = TRUE))
fc_coherent <- fdm_coherent |>
  forecast(h = 20) |>
  undo_pr(.smooth)
fc_coherent
#> # A vital fable: 4,040 x 6 [1Y]
#> # Key:           Age x (Sex, .model) [101 x 2]
#>     Year   Age Sex    .model      .smooth     .mean
#>    <int> <int> <chr>  <chr>        <dist>     <dbl>
#>  1  2025     0 Female hby    sample[2000] 0.00174  
#>  2  2025     1 Female hby    sample[2000] 0.000219 
#>  3  2025     2 Female hby    sample[2000] 0.000130 
#>  4  2025     3 Female hby    sample[2000] 0.0000959
#>  5  2025     4 Female hby    sample[2000] 0.0000781
#>  6  2025     5 Female hby    sample[2000] 0.0000687
#>  7  2025     6 Female hby    sample[2000] 0.0000644
#>  8  2025     7 Female hby    sample[2000] 0.0000623
#>  9  2025     8 Female hby    sample[2000] 0.0000632
#> 10  2025     9 Female hby    sample[2000] 0.0000659
#> # ℹ 4,030 more rows
```

Here,
[`make_pr()`](https://pkg.robjhyndman.com/vital/reference/make_pr.md)
makes the product-ratios, while
[`undo_pr()`](https://pkg.robjhyndman.com/vital/reference/undo_pr.md)
undoes them.

The argument `coherent = TRUE` in
[`FDM()`](https://pkg.robjhyndman.com/vital/reference/FDM.md) ensures
that the time series models fitted to the coefficients of the sex-ratios
are stationary (ARFIMA models by default), so the forecast ratios do not
diverge. The coefficients of the geometric mean are modelled with ARIMA
models by default.

## Other models

The [`FMEAN()`](https://pkg.robjhyndman.com/vital/reference/FMEAN.md)
and [`FNAIVE()`](https://pkg.robjhyndman.com/vital/reference/FNAIVE.md)
functions provide simple benchmark models.
[`FMEAN()`](https://pkg.robjhyndman.com/vital/reference/FMEAN.md)
forecasts each age using the mean of the observed values at that age,
while
[`FNAIVE()`](https://pkg.robjhyndman.com/vital/reference/FNAIVE.md) uses
a random walk from the last observation at each age. Here,
[`FNAIVE()`](https://pkg.robjhyndman.com/vital/reference/FNAIVE.md)
warns that some young ages have zero mortality in the final year, so the
last positive rate at those ages is used instead.

``` r

benchmarks <- nor |>
  filter(Year > 1990) |>
  model(mean = FMEAN(log(Mortality)), naive = FNAIVE(log(Mortality)))
#> Warning: Values are zero or missing in the final year for ages 17. Using the
#> last finite value as the starting point for these ages.
#> Warning: Values are zero or missing in the final year for ages 9. Using the
#> last finite value as the starting point for these ages.
benchmarks |>
  forecast(h = 10)
#> # A vital fable: 4,040 x 6 [1Y]
#> # Key:           Age x (Sex, .model) [101 x 4]
#>    Sex    .model  Year   Age        Mortality   .mean
#>    <chr>  <chr>  <int> <int>           <dist>   <dbl>
#>  1 Female mean    2025     0 t(N(-5.9, 0.13)) 0.00282
#>  2 Female mean    2026     0 t(N(-5.9, 0.13)) 0.00282
#>  3 Female mean    2027     0 t(N(-5.9, 0.13)) 0.00282
#>  4 Female mean    2028     0 t(N(-5.9, 0.13)) 0.00282
#>  5 Female mean    2029     0 t(N(-5.9, 0.13)) 0.00282
#>  6 Female mean    2030     0 t(N(-5.9, 0.13)) 0.00282
#>  7 Female mean    2031     0 t(N(-5.9, 0.13)) 0.00282
#>  8 Female mean    2032     0 t(N(-5.9, 0.13)) 0.00282
#>  9 Female mean    2033     0 t(N(-5.9, 0.13)) 0.00282
#> 10 Female mean    2034     0 t(N(-5.9, 0.13)) 0.00282
#> # ℹ 4,030 more rows
```

Generalized age-period-cohort (GAPC) models (Villegas et al. 2018) are
fitted using the StMoMo package. These include
[`LC2()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md) (an
alternative Lee-Carter model that allows zero rates),
[`CBD()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
[`APC()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
[`RH()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
[`M7()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
[`PLAT()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md), and the
general [`GAPC()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md)
function. They are fitted to the deaths and exposure variables, and
require annual data. For example, the Cairns-Blake-Dowd model is
designed for older ages.

``` r

cbd <- nor |>
  filter(Age >= 55, Age < 90, Year > 1970) |>
  model(cbd = CBD(Mortality))
autoplot(cbd)
```

![Components of the Cairns-Blake-Dowd model for mortality in
Norway.](vital_files/figure-html/cbd-1.png)

The [`forecast()`](https://generics.r-lib.org/reference/forecast.html)
function gives only point forecasts for GAPC models, unless
`simulate = TRUE` is used to obtain forecast distributions from
simulated future paths.

``` r

cbd |>
  forecast(h = 10, simulate = TRUE, times = 500) |>
  filter(Sex == "Female", Age == 80) |>
  mutate(pi = distributional::hilo(Mortality, 95))
#> # A vital fable: 10 x 7 [1Y]
#> # Key:           Age x (Sex, .model) [1 x 1]
#>    Sex    .model  Year   Age   Mortality  .mean                         pi
#>    <chr>  <chr>  <int> <int>      <dist>  <dbl>                     <hilo>
#>  1 Female cbd     2025    80 sample[500] 0.0357 [0.03408867, 0.03747005]95
#>  2 Female cbd     2026    80 sample[500] 0.0352 [0.03288361, 0.03770560]95
#>  3 Female cbd     2027    80 sample[500] 0.0348 [0.03195457, 0.03756781]95
#>  4 Female cbd     2028    80 sample[500] 0.0343 [0.03115913, 0.03746169]95
#>  5 Female cbd     2029    80 sample[500] 0.0338 [0.02997436, 0.03761811]95
#>  6 Female cbd     2030    80 sample[500] 0.0333 [0.02928113, 0.03761977]95
#>  7 Female cbd     2031    80 sample[500] 0.0329 [0.02843036, 0.03763687]95
#>  8 Female cbd     2032    80 sample[500] 0.0324 [0.02776402, 0.03777226]95
#>  9 Female cbd     2033    80 sample[500] 0.0320 [0.02704708, 0.03758400]95
#> 10 Female cbd     2034    80 sample[500] 0.0315 [0.02671539, 0.03713175]95
```

## References

Chiang, Chin Long. 1984. *The Life Table and Its Applications*. Robert E
Krieger Publishing Company.

Hyndman, Rob J, Heather Booth, and Farah Yasmeen. 2013. “Coherent
Mortality Forecasting: The Product-Ratio Method with Functional Time
Series Models.” *Demography* 50 (1): 261–83.
<https://robjhyndman.com/publications/coherentfdm/>.

Hyndman, Rob J, and Han Lin Shang. 2010. “Rainbow Plots, Bagplots, and
Boxplots for Functional Data.” *Journal of Computational and Graphical
Statistics* 19 (1): 29–45.
<https://robjhyndman.com/publications/rainbow-fda/>.

Hyndman, Rob J, and Md Shahid Ullah. 2007. “Robust Forecasting of
Mortality and Fertility Rates: A Functional Data Approach.”
*Computational Statistics & Data Analysis* 51 (10): 4942–56.
<https://robjhyndman.com/publications/funcfor/>.

Lee, Ronald D, and Lawrence R Carter. 1992. “Modeling and Forecasting US
Mortality.” *Journal of the American Statistical Association* 87 (419):
659–71.

Villegas, Andrés M, Pietro Millossovich, and Vladimir K Kaishev. 2018.
“StMoMo: An R Package for Stochastic Mortality Modeling.” *Journal of
Statistical Software* 84 (3): 1–38.
<https://doi.org/10.18637/jss.v084.i03>.
