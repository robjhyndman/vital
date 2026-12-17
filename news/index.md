# Changelog

## vital (development version)

## vital 3.0.0

CRAN release: 2026-12-17

### Breaking changes

- [`net_migration()`](https://pkg.robjhyndman.com/vital/reference/net_migration.md)
  and
  [`generate_population()`](https://pkg.robjhyndman.com/vital/reference/generate_population.md)
  now need a population variable containing the population on 1 January,
  and give an error if there isn’t one. If your object has exposures as
  its population variable, correct it using
  `as_vital(.population = , .exposure = )`.
- [`as_vital()`](https://pkg.robjhyndman.com/vital/reference/as_vital.md)
  now stores the `pop` component of a `demogdata` object as the exposure
  variable, so the population variable must be specified separately.
- [`read_hmd()`](https://pkg.robjhyndman.com/vital/reference/read_hmd.md)
  and
  [`read_hfd()`](https://pkg.robjhyndman.com/vital/reference/read_hfd.md)
  now always include `Country` as a key, even for a single country
  ([\#64](https://github.com/robjhyndman/vital/issues/64)).
- [`read_hmd()`](https://pkg.robjhyndman.com/vital/reference/read_hmd.md)
  and
  [`read_hmd_files()`](https://pkg.robjhyndman.com/vital/reference/read_hmd_files.md)
  now return `Exposures` as the exposure variable, and `Population` as
  the population variable.
- [`smooth_mortality()`](https://pkg.robjhyndman.com/vital/reference/smooth_vital.md)
  and
  [`smooth_fertility()`](https://pkg.robjhyndman.com/vital/reference/smooth_vital.md)
  now maximise a Poisson likelihood when the data include exposures or
  population. Ages with no deaths or births are kept in the fit, so
  smoothed rates of small populations are no longer biased.

### New features

- [`read_ahmd()`](https://pkg.robjhyndman.com/vital/reference/read_ahmd.md)
  and
  [`read_chmd()`](https://pkg.robjhyndman.com/vital/reference/read_ahmd.md)
  are new functions that read data from the Australian and Canadian
  Human Mortality Databases
  ([\#42](https://github.com/robjhyndman/vital/issues/42)).
- [`read_hmd()`](https://pkg.robjhyndman.com/vital/reference/read_hmd.md)
  and
  [`read_hfd()`](https://pkg.robjhyndman.com/vital/reference/read_hfd.md)
  accept a vector of countries, or `country = "all"`, and return a
  single `vital` object
  ([\#64](https://github.com/robjhyndman/vital/issues/64)).
- [`read_hmd_files()`](https://pkg.robjhyndman.com/vital/reference/read_hmd_files.md)
  and
  [`read_hfd_files()`](https://pkg.robjhyndman.com/vital/reference/read_hfd_files.md)
  gain a `country` argument, so files for several countries can be read
  at once ([\#64](https://github.com/robjhyndman/vital/issues/64)).
- [`vital()`](https://pkg.robjhyndman.com/vital/reference/vital.md) and
  [`as_vital()`](https://pkg.robjhyndman.com/vital/reference/as_vital.md)
  gain an `.exposure` argument. Exposures are used when computing rates,
  smoothing and fitting models, with the population used if there is no
  exposure variable.
- [`vital()`](https://pkg.robjhyndman.com/vital/reference/vital.md) and
  [`as_vital()`](https://pkg.robjhyndman.com/vital/reference/as_vital.md)
  gain `.mortality` and `.fertility` arguments to specify the rate
  variables. These are used by
  [`life_table()`](https://pkg.robjhyndman.com/vital/reference/life_table.md),
  [`life_expectancy()`](https://pkg.robjhyndman.com/vital/reference/life_expectancy.md),
  [`total_fertility_rate()`](https://pkg.robjhyndman.com/vital/reference/total_fertility_rate.md)
  and
  [`collapse_ages()`](https://pkg.robjhyndman.com/vital/reference/collapse_ages.md),
  so rates no longer need English names.
- `norway_mortality`, `norway_births` and `norway_fertility` include
  data up to 2024, and `norway_mortality` and `norway_fertility` now
  include `Exposures`.

### Minor improvements and fixes

- [`collapse_ages()`](https://pkg.robjhyndman.com/vital/reference/collapse_ages.md)
  keeps the units of fertility rates per 1000 women. Previously, the
  rate of the upper age group was per woman.
- [`life_table()`](https://pkg.robjhyndman.com/vital/reference/life_table.md)
  and
  [`life_expectancy()`](https://pkg.robjhyndman.com/vital/reference/life_expectancy.md)
  give correct results when the mortality rate at age 0 is missing.
- [`LC()`](https://pkg.robjhyndman.com/vital/reference/LC.md) gives a
  single warning naming any years in which no k_t reproduces the
  observed deaths or life expectancy, and
  [`report()`](https://fabletools.tidyverts.org/reference/report.html)
  lists them. These years no longer affect the adjustment of later
  years.
- `LC(adjust = "e0")` uses the sex-specific life table formula for
  infant mortality, which changes k_t very slightly.
- [`smooth_mortality()`](https://pkg.robjhyndman.com/vital/reference/smooth_vital.md)
  works with fewer ages than knots, such as data in 5-year age groups.
- [`life_table()`](https://pkg.robjhyndman.com/vital/reference/life_table.md),
  [`life_expectancy()`](https://pkg.robjhyndman.com/vital/reference/life_expectancy.md),
  [`net_migration()`](https://pkg.robjhyndman.com/vital/reference/net_migration.md)
  and the smoothing functions work with grouped `vital` objects.
- [`model()`](https://fabletools.tidyverts.org/reference/model.html)
  allows transformations to use variables defined inside a function,
  such as `box_cox(Mortality, lambda)`.
- [`read_hfd()`](https://pkg.robjhyndman.com/vital/reference/read_hfd.md)
  accepts country names as well as codes.
- [`read_hmd()`](https://pkg.robjhyndman.com/vital/reference/read_hmd.md)
  and
  [`read_hfd()`](https://pkg.robjhyndman.com/vital/reference/read_hfd.md)
  try again when there is a temporary connection problem.
- [`life_table()`](https://pkg.robjhyndman.com/vital/reference/life_table.md),
  [`life_expectancy()`](https://pkg.robjhyndman.com/vital/reference/life_expectancy.md),
  [`net_migration()`](https://pkg.robjhyndman.com/vital/reference/net_migration.md),
  [`generate()`](https://generics.r-lib.org/reference/generate.html),
  and `LC(adjust = "e0")` are faster.
- Now requires dplyr 1.1.0, fable 0.5.0 and tidyr 1.3.0 or later.
- Updated for compatibility with the next release of demography.
- Bug fixes.
- Documentation improvements.

## vital 2.1.1

CRAN release: 2026-11-04

- Bug fix in tests that fail on MKL

## vital 2.1.0

CRAN release: 2026-10-05

- Updated to work with fabletools v0.7.0+
- [`read_stmf()`](https://pkg.robjhyndman.com/vital/reference/read_stmf.md)
  now takes `username` and `password` arguments, as the HMD now requires
  a login to download STMF data.
- [`model()`](https://fabletools.tidyverts.org/reference/model.html) now
  estimates models in parallel when the `future` package is attached, as
  in fabletools (the previous implementation never ran)
- [`interpolate()`](https://generics.r-lib.org/reference/interpolate.html)
  now works for
  [`FNAIVE()`](https://pkg.robjhyndman.com/vital/reference/FNAIVE.md),
  [`LC()`](https://pkg.robjhyndman.com/vital/reference/LC.md),
  [`FDM()`](https://pkg.robjhyndman.com/vital/reference/FDM.md) and GAPC
  models
  ([`APC()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
  [`CBD()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md), etc.),
  as well as
  [`FMEAN()`](https://pkg.robjhyndman.com/vital/reference/FMEAN.md)
- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  now plots the age, period and cohort components of GAPC models
  ([`GAPC()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
  [`LC2()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
  [`CBD()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
  [`APC()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
  [`RH()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
  [`M7()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md) and
  [`PLAT()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md))
- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) now returns
  the coefficients of
  [`LC()`](https://pkg.robjhyndman.com/vital/reference/LC.md),
  [`FDM()`](https://pkg.robjhyndman.com/vital/reference/FDM.md),
  [`FNAIVE()`](https://pkg.robjhyndman.com/vital/reference/FNAIVE.md)
  and GAPC models in long form (`term` and `estimate`, with the age,
  time or birth year to which each refers)
- [`LC()`](https://pkg.robjhyndman.com/vital/reference/LC.md),
  [`FDM()`](https://pkg.robjhyndman.com/vital/reference/FDM.md),
  [`FMEAN()`](https://pkg.robjhyndman.com/vital/reference/FMEAN.md) and
  [`FNAIVE()`](https://pkg.robjhyndman.com/vital/reference/FNAIVE.md)
  now give an error for unused arguments, so misspelled arguments are no
  longer silently ignored
- Many bug fixes, documentation improvements, more informative errors,
  and speed ups.

## vital 2.0.3

CRAN release: 2026-02-13

- Added default ARFIMA modelling for coherent FDM
- Fixed to work with fabletools v0.6.0+

## vital 2.0.2

CRAN release: 2026-01-18

- Fixed to work with dplyr v1.2.0

## vital 2.0.1

CRAN release: 2025-10-05

- Updated HMDHFDplus dependency to v2.08+

## vital 2.0.0

CRAN release: 2025-08-20

- New data functions:
  [`read_ktdb()`](https://pkg.robjhyndman.com/vital/reference/read_ktdb.md),
  [`read_ktdb_files()`](https://pkg.robjhyndman.com/vital/reference/read_ktdb_files.md),
  [`read_stmf()`](https://pkg.robjhyndman.com/vital/reference/read_stmf.md),
  [`read_stmf_files()`](https://pkg.robjhyndman.com/vital/reference/read_stmf_files.md)
- New model functions:
  [`GAPC()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
  [`PLAT()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
  [`M7()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
  [`RH()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
  [`CBD()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md),
  [`LC2()`](https://pkg.robjhyndman.com/vital/reference/GAPC.md)
- New smoothing function:
  [`smooth_mortality_law()`](https://pkg.robjhyndman.com/vital/reference/smooth_mortality_law.md)
- New stochastic simulation function:
  [`generate_population()`](https://pkg.robjhyndman.com/vital/reference/generate_population.md)
- Added vignette introducing the package
- Added vignette on stochastic population forecasting
- Removed Australian data sets to reduce package size
- Updated Norwegian data sets
- Bug fixes and unit tests

## vital 1.1.0

CRAN release: 2024-06-21

- Improved formatting of vital objects when printed
- Added
  [`vital_vars()`](https://pkg.robjhyndman.com/vital/reference/vital_vars.md)
  function
- Added
  [`age_components()`](https://pkg.robjhyndman.com/vital/reference/age_components.md)
  methods for
  [`FNAIVE()`](https://pkg.robjhyndman.com/vital/reference/FNAIVE.md)
  and [`FMEAN()`](https://pkg.robjhyndman.com/vital/reference/FMEAN.md)
  models
- Data before 1900 removed from `norway_xxx` data sets

## vital 1.0.0

CRAN release: 2024-06-04

- First CRAN submission
