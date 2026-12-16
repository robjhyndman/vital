# Changelog

## vital (development version)

- [`read_hmd()`](https://pkg.robjhyndman.com/vital/reference/read_hmd.md)
  and
  [`read_hfd()`](https://pkg.robjhyndman.com/vital/reference/read_hfd.md)
  now accept a vector of countries, or `country = "all"`, and return a
  single `vital` object. `Country` is now always included as a key, even
  for a single country.
  ([\#64](https://github.com/robjhyndman/vital/issues/64))
- [`read_hmd_files()`](https://pkg.robjhyndman.com/vital/reference/read_hmd_files.md)
  and
  [`read_hfd_files()`](https://pkg.robjhyndman.com/vital/reference/read_hfd_files.md)
  have a new `country` argument, so files for several countries can be
  read at once ([\#64](https://github.com/robjhyndman/vital/issues/64))
- New functions
  [`read_ahmd()`](https://pkg.robjhyndman.com/vital/reference/read_ahmd.md)
  and
  [`read_chmd()`](https://pkg.robjhyndman.com/vital/reference/read_ahmd.md)
  read data for Australian states and Canadian provinces from the
  Australian and Canadian Human Mortality Databases
  ([\#42](https://github.com/robjhyndman/vital/issues/42))
- [`read_hfd()`](https://pkg.robjhyndman.com/vital/reference/read_hfd.md)
  now accepts country names as well as codes
- [`read_hmd()`](https://pkg.robjhyndman.com/vital/reference/read_hmd.md)
  and
  [`read_hfd()`](https://pkg.robjhyndman.com/vital/reference/read_hfd.md)
  now try again when there is a temporary connection problem
- `norway_mortality`, `norway_births` and `norway_fertility` now include
  data up to 2024, using the latest releases from the HMD and HFD
- `norway_mortality` and `norway_fertility` now include `Exposures`.
  `Population` in `norway_mortality` is still the population on 1
  January.
- A `vital` object can now have an exposure variable, specified using
  the new `.exposure` argument of
  [`vital()`](https://pkg.robjhyndman.com/vital/reference/vital.md) and
  [`as_vital()`](https://pkg.robjhyndman.com/vital/reference/as_vital.md),
  in addition to a population variable. Exposures are used when
  computing rates, smoothing and fitting models, with the population
  used instead if there is no exposure variable. Data from
  [`read_hmd()`](https://pkg.robjhyndman.com/vital/reference/read_hmd.md)
  and
  [`read_hmd_files()`](https://pkg.robjhyndman.com/vital/reference/read_hmd_files.md)
  now have `Exposures` as the exposure variable, and `Population` as the
  population variable.
- A `vital` object can also have mortality and fertility rate variables,
  specified using the new `.mortality` and `.fertility` arguments of
  [`vital()`](https://pkg.robjhyndman.com/vital/reference/vital.md) and
  [`as_vital()`](https://pkg.robjhyndman.com/vital/reference/as_vital.md).
  [`life_table()`](https://pkg.robjhyndman.com/vital/reference/life_table.md),
  [`life_expectancy()`](https://pkg.robjhyndman.com/vital/reference/life_expectancy.md),
  [`total_fertility_rate()`](https://pkg.robjhyndman.com/vital/reference/total_fertility_rate.md)
  and
  [`collapse_ages()`](https://pkg.robjhyndman.com/vital/reference/collapse_ages.md)
  use them, so rates no longer need English names. Previously,
  [`collapse_ages()`](https://pkg.robjhyndman.com/vital/reference/collapse_ages.md)
  summed rates with other names.
- [`net_migration()`](https://pkg.robjhyndman.com/vital/reference/net_migration.md)
  and
  [`generate_population()`](https://pkg.robjhyndman.com/vital/reference/generate_population.md)
  use the population variable, which should contain the population on 1
  January. They now give an error if there is no population variable. If
  your object has exposures as its population variable, use
  `as_vital(.population = , .exposure = )` to correct it. Objects
  converted from `demogdata` objects have an exposure variable but no
  population variable, so the population needs to be specified.
- [`smooth_mortality()`](https://pkg.robjhyndman.com/vital/reference/smooth_vital.md)
  now maximises a Poisson likelihood when the data include population,
  so ages with no deaths are kept in the fit and smoothed rates of small
  populations are no longer biased upwards
- [`smooth_fertility()`](https://pkg.robjhyndman.com/vital/reference/smooth_vital.md)
  also maximises a Poisson likelihood when the data include population,
  so ages with no births are kept in the fit and smoothed rates
  reproduce the observed number of births
- [`LC()`](https://pkg.robjhyndman.com/vital/reference/LC.md) gives a
  single warning naming any years in which no k_t reproduces the
  observed deaths or life expectancy, and
  [`report()`](https://fabletools.tidyverts.org/reference/report.html)
  lists them. Such years no longer affect the adjustment of later years.
- [`collapse_ages()`](https://pkg.robjhyndman.com/vital/reference/collapse_ages.md)
  now keeps the units of fertility rates per 1000 women. Previously, the
  rate of the upper age group was per woman.
- [`life_table()`](https://pkg.robjhyndman.com/vital/reference/life_table.md)
  and
  [`life_expectancy()`](https://pkg.robjhyndman.com/vital/reference/life_expectancy.md)
  now work when the mortality rate at age 0 is missing
- Updated a test for compatibility with the next release of demography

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
