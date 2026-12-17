# vital (development version)

# vital 3.0.0

## Breaking changes

- `net_migration()` and `generate_population()` now need a population variable containing the population on 1 January, and give an error if there isn't one. If your object has exposures as its population variable, correct it using `as_vital(.population = , .exposure = )`.
- `as_vital()` now stores the `pop` component of a `demogdata` object as the exposure variable, so the population variable must be specified separately.
- `read_hmd()` and `read_hfd()` now always include `Country` as a key, even for a single country (#64).
- `read_hmd()` and `read_hmd_files()` now return `Exposures` as the exposure variable, and `Population` as the population variable.
- `smooth_mortality()` and `smooth_fertility()` now maximise a Poisson likelihood when the data include exposures or population. Ages with no deaths or births are kept in the fit, so smoothed rates of small populations are no longer biased.

## New features

- `read_ahmd()` and `read_chmd()` are new functions that read data from the Australian and Canadian Human Mortality Databases (#42).
- `read_hmd()` and `read_hfd()` accept a vector of countries, or `country = "all"`, and return a single `vital` object (#64).
- `read_hmd_files()` and `read_hfd_files()` gain a `country` argument, so files for several countries can be read at once (#64).
- `vital()` and `as_vital()` gain an `.exposure` argument. Exposures are used when computing rates, smoothing and fitting models, with the population used if there is no exposure variable.
- `vital()` and `as_vital()` gain `.mortality` and `.fertility` arguments to specify the rate variables. These are used by `life_table()`, `life_expectancy()`, `total_fertility_rate()` and `collapse_ages()`, so rates no longer need English names.
- `norway_mortality`, `norway_births` and `norway_fertility` include data up to 2024, and `norway_mortality` and `norway_fertility` now include `Exposures`.

## Minor improvements and fixes

- `collapse_ages()` keeps the units of fertility rates per 1000 women. Previously, the rate of the upper age group was per woman.
- `life_table()` and `life_expectancy()` give correct results when the mortality rate at age 0 is missing.
- `LC()` gives a single warning naming any years in which no k_t reproduces the observed deaths or life expectancy, and `report()` lists them. These years no longer affect the adjustment of later years.
- `LC(adjust = "e0")` uses the sex-specific life table formula for infant mortality, which changes k_t very slightly.
- `smooth_mortality()` works with fewer ages than knots, such as data in 5-year age groups.
- `life_table()`, `life_expectancy()`, `net_migration()` and the smoothing functions work with grouped `vital` objects.
- `model()` allows transformations to use variables defined inside a function, such as `box_cox(Mortality, lambda)`.
- `read_hfd()` accepts country names as well as codes.
- `read_hmd()` and `read_hfd()` try again when there is a temporary connection problem.
- `life_table()`, `life_expectancy()`, `net_migration()`, `generate()`, and `LC(adjust = "e0")` are faster.
- Now requires dplyr 1.1.0, fable 0.5.0 and tidyr 1.3.0 or later.
- Updated for compatibility with the next release of demography.
- Bug fixes.
- Documentation improvements.

# vital 2.1.1

- Bug fix in tests that fail on MKL

# vital 2.1.0

- Updated to work with fabletools v0.7.0+
- `read_stmf()` now takes `username` and `password` arguments, as the HMD now requires a login to download STMF data.
- `model()` now estimates models in parallel when the `future` package is attached, as in fabletools (the previous implementation never ran)
- `interpolate()` now works for `FNAIVE()`, `LC()`, `FDM()` and GAPC models (`APC()`, `CBD()`, etc.), as well as `FMEAN()`
- `autoplot()` now plots the age, period and cohort components of GAPC models (`GAPC()`, `LC2()`, `CBD()`, `APC()`, `RH()`, `M7()` and `PLAT()`)
- `tidy()` now returns the coefficients of `LC()`, `FDM()`, `FNAIVE()` and GAPC models in long form (`term` and `estimate`, with the age, time or birth year to which each refers)
- `LC()`, `FDM()`, `FMEAN()` and `FNAIVE()` now give an error for unused arguments, so misspelled arguments are no longer silently ignored
- Many bug fixes, documentation improvements, more informative errors, and speed ups.

# vital 2.0.3

- Added default ARFIMA modelling for coherent FDM
- Fixed to work with fabletools v0.6.0+

# vital 2.0.2

- Fixed to work with dplyr v1.2.0

# vital 2.0.1

- Updated HMDHFDplus dependency to v2.08+

# vital 2.0.0

- New data functions: `read_ktdb()`, `read_ktdb_files()`, `read_stmf()`, `read_stmf_files()`
- New model functions: `GAPC()`, `PLAT()`, `M7()`, `RH()`, `CBD()`, `LC2()`
- New smoothing function: `smooth_mortality_law()`
- New stochastic simulation function: `generate_population()`
- Added vignette introducing the package
- Added vignette on stochastic population forecasting
- Removed Australian data sets to reduce package size
- Updated Norwegian data sets
- Bug fixes and unit tests

# vital 1.1.0

- Improved formatting of vital objects when printed
- Added `vital_vars()` function
- Added `age_components()` methods for `FNAIVE()` and `FMEAN()` models
- Data before 1900 removed from `norway_xxx` data sets

# vital 1.0.0

- First CRAN submission
