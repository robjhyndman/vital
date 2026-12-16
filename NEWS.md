# vital (development version)

- `read_hmd()` and `read_hfd()` now accept a vector of countries, or `country = "all"`, and return a single `vital` object. `Country` is now always included as a key, even for a single country. (#64)
- `read_hmd_files()` and `read_hfd_files()` have a new `country` argument, so files for several countries can be read at once (#64)
- New functions `read_ahmd()` and `read_chmd()` read data for Australian states and Canadian provinces from the Australian and Canadian Human Mortality Databases (#42)
- `read_hfd()` now accepts country names as well as codes
- `read_hmd()` and `read_hfd()` now try again when there is a temporary connection problem
- `norway_mortality`, `norway_births` and `norway_fertility` now include data up to 2024, using the latest releases from the HMD and HFD
- `norway_mortality` and `norway_fertility` now include `Exposures`. `Population` in `norway_mortality` is still the population on 1 January.
- A `vital` object can now have an exposure variable, specified using the new `.exposure` argument of `vital()` and `as_vital()`, in addition to a population variable. Exposures are used when computing rates, smoothing and fitting models, with the population used instead if there is no exposure variable. Data from `read_hmd()` and `read_hmd_files()` now have `Exposures` as the exposure variable, and `Population` as the population variable.
- A `vital` object can also have mortality and fertility rate variables, specified using the new `.mortality` and `.fertility` arguments of `vital()` and `as_vital()`. `life_table()`, `life_expectancy()`, `total_fertility_rate()` and `collapse_ages()` use them, so rates no longer need English names. Previously, `collapse_ages()` summed rates with other names.
- `net_migration()` and `generate_population()` use the population variable, which should contain the population on 1 January. They now give an error if there is no population variable. If your object has exposures as its population variable, use `as_vital(.population = , .exposure = )` to correct it. Objects converted from `demogdata` objects have an exposure variable but no population variable, so the population needs to be specified.
- `smooth_mortality()` now maximises a Poisson likelihood when the data include population, so ages with no deaths are kept in the fit and smoothed rates of small populations are no longer biased upwards
- `smooth_fertility()` also maximises a Poisson likelihood when the data include population, so ages with no births are kept in the fit and smoothed rates reproduce the observed number of births
- `LC()` gives a single warning naming any years in which no k_t reproduces the observed deaths or life expectancy, and `report()` lists them. Such years no longer affect the adjustment of later years.
- `collapse_ages()` now keeps the units of fertility rates per 1000 women. Previously, the rate of the upper age group was per woman.
- `life_table()` and `life_expectancy()` now work when the mortality rate at age 0 is missing
- Updated a test for compatibility with the next release of demography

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
