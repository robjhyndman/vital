devtools::load_all()
library(dplyr)

# HMD Norwegian data as downloaded from mortality.org (last modified 9 September 2025)
# HFD Norwegian data as downloaded from humanfertility.org (last modified 9 March 2026)
# Only include data from 1900 onwards to keep size down

# The population variable is Exposures, as used to compute the mortality rates.
# Population contains the population on 1 January. It is available for one more year
# than the other variables, but that year is omitted as it has no deaths or rates.
norway_mortality <- read_hmd_files(here::here(
  "data-raw",
  c("Deaths_1x1.txt", "Exposures_1x1.txt", "Population.txt", "Mx_1x1.txt")
)) |>
  mutate(
    Mortality = if_else(is.na(Mortality) & Exposures == 0, 0, Mortality)
  ) |>
  filter(Year >= 1900)
norway_births <- read_hmd_files(here::here("data-raw", "Births.txt")) |>
  filter(Year >= 1900)

# Fertility rates, with the female exposures at the same ages from the HMD.
# The open age groups (12 and under, 55 and over) use the exposures at ages 12 and 55.
norway_fertility <- read_hfd_files(here::here("data-raw", "NORasfrRR.txt")) |>
  rename(Fertility = ASFR) |>
  left_join(
    norway_mortality |>
      as_tibble() |>
      filter(Sex == "Female") |>
      select(Year, Age, Exposures),
    by = c("Year", "Age")
  ) |>
  as_vital(.population = "Exposures", reorder = TRUE)

usethis::use_data(norway_mortality, overwrite = TRUE)
usethis::use_data(norway_births, overwrite = TRUE)
usethis::use_data(norway_fertility, overwrite = TRUE)
