#' Norwegian mortality and births data
#'
#' `norway_births` is an annual `vital` object covering the years 1900-2024, from the
#' Human Mortality Database (last modified 9 September 2025).
#' @source
#' Human Mortality Database <https://mortality.org>
#'
#' @name norway_births
#' @format Time series of class `vital`
#' @keywords datasets
#' @examples
#' library(ggplot2)
#' # Births
#' norway_births
#' norway_births |>
#'   autoplot(Births)
#' # Deaths
#' norway_mortality
#' norway_mortality |>
#'   dplyr::filter(Age < 85, Year < 1950, Sex != "Total") |>
#'   autoplot(Mortality) +
#'   scale_y_log10()
#' # Fertility
#' norway_fertility
#' norway_fertility |>
#'   autoplot(Fertility)
NULL

#' Norwegian fertility data
#'
#' `norway_fertility` is an annual `vital` covering the years 1967-2024. Fertility rates
#' (births per woman) are from the Human Fertility Database (last modified 9 March 2026), and
#' `Exposures` contains the female exposures to risk from the Human Mortality Database.
#' Ages 12 and 55 are open age groups (12 and under, 55 and over).
#' @source Human Fertility Database <https://www.humanfertility.org>
#'
#' @name norway_fertility
#' @rdname norway_births
#'
NULL

#' Norwegian mortality data
#'
#' `norway_mortality` is an annual `vital` covering the years 1900-2024, from the
#' Human Mortality Database (last modified 9 September 2025). `Exposures` contains the exposures
#' to risk used to compute the mortality rates, and is the population variable of the object
#' (see [vital_vars()]). `Population` contains the population on 1 January.
#'
#' @name norway_mortality
#' @rdname norway_births
#'
NULL
