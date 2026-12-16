#' Return vital variables
#'
#' A vital object is a special case of a tsibble object with additional attributes
#' identifying the age, sex, deaths, births, population, exposure, mortality rate and
#' fertility rate variables.
#' `vital_vars()` returns a character vector of the names of the vital variables.
#' The population variable contains the population on 1 January, while the exposure
#' variable contains the exposure to risk used to compute rates.
#'
#' @param x A tsibble object.
#' @return A character vector of the names of the vital variables.
#' @examples
#' vital_vars(norway_mortality)
#' @export
vital_vars <- function(x) {
  attributes(x)$vital
}

# Simpler to work with a list for internal use
vital_var_list <- function(x) {
  as.list(vital_vars(x))
}

age_var <- function(x) {
  vital_var_list(x)$age
}
sex_var <- function(x) {
  vital_var_list(x)$sex
}

# Exposure to risk, approximated by the population if there is no exposure variable
exposure_var <- function(x) {
  vvar <- vital_var_list(x)
  vvar$exposure %||% vvar$population
}

# Population on 1 January. Exposures are not a substitute, as they give wrong answers
# when following cohorts from one year to the next.
population_var <- function(x) {
  population <- vital_var_list(x)$population
  if (is.null(population)) {
    stop(
      "No population variable found. Use as_vital(.population = ) to specify the ",
      "variable containing the population on 1 January (not exposures).",
      call. = FALSE
    )
  }
  population
}

# Keys other than age. Age group labels (e.g. AgeGroup from demogdata objects)
# are also keys, but do not identify separate series.
non_age_keys <- function(x) {
  keys <- tsibble::key_vars(x)
  age_names <- c(age_var(x), "Age", "AgeGroup", "Age_Group")
  keys[!(tolower(keys) %in% tolower(age_names))]
}
