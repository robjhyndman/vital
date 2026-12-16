# Find column in data frame
# names contains vector of names to search for

# Rate variables of a vital, where type is "mortality" or "fertility". The variable
# identified in the vital attributes comes first, then any with the given names.
find_rates <- function(.data, type, names) {
  unique(c(vital_var_list(.data)[[type]], find_measures(.data, names)))
}

find_measures <- function(.data, names) {
  measures <- tsibble::measured_vars(.data)
  col <- NULL
  for (i in seq_along(names)) {
    col <- c(col, measures[tolower(measures) == names[i]])
  }
  return(col)
}
