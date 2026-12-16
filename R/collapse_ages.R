# Function to collapse upper ages into a single age group

#' Collapse upper ages into a single age group
#'
#' Counts are summed while rates are recomputed where possible.
#' @details If the object includes deaths,
#' exposures and mortality rates, then deaths and exposures are summed and
#' mortality rates are recomputed as deaths/exposures. The population variable is used
#' if there is no exposure variable (see [vital_vars()]). But if the object contains
#' mortality rates but neither exposures nor population, then the last rate remains
#' unchanged (and a warning is generated). Rates are identified using the mortality
#' and fertility variables of the object, or by names such as `Mortality`, `mx`,
#' `Fertility` or `fx`. Any other numeric variables are assumed to be counts.
#' Fertility rates can be per woman or per 1000 women.
#'
#' @param .data A vital object including an age variable
#' @param max_age Maximum age to include in the collapsed age group.
#'
#' @return A vital object with the same variables as `.data`, but with the upper
#' ages collapsed into a single age group.
#' @author Rob J Hyndman
#' @examples
#' norway_mortality |>
#'   dplyr::filter(Sex == "Female") |>
#'   collapse_ages(max_age = 85)
#' @export

collapse_ages <- function(.data, max_age = 100) {
  if (!inherits(.data, "vital")) {
    stop(".data needs to be a vital object")
  }
  colnames <- colnames(.data)
  attr_data <- vital_var_list(.data)
  # Index variable
  index <- tsibble::index_var(.data)
  # Keys including age
  keys <- tsibble::key_vars(.data)
  age <- attr_data$age
  if (is.null(age)) {
    stop("No age variable found")
  }
  if (!(max_age %in% .data[[age]])) {
    stop("max_age must be one of the ages in .data")
  }
  keys_noage <- non_age_keys(.data)

  # Identify other columns
  pop <- exposure_var(.data)
  deaths <- attr_data$deaths
  births <- attr_data$births
  mortality <- find_rates(.data, "mortality", c("mx", "mortality"))
  fertility <- find_rates(.data, "fertility", c("fx", "fertility"))
  rates <- unique(c(mortality, fertility, find_measures(.data, "rate")))

  # Compute death and birth counts if they are missing
  for (i in rates) {
    if (!is.null(pop)) {
      if (i %in% mortality && is.null(deaths)) {
        .data[[".Deaths"]] <- .data[[i]] * .data[[pop]]
        deaths <- ".Deaths"
      } else if (i %in% fertility && is.null(births)) {
        .data[[".Births"]] <- .data[[i]] * .data[[pop]]
        births <- ".Births"
      }
    }
  }

  # Collapse data by summing for max_age and above, using the ages of each
  # group as some groups may not have all ages
  tbl <- .data |>
    as_tibble() |>
    dplyr::arrange(dplyr::across(all_of(c(index, keys_noage, age))))
  collapsed <- tbl |>
    group_by(across(all_of(c(index, keys_noage)))) |>
    dplyr::reframe(dplyr::across(
      everything(),
      function(x) {
        collapse_age_vector(
          x,
          tbl[[age]][dplyr::cur_group_rows()],
          max_age,
          # Rates are recomputed below
          dplyr::cur_column() %in% c(setdiff(keys, keys_noage), rates)
        )
      }
    )) |>
    as_tsibble(index = index, key = all_of(c(keys_noage, age)))
  upper_ages <- collapsed[[age]] == max_age

  # Recompute rates where possible
  for (i in rates) {
    if (i %in% mortality) {
      counts <- deaths
    } else if (i %in% fertility) {
      counts <- births
    } else {
      counts <- NULL
    }
    if (!is.null(pop) && !is.null(counts)) {
      per <- if (i %in% fertility) fertility_units(.data, i, pop, counts) else 1
      collapsed[[i]][upper_ages] <- per * collapsed[[counts]][upper_ages] /
        collapsed[[pop]][upper_ages]
    } else {
      # Rates were truncated, so keep the value at max_age
      warning("Cannot recompute rates for ", i, ". Using upper age value.")
    }
  }

  # Return result
  restore_vital(collapsed, attr_data, reorder = TRUE)[, colnames]
}

# Fertility rates can be per woman or per 1000 women. The latter imply about 1000
# times as many births as observed, so anything well above 1 is per 1000.
fertility_units <- function(.data, fertility, exposure, births) {
  expected <- .data[[fertility]] * .data[[exposure]]
  observed <- .data[[births]]
  ok <- !is.na(expected) & !is.na(observed)
  if (sum(expected[ok]) > 30 * sum(observed[ok])) 1000 else 1
}

collapse_age_vector <- function(x, ages, max_age, truncate = FALSE) {
  # Nothing to collapse if this group has no older ages
  if (!any(ages >= max_age)) {
    return(x)
  }
  if (is.numeric(x)) {
    # Truncate age and rate variables, and sum others
    if (truncate) {
      out <- x[ages <= max_age]
    } else {
      # Sum upper group
      out <- c(x[ages < max_age], sum(x[ages >= max_age]))
    }
  } else if (is.character(x)) {
    # Probably AgeGroup. Add + to upper group
    out <- x[ages <= max_age]
    if (!endsWith(out[length(out)], "+")) {
      out[length(out)] <- paste0(out[length(out)], "+")
    }
  } else if (is.logical(x)) {
    # Perhaps OpenInterval variable
    out <- c(x[ages < max_age], any(x[ages >= max_age]))
  } else {
    # No idea what this is, but just truncate
    out <- x[ages <= max_age]
  }
  return(out)
}
