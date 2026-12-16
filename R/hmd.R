#' Read data directly from HMD and construct a `vital` object for use in other functions
#'
#' `read_hmd` reads single-year and single-age data from the Human Mortality Database (HMD
#' <https://www.mortality.org>) and constructs a `vital` object suitable
#' for use in other functions. This function uses [HMDHFDplus::readHMDweb()]
#' to download the required data. It is designed to handle Deaths, Population,
#' Exposure, Death Rates and Births. By default, Deaths, Population, Exposure
#' and Death Rates are downloaded. It is better to handle Births separately as
#' they are not age-specific.
#'
#' In order to read the data, users are required to create an account with the
#' HMD website (<https://www.mortality.org>), and obtain a valid username and password.
#'
#' @param country Country name or country code as specified by the HMD. For instance, Australian
#' data can be obtained using \code{country = "Australia"} or \code{country = "AUS"}.
#' A vector of names or codes can be given to obtain data for several countries.
#' Use \code{country = "all"} to obtain data for every population in the HMD. This
#' downloads many files, so it is slow. It also includes overlapping populations, such as
#' East Germany, West Germany and Germany.
#' @param username HMD username (case-sensitive)
#' @param password HMD password (case-sensitive)
#' @param variables List of variables to download from the HMD. If the data
#' contains a mixture of age-specific and non-age-specific variables, then
#' the non-age-specific data will be repeated for each age.
#'
#' @return `read_hmd` returns a `vital` object combining the downloaded data. The
#' key variable `Country` contains the names or codes as given in `country`, or the
#' country names when `country = "all"`.
#'
#' @author Rob J Hyndman
#' @examples
#' \dontrun{
#' norway <- read_hmd(
#'   country = "Norway",
#'   username = "Nora.Weigh@mymail.com",
#'   password = "FF!5xeEFa6"
#' )
#' norway_births <- read_hmd(
#'   country = "Norway",
#'   username = "Nora.Weigh@mymail.com",
#'   password = "FF!5xeEFa6",
#'   variables = "Births"
#' )
#' nordic <- read_hmd(
#'   country = c("Denmark", "Norway", "Sweden"),
#'   username = "Nora.Weigh@mymail.com",
#'   password = "FF!5xeEFa6"
#' )
#' }
#' @export

read_hmd <- function(
  country,
  username,
  password,
  variables = c("Deaths", "Exposures", "Population", "Mx")
) {
  codes <- country_codes(country, HMDHFDplus::getHMDcountries)
  var1x1 <- variables %in% c("Deaths", "Exposures", "Mx")
  item <- variables
  item[var1x1] <- paste0(variables[var1x1], "_1x1")
  data <- download_countries(
    HMDHFDplus::readHMDweb,
    codes,
    items = item,
    username = username,
    password = password
  )
  names(data) <- variables
  hmd_to_vital(data)
}

# Find the HMD codes for a vector of country names or codes. The HFD uses the same codes.
# Returns a vector of unique codes, named by the corresponding elements of country.
# If country is "all", the codes are obtained using the function get_all.
country_codes <- function(country, get_all) {
  if (identical(country, "all")) {
    available <- get_all()
    codes <- available$CNTRY
    labels <- countries$Country[match(codes, countries$hmd_code)]
    names(codes) <- dplyr::coalesce(labels, available$Country)
  } else {
    if (!is.character(country) || length(country) == 0L) {
      stop("country must be a character vector of country names or codes")
    }
    codes <- if_else(
      country %in% countries$hmd_code,
      country,
      countries$hmd_code[match(country, countries$Country)]
    )
    if (anyNA(codes)) {
      stop("Unknown country: ", paste(country[is.na(codes)], collapse = ", "))
    }
    names(codes) <- country
  }
  codes[!duplicated(codes)]
}

# Download each item for each country, using either readHMDweb or readHFDweb.
# Returns a list with one data frame per item, each including a Country column.
download_countries <- function(
  reader,
  codes,
  items,
  username,
  password
) {
  lapply(items, function(item) {
    lapply(codes, function(code) {
      retry_download(
        reader(
          code,
          item = item,
          username = username,
          password = password,
          fixup = TRUE
        ),
        what = paste(item, "for", code)
      )
    }) |>
      dplyr::bind_rows(.id = "Country")
  })
}

# Evaluate expr, trying again if there is a connection problem. Other errors
# (e.g., an incorrect password) are not retried.
retry_download <- function(expr, what, tries = 4, pause = 2) {
  expr <- enquo(expr)
  for (i in seq_len(tries)) {
    result <- tryCatch(rlang::eval_tidy(expr), error = identity)
    if (!inherits(result, "error")) {
      return(result)
    }
    temporary <- inherits(result, "curl_error") ||
      grepl(
        "connect|timeout|timed out|resolve host|HTTP error 5",
        conditionMessage(result),
        ignore.case = TRUE
      )
    if (!temporary) {
      break
    }
    if (i < tries) {
      Sys.sleep(pause)
    }
  }
  stop("Unable to download ", what, ". ", conditionMessage(result), call. = FALSE)
}

#' Read data from files downloaded from HMD and construct a `vital` object for use in other functions
#'
#' `read_hmd_files` reads single-year and single-age data from files downloaded from the Human Mortality
#' Database (HMD <https://www.mortality.org>) and constructs a `vital` object suitable
#' for use in other functions. This function uses [HMDHFDplus::readHMD()]
#' to parse the files.
#'
#' @param files Vector of file names containing data downloaded from the HMD.
#' The file names are used to determine what they contain. If the file names are
#' as per the HMD, then the function will automatically determine the contents.
#' If it is unclear what a file contains, the columns will be named according to the filename.
#' If the data contains a mixture of age-specific and non-age-specific variables,
#' then the non-age-specific data will be repeated for each age. If you have HMD files
#' for many countries, all with the same names, then you should put them in separate
#' folders to avoid confusion, and to save changing all the filenames.
#' @param country Optional vector of country names, one for each file (or a single name
#' applying to all files). If given, it is added to the data as a key variable `Country`,
#' so files for several countries can be read at once. The same variables must be
#' provided for every country.
#'
#' @return `read_hmd_files` returns a `vital` object combining the downloaded data.
#'
#' @author Rob J Hyndman
#' @examples
#' \dontrun{
#' # Files downloaded from the [Human Mortality Database](https://mortality.org)
#' mortality <- read_hmd_files(
#'   c("Deaths_1x1.txt", "Exposures_1x1.txt", "Population.txt", "Mx_1x1.txt")
#' )
#' births <- read_hmd_files("Births.txt")
#' # Files for two countries, saved in separate folders
#' mx <- read_hmd_files(
#'   c("AUS/Mx_1x1.txt", "NOR/Mx_1x1.txt"),
#'   country = c("Australia", "Norway")
#' )
#' }
#' @keywords manip
#' @export
#'
read_hmd_files <- function(files, country = NULL) {
  # Remove suffixes from file names
  variables <- gsub("\\.txt$", "", files)
  variables <- gsub("_1x1", "", variables)
  # Remove paths from file names
  variables <- gsub(".*/", "", variables)
  data <- list()
  for (i in seq_along(files)) {
    data[[i]] <- HMDHFDplus::readHMD(files[i], fixup = TRUE)
  }
  names(data) <- variables
  if (!is.null(country)) {
    data <- combine_country_files(data, country)
  }
  hmd_to_vital(data)
}

# Combine data from files for several countries, where the names of data are the
# variables, and country gives the corresponding countries.
# Returns a list with one data frame per variable.
combine_country_files <- function(data, country) {
  if (!(length(country) %in% c(1L, length(data)))) {
    stop("country must have length 1 or the same length as files")
  }
  country <- rep_len(as.character(country), length(data))
  # Every country must have exactly one file for each variable
  if (anyNA(country) || any(table(names(data), country) != 1L)) {
    stop("There must be one file for each combination of variable and country")
  }
  variables <- unique(names(data))
  combined <- lapply(variables, function(v) {
    selected <- names(data) == v
    dplyr::bind_rows(
      stats::setNames(data[selected], country[selected]),
      .id = "Country"
    )
  })
  stats::setNames(combined, variables)
}

# Convert hmd files into a vital object
hmd_to_vital <- function(object) {
  variables <- names(object)
  sex_included <- any(grepl(
    "female",
    colnames(object[[1]]),
    ignore.case = TRUE
  ))
  if (sex_included) {
    sex <- "Sex"
  } else {
    sex <- NULL
  }
  # Country or Region is a key if it is known
  country <- intersect(c("Country", "Region"), colnames(object[[1]]))
  for (i in seq_along(object)) {
    # Remove columns ending with "2"
    object[[i]] <- object[[i]] |>
      dplyr::select(-dplyr::ends_with("2")) |>
      dplyr::rename_with(~ gsub("1$", "", .x), dplyr::ends_with("1"))
    if (sex_included) {
      # Turn Sex into a variable
      object[[i]] <- object[[i]] |>
        tidyr::pivot_longer(
          Female:Total,
          names_to = sex,
          values_to = variables[i]
        )
    }
  }

  # Find which variables are present to be added as attributes
  deaths <- population <- exposure <- births <- NULL
  if ("Deaths" %in% variables) {
    deaths <- "Deaths"
  }
  if ("Exposures" %in% variables) {
    exposure <- "Exposures"
  }
  if ("Population" %in% variables) {
    population <- "Population"
  }
  if ("Births" %in% variables) {
    births <- "Births"
  }

  # Combine age-specific data and age-non-specific data into separate tsibbles
  data1 <- data2 <- NULL
  age_included <- unlist(lapply(object, function(x) {
    "Age" %in% colnames(x)
  }))
  if (any(age_included)) {
    data1 <- purrr::reduce(object[age_included], dplyr::left_join) |>
      suppressMessages() |>
      mutate(Age = as.integer(Age)) |>
      tsibble::as_tsibble(index = Year, key = all_of(c(country, "Age", sex)))

    if ("Mx" %in% colnames(data1)) {
      data1 <- data1 |>
        dplyr::rename(Mortality = Mx)
    }
    data1 <- data1 |>
      as_vital(
        .age = "Age",
        .sex = sex,
        .deaths = deaths,
        .population = population,
        .exposure = exposure,
        .mortality = "Mortality",
        .fertility = "ASFR",
        reorder = TRUE
      )
  }
  if (!all(age_included)) {
    data2 <- purrr::reduce(object[!age_included], dplyr::left_join) |>
      suppressMessages() |>
      tsibble::as_tsibble(index = Year, key = all_of(c(country, sex))) |>
      as_vital(
        .sex = sex,
        .deaths = deaths,
        .population = population,
        .exposure = exposure,
        .births = births,
        reorder = TRUE
      )
  }
  if (!is.null(data1) && !is.null(data2)) {
    # Join age-specific and age-non-specific data by Year, Country and Sex
    warning("Duplicating non-age-specific data for each age group")
    return(
      left_join(data1, data2, by = c("Year", country, sex)) |>
        as_vital(
          .age = "Age",
          .sex = sex,
          .deaths = deaths,
          .population = population,
          .exposure = exposure,
          .mortality = "Mortality",
          .fertility = "ASFR",
          .births = births,
          reorder = TRUE
        )
    )
  } else if (!is.null(data1)) {
    return(data1)
  } else {
    return(data2)
  }
}
