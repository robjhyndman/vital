#' Read Australian or Canadian regional mortality data and construct a `vital` object
#'
#' `read_ahmd()` reads data for Australian states and territories from the
#' Australian Human Mortality Database (AHMD, <https://aushd.org>). `read_chmd()`
#' reads data for Canadian provinces and territories from the Canadian Human Mortality
#' Database (CHMD, <https://www.prdh.umontreal.ca/BDLC/chmd/>). Both databases use the
#' same methodology and file format as the Human Mortality Database (HMD), and
#' neither requires a login. The results are like those from [read_hmd()], except that
#' the key variable is `Region` rather than `Country`.
#'
#' @param region Vector of region names or codes, or `"all"` to read every region.
#'
#' For `read_ahmd()`, the regions are Australian Capital Territory (`"ACT"`),
#' New South Wales (`"NSW"`), Northern Territory (`"NT"`), Queensland (`"QLD"`),
#' South Australia (`"SA"`), Tasmania (`"TAS"`), Victoria (`"VIC"`) and
#' Western Australia (`"WA"`).
#'
#' For `read_chmd()`, the regions are Canada (`"CAN"`), Newfoundland (`"NFL"`),
#' Prince Edward Island (`"PEI"`), Nova Scotia (`"NSC"`), New Brunswick (`"NBR"`),
#' Quebec (`"QUE"`), Ontario (`"ONT"`), Manitoba (`"MAN"`), Saskatchewan (`"SAS"`),
#' Alberta (`"ALB"`), British Columbia (`"BCO"`), Northwest Territories (`"NWT"`) and
#' Yukon (`"YUK"`). Note that `"all"` includes Canada as well as its provinces and territories.
#' @param variables Vector of variables to download: any of `"Deaths"`, `"Exposures"`,
#' `"Population"`, `"Mx"` and `"Births"`. It is better to read births separately, as
#' they are not age-specific and will otherwise be repeated for each age.
#'
#' @return A `vital` object combining the downloaded data. The key variable `Region`
#' contains the names or codes as given in `region`, or the region names when
#' `region = "all"`.
#'
#' @author Rob J Hyndman
#' @seealso [read_hmd()] for national data, and [read_hmd_files()] for reading files
#' that have already been downloaded.
#' @examples
#' \dontrun{
#' victoria <- read_ahmd("Victoria")
#' australian_births <- read_ahmd("all", variables = "Births")
#' canada <- read_chmd(c("Ontario", "Quebec"))
#' }
#' @export
read_ahmd <- function(
  region,
  variables = c("Deaths", "Exposures", "Population", "Mx")
) {
  read_regional_hmd(
    region,
    variables,
    available = c(
      "Australian Capital Territory" = "ACT",
      "New South Wales" = "NSW",
      "Northern Territory" = "NT",
      "Queensland" = "QLD",
      "South Australia" = "SA",
      "Tasmania" = "TAS",
      "Victoria" = "VIC",
      "Western Australia" = "WA"
    ),
    url = "https://aushd.org/assets/txtFiles/humanMortality/"
  )
}

#' @rdname read_ahmd
#' @export
read_chmd <- function(
  region,
  variables = c("Deaths", "Exposures", "Population", "Mx")
) {
  read_regional_hmd(
    region,
    variables,
    available = c(
      "Canada" = "CAN",
      "Newfoundland" = "NFL",
      "Prince Edward Island" = "PEI",
      "Nova Scotia" = "NSC",
      "New Brunswick" = "NBR",
      "Quebec" = "QUE",
      "Ontario" = "ONT",
      "Manitoba" = "MAN",
      "Saskatchewan" = "SAS",
      "Alberta" = "ALB",
      "British Columbia" = "BCO",
      "Northwest Territories" = "NWT",
      "Yukon" = "YUK"
    ),
    url = "https://www.prdh.umontreal.ca/BDLC/data/"
  )
}

# Read files in HMD format from url/code/, where available is a vector of region
# codes named by the corresponding region names.
read_regional_hmd <- function(region, variables, available, url) {
  variables <- rlang::arg_match(
    variables,
    c("Deaths", "Exposures", "Population", "Mx", "Births"),
    multiple = TRUE
  )
  codes <- region_codes(region, available)
  data <- lapply(variables, function(variable) {
    age_specific <- variable %in% c("Deaths", "Exposures", "Mx")
    file <- paste0(variable, if (age_specific) "_1x1", ".txt")
    lapply(codes, function(code) {
      retry_download(
        HMDHFDplus::readHMD(paste0(url, code, "/", file), fixup = TRUE),
        what = paste(variable, "for", code)
      )
    }) |>
      dplyr::bind_rows(.id = "Region")
  })
  names(data) <- variables
  hmd_to_vital(data)
}

# Find the codes for a vector of region names or codes.
# Returns a vector of unique codes, named by the corresponding elements of region.
region_codes <- function(region, available) {
  if (identical(region, "all")) {
    return(available)
  }
  if (!is.character(region) || length(region) == 0L) {
    stop("region must be a character vector of region names or codes")
  }
  codes <- if_else(region %in% available, region, unname(available[region]))
  if (anyNA(codes)) {
    stop(
      "Unknown region: ",
      paste(region[is.na(codes)], collapse = ", "),
      ". Available regions: ",
      paste0(names(available), " (", available, ")", collapse = ", ")
    )
  }
  names(codes) <- region
  codes[!duplicated(codes)]
}
