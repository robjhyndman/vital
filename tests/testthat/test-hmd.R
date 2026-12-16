# Check reading in HMD files

test_that("read_hmd fails with an incorrect username and password", {
  skip_on_cran()
  skip_if_offline()
  expect_error(read_hmd("AUS", "fred@gmail.com", "password"))
})

test_that("read_hmd_files", {
  # Read all files
  z <- read_hmd_files(c(
    "Deaths_1x1.txt",
    "Exposures_1x1.txt",
    "Population.txt",
    "Mx_1x1.txt"
  ))
  expect_identical(dim(z), c(33300L, 8L))
  expect_identical(
    colnames(z),
    c(
      "Year",
      "Age",
      "OpenInterval",
      "Sex",
      "Deaths",
      "Exposures",
      "Population",
      "Mortality"
    )
  )
  expect_true(tsibble::is_tsibble(z))
  # Read subset of files
  z <- read_hmd_files(c("Exposures_1x1.txt", "Population.txt", "Mx_1x1.txt"))
  expect_identical(dim(z), c(33300L, 7L))
  # Read 1 file
  z <- read_hmd_files("Mx_1x1.txt")
  expect_identical(dim(z), c(33300L, 5L))
  # Read 0 files
  expect_error(read_hmd_files(), "argument \"files\" is missing")
})

test_that("read_hmd_files orders combined age and non-age data by year", {
  z <- read_hmd_files(c("Deaths_1x1.txt", "Births.txt")) |>
    expect_warning("Duplicating non-age-specific data")
  expect_false(is.unsorted(z$Year))
  expect_true(all(c("Deaths", "Births") %in% colnames(z)))
})

test_that("read_hmd looks up the country and reads single-year data", {
  requested <- list()
  local_mocked_bindings(
    readHMDweb = function(CNTRY, item, username, password, fixup) {
      requested[[length(requested) + 1]] <<- c(CNTRY, item)
      HMDHFDplus::readHMD(test_path(paste0(item, ".txt")), fixup = fixup)
    },
    .package = "HMDHFDplus"
  )
  z <- read_hmd("Australia", "user", "pass")
  expect_identical(
    requested,
    list(
      c("AUS", "Deaths_1x1"),
      c("AUS", "Exposures_1x1"),
      c("AUS", "Population"),
      c("AUS", "Mx_1x1")
    )
  )
  expect_identical(
    z,
    read_hmd_files(
      c("Deaths_1x1.txt", "Exposures_1x1.txt", "Population.txt", "Mx_1x1.txt"),
      country = "Australia"
    )
  )
  # Country codes are used as given
  requested <- list()
  read_hmd("NOR", "user", "pass", variables = "Mx")
  expect_identical(requested, list(c("NOR", "Mx_1x1")))
  expect_error(read_hmd("Narnia", "user", "pass"), "Unknown country")
})

# Mimic readHMDweb() using local files, with mortality depending on the country
local_mock_hmd <- function(env = parent.frame()) {
  local_mocked_bindings(
    readHMDweb = function(CNTRY, item, username, password, fixup) {
      out <- HMDHFDplus::readHMD(test_path(paste0(item, ".txt")), fixup = fixup)
      if (item == "Mx_1x1" && CNTRY == "NOR") {
        out$Female <- 2 * out$Female
      }
      out
    },
    getHMDcountries = function() {
      data.frame(Country = c("Norway", "U.K.", "Narnia"), CNTRY = c("NOR", "GBR_NP", "NAR"))
    },
    .package = "HMDHFDplus",
    .env = env
  )
}

test_that("read_hmd combines several countries", {
  local_mock_hmd()
  z <- read_hmd(c("AUS", "Norway"), "user", "pass")
  expect_s3_class(z, "vital")
  expect_setequal(tsibble::key_vars(z), c("Country", "Age", "Sex"))
  expect_identical(unique(z$Country), c("AUS", "Norway"))
  # Each country is the same as when it is read separately
  for (country in c("AUS", "Norway")) {
    single <- read_hmd(country, "user", "pass")
    expect_setequal(tsibble::key_vars(single), c("Country", "Age", "Sex"))
    expect_identical(vital_vars(z), vital_vars(single))
    expect_equal(
      z |> tibble::as_tibble() |> dplyr::filter(Country == country),
      tibble::as_tibble(single)
    )
  }
  # Repeated countries are only read once
  z <- read_hmd(c("AUS", "Australia", "NOR"), "user", "pass", variables = "Mx")
  expect_identical(unique(z$Country), c("AUS", "NOR"))
  expect_error(
    read_hmd(c("AUS", "Narnia", "Oz"), "user", "pass"),
    "Unknown country: Narnia, Oz"
  )
  expect_error(read_hmd(character(), "user", "pass"), "must be a character vector")
})

test_that("read_hmd combines several countries with data that are not age-specific", {
  local_mock_hmd()
  z <- read_hmd(c("AUS", "NOR"), "user", "pass", variables = "Births")
  expect_setequal(tsibble::key_vars(z), c("Country", "Sex"))
  z <- read_hmd(c("AUS", "NOR"), "user", "pass", variables = c("Deaths", "Births")) |>
    expect_warning("Duplicating non-age-specific data")
  expect_setequal(tsibble::key_vars(z), c("Country", "Age", "Sex"))
  expect_identical(nrow(z), 2L * 33300L)
})

test_that("read_hmd can read all countries", {
  local_mock_hmd()
  z <- read_hmd("all", "user", "pass", variables = "Mx")
  # Countries missing from the lookup table keep the name used by the HMD
  expect_setequal(z$Country, c("Norway", "United Kingdom", "Narnia"))
})

test_that("read_hmd_files combines files for several countries", {
  files <- c("Deaths_1x1.txt", "Mx_1x1.txt")
  z <- read_hmd_files(rep(files, 2), country = rep(c("Australia", "Copy"), each = 2))
  expect_setequal(tsibble::key_vars(z), c("Country", "Age", "Sex"))
  expect_identical(nrow(z), 2L * 33300L)
  expect_identical(unique(read_hmd_files(files, country = "Australia")$Country), "Australia")
  expect_error(read_hmd_files(files, country = c("A", "B", "C")), "same length as files")
  expect_error(read_hmd_files(files, country = c("A", "B")), "one file for each combination")
  expect_error(read_hmd_files(rep(files, 2), country = "A"), "one file for each combination")
})

test_that("downloads are tried again only after connection problems", {
  attempts <- 0
  flaky <- function() {
    attempts <<- attempts + 1
    if (attempts < 3) stop("cannot open the connection")
    "data"
  }
  expect_identical(retry_download(flaky(), "Mx for AUS", pause = 0), "data")
  expect_identical(attempts, 3)
  attempts <- 0
  fails <- function(message) {
    attempts <<- attempts + 1
    stop(message)
  }
  expect_error(
    retry_download(fails("login didn't work"), "Mx for AUS", pause = 0),
    "Unable to download Mx for AUS. login didn't work"
  )
  expect_identical(attempts, 1)
  attempts <- 0
  expect_error(retry_download(fails("Timeout was reached"), "Mx for AUS", tries = 2, pause = 0))
  expect_identical(attempts, 2)
})
