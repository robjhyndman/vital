# Mimic readHMD() using local files, recording the URLs requested
local_mock_regional <- function(env = parent.frame()) {
  requested <- new.env()
  read_local <- HMDHFDplus::readHMD
  local_mocked_bindings(
    readHMD = function(filepath, fixup) {
      requested$urls <- c(requested$urls, filepath)
      read_local(test_path(basename(filepath)), fixup = fixup)
    },
    .package = "HMDHFDplus",
    .env = env
  )
  requested
}

test_that("read_ahmd and read_chmd return the same data as read_hmd_files", {
  requested <- local_mock_regional()
  files <- c(
    "Deaths_1x1.txt",
    "Exposures_1x1.txt",
    "Population.txt",
    "Mx_1x1.txt"
  )
  z <- read_ahmd("Victoria")
  expect_identical(
    requested$urls,
    paste0("https://aushd.org/assets/txtFiles/humanMortality/VIC/", files)
  )
  expect_s3_class(z, "vital")
  expect_setequal(tsibble::key_vars(z), c("Region", "Age", "Sex"))
  expected <- read_hmd_files(files, country = "Victoria")
  expect_identical(vital_vars(z), vital_vars(expected))
  expect_equal(
    tibble::as_tibble(z),
    tibble::as_tibble(expected) |> dplyr::rename(Region = Country)
  )
  requested$urls <- NULL
  z <- read_chmd("ONT", variables = "Births")
  expect_identical(
    requested$urls,
    "https://www.prdh.umontreal.ca/BDLC/data/ONT/Births.txt"
  )
  expect_setequal(tsibble::key_vars(z), c("Region", "Sex"))
})

test_that("read_ahmd and read_chmd combine several regions", {
  local_mock_regional()
  # Repeated regions are only read once
  z <- read_ahmd(c("VIC", "Tasmania", "Victoria"), variables = "Mx")
  expect_setequal(z$Region, c("VIC", "Tasmania"))
  expect_identical(nrow(z), 2L * 33300L)
  z <- read_ahmd(c("VIC", "TAS"), variables = c("Deaths", "Births")) |>
    expect_warning("Duplicating non-age-specific data")
  expect_setequal(tsibble::key_vars(z), c("Region", "Age", "Sex"))
  expect_identical(nrow(z), 2L * 33300L)
  expect_length(unique(read_ahmd("all", "Births")$Region), 8)
  expect_length(unique(read_chmd("all", "Births")$Region), 13)
})

test_that("read_ahmd and read_chmd check their arguments", {
  expect_error(read_ahmd(c("VIC", "Ontario")), "Unknown region: Ontario")
  expect_error(read_chmd("VIC"), "Unknown region: VIC")
  expect_error(read_ahmd(3), "must be a character vector")
  expect_error(read_ahmd("VIC", variables = "mx"), "must be one of")
})

test_that("read_ahmd and read_chmd can download data", {
  skip_on_cran()
  skip_on_ci()
  skip_if_offline()
  z <- read_ahmd("ACT")
  expect_true(all(
    c("Deaths", "Exposures", "Population", "Mortality") %in% colnames(z)
  ))
  expect_identical(min(z$Year), 1971L)
  expect_identical(min(read_chmd("Yukon", "Births")$Year), 1950L)
})
