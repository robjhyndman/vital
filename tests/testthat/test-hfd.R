test_that("read_hfd_files reads fertility rates", {
  z <- read_hfd_files("NORasfrRR.txt")
  expect_s3_class(z, "vital")
  expect_identical(colnames(z), c("Year", "Age", "ASFR", "OpenInterval"))
  expect_identical(vital_vars(z), c(age = "Age", fertility = "ASFR"))
  expect_identical(range(z$Age), c(12L, 55L))
  expect_false(anyNA(z$ASFR))
})

test_that("read_hfd reads the requested variables", {
  requested <- list()
  local_mocked_bindings(
    readHFDweb = function(CNTRY, item, username, password, fixup) {
      requested[[length(requested) + 1]] <<- c(CNTRY, item)
      HMDHFDplus::readHFD(test_path(paste0("NOR", item, ".txt")), fixup = fixup)
    },
    .package = "HMDHFDplus"
  )
  z <- read_hfd("NOR", "user", "pass")
  expect_identical(requested, list(c("NOR", "asfrRR")))
  expect_identical(z, read_hfd_files("NORasfrRR.txt", country = "NOR"))
})

test_that("read_hfd combines several countries", {
  local_mocked_bindings(
    readHFDweb = function(CNTRY, item, username, password, fixup) {
      HMDHFDplus::readHFD(test_path(paste0("NOR", item, ".txt")), fixup = fixup)
    },
    getHFDcountries = function() {
      data.frame(Country = c("Norway", "Sweden"), CNTRY = c("NOR", "SWE"))
    },
    .package = "HMDHFDplus"
  )
  z <- read_hfd(c("Norway", "Sweden"), "user", "pass")
  expect_setequal(tsibble::key_vars(z), c("Country", "Age"))
  expect_identical(unique(z$Country), c("Norway", "Sweden"))
  expect_identical(z, read_hfd("all", "user", "pass"))
  expect_error(read_hfd("Narnia", "user", "pass"), "Unknown country: Narnia")
})

test_that("read_hfd_files combines files for several countries", {
  sweden <- file.path(tempdir(), "SWEasfrRR.txt")
  on.exit(unlink(sweden))
  file.copy("NORasfrRR.txt", sweden)
  z <- read_hfd_files(c("NORasfrRR.txt", sweden), country = c("Norway", "Sweden"))
  expect_setequal(tsibble::key_vars(z), c("Country", "Age"))
  expect_identical(nrow(z), 2L * nrow(read_hfd_files("NORasfrRR.txt")))
})
