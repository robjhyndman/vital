test_that("life_table() requires mortality rates", {
  expect_error(norway_fertility |> life_table(), "Mortality variable not found")
})

test_that("normortality", {
  lt <- norway_mortality |>
    dplyr::filter(Year == 1950, Sex == "Male") |>
    life_table()
  expect_lt(abs(lt$ex[10] - 63.97662), 1e-3)
})

test_that("life_expectancy uses the mortality argument", {
  nor <- norway_mortality |>
    dplyr::filter(Year == 2000) |>
    dplyr::mutate(mx2 = Mortality * 2)
  e_double <- life_expectancy(nor, mortality = mx2)
  expect_equal(
    e_double$ex,
    life_expectancy(nor |> dplyr::mutate(Mortality = mx2))$ex
  )
  expect_equal(
    life_expectancy(nor, mortality = "mx2")$ex,
    e_double$ex
  )
  expect_equal(
    life_table(nor, mortality = mx2)$ex,
    life_table(nor |> dplyr::mutate(Mortality = mx2))$ex
  )
})

test_that("life_expectancy works with any age variable name", {
  nor <- norway_mortality |>
    dplyr::filter(Year == 2000)
  nor_lower <- nor |>
    tibble::as_tibble() |>
    dplyr::rename(age = Age) |>
    as_vital(
      index = Year,
      key = c(age, Sex),
      .age = "age",
      .sex = "Sex",
      .deaths = "Deaths",
      .population = "Population"
    )
  expect_equal(
    life_expectancy(nor_lower, from_age = 65)$ex,
    life_expectancy(nor, from_age = 65)$ex
  )
})

test_that("life_table uses sex-specific a0 regardless of case", {
  nor <- norway_mortality |>
    dplyr::filter(Year == 1950, Sex != "Total")
  nor_lower <- nor |>
    dplyr::mutate(Sex = tolower(Sex))
  expect_equal(life_table(nor)$ax, life_table(nor_lower)$ax)
})

# Aggregate single-year Norwegian data into the given age groups
group_ages <- function(data, groups) {
  data |>
    tibble::as_tibble() |>
    dplyr::mutate(Age = groups[findInterval(Age, groups)]) |>
    dplyr::summarise(
      Deaths = sum(Deaths),
      Population = sum(Population),
      .by = c(Year, Sex, Age)
    ) |>
    dplyr::mutate(Mortality = Deaths / Population) |>
    as_vital(
      index = Year,
      key = c(Age, Sex),
      .age = "Age",
      .sex = "Sex",
      .deaths = "Deaths",
      .population = "Population"
    )
}

test_that("life_table handles abridged age groups", {
  nor <- norway_mortality |>
    dplyr::filter(Year == 2000, Sex == "Female")
  abridged <- group_ages(nor, c(0, 1, seq(5, 100, by = 5)))
  lt <- life_table(abridged)
  expect_equal(lt$nx, c(1, 4, rep(5, 19), Inf))
  # Close to the single-year life expectancy
  expect_lt(abs(lt$ex[1] - life_table(nor)$ex[1]), 0.2)
})

test_that("life_table handles 5-year age groups above age 5", {
  nor <- norway_mortality |>
    dplyr::filter(Year == 2000, Sex == "Female", Age >= 20)
  lt <- life_table(group_ages(nor, seq(20, 100, by = 5)))
  expect_equal(lt$nx, c(rep(5, 16), Inf))
  expect_equal(lt$ax, c(rep(2.6, 16), Inf))
  expect_lt(abs(lt$ex[1] - life_table(nor)$ex[1]), 0.2)
})

test_that("life_table rejects 5-year age groups without an infant group", {
  nor <- norway_mortality |>
    dplyr::filter(Year == 2000, Sex == "Female")
  expect_error(life_table(group_ages(nor, seq(0, 100, by = 5))), "separate")
})

test_that("life_expectancy returns only the index, keys and ex", {
  e0 <- norway_mortality |>
    dplyr::filter(Year == 2000) |>
    life_expectancy()
  expect_identical(colnames(e0), c("Year", "Age", "Sex", "ex"))
})

test_that("life_table() interpolates missing rates from neighbouring ages", {
  x <- norway_mortality |>
    dplyr::filter(Sex == "Female", Year == 2010)
  x$Mortality[x$Age == 49] <- NA
  expect_warning(lt <- life_table(x), "interpolated")
  m <- x$Mortality[x$Age %in% c(48, 50)]
  expect_equal(lt$mx[lt$Age == 49], sqrt(prod(m)))
  expect_false(anyNA(lt$ex))
})

test_that("life_table caps qx at 1 when mortality rates are very high", {
  lt <- norway_mortality |>
    dplyr::filter(Year == 1900, Sex == "Female") |>
    life_table()
  expect_true(all(lt$qx <= 1))
  expect_true(all(lt$dx >= 0))
  expect_true(all(diff(lt$lx) <= 0))
  expect_false(any(is.infinite(lt$ex)))
})

test_that("life_table works for short abridged tables", {
  mk <- function(ages) {
    vital(
      tibble::tibble(Year = 2000L, Age = ages, Mortality = 0.01 * seq_along(ages)),
      index = Year,
      key = Age,
      .age = "Age"
    )
  }
  lt3 <- life_table(mk(c(0, 1, 5)))
  expect_equal(lt3$rx[3], lt3$Tx[3] / lt3$Tx[1])
  lt4 <- life_table(mk(c(0, 1, 5, 10)))
  expect_equal(lt4$rx[3], lt4$Lx[3] / (lt4$Lx[1] + lt4$Lx[2]))
  expect_equal(lt4$rx[4], lt4$Tx[4] / lt4$Tx[3])
})

test_that("life_expectancy warns about ages not in the data", {
  nor <- norway_mortality |>
    dplyr::filter(Year == 2000, Sex == "Female")
  expect_warning(
    e <- life_expectancy(nor, from_age = c(65, 200)),
    "Ages not in the data are ignored: 200"
  )
  expect_identical(NROW(e), 1L)
})

test_that("life_table computes rates from deaths and population when needed", {
  nor <- norway_mortality |>
    dplyr::filter(Year == 2000, Sex == "Female", Age < 100)
  from_counts <- life_table(dplyr::select(nor, -Mortality))
  expect_equal(from_counts$mx, nor$Deaths / nor$Exposures)
  expect_equal(
    from_counts$ex,
    life_table(dplyr::mutate(nor, Mortality = Deaths / Exposures))$ex
  )
  expect_error(
    life_table(dplyr::select(nor, -Mortality) |> as_vital(.deaths = NULL)),
    "Mortality variable not found"
  )
})

test_that("life_table works with one or two ages", {
  one <- vital(
    tibble::tibble(Year = 2000L, Age = 90L, Mortality = 0.2),
    index = Year, key = Age, .age = "Age"
  )
  lt1 <- life_table(one)
  expect_equal(lt1$ex, 1 / 0.2)
  expect_equal(lt1$qx, 1)
  two <- vital(
    tibble::tibble(Year = 2000L, Age = 90:91, Mortality = c(0.2, 0.3)),
    index = Year, key = Age, .age = "Age"
  )
  lt2 <- life_table(two)
  expect_equal(lt2$lx, c(1, 1 - lt2$qx[1]))
  expect_equal(lt2$rx[2], lt2$Tx[2] / lt2$Tx[1])
})

test_that("life_table rejects unsupported age groups", {
  x <- vital(
    tibble::tibble(Year = 2000L, Age = c(0L, 2L, 7L), Mortality = 0.01),
    index = Year, key = Age, .age = "Age"
  )
  expect_error(life_table(x), "Only 1-year and 5-year agegroups handled")
  no_age <- norway_mortality |>
    dplyr::filter(Year == 2000, Sex == "Female") |>
    as_vital(.age = NULL)
  expect_error(life_table(no_age), "No age variable found")
})

test_that("a missing infant mortality rate is interpolated", {
  nf <- norway_mortality |> dplyr::filter(Sex == "Female", Year == 2000)
  filled <- dplyr::mutate(nf, Mortality = replace(Mortality, Age == 0, Mortality[Age == 1]))
  nf <- dplyr::mutate(nf, Mortality = replace(Mortality, Age == 0, NA))
  expect_warning(ex <- life_expectancy(nf)$ex, "interpolated")
  expect_equal(ex, life_expectancy(filled)$ex)
})

test_that("life_table() and net_migration() ignore grouping", {
  nor <- norway_mortality |>
    dplyr::filter(Year > 2020, Sex != "Total")
  grouped <- dplyr::group_by(nor, Sex)
  expect_equal(life_table(grouped), life_table(nor))
  births <- norway_births |> dplyr::filter(Year > 2020, Sex != "Total")
  expect_equal(net_migration(grouped, births), net_migration(nor, births))
})
