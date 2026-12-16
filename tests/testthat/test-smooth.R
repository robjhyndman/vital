test_that("smoothing functions", {
  sm <- norway_fertility |>
    smooth_fertility(Fertility)
  expect_identical(
    colnames(sm),
    c("Year", "Age", "Fertility", "OpenInterval", "Exposures", ".smooth", ".smooth_se")
  )
  sm <- norway_mortality |>
    dplyr::filter(Year <= 1903, Sex == "Male") |>
    smooth_mortality(Mortality)
  expect_identical(dim(sm), c(444L, 10L))
  expect_no_error(ggplot2::ggplot_build(autoplot(sm, .smooth) + ggplot2::scale_y_log10()))
  sm <- norway_fertility |>
    smooth_spline(Fertility, k = -1)
  expect_no_error(ggplot2::ggplot_build(autoplot(sm, .smooth)))
  sm <- norway_fertility |>
    smooth_loess(Fertility, span = 0.3)
  expect_identical(NROW(sm), 2552L)

})

test_that("smooth_mortality is similar to demography::smooth.demogdata()", {
  skip_if_not_installed("demography")
  fr <- demography::fr.mort
  sm1 <- demography::smooth.demogdata(demography::extract.years(fr, 1945))
  expect_error(smooth_mortality(as_vital(fr)), ".var is missing")
  sm2 <- smooth_mortality(
    as_vital(fr) |> dplyr::filter(Year == 1945, Sex == "male"),
    Mortality
  )
  test1 <- demography::extract.years(sm1, 1945)$rate$male
  # The methods differ at the oldest ages, where there is almost no population
  keep <- sm2$Age <= 95
  expect_lt(max(abs(c(test1) - sm2$.smooth)[keep]), 0.01)
})

test_that("smoothing keeps integer ages when possible", {
  nf <- norway_mortality |> dplyr::filter(Sex == "Female", Year == 2000)
  expect_type(smooth_loess(nf, Mortality)$Age, "integer")
  expect_type(smooth_loess(nf, Mortality, age_spacing = 0.5)$Age, "double")
})

test_that("autoplot of several variables plots each separately", {
  x <- norway_mortality |>
    dplyr::filter(Year > 2015, Sex != "Total")
  built <- ggplot2::ggplot_build(autoplot(x, ggplot2::vars(Deaths, Population)))
  expect_identical(NROW(built$layout$layout), 4L)
  d <- built$data[[1]]
  expect_identical(unique(as.vector(table(paste(d$PANEL, d$group)))), 111L)
})

test_that("smooth_mortality works for data starting above age 50", {
  sm <- norway_mortality |>
    dplyr::filter(Sex == "Female", Year == 2010, Age > 50, Age < 90) |>
    smooth_mortality(Mortality)
  expect_true(all(is.finite(sm$.smooth)))
  expect_true(all(diff(sm$.smooth[sm$Age >= 65]) >= 0))
})

test_that("smooth_loess weights rates by population over rate", {
  nor <- norway_mortality |>
    dplyr::filter(Year == 2000, Sex == "Female", Age >= 30, Age <= 90)
  sm <- smooth_loess(nor, Mortality)
  w <- nor$Exposures / nor$Mortality
  fit <- stats::loess(
    Mortality ~ Age,
    data = nor,
    span = 0.2,
    degree = 2,
    weights = w / sum(w),
    surface = "direct"
  )
  expect_equal(unname(sm$.smooth), unname(predict(fit, newdata = nor)))
})

test_that("smoothing checks its inputs", {
  nf <- norway_mortality |> dplyr::filter(Sex == "Female", Year == 2000)
  expect_error(smooth_loess(nf), ".var is missing")
  expect_error(
    smooth_loess(dplyr::mutate(nf, .smooth = 1), Mortality),
    "already contains a variable named '.smooth'"
  )
  expect_error(
    smooth_loess(dplyr::mutate(nf, .smooth_se = 1), Mortality),
    "already contains a variable named '.smooth_se'"
  )
  expect_error(smooth_loess(as_vital(nf, .age = NULL), Mortality), "No age variable found")
  expect_error(smooth.monotonic(1:10, 1:10, b = 5, k = 2), "Inappropriate value of k")
})

test_that("smooth_mortality works without population and below the monotonic age", {
  nf <- norway_mortality |> dplyr::filter(Sex == "Female", Year == 2000)
  no_pop <- smooth_mortality(as_vital(nf, .population = NULL, .exposure = NULL), Mortality)
  expect_true(all(is.finite(no_pop$.smooth)))
  young <- smooth_mortality(dplyr::filter(nf, Age < 60), Mortality, b = 65)
  expect_true(all(is.finite(young$.smooth)))
  expect_identical(max(young$Age), 59L)
})

test_that("smooth_spline weights rates by population", {
  nf <- norway_mortality |> dplyr::filter(Sex == "Female", Year == 2000, Age >= 30, Age <= 90)
  sm <- smooth_spline(nf, Mortality)
  w <- nf$Exposures / max(nf$Exposures) * nf$Mortality^(-1)
  fit <- mgcv::gam(Mortality ~ s(Age, k = -1), weights = w / sum(w), data = nf)
  expect_equal(sm$.smooth, as.vector(stats::predict(fit, newdata = nf)))
})

test_that("smoothed values are plain numeric vectors", {
  nf <- norway_mortality |> dplyr::filter(Sex == "Female", Year == 2000, Age >= 30)
  for (sm in list(smooth_spline(nf, Mortality), smooth_loess(nf, Mortality))) {
    expect_null(attributes(sm$.smooth))
    expect_null(attributes(sm$.smooth_se))
  }
})

test_that("smooth_mortality is unbiased for small populations", {
  # Stationary population with many cells having no deaths
  ages <- 0:100
  mx <- 0.0003 + exp(-10 + 0.1 * ages)
  mx[1] <- 0.01
  pop <- 200 * exp(-cumsum(c(0, head(mx, -1))))
  x <- tibble::tibble(
    Year = rep(2001:2020, each = 101),
    Age = rep(ages, 20),
    Pop = rep(pop, 20)
  )
  set.seed(3)
  x$Mx <- stats::rpois(NROW(x), rep(mx * pop, 20)) / x$Pop
  expect_gt(mean(x$Mx == 0), 0.4)
  sm <- tsibble::as_tsibble(x, index = Year, key = Age) |>
    as_vital(.age = "Age", .population = "Pop") |>
    smooth_mortality(Mx)
  expect_true(all(is.finite(sm$.smooth) & sm$.smooth > 0))
  expect_true(all(is.finite(sm$.smooth_se)))
  # Fitted deaths match observed deaths in every year
  expect_equal(
    c(tapply(sm$.smooth * sm$Pop, sm$Year, sum)),
    c(tapply(sm$Mx * sm$Pop, sm$Year, sum)),
    tolerance = 1e-4
  )
  # Rates where deaths are rare are not too high
  young <- sm$Age %in% 5:14
  expect_lt(mean(sm$.smooth[young]), 2 * mean(mx[6:15]))
  # Monotonic above age 65
  slopes <- tapply(sm$.smooth, sm$Year, function(y) min(diff(y[66:101])))
  expect_gte(min(slopes), 0)
})

test_that("smooth_mortality returns missing values when there are no deaths", {
  nf <- norway_mortality |>
    dplyr::filter(Sex == "Female", Year %in% 2000:2001) |>
    dplyr::mutate(Mortality = dplyr::if_else(Year == 2000, 0, Mortality))
  sm <- smooth_mortality(nf, Mortality)
  expect_true(all(is.na(sm$.smooth[sm$Year == 2000])))
  expect_true(all(is.finite(sm$.smooth[sm$Year == 2001])))
})

test_that("smooth_fertility reproduces the observed births", {
  nf <- norway_fertility |>
    dplyr::filter(Year %in% 2000:2004, Age >= 15, Age <= 49) |>
    dplyr::mutate(Pop = 200)
  set.seed(1)
  nf$Rate <- stats::rpois(NROW(nf), nf$Fertility * nf$Pop) / nf$Pop
  nf <- as_vital(nf, .age = "Age", .exposure = "Pop")
  expect_gt(mean(nf$Rate == 0), 0.1)
  sm <- smooth_fertility(nf, Rate)
  expect_equal(
    c(tapply(sm$.smooth, sm$Year, sum)),
    c(tapply(sm$Rate, sm$Year, sum)),
    tolerance = 1e-4
  )
  expect_lt(
    sqrt(mean((sm$.smooth - sm$Fertility)^2)),
    sqrt(mean((sm$Rate - sm$Fertility)^2)) / 2
  )
  expect_true(all(is.finite(sm$.smooth_se)))
  # Rates per 1000 women give the same curves
  sm1000 <- smooth_fertility(dplyr::mutate(nf, Rate = Rate * 1000), Rate)
  expect_equal(sm1000$.smooth, sm$.smooth * 1000)
  expect_equal(sm1000$.smooth_se, sm$.smooth_se * 1000)
})

test_that("smooth_mortality() works with fewer ages than knots", {
  df <- data.frame(
    Year = 2000L,
    Age = c(0, 1, seq(5, 85, by = 5)),
    Mortality = exp(seq(-7, -1.5, length.out = 19)),
    Exposures = 1e5
  )
  for (exposure in list(NULL, "Exposures")) {
    sm <- df |>
      as_vital(index = Year, key = Age, .age = "Age", .exposure = exposure) |>
      smooth_mortality(Mortality, age_spacing = 5)
    expect_lt(max(abs(log(sm$.smooth / sm$Mortality)), na.rm = TRUE), 0.1)
  }
})

test_that("Smoothing ignores grouping", {
  nor <- norway_mortality |> dplyr::filter(Year == 2000)
  expect_equal(
    smooth_loess(dplyr::group_by(nor, Sex), Mortality),
    smooth_loess(nor, Mortality)
  )
})
