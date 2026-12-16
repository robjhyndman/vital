#' Functions to smooth demographic data
#'
#' These smoothing functions allow smoothing of a variable in a vital object.
#' The vital object is returned along with some additional columns containing
#' information about the smoothed variable: usually `.smooth` containing the
#' smoothed values, and `.smooth_se` containing the corresponding standard errors.
#'
#' `smooth_mortality()` uses penalized regression splines applied to log mortality
#' with a monotonicity constraint above age `b`. The methodology is based on Wood (1994).
#' If `.data` has an exposure or population variable (see [vital_vars()]), the curves maximise the
#' penalized Poisson likelihood of the deaths (rate times exposure), so ages with
#' no deaths are included in the fit. Otherwise, the log rates are smoothed directly,
#' with rates of zero replaced by half the smallest positive rate.
#' `smooth_fertility()` uses penalized regression splines applied to log fertility with a
#' concavity constraint, maximising the penalized Poisson likelihood of the births (rate
#' times exposure). Rates can be per woman or per 1000 women. If there is neither
#' variable, weighted regression B-splines with a concavity constraint are used instead,
#' based on He and Ng (1999). The function `smooth_loess()` uses locally quadratic
#' regression, while `smooth_spline()` uses penalized regression splines.
#' @param .data A vital object
#' @param .var name of variable to smooth
#' @param age_spacing Spacing between ages for smoothed vital. Default is 1.
#' @param power Power transformation for age variable before smoothing. Default is 0.4 (for mortality data).
#' @param b Lower age for monotonicity. Above this, the smooth curve is assumed to be monotonically increasing.
#' @param k Number of knots to use for penalized regression spline estimate. For `smooth_mortality()`, this is
#' reduced if there are fewer ages than knots.
#' @param span Span for loess smooth.
#' @param lambda Penalty for constrained regression spline. Only used if `.data` has no exposure or population variable.
#' @return vital with added columns containing smoothed values and their standard errors
#' @references Hyndman, R.J., and Ullah, S. (2007) Robust forecasting of
#' mortality and fertility rates: a functional data approach.
#' *Computational Statistics & Data Analysis*, 51, 4942-4956.
#' <https://robjhyndman.com/publications/funcfor/>

#' @keywords smooth
#' @rdname smooth_vital
#' @author Rob J Hyndman
#' @examples
#' library(dplyr)
#' norway_mortality |>
#'   filter(Sex == "Female", Year > 2000) |>
#'   smooth_mortality(Mortality)
#' norway_fertility |>
#'   filter(Year > 2000) |>
#'   smooth_fertility(Fertility)
#' @export
smooth_spline <- function(.data, .var, age_spacing = 1, k = -1) {
  smooth_vital(.data, {{ .var }}, age_spacing, smooth_spline_x, k = k)
}

smooth_spline_x <- function(data, var, age_spacing, age, popvar, k = -1) {
  # smoothing with penalized spline
  if (is.null(popvar)) {
    pop <- rep(1, NROW(data))
  } else {
    pop <- data[[popvar]]
  }
  weights <- smooth_weights(data[[var]], pop, lambda = 1)
  form <- as.formula(paste(var, "~ s(", age, ",k =", k, ")"))
  fit <- mgcv::gam(form, weights = weights, data = data)
  new_data <- data.frame(
    age = seq(min(data[[age]]), max(data[[age]]), by = age_spacing)
  )
  colnames(new_data) <- age
  pred <- mgcv::predict.gam(fit, se.fit = TRUE, newdata = new_data)
  out <- tibble(
    age = new_data[[age]],
    .smooth = as.vector(pred$fit),
    .smooth_se = as.vector(pred$se.fit)
  )
  colnames(out)[1] <- age
  return(out)
}

## Function to smooth mortality curves
## Divides age into three sections: 0-a, a-b and b+
## Will interpolate first period (0-a)
## Will smooth second period (a-b)
## For third period (b+) it uses monotonically increasing smooths if monotonic TRUE

#' @rdname smooth_vital
#' @export
smooth_mortality <- function(
  .data,
  .var,
  age_spacing = 1,
  b = 65,
  power = 0.4,
  k = 30
) {
  smooth_vital(
    .data,
    {{ .var }},
    age_spacing,
    smooth_mortality_x,
    b = b,
    power = power,
    k = k
  )
}

smooth_mortality_x <- function(
  data,
  var,
  age_spacing,
  age,
  popvar,
  b = 65,
  power = 0.4,
  k = 30
) {
  x_trans <- data[[age]]^power
  age_grid <- seq(min(data[[age]]), max(data[[age]]), by = age_spacing)
  xgrid <- age_grid^power
  y <- data[[var]]
  # There cannot be more knots than ages used in the fit
  exposure <- if (is.null(popvar)) y else data[[popvar]]
  k <- min(k, sum(!is.na(y) & !is.na(exposure) & exposure > 0))

  if (is.null(popvar)) {
    # Replace 0 rates with half of smallest available
    y[y == 0] <- min(y[y > 0], na.rm = TRUE) / 2
    smooth.fit <- smooth.monotonic(
      x_trans,
      log(y),
      b^power,
      w = smooth_weights(data[[var]], rep(1, NROW(data)), lambda = 0),
      k = k,
      newx = xgrid
    )
  } else {
    smooth.fit <- smooth_poisson(
      x_trans,
      deaths = y * data[[popvar]],
      exposure = data[[popvar]],
      b = b^power,
      k = k,
      newx = xgrid
    )
  }
  out <- tibble(
    age = age_grid,
    .smooth = exp(as.vector(smooth.fit$fit)),
    .smooth_se = .smooth * as.vector(smooth.fit$se.fit)
  )
  colnames(out)[1] <- age
  return(out)
}

#' @rdname smooth_vital
#' @export
smooth_fertility <- function(.data, .var, age_spacing = 1, lambda = 1e-10) {
  smooth_vital(
    .data,
    {{ .var }},
    age_spacing,
    smooth_fertility_x,
    lambda = lambda
  )
}

smooth_fertility_x <- function(
  data,
  var,
  age_spacing,
  age,
  popvar,
  lambda = 1e-10
) {
  y <- data[[var]]
  x <- data[[age]]
  age_grid <- seq(min(data[[age]]), max(data[[age]]), by = age_spacing)
  if (is.null(popvar)) {
    weights <- smooth_weights(y, rep(1, NROW(data)), lambda = 0)
    smooth_y <- fert.curve(x, log(y + 0.0000001), weights, lambda, age_grid)
  } else {
    births <- y * data[[popvar]]
    usable <- !is.na(births) & data[[popvar]] > 0
    # There cannot be more births than women, so rates must be per 1000 women
    per <- if (sum(births[usable]) > sum(data[[popvar]][usable])) 1000 else 1
    smooth_y <- smooth_poisson(
      x,
      deaths = births / per,
      exposure = data[[popvar]] / per,
      k = max(min(sum(usable), 30), 4),
      newx = age_grid,
      constraint = "concave"
    )
    smooth_y$se <- smooth_y$se.fit
  }
  out <- tibble(
    age = age_grid,
    .smooth = exp(smooth_y$fit),
    .smooth_se = .smooth * smooth_y$se
  )
  colnames(out)[1] <- age
  return(out[c(age, ".smooth", ".smooth_se")])
}

#' @rdname smooth_vital
#' @export
smooth_loess <- function(.data, .var, age_spacing = 1, span = 0.2) {
  smooth_vital(.data, {{ .var }}, age_spacing, smooth_loess_x, span = span)
}

smooth_loess_x <- function(data, var, age_spacing, age, popvar, span = 0.2) {
  x <- data[[age]]
  y <- data[[var]]
  # Avoid small spans when there is insufficient data
  span <- max(span, 12 / length(x))
  if (is.null(popvar)) {
    pop <- rep(1, NROW(data))
  } else {
    pop <- data[[popvar]]
  }
  weights <- smooth_weights(data[[var]], pop, lambda = 1)
  fit <- stats::loess(
    y ~ x,
    span = span,
    degree = 2,
    weights = weights,
    surface = "direct"
  )
  age_grid <- seq(min(data[[age]]), max(data[[age]]), by = age_spacing)
  smooth_y <- predict(fit, se = TRUE, newdata = data.frame(x = age_grid))
  out <- tibble(
    age = age_grid,
    .smooth = as.vector(smooth_y$fit),
    .smooth_se = as.vector(smooth_y$se.fit)
  )
  colnames(out)[1] <- age
  return(out[c(age, ".smooth", ".smooth_se")])
}

# Concave smoothing of fertility data

fert.curve <- function(x, y, w, lambda = 1, newx = x) {
  w <- w / sum(w)
  fred <- stats::predict(
    cobs::cobs(
      x,
      y,
      w = w,
      constraint = "concave",
      lambda = lambda,
      print.warn = FALSE,
      print.mesg = FALSE,
      maxiter = 1e4
    ),
    interval = "conf",
    nz = 200
  ) |>
    suppressWarnings()

  fit <- stats::approx(fred[, 1], fred[, 2], xout = newx, rule = 1)$y
  se <- stats::approx(
    fred[, 1],
    (fred[, 4] - fred[, 3]) / 2 / 1.96,
    xout = newx,
    rule = 1
  )$y
  return(list(fit = fit, se = se))
}

# Function to do cubic smoothing spline fit to y ~ x
# with constraint of monotonic increasing for x>b.
# Based on code provided by Simon Wood
# Last updated: 1 February 2014

smooth.monotonic <- function(x, y, b, k = -1, w = NULL, newx = x) {
  weight <- !is.null(w)
  if (k < 3 && k != -1) {
    stop("Inappropriate value of k")
  }

  # Unconstrained smooth.
  miss <- is.na(y)
  if (weight) {
    miss <- miss | w < 1e-9
  }
  yy <- y[!miss]
  xx <- x[!miss]
  if (weight) {
    w <- w[!miss]
    w <- w / sum(w) * length(w)
    f.ug <- mgcv::gam(yy ~ s(xx, k = k), weights = w)
  } else {
    f.ug <- mgcv::gam(yy ~ s(xx, k = k))
  }

  if (max(xx) <= b) {
    return(mgcv::predict.gam(
      f.ug,
      newdata = data.frame(xx = newx),
      se.fit = TRUE
    ))
  }

  # Create Design matrix, constraints etc. for monotonic spline....
  G <- mgcv::gam(
    yy ~ s(xx, k = k),
    data = data.frame(xx = xx, yy = yy),
    fit = FALSE
  )
  if (weight) {
    G$w <- w
  }
  nc <- 200 # number of constraints
  xc <- seq(b, max(xx), l = nc + 1) # points at which to impose constraints
  A0 <- mgcv::predict.gam(f.ug, data.frame(xx = xc), type = "lpmatrix")
  # A0%*%p will evaluate spline at the xc points
  A1 <- mgcv::predict.gam(f.ug, data.frame(xx = xc + 1e-6), type = "lpmatrix")
  A <- (A1 - A0) / 1e-6 # approximate constraint matrix
  # (A%%p is  -ve gradient of spline at points xc)

  G$Ain <- A # constraint matrix
  G$bin <- rep(0, nc + 1) # constraint vector
  G$sp <- f.ug$sp # use smoothing parameters from un-constrained fit
  # Feasible starting parameters: an increasing straight line, which the
  # spline basis can represent exactly
  G$p <- qr.coef(qr(G$X), mean(yy) + 0.1 * (xx - mean(xx)))
  G$p[is.na(G$p)] <- 0
  G$y <- yy
  G$off <- G$off - 1 # indexing inconsistency between pcls and internal gam
  G$C <- matrix(0, 0, 0) # fixed constraint matrix (there are none)
  p <- mgcv::pcls(G) # fit spline (using s.p. from unconstrained fit)

  # now modify the gam object from unconstrained fit a little, to use it
  # for predicting and plotting constrained fit.
  f.ug$coefficients <- p
  return(mgcv::predict.gam(
    f.ug,
    newdata = data.frame(xx = newx),
    se.fit = TRUE
  ))
}

# Smooth log rates against x by maximising the penalized Poisson
# likelihood of the deaths (or births) given the exposures, with the curve constrained to
# be increasing for x > b, or to be concave everywhere (when b is ignored).
# Returns the fit and its standard errors at newx.
smooth_poisson <- function(x, deaths, exposure, b, k = -1, newx = x,
                           constraint = c("increasing", "concave")) {
  constraint <- match.arg(constraint)
  keep <- !is.na(deaths) & !is.na(exposure) & exposure > 0
  x <- x[keep]
  deaths <- deaths[keep]
  exposure <- exposure[keep]
  if (sum(deaths) <= 0) {
    # Log rates cannot be estimated without any deaths
    return(list(fit = rep(NA_real_, length(newx)), se.fit = rep(NA_real_, length(newx))))
  }

  # Unconstrained fit, with the smoothing parameter chosen by REML. Deaths are
  # rates times population, so need not be integers as poisson() requires.
  # With scale = 1, quasipoisson() has the same likelihood.
  fit <- mgcv::gam(
    deaths ~ s(x, k = k) + offset(log(exposure)),
    family = stats::quasipoisson(),
    scale = 1,
    method = "REML"
  )
  # With no offset, so these give the log rates
  lpmatrix <- function(x) {
    mgcv::predict.gam(fit, data.frame(x = x, exposure = 1), type = "lpmatrix")
  }
  # Each row of A multiplied by the coefficients must be non-negative
  if (constraint == "concave") {
    # Minus the second derivatives of the curve, and a concave starting curve
    h <- diff(range(x)) / 1000
    xc <- seq(min(x) + h, max(x) - h, length.out = 201)
    A <- (2 * lpmatrix(xc) - lpmatrix(xc - h) - lpmatrix(xc + h)) / h^2
    start <- -((x - mean(x)) / diff(range(x)))^2
  } else if (max(x) > b) {
    # Gradients of the curve, and an increasing starting line
    xc <- seq(b, max(x), length.out = 201)
    A <- (lpmatrix(xc + 1e-6) - lpmatrix(xc)) / 1e-6
    start <- (x - mean(x)) / diff(range(x))
  } else {
    A <- NULL
  }
  if (!is.null(A) && any(A %*% fit$coefficients < 0)) {
    fit$coefficients <- constrain_poisson(fit, deaths, exposure, A, start)
  }
  X <- lpmatrix(newx)
  list(
    fit = drop(X %*% fit$coefficients),
    se.fit = sqrt(rowSums((X %*% fit$Vp) * X))
  )
}

# Coefficients of a Poisson gam with a single smooth of x, refitted with the same
# smoothing parameter subject to A %*% coefficients >= 0. The curve given by
# start must satisfy the constraints.
# Uses iteratively reweighted least squares, halving any step that does not
# reduce the penalized deviance, so that it cannot diverge.
constrain_poisson <- function(fit, deaths, exposure, A, start) {
  X <- stats::model.matrix(fit)
  smooth <- fit$smooth[[1]]
  penalized <- smooth$first.para:smooth$last.para
  penalized_deviance <- function(p) {
    mu <- exposure * exp(drop(X %*% p))
    log_ratio <- ifelse(deaths > 0, deaths * log(deaths / mu), 0)
    2 * sum(log_ratio - (deaths - mu)) +
      fit$sp * drop(p[penalized] %*% smooth$S[[1]] %*% p[penalized])
  }
  # Feasible starting parameters
  start <- qr.coef(qr(X), log(sum(deaths) / sum(exposure)) + start)
  start[is.na(start)] <- 0
  p <- start
  objective <- penalized_deviance(p)
  for (iter in seq_len(100)) {
    eta <- drop(X %*% p)
    mu <- exposure * exp(eta)
    proposal <- mgcv::pcls(list(
      y = eta + (deaths - mu) / mu,
      w = mu,
      X = X,
      C = matrix(0, 0, 0),
      S = smooth$S,
      off = smooth$first.para - 1,
      sp = fit$sp,
      p = start,
      Ain = A,
      bin = rep(0, NROW(A))
    ))
    # Any point between two feasible points is also feasible
    step <- proposal - p
    improvement <- -Inf
    for (halving in 0:20) {
      new_p <- p + step / 2^halving
      new_objective <- penalized_deviance(new_p)
      if (is.finite(new_objective) && new_objective < objective) {
        improvement <- objective - new_objective
        break
      }
    }
    if (improvement <= 0) {
      break
    }
    p <- new_p
    objective <- new_objective
    if (improvement < 1e-7 * (abs(objective) + 0.1)) {
      break
    }
  }
  p
}

smooth_vital <- function(.data, .var, age_spacing, smooth_fn, ...) {
  if (rlang::quo_is_missing(enquo(.var))) {
    stop(
      "Please specify which variable to smooth. .var is missing with no default."
    )
  }
  if (".smooth" %in% colnames(.data)) {
    stop(
      ".data already contains a variable named '.smooth'. Please rename it or remove it before smoothing."
    )
  }
  if (".smooth_se" %in% colnames(.data)) {
    stop(
      ".data already contains a variable named '.smooth_se'. Please rename it or remove it before smoothing."
    )
  }
  .data <- ungroup(.data)
  # Index variable
  index <- tsibble::index_var(.data)
  # Keys including age
  keys <- tsibble::key_vars(.data)
  attrx <- vital_var_list(.data)
  age <- attrx$age
  if (is.null(age)) {
    stop("No age variable found")
  }
  pop <- exposure_var(.data)
  # Drop Age as a key and nest results
  keys_noage <- non_age_keys(.data)
  # Turn .var into character
  resp <- names(eval_select(enquo(.var), data = .data))
  nested_data <- tidyr::nest(
    as_tibble(.data),
    .by = tidyr::all_of(c(index, keys_noage))
  )
  smooth <- purrr::map(
    nested_data[["data"]],
    \(x) {
      smooth_fn(
        x,
        var = resp,
        age_spacing = age_spacing,
        age = age,
        popvar = pop,
        ...
      )
    }
  )
  nested_data$sm <- smooth
  nested_data$data <- NULL
  out <- tsibble::as_tibble(nested_data) |>
    tidyr::unnest(cols = sm)
  # Keep integer ages when the smoothed ages are whole numbers
  if (is.integer(.data[[age]]) && all(out[[age]] == round(out[[age]]))) {
    out[[age]] <- as.integer(out[[age]])
  }
  out <- left_join(out, as_tibble(.data), by = c(index, keys_noage, age))
  cols <- c(colnames(.data), ".smooth", ".smooth_se")
  out[cols] |>
    restore_vital(attrx, index = index, key = all_of(keys), reorder = TRUE)
}

# Weights for smoothing rates, inversely proportional to their variances on
# the Box-Cox scale with parameter lambda
smooth_weights <- function(rate, pop, lambda) {
  pop <- pop / max(pop, na.rm = TRUE)
  weight <- pop * abs(rate)^(1 - 2 * lambda)
  weight[weight < 0 | is.na(weight) | abs(weight) > 1e50] <- 0
  return(weight / sum(weight, na.rm = TRUE))
}
