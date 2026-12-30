mv_y <- ts(
  cbind(
    rnorm(120, 0, 3) + 1:120 + 20 * sin(2 * pi * (1:120) / 12),
    rnorm(120, 3, 7) + 1:120 + 16 * sin(2 * pi * (1:120 + 6) / 12)
  ),
  frequency = 12
)
v_y <- ts(
  rnorm(120, 0, 8) + (1:120) / 2 + 12 * sin(2 * pi * (1:120) / 12),
  frequency = 12
)
v_x <- ts(
  rnorm(120, 0, 1) + (1:120) * (-1) + 28 * sin(2 * pi * (1:120) / 12),
  frequency = 12
)

data <- datamat(mv_y, v_y, v_x, fourier(v_y, 3))

test_that("tests on model building with univariate time series", {
  fit1 <- tslm(v_y ~ trend + season, data = data)
  fit2 <- tslm(v_y ~ trend + season, data = data, lambda = 2, biasadj = FALSE)
  fit3 <- tslm(v_y ~ trend + season, data = data, lambda = 2, biasadj = TRUE)
  expect_false(identical(fit2$fitted.values, fit3$fitted.values))
  y_na <- v_y
  y_na[5] <- NA
  fit_na <- tslm(y_na ~ trend + season, lambda = 2, biasadj = TRUE)
  expect_identical(which(is.na(fitted(fit_na))), 5L)
  fit2 <- tslm(v_y ~ trend + season, data = data.frame(trend = rnorm(120)))
  expect_false(identical(fit1$model, fit2$model))
  fit2 <- tslm(v_y ~ trend + season)
  expect_named(fit1, names(fit2))
  expect_identical(fit1$model, fit2$model, ignore_attr = "terms")
  expect_equal(fit1$coefficients, fit2$coefficients)
  fit1 <- tslm(USAccDeaths ~ trend + season, data = USAccDeaths)
  fit2 <- tslm(USAccDeaths ~ trend + season)
  expect_named(fit1, names(fit2))
  expect_identical(fit1$model, fit2$model, ignore_attr = "terms")
  expect_equal(fit1$coefficients, fit2$coefficients)
  expect_warning(
    tslm(
      USAccDeaths ~ trend + season,
      data = USAccDeaths,
      subset = time(USAccDeaths) %% 1 < 0.1
    )
  )
  fit <- tslm(USAccDeaths ~ trend + season + trend * season, data = USAccDeaths)
  expect_true("trend:season" %in% attr(fit$terms, "term.labels"))
})

test_that("tslm parity with lm", {
  fit1 <- tslm(v_y ~ v_x + fourier(v_y, 3), data = data.frame(v_y = v_y))
  fit2 <- lm(v_y ~ v_x + fourier(v_y, 3), data = data.frame(v_y = v_y))
  expect_equal(fit1$coefficients, fit2$coefficients)
  expect_equal(fit1$model, fit2$model, ignore_attr = "terms")
})

test_that("tests on subsetting data", {
  a <- mv_y[, 1]
  expect_warning(
    tslm(mv_y ~ trend, subset = a < 20),
    "`subset` has been assumed contiguous"
  )
  expect_error(
    tslm(mv_y ~ trend, subset = subset(mv_y, mv_y[, 1] < 20))
  )
  expect_warning(
    tslm(v_y ~ trend + season + trend * season, subset = v_y < 100),
    "`subset` has been assumed contiguous"
  )
})

test_that("tests on model building with multivariate time series", {
  fit1 <- tslm(mv_y ~ trend + season)
  fit2 <- tslm(mv_y ~ trend + season, lambda = 0.5)
  expect_false(identical(fit1$coefficients, fit2$coefficients))
  fit3 <- tslm(mv_y ~ trend + season, lambda = 0.5, biasadj = TRUE)
  expect_false(identical(fit2$fitted.values, fit3$fitted.values))
  fit2 <- tslm(mv_y ~ trend + season, data = data)
  expect_named(fit1, names(fit2))
  expect_identical(fit1$model, fit2$model, ignore_attr = "terms")
  expect_equal(fit1$coefficients, fit2$coefficients)
  expect_warning(
    fit3 <- tslm(mv_y ~ trend + season, subset = mv_y[, 1] < 1),
    "`subset` has been assumed contiguous"
  )
  expect_warning(
    fit4 <- tslm(mv_y ~ trend + season, data = data, subset = mv_y[, 1] < 1),
    "`subset` has been assumed contiguous"
  )
  expect_named(fit3, names(fit4))
  expect_identical(fit3$model, fit4$model, ignore_attr = "terms")
  expect_equal(fit3$coefficients, fit4$coefficients)
})

test_that("tests with bad input", {
  expect_error(tslm(mpg ~ cyl, data = mtcars), "Not time series data")
})

test_that("forecast.lm", {
  fit1 <- tslm(v_y ~ trend + season, lambda = 2, biasadj = FALSE)
  fit2 <- tslm(v_y ~ trend + season, lambda = 2, biasadj = TRUE)
  fcast1 <- forecast(fit1, h = 60, biasadj = FALSE)
  fcast2 <- forecast(fit2, h = 60, biasadj = TRUE)
  expect_false(identical(fcast1$mean, fcast2$mean))

  fred <- tslm(ldeaths ~ trend + season, lambda = 0)
  fc <- forecast(fred)
  expect_s3_class(fc, "forecast")
})

test_that("tslm() and forecast.lm() ignore global dataname and oldnewdata", {
  assign("dataname", "oops", envir = globalenv())
  assign("oldnewdata", "oops", envir = globalenv())
  on.exit(rm("dataname", "oldnewdata", envir = globalenv()), add = TRUE)
  fit <- tslm(USAccDeaths ~ trend)
  expect_null(fit$call$data)
  expect_s3_class(forecast(fit, h = 2)$newdata, "data.frame")

  fit <- tslm(USAccDeaths ~ trend, data = USAccDeaths)
  expect_identical(fit$call$data, quote(USAccDeaths))
  newdata <- data.frame(v_x = c(1, 2))
  fc <- forecast(tslm(v_y ~ v_x), newdata = newdata)
  expect_identical(fc$newdata, newdata)
})

test_that("tslm with function terms in formula", {
  expect_silent(tslm(v_y ~ trend + v_x + I(v_x^2) + fourier(v_x, 3)))
})

test_that("Missing values", {
  USMissingDeaths <- USAccDeaths
  USMissingDeaths[c(1, 44, 72)] <- NA
  timetrend <- 1:72
  fit <- tslm(USMissingDeaths ~ season + timetrend)
  expect_equal(sum(is.na(residuals(fit))), 3)
  fc <- forecast(fit, newdata = data.frame(timetrend = 73))
  expect_length(fc$mean, 1)
})

test_that("fitted.tslm returns fitted values", {
  fit <- tslm(USAccDeaths ~ trend + season)
  expect_identical(fitted(fit), fit$fitted.values)
  expect_s3_class(fitted(fit), "ts")
})

test_that("summary.tslm works", {
  fit <- tslm(USAccDeaths ~ trend + season)
  s <- summary(fit)
  expect_s3_class(s, "summary.lm")
  expect_false(is.null(s$adj.r.squared))
})

test_that("summary.tslm with lambda", {
  fit <- tslm(USAccDeaths ~ trend + season, lambda = 0)
  s <- summary(fit)
  expect_s3_class(s, "summary.lm")
})

test_that("CV returns named numeric vector", {
  fit <- tslm(USAccDeaths ~ trend + season)
  cv <- CV(fit)
  expect_named(cv, c("CV", "AIC", "AICc", "BIC", "AdjR2"))
  expect_length(cv, 5)
  expect_true(all(is.finite(cv)))
})

test_that("CV errors for non-lm objects", {
  expect_error(CV(1:10), "`obj` must be an `lm` object")
})

test_that("CV works with plain lm", {
  fit <- lm(mpg ~ cyl + disp, data = mtcars)
  cv <- CV(fit)
  expect_named(cv, c("CV", "AIC", "AICc", "BIC", "AdjR2"))
  expect_true(cv["AdjR2"] > 0 && cv["AdjR2"] < 1)
})

test_that("forecast.lm with multiple levels", {
  fit <- tslm(USAccDeaths ~ trend + season)
  fc <- forecast(fit, h = 12, level = c(80, 95))
  expect_equal(fc$level, c(80, 95))
  expect_equal(NCOL(fc$lower), 2)
  expect_equal(NCOL(fc$upper), 2)
  expect_s3_class(fc$mean, "ts")
})

test_that("forecast.lm returns interval matrices named by level", {
  fit <- tslm(USAccDeaths ~ trend + season)
  fc <- forecast(fit, h = 12, level = 95)
  expect_identical(dim(fc$lower), c(12L, 1L))
  expect_identical(colnames(fc$upper), "95%")
  expect_identical(dim(forecast(fc, h = 3)$upper), c(3L, 1L))
  expect_identical(colnames(forecast(fit, h = 12)$lower), c("80%", "95%"))
})

test_that("forecast.lm keeps row names for non-time-series data", {
  fc <- forecast(lm(mpg ~ wt, mtcars[1:25, ]), newdata = mtcars[26:28, ])
  cars <- row.names(mtcars)[26:28]
  expect_named(fc$mean, cars)
  expect_identical(dimnames(fc$lower), list(cars, c("80%", "95%")))
  expect_identical(dimnames(fc$upper), dimnames(fc$lower))

  fc <- forecast(lm(mpg ~ wt, mtcars[1:25, ]), newdata = mtcars[26, ])
  expect_named(fc$mean, cars[1])
  expect_identical(dimnames(fc$lower), list(cars[1], c("80%", "95%")))
  expect_identical(dimnames(fc$upper), dimnames(fc$lower))
})

test_that("forecast.lm returns time series without row names", {
  fc <- forecast(tslm(USAccDeaths ~ trend + season), h = 3)
  for (component in c("mean", "x", "fitted", "residuals")) {
    expect_null(names(fc[[component]]))
  }
  expect_identical(dimnames(fc$lower), list(NULL, c("80%", "95%")))
  expect_identical(dimnames(fc$upper), dimnames(fc$lower))
})

test_that("forecast.lm with fan", {
  fit <- tslm(USAccDeaths ~ trend + season)
  fc <- forecast(fit, h = 12, fan = TRUE)
  expect_length(fc$level, 17)
})

test_that("forecast.lm errors with h < 1", {
  fit <- tslm(USAccDeaths ~ trend + season)
  expect_error(forecast(fit, h = 0), "`h` must be at least 1")
})

test_that("forecast.lm with newdata", {
  fit <- tslm(v_y ~ trend + season + v_x)
  nd <- data.frame(v_x = ts(rnorm(6), frequency = 12))
  fc <- forecast(fit, newdata = nd)
  expect_s3_class(fc, "forecast")
  expect_length(fc$mean, 6)
})

test_that("forecast.lm ts attributes are correct", {
  fit <- tslm(USAccDeaths ~ trend + season)
  fc <- forecast(fit, h = 24)
  expect_equal(frequency(fc$mean), 12)
  expect_equal(frequency(fc$lower), 12)
  expect_equal(frequency(fc$upper), 12)
  expect_length(fc$mean, 24)
})

test_that("tslm with non-seasonal data and trend only", {
  y <- ts(1:50 + rnorm(50), frequency = 1)
  fit <- tslm(y ~ trend)
  expect_s3_class(fit, "tslm")
  fc <- forecast(fit, h = 5)
  expect_length(fc$mean, 5)
})

test_that("tslm errors on non-seasonal data with season", {
  y <- ts(1:50 + rnorm(50), frequency = 1)
  expect_error(
    tslm(y ~ trend + season),
    "Non-seasonal data can't be modelled using a seasonal factor"
  )
})

test_that("tslm with string formula", {
  fit <- tslm("USAccDeaths ~ trend + season")
  expect_s3_class(fit, "tslm")
})

test_that("CV() matches lm() when tslm() is fitted with missing values", {
  internal <- leading <- AirPassengers
  internal[20:25] <- NA
  leading[1:15] <- NA
  for (y in list(internal, leading)) {
    df <- data.frame(y = c(y), trend = seq_along(y), season = factor(cycle(y)))
    expect_equal(
      CV(tslm(y ~ trend + season)),
      CV(lm(y ~ trend + season, data = df))
    )
  }
})

test_that("logLik(), nobs() and extractAIC() match lm() when tslm() is fitted with missing values", {
  internal <- leading <- AirPassengers
  internal[20:25] <- NA
  leading[1:15] <- NA
  w <- rep(0:2, 48)
  for (y in list(AirPassengers, internal, leading)) {
    df <- data.frame(y = c(y), trend = seq_along(y), season = factor(cycle(y)))
    fits <- list(
      list(tslm(y ~ trend + season), lm(y ~ trend + season, data = df)),
      list(
        tslm(y ~ trend + season, weights = w),
        lm(y ~ trend + season, data = df, weights = w)
      )
    )
    for (fit in fits) {
      for (fn in list(logLik, nobs, AIC, BIC, extractAIC)) {
        expect_equal(fn(fit[[1]]), fn(fit[[2]]))
      }
      expect_equal(logLik(fit[[1]], REML = TRUE), logLik(fit[[2]], REML = TRUE))
    }
  }
})

test_that("deviance residuals of weighted tslm() models match lm()", {
  w <- rep(0:2, 48)
  y_na <- AirPassengers
  y_na[20:25] <- NA
  for (y in list(AirPassengers, y_na)) {
    df <- data.frame(y = c(y), trend = seq_along(y))
    fit <- tslm(y ~ trend, weights = w)
    fit_lm <- lm(y ~ trend, data = df, weights = w, na.action = na.exclude)
    res <- residuals(fit, type = "deviance")
    expect_equal(tsp(res), tsp(AirPassengers))
    expect_equal(c(res), residuals(fit_lm, type = "deviance"))
    expect_equal(deviance(fit), deviance(fit_lm))
    expect_equal(sigma(fit), sigma(fit_lm))
    expect_equal(residuals(fit), fit$residuals)
  }
})
