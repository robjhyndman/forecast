# A unit test for Arima() function
test_that("tests for a non-ts object", {
  set.seed(123)
  abc <- rnorm(50, 5, 1)
  fit <- Arima(abc, order = c(2, 0, 1))
  expect_identical(fit$arma, c(2L, 1L, 0L, 0L, 1L, 0L, 0L))
})

test_that("tests for a ts with the seasonal component", {
  fit <- Arima(wineind, order = c(1, 1, 1), seasonal = c(0, 1, 1))
  expect_identical(fit$arma, c(1L, 1L, 0L, 1L, 12L, 1L, 1L))
})

test_that("deprecated x argument still works", {
  fit_y <- Arima(wineind, order = c(1, 0, 0))
  fit_x <- Arima(x = wineind, order = c(1, 0, 0))
  expect_equal(fit_x$coef, fit_y$coef)
  expect_identical(fit_x$x, wineind)
  expect_identical(fit_x$series, "wineind")
})

test_that("Arima() refit keeps the bias adjustment of the model", {
  fit <- Arima(
    AirPassengers,
    order = c(0, 1, 1),
    seasonal = c(0, 1, 1),
    lambda = 0,
    biasadj = TRUE
  )
  refit <- Arima(AirPassengers, model = fit)
  expect_equal(fitted(refit), fitted(fit))
  expect_equal(refit$lambda, fit$lambda)
  refit <- Arima(AirPassengers, model = fit, biasadj = FALSE)
  expect_identical(attr(refit$lambda, "biasadj"), FALSE)
})

test_that("Arima() prefers an explicit biasadj over the one stored on lambda", {
  lambda <- structure(0, biasadj = TRUE)
  fit <- Arima(AirPassengers, order = c(0, 1, 1), lambda = lambda)
  expect_identical(attr(fit$lambda, "biasadj"), TRUE)
  fit <- Arima(
    AirPassengers,
    order = c(0, 1, 1),
    lambda = lambda,
    biasadj = FALSE
  )
  expect_identical(attr(fit$lambda, "biasadj"), FALSE)
})

test_that("tests for ARIMA errors", {
  fit <- Arima(wineind, order = c(1, 1, 1), seasonal = c(0, 1, 1))
  expect_identical(residuals(fit, type = "regression"), wineind)
})

test_that("ARIMA errors use the caller's regressors for stats::arima() fits", {
  xreg <- x <- rep(0:1, 50)
  expected <- residuals(
    Arima(WWWusage, order = c(1, 1, 0), xreg = xreg),
    type = "regression"
  )
  fit <- stats::arima(WWWusage, order = c(1, 1, 0), xreg = xreg)
  expect_equal(residuals(fit, type = "regression"), expected)
  fit <- stats::arima(WWWusage, order = c(1, 1, 0), xreg = x)
  expect_equal(residuals(fit, type = "regression"), expected)
})

test_that("ARIMA errors handle stats::arima() fits with a data frame xreg", {
  df <- data.frame(a = rep(0:1, 50), b = sin(1:100))
  expected <- residuals(
    Arima(WWWusage, order = c(1, 1, 0), xreg = as.matrix(df)),
    type = "regression"
  )
  fit <- stats::arima(WWWusage, order = c(1, 1, 0), xreg = df)
  expect_equal(residuals(fit, type = "regression"), expected)
})

test_that("ARIMA errors handle stats::arima() fits with xreg = NULL", {
  fit <- stats::arima(WWWusage, order = c(1, 1, 0), xreg = NULL)
  expect_identical(residuals(fit, type = "regression"), WWWusage)
})

test_that("ARIMA errors fail clearly when the regressors can't be found", {
  fit_arima <- function() {
    z <- rep(0:1, 50)
    stats::arima(WWWusage, order = c(1, 1, 0), xreg = z)
  }
  fit <- fit_arima()
  expect_snapshot(error = TRUE, {
    residuals(fit, type = "regression")
  })
  z <- 1:3
  expect_snapshot(error = TRUE, {
    residuals(fit, type = "regression")
  })
  z <- cbind(rep(0:1, 50), 1:100)
  expect_snapshot(error = TRUE, {
    residuals(fit, type = "regression")
  })
})

test_that("tests for arimaorder", {
  for (ar in 0:2) {
    for (i in 0:1) {
      for (ma in 0:2) {
        fitarima <- Arima(
          lynx,
          order = c(ar, i, ma),
          method = "ML",
          include.constant = TRUE,
          lambda = 0.5
        )
        if (!inherits(fitarima, "try-error")) {
          arextracted <- fitarima$arma[1]
          iextracted <- fitarima$arma[6]
          maextracted <- fitarima$arma[2]
          expect_true(all(
            arimaorder(fitarima) == c(arextracted, iextracted, maextracted)
          ))
          expect_named(arimaorder(fitarima), c("p", "d", "q"))
          expect_true(arimaorder(fitarima)["p"] == ar)
          expect_true(arimaorder(fitarima)["d"] == i)
          expect_true(arimaorder(fitarima)["q"] == ma)
        }
      }
    }
  }

  # Test ar
  arMod <- ar(lynx, order.max = 2)
  expect_true(arimaorder(arMod)["p"] == 2)
  expect_true(arimaorder(arMod)["d"] == 0)
  expect_true(arimaorder(arMod)["q"] == 0)
  expect_named(arimaorder(arMod), c("p", "d", "q"))

  # Test SARIMA
  sarimaMod <- Arima(wineind, order = c(1, 1, 2), seasonal = c(0, 1, 1))
  expect_named(
    arimaorder(sarimaMod),
    c("p", "d", "q", "P", "D", "Q", "Frequency")
  )
  expect_true(arimaorder(sarimaMod)["p"] == 1)
  expect_true(arimaorder(sarimaMod)["d"] == 1)
  expect_true(arimaorder(sarimaMod)["q"] == 2)
  expect_true(arimaorder(sarimaMod)["P"] == 0)
  expect_true(arimaorder(sarimaMod)["D"] == 1)
  expect_true(arimaorder(sarimaMod)["Q"] == 1)
  expect_true(arimaorder(sarimaMod)["Frequency"] == frequency(wineind))

  # Test fracdiff
  set.seed(4)
  fracdiffMod <- fracdiff::fracdiff(lynx, nar = 2)
  expect_named(arimaorder(fracdiffMod), c("p", "d", "q"))
  expect_true(arimaorder(fracdiffMod)["p"] == 2)
  expect_true(arimaorder(fracdiffMod)["d"] >= 0)
  expect_true(arimaorder(fracdiffMod)["d"] <= 1)
  expect_true(arimaorder(fracdiffMod)["p"] == 2)
})

test_that("tests for forecast.Arima", {
  fit1 <- Arima(
    wineind,
    order = c(1, 1, 2),
    seasonal = c(0, 1, 1),
    method = "CSS"
  )
  expect_warning(forecast.Arima(fit1, xreg = 1:10), "`xreg` is ignored")
  expect_warning(forecast.Arima(fit1, include.drift = TRUE))
  expect_true(all.equal(
    forecast.Arima(fit1, bootstrap = TRUE, npaths = 100)$mean,
    forecast.Arima(fit1)$mean
  ))

  fit2 <- Arima(
    wineind,
    order = c(1, 0, 1),
    seasonal = c(0, 0, 0),
    include.drift = TRUE
  )
  expect_warning(Arima(wineind, order = c(1, 2, 1), include.drift = TRUE))
  expect_true("drift" %in% names(coef(fit2)))
  expect_length(forecast.Arima(fit2)$mean, 2 * frequency(wineind))

  fit3 <- Arima(
    wineind,
    order = c(1, 1, 2),
    seasonal = c(0, 1, 1),
    include.mean = FALSE
  )
  expect_false("intercept" %in% names(coef(fit3)))
  expect_true(frequency(forecast.Arima(fit3)$mean) == frequency(wineind))

  fit4 <- Arima(
    wineind,
    order = c(1, 1, 2),
    seasonal = c(0, 1, 1),
    xreg = rnorm(length(wineind))
  )
  expect_error(forecast.Arima(fit4))
  expect_error(forecast.Arima(fit4, xreg = matrix(rnorm(40), ncol = 2)))
  forecast.Arima(fit4, xreg = rnorm(20))$mean |>
    expect_length(20)
  forecast.Arima(fit4, xreg = rnorm(20), bootstrap = TRUE, npaths = 100)$mean |>
    expect_length(20)

  fit5 <- Arima(
    wineind[1:150],
    order = c(1, 1, 2),
    seasonal = c(0, 1, 1),
    method = "ML"
  )
  expect_true(
    accuracy(fit5)[1, "MAPE"] <
      accuracy(Arima(wineind, model = fit5))[1, "MAPE"]
  )

  fit6 <- Arima(
    wineind,
    order = c(1, 1, 2),
    seasonal = c(0, 1, 1),
    method = "CSS",
    lambda = 5
  )
  expect_false(identical(fit1$coef, fit6$coef))
})

test_that("forecast.Arima() warns once about unknown arguments", {
  fit <- Arima(lh, order = c(1, 0, 0))
  expect_snapshot(fc <- forecast(fit, h = 2, foo = 1, bar = 2))
})

test_that("forecast.Arima() drops the row names of xreg from the forecasts", {
  fit <- Arima(lh, order = c(1, 0, 0), xreg = cbind(x = seq_along(lh)))
  xreg <- matrix(49:50, dimnames = list(c("a", "b"), "x"))
  expect_null(names(forecast(fit, xreg = xreg)$mean))
})

test_that("tests for search.arima", {
  set.seed(444)
  arimasim <- arima.sim(
    n = 300,
    model = list(ar = runif(8, -.1, 0.1), ma = runif(8, -0.1, 0.1), sd = 0.1)
  )
  expect_true(
    AIC(auto.arima(arimasim)) >= AIC(auto.arima(arimasim, stepwise = FALSE))
  )
})

test_that("tests for forecast.ar()", {
  fitar <- ar(taylor)
  arfc <- forecast.ar(fitar)$mean
  expect_identical(
    arfc,
    forecast.ar(fitar, bootstrap = TRUE, npaths = 100)$mean
  )
  expect_identical(arfc, forecast.ar(fitar, fan = TRUE)$mean)
  expect_error(forecast.ar(fitar, level = -10))
  expect_error(forecast.ar(fitar, level = 110))
  expect_true(all(arfc + 1 == forecast.ar(fitar, lambda = 1)$mean))
  arfcbc <- forecast.ar(fitar, lambda = 2)
  arfcabc <- forecast.ar(fitar, lambda = 2, biasadj = TRUE)
  expect_false(identical(arfcbc$mean, arfcabc$mean))
})

test_that("tests for as.character.Arima()", {
  expect_match(as.character(auto.arima(woolyrnq)), regexp = "ARIMA")
})

test_that("Arima() checks the class of model", {
  expect_snapshot(Arima(lh, model = ets(lh)), error = TRUE)
  fit <- stats::arima(lh, order = c(1, 0, 0))
  expect_identical(coef(Arima(lh, model = fit)), coef(fit))
})

test_that("simulated prediction intervals of ARIMA models match simulate()", {
  fits <- list(
    Arima(lynx, order = c(2, 0, 1), lambda = 0),
    Arima(WWWusage, order = c(1, 1, 1), include.drift = TRUE),
    Arima(USAccDeaths, order = c(0, 1, 1), seasonal = c(0, 1, 1))
  )
  h <- 15
  for (fit in fits) {
    for (bootstrap in c(FALSE, TRUE)) {
      withr::local_seed(1)
      fc <- forecast(
        fit,
        h = h,
        level = 80,
        simulate = TRUE,
        bootstrap = bootstrap,
        npaths = 50
      )
      withr::local_seed(1)
      sim <- replicate(50, simulate(fit, nsim = h, bootstrap = bootstrap))
      limits <- apply(sim, 1, quantile, c(0.1, 0.9), type = 8)
      expect_equal(c(fc$lower), limits[1, ], ignore_attr = TRUE)
      expect_equal(c(fc$upper), limits[2, ], ignore_attr = TRUE)
    }
  }
})
