# A unit test for arfima.R
arfima1 <- arfima(WWWusage, estim = "mle")
arfima2 <- arfima(WWWusage, estim = "ls")
arfimabc <- arfima(WWWusage, estim = "mle", lambda = 0.75, biasadj = FALSE)
arfimabc2 <- arfima(WWWusage, estim = "mle", lambda = 0.75, biasadj = TRUE)

test_that("test accuracy(), fitted(), and residuals().", {
  expect_identical(arimaorder(arfima1), arimaorder(arfima2))
  fitarfima <- fitted(arfima1)
  residarfima <- residuals(arfima2)
  expect_length(fitarfima, length(residarfima))
  fit_na <- arfima(ts(c(NA, WWWusage)), lambda = 0.75, biasadj = TRUE)
  expect_identical(which(is.na(fitted(fit_na))), 1L)
  expect_identical(getResponse(arfima1), WWWusage)
  expect_false(identical(arfimabc$fitted, arfimabc2$fitted))
  expect_no_error(accuracy(arfima1))
  expect_equal(mean(residuals(arfima1)), accuracy(arfima1)[, "ME"])
})

test_that("test forecast.fracdiff()", {
  expect_identical(
    forecast(arfima1, fan = TRUE)$mean,
    forecast(arfima1, fan = FALSE)$mean
  )
  expect_error(forecast(arfimabc, level = -10))
  expect_error(forecast(arfimabc, level = 110))
  expect_false(identical(
    forecast(arfimabc, biasadj = FALSE),
    forecast(arfimabc, biasadj = TRUE)
  ))
  expect_equal(fitted(forecast(arfimabc2)), fitted(arfimabc2))
  expect_output(
    print(summary(forecast(arfimabc))),
    regexp = "Forecast method: ARFIMA"
  )
})

test_that("arfima() refit keeps the Box-Cox transformation of the model", {
  fit <- arfima(WWWusage, lambda = 0.75, biasadj = TRUE)
  refit <- arfima(WWWusage, model = fit)
  expect_equal(fitted(refit), fitted(fit))
  expect_equal(refit$lambda, fit$lambda)
  refit <- arfima(WWWusage, model = fit, biasadj = FALSE)
  expect_identical(attr(refit$lambda, "biasadj"), FALSE)
})

test_that("arfima() keeps series name with deprecated x argument", {
  expect_identical(arfima(x = WWWusage)$series, "WWWusage")
})

test_that("arfima() checks the class of model", {
  expect_snapshot(arfima(lh, model = Arima(lh)), error = TRUE)
})

test_that("forecast.fracdiff() handles leading missing values", {
  fit <- arfima(WWWusage)
  fit_na <- arfima(ts(c(NA, NA, NA, WWWusage), end = end(WWWusage)))
  expect_no_warning(fc_na <- forecast(fit_na, h = 5))
  expect_equal(
    as.numeric(fc_na$mean),
    as.numeric(forecast(fit, h = 5)$mean)
  )
})

test_that("forecast.fracdiff() checks h", {
  fit <- arfima(lh)
  expect_snapshot(error = TRUE, {
    forecast(fit, h = 0)
    forecast(fit, h = 1.5)
    forecast(fit, h = c(1, 2))
  })
})

test_that("arfima() returns a stationary AR part (#1347)", {
  set.seed(84)
  x <- cumsum(rnorm(50, 0.02, 0.1))
  for (estim in c("mle", "ls")) {
    expect_warning(
      fit <- arfima(x, estim = estim),
      "AR part is not stationary"
    )
    expect_gt(min(Mod(polyroot(c(1, -fit$ar)))), 1)
    expect_no_error(simulate(fit, nsim = 10, future = TRUE))
  }
})

test_that("arfima() refit handles missing values at the ends", {
  fit <- arfima(WWWusage, lambda = 0.75)
  refit <- arfima(ts(c(NA, WWWusage, NA), start = 0), model = fit)
  expect_equal(c(residuals(refit)), c(NA, residuals(fit), NA))
  expect_equal(c(fitted(refit)), c(NA, fitted(fit), NA))
})

test_that("arfima() refit uses the new data", {
  fit <- arfima(window(LakeHuron, end = 1950))
  refit <- arfima(LakeHuron, model = fit)
  expect_length(residuals(refit), length(LakeHuron))
  expect_equal(residuals(refit) + fitted(refit), LakeHuron)
})

test_that("residuals.ARFIMA() supports multi-step response residuals", {
  fit <- arfima(WWWusage)
  expect_equal(
    residuals(fit, type = "response", h = 2),
    WWWusage - fitted(fit, h = 2)
  )
})
