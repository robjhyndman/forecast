test_that("rw_model works", {
  fit <- rw_model(gold)
  expect_s3_class(fit, "rw_model")
  expect_false(fit$par$includedrift)
  expect_length(fitted(fit), length(gold))
  expect_length(residuals(fit), length(gold))
})

test_that("forecast.rw_model orders the intervals by level", {
  fc <- naive(gold, h = 3)
  fc_rev <- naive(gold, h = 3, level = c(95, 80))
  expect_identical(fc_rev$level, c(80, 95))
  expect_identical(fc_rev$lower, fc$lower)
  expect_identical(fc_rev$upper, fc$upper)
})

test_that("rw_model with drift", {
  fit <- rw_model(gold, drift = TRUE)
  expect_true(fit$par$includedrift)
  expect_equal(fit$method, "Lag walk with drift")
})

test_that("rw_model rejects multivariate ts", {
  expect_error(rw_model(ts(matrix(1:10, ncol = 2))), "univariate")
})

test_that("forecast.rw_model works", {
  fit <- rw_model(gold)
  fc <- forecast(fit, h = 10)
  expect_s3_class(fc, "forecast")
  expect_length(fc$mean, 10)
  expect_shape(fc$lower, ncol = 2)
  expect_shape(fc$upper, ncol = 2)
})

test_that("rwf works", {
  fc <- rwf(gold, h = 10)
  expect_s3_class(fc, "forecast")
  expect_equal(fc$method, "Random walk")
  fc_drift <- rwf(gold, h = 10, drift = TRUE)
  expect_equal(fc_drift$method, "Random walk with drift")
})

test_that("naive works", {
  fc <- naive(gold, h = 10)
  expect_s3_class(fc, "forecast")
  expect_equal(fc$method, "Naive method")
  expect_length(fc$mean, 10)
  # point forecasts equal last observation
  expect_true(all(fc$mean == tail(gold[!is.na(gold)], 1)))
})

test_that("snaive works", {
  fc <- snaive(wineind, h = 12)
  expect_s3_class(fc, "forecast")
  expect_equal(fc$method, "Seasonal naive method")
  expect_length(fc$mean, 12)
})

test_that("rwf with lambda", {
  fc <- rwf(gold, h = 10, lambda = 0)
  expect_s3_class(fc, "forecast")
  expect_false(is.null(fc$lambda))
})

test_that("rw_model with biasadj", {
  fit1 <- rw_model(wineind, lambda = 0, biasadj = FALSE)
  fit2 <- rw_model(wineind, lambda = 0, biasadj = TRUE)
  expect_identical(is.na(fitted(fit2)), is.na(fitted(fit1)))
  expect_all_true(fitted(fit2)[-1] > fitted(fit1)[-1])
})

test_that("forecast.rw_model with biasadj", {
  fit1 <- rw_model(wineind, lambda = 0, biasadj = FALSE)
  fit2 <- rw_model(wineind, lambda = 0, biasadj = TRUE)
  expect_all_true(
    as.numeric(forecast(fit2)$mean) > as.numeric(forecast(fit1)$mean)
  )
  expect_identical(
    forecast(fit2)$mean,
    rwf(wineind, lambda = 0, biasadj = TRUE)$mean
  )
})

test_that("rwf(), naive() and snaive() keep series name with deprecated x argument", {
  expect_identical(rwf(x = USAccDeaths)$series, "USAccDeaths")
  expect_identical(naive(x = USAccDeaths)$series, "USAccDeaths")
  expect_identical(snaive(x = USAccDeaths)$series, "USAccDeaths")
})

test_that("residuals() of rw_model() returns response residuals on the original scale", {
  fit <- rw_model(AirPassengers, drift = TRUE, lambda = 0)
  expect_equal(residuals(fit), fit$residuals)
  expect_equal(
    residuals(fit, type = "response"),
    getResponse(fit) - fitted(fit)
  )
})
