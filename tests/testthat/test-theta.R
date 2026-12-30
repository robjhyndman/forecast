test_that("theta_model fits non-seasonal data", {
  fit <- theta_model(Nile)
  expect_s3_class(fit, "theta_model")
  expect_s3_class(fit, "fc_model")
  expect_length(fit$fitted, length(Nile))
  expect_length(fit$residuals, length(Nile))
  expect_null(fit$seas_component)
  expect_null(fit$lambda)
  expect_true(is.numeric(fit$alpha))
  expect_true(is.numeric(fit$drift))
  expect_true(is.numeric(fit$sigma2))
  expect_output(print(fit), "Theta model")
})

test_that("theta_model fits seasonal data", {
  fit <- theta_model(USAccDeaths)
  expect_s3_class(fit, "theta_model")
  expect_false(is.null(fit$seas_component))
  expect_length(fit$seas_component, frequency(USAccDeaths))
  expect_output(print(fit), "Deseasonalized")
})

test_that("theta_model with additive decomposition", {
  fit_mult <- theta_model(USAccDeaths, type = "multiplicative")
  fit_add <- theta_model(USAccDeaths, type = "additive")
  expect_false(is.null(fit_mult$seas_component))
  expect_false(is.null(fit_add$seas_component))
  expect_equal(fit_mult$type, "multiplicative")
  expect_equal(fit_add$type, "additive")
  expect_false(identical(fit_mult$fitted, fit_add$fitted))
  expect_equal(sum(fit_add$seas_component), 0, tolerance = 1e-6)
  expect_equal(mean(fit_mult$seas_component), 1, tolerance = 1e-6)
})

test_that("forecast.theta_model with additive decomposition", {
  fit <- theta_model(USAccDeaths, type = "additive")
  fc <- forecast(fit, h = 12)
  expect_s3_class(fc, "forecast")
  expect_length(fc$mean, 12)
})

test_that("theta_model with lambda", {
  fit <- theta_model(Nile, lambda = 0)
  expect_equal(fit$lambda, 0, ignore_attr = TRUE)
  fit2 <- theta_model(Nile, lambda = "auto")
  expect_true(is.numeric(fit2$lambda))
})

test_that("theta_model with biasadj", {
  fit1 <- theta_model(Nile, lambda = 0, biasadj = FALSE)
  fit2 <- theta_model(Nile, lambda = 0, biasadj = TRUE)
  expect_false(identical(fit1$fitted, fit2$fitted))
  y_na <- Nile
  y_na[50] <- NA
  fit_na <- suppressWarnings(theta_model(y_na, lambda = 0, biasadj = TRUE))
  expect_identical(which(is.na(fitted(fit_na))), integer())
})

test_that("forecast.theta_model and thetaf with biasadj", {
  fit1 <- theta_model(Nile, lambda = 0, biasadj = FALSE)
  fit2 <- theta_model(Nile, lambda = 0, biasadj = TRUE)
  fc1 <- forecast(fit1)
  fc2 <- forecast(fit2)
  expect_all_true(as.numeric(fc2$mean) > as.numeric(fc1$mean))
  expect_identical(fc2$lower, fc1$lower)
  expect_identical(forecast(fit1, biasadj = TRUE)$mean, fc2$mean)
  expect_identical(thetaf(Nile, lambda = 0, biasadj = TRUE)$mean, fc2$mean)
})

test_that("forecast.theta_model non-seasonal", {
  fit <- theta_model(Nile)
  fc <- forecast(fit, h = 10)
  expect_s3_class(fc, "forecast")
  expect_length(fc$mean, 10)
  expect_equal(NCOL(fc$lower), 2)
  expect_equal(NCOL(fc$upper), 2)
  expect_equal(fc$level, c(80, 95))
  expect_identical(fc$x, Nile)
})

test_that("forecast.theta_model labels the intervals by level", {
  fc <- forecast(theta_model(Nile), h = 3)
  expect_identical(colnames(fc$lower), c("80%", "95%"))
  expect_identical(colnames(fc$upper), c("80%", "95%"))
  expect_identical(forecast(theta_model(Nile), h = 3, level = c(95, 80)), fc)
})

test_that("forecast.theta_model ignores additional arguments", {
  fit <- theta_model(Nile)
  expect_identical(forecast(fit, h = 3, PI = FALSE), forecast(fit, h = 3))
})

test_that("theta_model stores a numeric vector as a time series", {
  fit <- theta_model(as.numeric(Nile))
  expect_s3_class(fit$y, "ts")
  expect_s3_class(forecast(fit, h = 3)$x, "ts")
})

test_that("forecast.theta_model seasonal", {
  fit <- theta_model(USAccDeaths)
  fc <- forecast(fit, h = 24)
  expect_length(fc$mean, 24)
  expect_equal(frequency(fc$mean), 12)
})

test_that("forecast.theta_model with fan", {
  fit <- theta_model(Nile)
  fc <- forecast(fit, fan = TRUE)
  expect_length(fc$level, 17)
  expect_equal(NCOL(fc$lower), 17)
})

test_that("forecast.theta_model with lambda", {
  fit <- theta_model(Nile, lambda = 0)
  fc <- forecast(fit, h = 5)
  expect_true(all(fc$mean > 0))
  expect_true(all(fc$lower > 0))
})

test_that("forecast.theta_model default h", {
  fit_ns <- theta_model(Nile)
  fc_ns <- forecast(fit_ns)
  expect_length(fc_ns$mean, 10)
  fit_s <- theta_model(USAccDeaths)
  fc_s <- forecast(fit_s)
  expect_length(fc_s$mean, 24)
})

test_that("thetaf shortcut", {
  fc <- thetaf(Nile, h = 5)
  expect_s3_class(fc, "forecast")
  expect_length(fc$mean, 5)
})

test_that("thetaf with lambda", {
  fc <- thetaf(Nile, h = 5, lambda = 0)
  expect_true(all(fc$mean > 0))
})

test_that("thetaf seasonal", {
  fc <- thetaf(USAccDeaths, h = 12)
  expect_length(fc$mean, 12)
  expect_equal(frequency(fc$mean), 12)
})

test_that("theta_model scales uncertainty by multiplicative seasonality", {
  # Issue #1357
  half_width <- function(fc) as.numeric(fc$upper - fc$lower) / 2
  se <- function(fit) sqrt(fit$sigma2 * (1 + 0:11 * fit$alpha^2))
  fit <- theta_model(USAccDeaths)
  fc <- forecast(fit, h = 12, level = 95)
  expect_equal(
    half_width(fc),
    qnorm(0.975) * se(fit) * as.numeric(fit$seas_component)
  )
  fit <- theta_model(USAccDeaths, type = "additive")
  fc <- forecast(fit, h = 12, level = 95)
  expect_equal(half_width(fc), qnorm(0.975) * se(fit))

  # Bias adjustment uses the variance on the seasonal scale
  fit1 <- theta_model(USAccDeaths, lambda = 0)
  fit2 <- theta_model(USAccDeaths, lambda = 0, biasadj = TRUE)
  adj <- as.numeric(fitted(fit2) / fitted(fit1) - 1)
  seas <- rep(as.numeric(fit1$seas_component), 6)
  expect_equal(adj / adj[1], (seas / seas[1])^2)
})

test_that("forecast.theta_model limits are ordered with negative seasonal indexes", {
  set.seed(1)
  y <- ts(exp(rep(c(-1, 1, 3, 1), 20) + rnorm(80, 0, 0.05)), frequency = 4)
  fit <- theta_model(y, lambda = 0)
  expect_lt(min(fit$seas_component), 0)
  fc <- forecast(fit, h = 8)
  expect_true(all(fc$lower < fc$upper))
})
