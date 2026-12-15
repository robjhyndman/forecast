# A unit test for spline.R
test_that("Tests for splinef()", {
  fit <- spline_model(airmiles)
  expect_equal(fit$beta, 0.5591, tolerance = 1e-4)
  fc <- forecast(fit)
  expect_true(all(as.data.frame(fc) > 24000))
  expect_no_error(autoplot(fc))
  fit1 <- splinef(woolyrnq, lambda = 0.2, biasadj = FALSE)
  fit2 <- splinef(woolyrnq, lambda = 0.2, biasadj = TRUE)
  expect_false(identical(fit1$mean, fit2$mean))
  splinef(woolyrnq, method = "mle")
  splinef(WWWusage, method = "mle")
  expect_error(splinef(woolyrnq, level = 110))
  expect_error(splinef(woolyrnq, level = -10))
})

test_that("splinef() returns univariate time series", {
  expect_null(dim(splinef(uspop, h = 3)$mean))
  expect_null(dim(splinef(uspop, h = 3, lambda = 0)$mean))
  expect_s3_class(splinef(uspop, method = "mle")$fitted, "ts")
})

test_that("splinef() returns lambda as a component", {
  fc <- splinef(uspop, h = 3, lambda = 0)
  expect_equal(fc$lambda, 0, ignore_attr = TRUE)
  expect_null(attr(fc, "lambda"))
})

test_that("splinef() keeps series name", {
  expect_identical(splinef(airmiles)$series, "airmiles")
  expect_identical(splinef(x = airmiles)$series, "airmiles")
})

test_that("simulate.spline_model() works with future = FALSE", {
  fit <- spline_model(AirPassengers, lambda = 0)
  log_fit <- spline_model(log(AirPassengers))
  sim <- simulate(fit, nsim = 3, seed = 123, future = FALSE)
  expected <- exp(simulate(log_fit, nsim = 3, seed = 123, future = FALSE))
  expect_all_true(is.finite(sim))
  expect_equal(sim, expected)
})

test_that("residuals() returns three types of residuals for spline models", {
  for (lambda in list(NULL, 0)) {
    fit <- spline_model(uspop, lambda = lambda)
    fc <- forecast(fit, h = 3)
    expect_identical(residuals(fit), fit$residuals)
    expect_equal(residuals(fit, type = "response"), uspop - fit$onestepf)
    expect_equal(residuals(fit, type = "smooth"), uspop - fitted(fit))
    for (type in c("innovation", "response", "smooth")) {
      expect_identical(residuals(fc, type = type), residuals(fit, type = type))
    }
    # Response residuals are consistent with accuracy()
    expect_equal(
      sqrt(mean(residuals(fit, type = "response")^2, na.rm = TRUE)),
      accuracy(fit)[, "RMSE"],
      ignore_attr = TRUE
    )
  }
})

test_that("innovation residuals of spline models are not affected by a shift", {
  expect_equal(
    residuals(spline_model(Nile)),
    residuals(spline_model(Nile, lambda = 1)),
    tolerance = 1e-4
  )
})
