test_that("non-numeric alpha errors", {
  expect_snapshot(ses(WWWusage, initial = "simple", alpha = TRUE), error = TRUE)
})

test_that("simple initialization with biasadj handles missing values", {
  y <- AirPassengers
  y[20] <- NA
  fit <- hw(y, initial = "simple", lambda = 0.2, biasadj = TRUE)
  expect_false(anyNA(fitted(fit)))
})

test_that("simple initialization uses the ets form of beta", {
  fc <- holt(
    WWWusage,
    h = 8,
    level = 95,
    initial = "simple",
    alpha = 0.8,
    beta = 0.24
  )
  hw <- HoltWinters(WWWusage, alpha = 0.8, beta = 0.3, gamma = FALSE)
  hwfc <- predict(hw, 8, prediction.interval = TRUE)
  expect_equal(fc$model$par[["beta"]], 0.24)
  expect_equal(as.numeric(fc$mean), as.numeric(hwfc[, "fit"]))
  width <- as.numeric(fc$upper - fc$mean)
  hwwidth <- as.numeric(hwfc[, "upr"] - hwfc[, "fit"])
  expect_equal(width / width[1], hwwidth / hwwidth[1])

  # ets recursions reproduce the states
  fits <- list(
    fc$model,
    holt(WWWusage, initial = "simple", exponential = TRUE)$model,
    hw(USAccDeaths, initial = "simple")$model,
    hw(USAccDeaths, initial = "simple", seasonal = "multiplicative")$model
  )
  for (fit in fits) {
    refit <- ets(fit$x, model = fit, use.initial.values = TRUE)
    expect_equal(refit$states, fit$states)
  }
})

test_that("ets() uses the ets form of beta for very short series", {
  y <- ts(c(10, 12, 11, 15, 14, 18, 17, 21))
  fit <- ets(y, "AAN", alpha = 0.5, beta = 0.2, damped = FALSE)
  expect_equal(fit$par[["beta"]], 0.2)
  expect_equal(
    as.numeric(diff(fit$states[, "b"])),
    0.2 * as.numeric(residuals(fit))
  )
  refit <- suppressMessages(ets(y, model = fit))
  expect_equal(refit$par, fit$par)
  fit <- ets(y, "AAN", beta = 0.2, damped = FALSE)
  expect_equal(fit$par[["beta"]], 0.2)
})

test_that("simple initialization requires beta <= alpha", {
  expect_error(
    holt(WWWusage, initial = "simple", alpha = 0.2, beta = 0.5),
    "must not be greater than"
  )
  fit <- holt(WWWusage, initial = "simple", beta = 0.5)$model
  expect_equal(fit$par[["beta"]], 0.5)
  expect_gte(fit$par[["alpha"]], 0.5)
})
