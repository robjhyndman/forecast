test_that("residuals() methods for specific models take precedence over fc_model", {
  fit <- Arima(lynx, order = c(1, 0, 0), lambda = 0.5)
  expect_identical(tail(class(fit), 1), "fc_model")
  expect_equal(
    residuals(fit, type = "regression"),
    BoxCox(lynx, 0.5) - coef(fit)["intercept"],
    ignore_attr = TRUE
  )
})

test_that("residuals() works for models saved by v9.0.0 to v9.1.0", {
  y <- window(AirPassengers, start = 1957)
  fits <- list(
    Arima = Arima(y, order = c(1, 0, 0), lambda = 0),
    arfima = arfima(y, lambda = 0),
    bats = bats(y, lambda = 0, use.parallel = FALSE),
    ets = ets(y, lambda = 0),
    rw = rw_model(y, lambda = 0),
    stlm = stlm(y, lambda = 0)
  )
  for (model in names(fits)) {
    fit <- fits[[model]]
    # These had "fc_model" first
    old <- fit
    class(old) <- c("fc_model", setdiff(class(fit), "fc_model"))
    expect_identical(residuals(old), residuals(fit), info = model)
    expect_identical(
      residuals(old, type = "response"),
      residuals(fit, type = "response"),
      info = model
    )
  }
  old <- fits$Arima
  class(old) <- c("fc_model", setdiff(class(old), "fc_model"))
  expect_identical(
    residuals(old, type = "regression"),
    residuals(fits$Arima, type = "regression")
  )
})
