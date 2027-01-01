# A unit test for dshw function
test_that("Test dshw()", {
  # Test negative values and period1 and period2 not specified
  set.seed(345)
  expect_error(dshw(-10:10))
  expect_error(dshw(abs(rnorm(100))))
  # Test fits with period1 and period2 swapped
  set.seed(5555)
  t <- seq(0, 1, by = 0.1)
  x <- exp(sin(2 * pi * t) + cos(2 * pi * t * 4) + rnorm(length(t), 0, 0.1))
  fit1 <- dshw(x, period1 = 4, period2 = 2)$mean
  fit2 <- dshw(x, period1 = 2, period2 = 4)$mean
  expect_true(all(fit1 == fit2))
  # Test fits with lambda specified and armethod = FALSE
  y <- x + 1
  fit3 <- dshw(y, period1 = 2, period2 = 4, lambda = 2, biasadj = FALSE)
  fit4 <- dshw(y, period1 = 2, period2 = 4, lambda = 2, biasadj = TRUE)
  expect_false(identical(fit3$mean, fit4$mean))
  fit5 <- dshw(x, period1 = 2, period2 = 4, armethod = FALSE)
  # Test fits with inappropriate periods specified
  expect_error(dshw(x, period1 = 2, period2 = 2))
  expect_error(dshw(x, period1 = 2, period2 = 4.1))
})

test_that("dshw() reproduces an exact seasonal pattern", {
  y <- msts(rep(c(10, 20, 30, 10), 15), c(4, 20))
  fit <- dshw(y, alpha = 0.1, beta = 0.1, gamma = 0.1, omega = 0.1, phi = 0)
  expect_equal(fitted(fit), y)
  expect_equal(as.numeric(fit$mean), rep(c(10, 20, 30, 10), 10))
})

test_that("dshw() starts with the right trend", {
  y <- msts(100 + 0.5 * (1:200), c(4, 20))
  fit <- dshw(y, alpha = 0.1, beta = 0.1, gamma = 0.1, omega = 0.1, phi = 0)
  expect_equal(fit$model$b0, 0.5)
  expect_equal(fitted(fit), y)
  expect_equal(as.numeric(fit$mean), 100 + 0.5 * (201:240))
  # The seasonal pattern is not taken as trend
  y <- msts(rep(c(10, 20, 30, 40), 15), c(4, 20))
  fit <- dshw(y, alpha = 0.1, beta = 0.1, gamma = 0.1, omega = 0.1, phi = 0)
  expect_equal(fit$model$b0, 0)
  expect_equal(fitted(fit), y)
})

test_that("dshw() refit reuses lambda and biasadj unless supplied", {
  y <- msts(taylor[1:700], c(48, 336))
  fit <- dshw(y, lambda = 0, biasadj = TRUE)
  refit <- dshw(y, model = fit)
  expect_equal(refit$mean, fit$mean)
  expect_equal(refit$model$lambda, fit$model$lambda)
  refit <- dshw(y, model = fit, biasadj = FALSE)
  expect_identical(attr(refit$model$lambda, "biasadj"), FALSE)
  refit <- dshw(y, model = fit, lambda = 0.5)
  expect_equal(refit$model$lambda, 0.5, ignore_attr = TRUE)
})

test_that("dshw() checks the class of model", {
  expect_snapshot(error = TRUE, {
    dshw(taylor, model = ets(lh))
    dshw(taylor, model = ses(lh))
    dshw(taylor - mean(taylor), model = ets(lh))
  })
})
