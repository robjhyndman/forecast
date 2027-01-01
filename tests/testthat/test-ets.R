# A unit test for ets function
test_that("tests for some arguments in ets", {
  fit <- ets(wineind, model = "ZZM")
  comp <- paste0(fit$components[1:3], collapse = "")
  expect_identical(comp, "MAM")
})

test_that("tests for some arguments in ets", {
  fit <- ets(wineind, model = "MAM", alpha = 0.1611)
  expect_identical(as.numeric(fit$par["alpha"]), 0.1611)
})

test_that("refit ets model to new data", {
  fit <- ets(wineind, model = "MAM", alpha = 0.1611)
  parnames <- c("alpha", "beta", "gamma")
  par <- fit$par[parnames]
  expect_identical(
    ets(wineind, model = fit, alpha = 0.1611, use.initial.values = FALSE)$par[
      parnames
    ],
    par
  )
  expect_identical(
    ets(
      wineind,
      model = fit,
      alpha = 0.1611,
      beta = NA,
      use.initial.values = FALSE
    )$par[parnames],
    par
  )
  expect_identical(
    ets(
      wineind,
      model = fit,
      alpha = 0.1611,
      gamma = NA,
      use.initial.values = FALSE
    )$par[parnames],
    par
  )
  expect_identical(
    ets(
      wineind,
      model = fit,
      alpha = 0.1611,
      phi = NA,
      use.initial.values = FALSE
    )$par[parnames],
    par
  )
  expect_identical(
    ets(wineind, model = fit, alpha = 0.1611, use.initial.values = TRUE)$par,
    fit$par
  )
})

test_that("ets() refit with initial values keeps sigma2", {
  fit <- ets(USAccDeaths)
  refit <- ets(USAccDeaths, model = fit, use.initial.values = TRUE)
  expect_equal(refit$sigma2, fit$sigma2)
})

test_that("ets() refit keeps the bias adjustment of the model", {
  fit <- ets(AirPassengers, lambda = 0, biasadj = TRUE)
  refit <- ets(AirPassengers, model = fit, use.initial.values = TRUE)
  expect_equal(fitted(refit), fitted(fit))
  expect_equal(refit$lambda, fit$lambda)
  refit <- ets(
    AirPassengers,
    model = fit,
    biasadj = FALSE,
    use.initial.values = TRUE
  )
  expect_identical(attr(refit$lambda, "biasadj"), FALSE)
})

test_that("ets() uses the biasadj stored on a supplied lambda", {
  lambda <- structure(0, biasadj = TRUE)
  fit <- ets(AirPassengers, model = "ANA", lambda = lambda)
  expect_identical(attr(fit$lambda, "biasadj"), TRUE)
  fit <- ets(AirPassengers, model = "ANA", lambda = lambda, biasadj = FALSE)
  expect_identical(attr(fit$lambda, "biasadj"), FALSE)
})

test_that("class methods for ets work", {
  fit <- ets(wineind, model = "MAM", alpha = 0.1611)
  expect_output(print(summary(fit)), "Smoothing parameters")
  expect_length(coef(fit), 16L)
  expect_lt(abs(logLik(fit) + 1802.9586023), 1e-5)
  plot(fit)
})

test_that("test ets() for errors", {
  expect_warning(ets(taylor))
  fit1 <- ets(airmiles, lambda = 0.15, biasadj = FALSE)
  expect_gt(fit1$par["alpha"], 0.95)
  fit2 <- ets(airmiles, lambda = 0.15, biasadj = TRUE)
  expect_lt(fit2$par["beta"], 1e-3)
  expect_false(identical(fit1$fitted, fit2$fitted))
  expect_error(ets(taylor, model = "ZZA"))
})

test_that("ets() ignores seasonality for frequency greater than 24", {
  y <- ts(sin(1:100) + 10, frequency = 48)
  expect_snapshot(fit <- ets(y))
  expect_snapshot(ets(y, model = "ZZA"), error = TRUE)
})

test_that("ets() refit with initial values requires a matching seasonal period", {
  fit <- ets(USAccDeaths, model = "AAA")
  y <- sin(1:60) + 10
  expect_snapshot(
    ets(ts(y, frequency = 24), model = fit, use.initial.values = TRUE),
    error = TRUE
  )
  expect_snapshot(
    ets(ts(y, frequency = 4), model = fit, use.initial.values = TRUE),
    error = TRUE
  )
  expect_snapshot(
    ets(y, model = fit, use.initial.values = TRUE),
    error = TRUE
  )
})

test_that("ets() fits simple models to very short series", {
  fit <- ets(ts(c(3, 5, 4, 6, 7)))
  expect_s3_class(fit, "ets")
  expect_length(forecast(fit, h = 3)$mean, 3)

  expect_identical(
    ets(ts(c(3, 5, 4, 6, 7)), model = "AAN")$method,
    "ETS(A,A,N)"
  )

  y <- ts(c(10, 12, 9, 14, 11, 13, 10, 15), frequency = 4)
  expect_identical(ets(y, model = "AAA")$method, "ETS(A,A,A)")

  # Rounding error can put estimates on a boundary just outside it
  withr::local_seed(1)
  for (i in 1:100) {
    fit <- ets(y * (1 + rnorm(8, sd = 1e-6)), model = "AAA")
    expect_identical(fit$method, "ETS(A,A,A)")
    expect_gte(fit$par[["gamma"]], 0)
  }

  expect_snapshot(fit <- ets(ts(c(3, 5, 4, 6, 7)), damped = TRUE))
})

test_that("forecast.ets()", {
  fit <- ets(airmiles, lambda = 0.15, biasadj = TRUE)
  fcast1 <- forecast(fit, PI = FALSE)
  expect_true(is.null(fcast1$upper) && is.null(fcast1$lower))
  fcast1 <- forecast(fit, biasadj = FALSE)
  fcast2 <- forecast(fit, biasadj = TRUE)
  expect_false(identical(fcast1$mean, fcast2$mean))
  fcast <- forecast(fit, simulate = TRUE)
  expect_true(!is.null(fcast$upper) && !is.null(fcast$lower))
  expect_true(all(fcast$upper > fcast$lower))
})

test_that("forecast.ets() uses phi for damped multiplicative seasonal models", {
  fit <- ets(AirPassengers, "MAM", damped = TRUE, phi = 0.8)
  # Within one seasonal period the analytic mean equals the recursive point
  # forecast used by the simulation path
  recursive <- forecast(fit, h = 12, simulate = TRUE, npaths = 5)$mean
  expect_equal(forecast(fit, h = 12)$mean, recursive)
})

test_that("class1() gives the exact forecast mean and variance", {
  h <- 10
  phi <- 0.9
  out <- class1(
    h = h,
    last.state = c(100, 2, 1, -3, 4, -2),
    trendtype = "A",
    seasontype = "A",
    damped = TRUE,
    m = 4,
    sigma2 = 2,
    par = c(alpha = 0.3, beta = 0.1, gamma = 0.2, phi = phi)
  )
  j <- seq_len(h)
  phij <- cumsum(phi^j)
  cj <- 0.3 + 0.1 * phij + 0.2 * (j %% 4 == 0)
  expect_equal(out$mu, 100 + 2 * phij + rep_len(c(-2, 4, -3, 1), h))
  expect_equal(out$var, 2 * (1 + cumsum(c(0, cj[-h]^2))))
})

test_that("class3() uses phi in the forecast variance", {
  out <- class3(
    h = 4,
    last.state = c(100, 2, 1.1, 0.9),
    trendtype = "A",
    damped = TRUE,
    m = 2,
    sigma2 = 0.01,
    par = c(alpha = 0.5, beta = 0.1, gamma = 0.1, phi = 0.8)
  )
  expect_equal(out$mu, c(91.44, 113.168, 93.57248736, 115.268400192))
  expect_equal(
    out$var,
    c(83.612736, 170.507496977664, 163.890150274293, 310.920875239663)
  )
})

test_that("ets() checks the class of model", {
  expect_snapshot(error = TRUE, {
    ets(lh, model = Arima(lh))
    ets(lh, model = ses(lh))
    ets(lh, model = c("ANN", "AAN"))
    ets(lh, model = NA_character_)
    ets(lh, model = "ANNX")
    ets(cbind(lh, lh), model = Arima(lh))
  })
})

test_that("admissible() agrees with the roots of the characteristic equation", {
  # Largest root, after removing the root at 1 when there is no trend
  max_root <- function(alpha, beta, gamma, phi, m) {
    p <- if (is.null(beta)) {
      c(alpha + gamma - 1, rep(alpha, m - 1), 1)
    } else {
      theta <- alpha + beta - alpha * phi
      c(
        phi * (1 - alpha - gamma),
        theta + gamma - 1,
        rep(theta, m - 2),
        alpha + beta - phi,
        1
      )
    }
    max(Mod(polyroot(p)))
  }
  grid <- expand.grid(
    alpha = seq(0.05, 1.45, by = 0.2),
    gamma = seq(0.05, 1.45, by = 0.2),
    m = c(2, 4, 7, 12, 24)
  )
  trends <- list(
    list(beta = NULL, phi = 1),
    list(beta = 0.1, phi = 1),
    list(beta = 0.1, phi = 0.9)
  )
  for (tr in trends) {
    root <- mapply(
      \(alpha, gamma, m) max_root(alpha, tr$beta, gamma, tr$phi, m),
      grid$alpha,
      grid$gamma,
      grid$m
    )
    ok <- mapply(
      \(alpha, gamma, m) admissible(alpha, tr$beta, gamma, tr$phi, m),
      grid$alpha,
      grid$gamma,
      grid$m
    )
    clear <- abs(root - 1) > 1e-8
    expect_true(any(ok) && !all(ok))
    expect_identical(ok[clear], root[clear] < 1)
  }

  # Close to the boundary
  for (m in c(4, 7, 12)) {
    edge <- uniroot(
      \(alpha) max_root(alpha, 0.1, 0.5, 0.9, m) - 1,
      c(0.5, 2),
      tol = 1e-12
    )$root
    expect_true(admissible(edge - 1e-6, 0.1, 0.5, 0.9, m))
    expect_false(admissible(edge + 1e-6, 0.1, 0.5, 0.9, m))
  }
})

test_that("ets() with admissible bounds fits seasonal models without a trend", {
  # Rounding error in the root at 1 used to reject the quarterly starting values
  expect_true(admissible(5e-5, NULL, 5e-5, NULL, 4))
  for (model in c("ANA", "MNM")) {
    fit <- ets(UKgas, model = model, bounds = "admissible")
    expect_identical(paste(fit$components[1:3], collapse = ""), model)
    expect_true(is.finite(fit$loglik))
  }
})

test_that("ets() uses nmse only for the amse criterion", {
  fit_lik1 <- ets(USAccDeaths, model = "ANA", nmse = 1)
  fit_lik3 <- ets(USAccDeaths, model = "ANA", nmse = 3)
  expect_identical(fit_lik1$par, fit_lik3$par)
  fit_amse1 <- ets(USAccDeaths, model = "ANA", opt.crit = "amse", nmse = 1)
  fit_amse3 <- ets(USAccDeaths, model = "ANA", opt.crit = "amse", nmse = 3)
  expect_gt(max(abs(fit_amse1$par - fit_amse3$par)), 1e-6)
})
