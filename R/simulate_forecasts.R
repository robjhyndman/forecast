# Compute prediction intervals using simulations
simulate_forecast <- function(
  object,
  h,
  level = 80,
  npaths = 1000,
  bootstrap = FALSE,
  innov = NULL,
  lambda = NULL,
  ...
) {
  if (!is.null(innov)) {
    if (length(innov) != h * npaths) {
      stop("`innov` must have `h * npaths` values.")
    }
    innov <- matrix(innov, nrow = h, ncol = npaths)
    if (bootstrap) {
      warning("`bootstrap` is ignored when `innov` is supplied.")
    }
    bootstrap <- FALSE
  }
  if (inherits(object, "Arima")) {
    sim <- simulate_arima_paths(
      object,
      h = h,
      npaths = npaths,
      bootstrap = bootstrap,
      innov = innov,
      lambda = lambda,
      ...
    )
  } else {
    sim <- matrix(NA_real_, nrow = npaths, ncol = h)
    for (i in seq_len(npaths)) {
      sim[i, ] <- simulate(
        object,
        nsim = h,
        bootstrap = bootstrap,
        lambda = lambda,
        innov = if (is.null(innov)) NULL else innov[, i],
        future = TRUE,
        ...
      )
    }
  }
  lower <- apply(sim, 2, quantile, 0.5 - level / 200, type = 8)
  upper <- apply(sim, 2, quantile, 0.5 + level / 200, type = 8)
  if (length(level) > 1L) {
    lower <- t(lower)
    upper <- t(upper)
  } else {
    lower <- matrix(lower, ncol = 1)
    upper <- matrix(upper, ncol = 1)
  }
  colnames(lower) <- colnames(upper) <- paste0(level, "%")
  y <- getResponse(object)
  tspy <- tsp(y) %||% c(1, length(y), 1)
  m <- tspy[3]
  lower <- ts(lower, start = tspy[2] + 1 / m, frequency = m)
  upper <- ts(upper, start = tspy[2] + 1 / m, frequency = m)
  list(lower = lower, upper = upper)
}

# Simulate future sample paths of an ARIMA model, one per row.
# Each path is the path without innovations plus the innovations weighted by the
# psi weights of the model, so simulate() is only needed once.
simulate_arima_paths <- function(
  object,
  h,
  npaths,
  bootstrap,
  innov,
  lambda,
  ...
) {
  if (bootstrap) {
    res <- na.omit(c(residuals(object)) - mean(residuals(object), na.rm = TRUE))
    innov <- sample(res, h * npaths, replace = TRUE)
  } else if (is.null(innov)) {
    innov <- rnorm(h * npaths, 0, sqrt(object$sigma2))
  }
  innov <- matrix(innov, nrow = h, ncol = npaths)

  # Work on the transformed scale, where the model is linear
  object$x <- getResponse(object)
  if (!is.null(lambda)) {
    object$x <- BoxCox(object$x, lambda)
    lambda <- attr(object$x, "lambda")
  }
  centre <- simulate(
    object,
    innov = numeric(h),
    lambda = NULL,
    future = TRUE,
    ...
  )

  # Psi weights of the ARMA part, followed by undifferencing
  psi <- stats::ARMAtoMA(object$model$phi, object$model$theta, h)
  psi <- c(1, psi)[seq_len(h)]
  m <- object$arma[5]
  d <- object$arma[6]
  D <- object$arma[7]
  if (d > 0) {
    psi <- diffinv(psi, differences = d)[-seq_len(d)]
  }
  if (D > 0) {
    psi <- diffinv(psi, lag = m, differences = D)[-seq_len(D * m)]
  }
  psi.matrix <- matrix(0, nrow = h, ncol = h)
  psi.matrix[lower.tri(psi.matrix, diag = TRUE)] <- psi[sequence(h:1)]

  sim <- c(centre) + psi.matrix %*% innov
  if (!is.null(lambda)) {
    sim <- InvBoxCox(sim, lambda)
  }
  t(sim)
}
