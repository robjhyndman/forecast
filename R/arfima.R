# Remove missing values from end points
na.ends <- function(x) {
  tspx <- tsp(x)
  # Strip initial and final missing values
  nonmiss <- which(!is.na(x), useNames = FALSE)
  if (length(nonmiss) == 0) {
    stop("No non-missing data.")
  }
  j <- nonmiss[1]
  k <- nonmiss[length(nonmiss)]
  x <- x[j:k]
  if (!is.null(tspx)) {
    x <- ts(x, start = tspx[1] + (j - 1) / tspx[3], frequency = tspx[3])
  }
  x
}

# Add back missing values at ends
# x is original series. y is the series with NAs removed at ends.
# returns y with the nas put back at beginning but not end.
undo.na.ends <- function(x, y) {
  n <- length(x)
  nonmiss <- which(!is.na(x), useNames = FALSE)
  j <- nonmiss[1]
  k <- nonmiss[length(nonmiss)]
  if (j > 1) {
    y <- c(rep(NA_real_, j - 1), y)
  }
  if (k < n) {
    y <- c(y, rep(NA_real_, n - k))
  }
  tspx <- tsp(x)
  if (!is.null(tspx)) {
    tsp(y) <- tsp(x)
  }
  y
}

## Undifference
unfracdiff <- function(x, y, n, h, d) {
  bin.c <- (-1)^(0:(n + h)) * choose(d, (0:(n + h)))
  b <- numeric(n)
  xnew <- LHS <- numeric(h)
  RHS <- cumsum(y)
  bs <- cumsum(bin.c[seq_len(h)])
  b <- bin.c[(1:n) + 1]
  xnew[1] <- RHS[1] <- y[1] - sum(b * rev(x))
  if (h > 1) {
    for (k in 2:h) {
      b <- b + bin.c[(1:n) + k]
      RHS[k] <- RHS[k] - sum(b * rev(x))
      LHS[k] <- sum(rev(xnew[1:(k - 1)]) * bs[2:k])
      xnew[k] <- RHS[k] - LHS[k]
    }
  }
  tspx <- tsp(x) %||% c(1, length(x), 1)
  ts(xnew, frequency = tspx[3], start = tspx[2] + 1 / tspx[3])
}

## Automatic ARFIMA modelling
## Will return Arima object if d < 0.01 to prevent estimation problems

#' Fit a fractionally differenced ARFIMA model
#'
#' An ARFIMA(p,d,q) model is selected and estimated automatically using the
#' Hyndman-Khandakar (2008) algorithm to select p and q and the Haslett and
#' Raftery (1989) algorithm to estimate the parameters including d.
#'
#' This function combines [fracdiff::fracdiff()] and
#' [auto.arima()] to automatically select and estimate an ARFIMA
#' model. The fractional differencing parameter is chosen first assuming an
#' ARFIMA(2,d,0) model. Then the data are fractionally differenced using the
#' estimated d and an ARMA model is selected for the resulting time series
#' using [auto.arima()]. Finally, the full ARFIMA(p,d,q) model is
#' re-estimated using [fracdiff::fracdiff()]. If `estim = "mle"`,
#' the ARMA coefficients are refined using [stats::arima()].
#'
#' @inheritParams Arima
#' @param drange Allowable values of d to be considered. Default of
#' `c(0, 0.5)` ensures a stationary model is returned. If the estimated AR
#' part is not stationary, the stationary ARMA model selected by
#' [auto.arima()] is returned instead, with a warning.
#' @param estim If `estim = "ls"`, then the ARMA parameters are calculated
#' using the Haslett-Raftery algorithm. If `estim = "mle"`, then the ARMA
#' parameters are calculated using full MLE via the [stats::arima()] function.
#' @param model Output from a previous call to `arfima`. If model is
#' passed, this same model is fitted to y without re-estimating any parameters.
#' @param ... Other arguments passed to [auto.arima()] when selecting p and q.
#'
#' @return A list object of S3 class `fracdiff`, which is described in
#' the [fracdiff::fracdiff()] documentation. A few additional objects
#' are added to the list including `x` (the original time series), and the
#' `residuals` and `fitted` values.
#'
#' @export
#'
#' @author Rob J Hyndman and Farah Yasmeen
#' @seealso [fracdiff::fracdiff()], [auto.arima()], [forecast.fracdiff()].
#' @references J. Haslett and A. E. Raftery (1989) Space-time Modelling with
#' Long-memory Dependence: Assessing Ireland's Wind Power Resource (with
#' discussion); \emph{Applied Statistics} \bold{38}, 1-50.
#'
#' Hyndman, R.J. and Khandakar, Y. (2008) "Automatic time series forecasting:
#' The forecast package for R", \emph{Journal of Statistical Software},
#' \bold{27}(3), 1-22.
#' @keywords ts
#' @examples
#' library(fracdiff)
#' x <- fracdiff.sim(100, ma = -0.4, d = 0.3)$series
#' fit <- arfima(x)
#' tsdisplay(residuals(fit))
arfima <- function(
  y,
  drange = c(0, 0.5),
  estim = c("mle", "ls"),
  model = NULL,
  lambda = NULL,
  biasadj = NULL,
  xreg = NULL,
  x = y,
  ...
) {
  estim <- match.arg(estim)
  seriesname <- if (missing(x)) {
    deparse1(substitute(y))
  } else {
    deparse1(substitute(x))
  }

  if (!is.null(model) && !inherits(model, "ARFIMA")) {
    stop("`model` must be the output of a previous call to `arfima()`.")
  }
  if (!is.null(model) && is.null(lambda)) {
    lambda <- model$lambda
  }
  biasadj <- biasadj %||% attr(lambda, "biasadj") %||% FALSE

  orig.x <- x
  if (!is.null(lambda)) {
    x <- BoxCox(x, lambda)
    lambda <- attr(x, "lambda")
    attr(lambda, "biasadj") <- biasadj
  }

  # Re-fit arfima model
  if (!is.null(model)) {
    fit <- model
    xx <- na.ends(x)
    armafit <- arima(
      fracdiff::diffseries(xx - mean(xx), d = fit$d),
      order = c(length(fit$ar), 0, length(fit$ma)),
      include.mean = FALSE,
      fixed = c(fit$ar, -fit$ma)
    )
    fit$residuals <- residuals(armafit)
  } else {
    # Estimate model
    # Strip initial and final missing values
    xx <- na.ends(x)

    # Remove mean
    meanx <- mean(xx)
    xx <- xx - meanx

    # Choose differencing parameter with AR(2) proxy to handle correlations
    suppressWarnings(fit <- fracdiff::fracdiff(xx, nar = 2, drange = drange))

    # Choose p and q
    d <- fit$d
    y <- fracdiff::diffseries(xx, d = d)
    armafit <- fit <- auto.arima(
      y,
      max.P = 0,
      max.Q = 0,
      stationary = TRUE,
      xreg = xreg,
      allowmean = FALSE,
      ...
    )

    # Refit model using fracdiff
    suppressWarnings(
      fit <- fracdiff::fracdiff(
        xx,
        nar = fit$arma[1],
        nma = fit$arma[2],
        drange = drange
      )
    )

    # Refine parameters with MLE
    mle.failed <- FALSE
    if (estim == "mle") {
      y <- fracdiff::diffseries(xx, d = fit$d)
      p <- length(fit$ar)
      q <- length(fit$ma)
      fit2 <- try(Arima(
        y,
        order = c(p, 0, q),
        include.mean = FALSE,
        xreg = xreg
      ), silent = TRUE)
      if (inherits(fit2, "try-error")) {
        fit2 <- try(Arima(
          y,
          order = c(p, 0, q),
          include.mean = FALSE,
          method = "ML",
          xreg = xreg
        ), silent = TRUE)
      }
      if (!inherits(fit2, "try-error")) {
        if (p > 0) {
          fit$ar <- fit2$coef[1:p]
        }
        if (q > 0) {
          fit$ma <- -fit2$coef[p + (1:q)]
        }
        fit$residuals <- fit2$residuals
      } else {
        mle.failed <- TRUE
      }
    }

    # Neither fracdiff() nor the MLE failure fallback constrains the AR part
    # to be stationary. If it is not, return the stationary ARMA model
    # selected by auto.arima() along with the d used to select it.
    if (length(fit$ar) > 0L && min(Mod(polyroot(c(1, -fit$ar)))) <= 1) {
      warning(
        "Estimated AR part is not stationary, ",
        "returning the ARMA model selected by `auto.arima()` with d = ",
        format(d, digits = 3),
        "."
      )
      p <- armafit$arma[1]
      q <- armafit$arma[2]
      fit$d <- d
      fit$ar <- armafit$coef[seq_len(p)]
      fit$ma <- -armafit$coef[p + seq_len(q)]
      fit$sigma <- sqrt(armafit$sigma2)
      fit$residuals <- armafit$residuals
    } else if (mle.failed) {
      warning("MLE estimation failed, returning LS estimates.")
    }
  }

  # Add things to model that will be needed by forecast.fracdiff
  fit$x <- orig.x
  fit$residuals <- undo.na.ends(x, residuals(fit))
  fit$fitted <- x - fit$residuals
  if (!is.null(lambda)) {
    fit$fitted <- InvBoxCox(
      fit$fitted,
      lambda,
      biasadj,
      var(fit$residuals, na.rm = TRUE)
    )
  }
  fit$lambda <- lambda
  fit$call <- match.call()
  fit$series <- seriesname
  fit <- structure(fit, class = c("ARFIMA", "fracdiff", "fc_model"))
  fit
}

# Forecast the output of fracdiff() or arfima()

#' @rdname forecast.Arima
#' @export
forecast.fracdiff <- function(
  object,
  h = 10,
  level = c(80, 95),
  fan = FALSE,
  simulate = FALSE,
  bootstrap = FALSE,
  innov = NULL,
  npaths = 5000,
  lambda = object$lambda,
  biasadj = attr(lambda, "biasadj"),
  ...
) {
  biasadj <- biasadj %||% FALSE
  if (!is_count(h)) {
    stop("`h` must be a positive integer.")
  }
  h <- as.integer(h)
  # Extract data
  x <- object$x <- getResponse(object)
  m <- frequency(x)
  endx <- tsp(x)[2]
  if (is.null(x)) {
    stop("Can't find the original time series.")
  }
  if (!is.null(lambda)) {
    x <- BoxCox(x, lambda)
    lambda <- attr(x, "lambda")
    attr(lambda, "biasadj") <- biasadj
  }
  xx <- na.ends(x)
  n <- length(xx)
  meanx <- mean(xx)
  xx <- xx - meanx

  # Construct ARMA part of model and forecast with it
  y <- fracdiff::diffseries(xx, d = object$d)
  fit <- Arima(
    y,
    order = c(length(object$ar), 0, length(object$ma)),
    include.mean = FALSE,
    fixed = c(object$ar, -object$ma)
  )
  fcast.y <- forecast(fit, h = h, level = level)
  # Undifference
  fcast.x <- unfracdiff(xx, fcast.y$mean, n, h, object$d)
  # Binomial coefficient for expansion of d
  bin.c <- (-1)^(0:(n + h)) * choose(object$d, (0:(n + h)))

  # Extract stuff from ARMA model
  p <- fit$arma[1]
  q <- fit$arma[2]
  phi <- theta <- numeric(h)
  if (p > 0) {
    phi[seq_len(p)] <- fit$coef[seq_len(p)]
  }
  if (q > 0) {
    theta[seq_len(q)] <- fit$coef[p + seq_len(q)]
  }
  # Calculate psi weights
  new.phi <- psi <- numeric(h)
  psi[1] <- new.phi[1] <- 1
  if (h > 1) {
    new.phi[2L:h] <- -bin.c[2L:h]
    for (i in 2L:h) {
      j <- seq_len(i - 1)
      if (p > 0) {
        new.phi[i] <- sum(phi[j] * bin.c[rev(j)]) - bin.c[i]
      }
      psi[i] <- sum(new.phi[2L:i] * rev(psi[j])) + theta[i - 1]
    }
  }

  # Compute forecast variances
  fse <- sqrt(cumsum(psi^2) * fit$sigma2)
  # Compute prediction intervals
  level <- get_conf_level(level, fan)
  if (simulate || bootstrap) {
    # Compute prediction intervals using simulations
    hilo <- simulate_forecast(
      object = object,
      h = h,
      level = level,
      npaths = npaths,
      bootstrap = bootstrap,
      innov = innov,
      lambda = lambda,
      ...
    )
    lower <- hilo$lower
    upper <- hilo$upper
  } else {
    # Compute prediction intervals using normal approximation
    hilo <- normal_intervals(fcast.x + meanx, fse, level)
    lower <- ts(hilo$lower, start = endx + 1 / m, frequency = m)
    upper <- ts(hilo$upper, start = endx + 1 / m, frequency = m)
  }
  res <- undo.na.ends(x, residuals(fit))
  fits <- x - res
  mean.fcast <- ts(
    fcast.x + meanx,
    start = endx + 1 / m,
    frequency = m
  )
  if (!is.null(lambda)) {
    x <- InvBoxCox(x, lambda)
    fits <- InvBoxCox(fits, lambda, biasadj, var(res, na.rm = TRUE))
    mean.fcast <- InvBoxCox(
      mean.fcast,
      lambda = lambda,
      biasadj = biasadj,
      fvar = fse^2
    )
    if (!bootstrap && !simulate) {
      # Bootstrap intervals are already backtransformed
      lower <- InvBoxCox(lower, lambda)
      upper <- InvBoxCox(upper, lambda)
    }
  }

  seriesname <- object$series %||% deparse1(object$call$x)
  structure(
    list(
      x = x,
      mean = mean.fcast,
      upper = upper,
      lower = lower,
      level = level,
      method = paste0("ARFIMA(", p, ",", round(object$d, 2), ",", q, ")"),
      model = object,
      series = seriesname,
      residuals = res,
      fitted = fits
    ),
    class = "forecast"
  )
}

# Fitted values from arfima()

#' @rdname fitted.Arima
#' @export
fitted.ARFIMA <- function(object, h = 1, ...) {
  if (!is.null(object$fitted)) {
    # Object produced by arfima()
    if (h == 1) {
      return(object$fitted)
    } else {
      return(hfitted(object = object, h = h, FUN = "arfima", ...))
    }
  } else {
    if (h != 1) {
      warning(
        "Multi-step fits are not supported for models produced by `fracdiff()`, returning one-step fits (`h = 1`)."
      )
    }
    x <- getResponse(object)
    return(x - residuals(object))
  }
}
