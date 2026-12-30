#' Residuals for various time series models
#'
#' Returns time series of residuals from a fitted model.
#'
#' Innovation residuals correspond to the white noise process that drives the
#' evolution of the time series model. Response residuals are the difference
#' between the observations and the fitted values (equivalent to `h`-step
#' forecasts). For functions with no `h` argument, `h = 1`. For
#' homoscedastic models, the innovation residuals and the response residuals
#' for `h = 1` are identical. Regression residuals are available for
#' regression models with ARIMA errors, and are equal to the original data
#' minus the effect of the regression variables. If there are no regression
#' variables, the errors will be identical to the original series (possibly
#' adjusted to have zero mean). `arima.errors` is a deprecated function
#' which is identical to `residuals.Arima(object, type="regression")`.
#' For `nnetar` objects, the fitted values are averaged over the fitted neural
#' networks before the residuals are computed.
#'
#' For `spline_model` objects, and forecasts from them, the fitted values are
#' from a smoothing spline that uses all observations, rather than one-step
#' forecasts. So the response residuals are the observations minus the one-step
#' forecasts, and the smooth residuals are the observations minus the fitted
#' values. The innovation residuals are the one-step forecast errors (on the
#' transformed scale if `lambda` is used), scaled to have constant variance.
#'
#' @param object An object containing a time series model of class `ar`,
#' `Arima` or `tslm`, or any model of class `fc_model` (such as those returned
#' by [ets()], [tbats()], [nnetar()], [mean_model()] or [rw_model()]).
#' If `object` is of class `forecast`, then the function will return
#' `object$residuals` if it exists, otherwise it returns the differences between
#' the observations and their fitted values.
#' @param type Type of residual. The `innovation` residuals are estimates of the innovations in the model; these should look like white noise for a well-fitted model. The `response` residuals are equal to the observation minus its fitted value. For many models, `innovation` and `response` residuals will be identical, but not if there has been a transformation used, or for an ETS model with multiplicative errors. A `regression` residual from a dynamic regression model (`residuals.Arima`) is equal to the response variable minus the linear combination of predictors. A `smooth` residual from a spline model (`residuals.spline_model`) is equal to the observation minus the smoothing spline. A `deviance` residual from a `tslm` model is the innovation residual multiplied by the square root of its weight, if weights were used.
#' @param h If `type = "response"`, then the fitted values are computed for
#' `h`-step forecasts.
#' @param ... Other arguments not used.
#' @return A `ts` object.
#' @author Rob J Hyndman
#' @seealso [fitted.Arima()], [checkresiduals()].
#' @keywords ts
#'
#' @export
residuals.forecast <- function(
  object,
  type = c("innovation", "response"),
  ...
) {
  type <- match.arg(type)
  if (type == "innovation") {
    object$residuals
  } else {
    getResponse(object) - fitted(object)
  }
}

#' @rdname residuals.forecast
#' @aliases residuals.ARFIMA residuals.ets residuals.stlm residuals.tbats residuals.splineforecast
#' @export
residuals.fc_model <- function(
  object,
  type = c("innovation", "response"),
  h = 1,
  ...
) {
  # Models saved by v9.0.0 to v9.1.0 have "fc_model" first in the class vector.
  # Put it last and dispatch again, so that any method for the specific model
  # class is used.
  if (tail(class(object), 1) != "fc_model") {
    class(object) <- c(setdiff(class(object), "fc_model"), "fc_model")
    if (missing(type)) {
      return(residuals(object, h = h, ...))
    }
    return(residuals(object, type = type, h = h, ...))
  }
  type <- match.arg(type)
  if (type == "innovation") {
    object$residuals
  } else {
    getResponse(object) - fitted(object, h = h)
  }
}

# Needed so that fracdiff:::residuals.fracdiff() is not used
#' @export
residuals.ARFIMA <- residuals.fc_model

#' @rdname residuals.forecast
#' @export
residuals.ar <- function(object, type = c("innovation", "response"), ...) {
  type <- match.arg(type)
  # innovation and response residuals are the same for AR models
  object$resid
}

#' @rdname residuals.forecast
#'
#' @aliases residuals.forecast_ARIMA
#' @examples
#' fit <- Arima(lynx, order = c(4, 0, 0), lambda = 0.5)
#'
#' plot(residuals(fit))
#' plot(residuals(fit, type = "response"))
#' @export
residuals.Arima <- function(
  object,
  type = c("innovation", "response", "regression"),
  h = 1,
  ...
) {
  type <- match.arg(type)
  if (type == "innovation") {
    object$residuals
  } else if (type == "response") {
    getResponse(object) - fitted(object, h = h)
  } else {
    x <- getResponse(object)
    if (!is.null(object$lambda)) {
      x <- BoxCox(x, object$lambda)
    }
    xreg <- getxreg(object, env = parent.frame())
    # Remove intercept
    if ("intercept" %in% names(object$coef)) {
      xreg <- cbind(rep(1, length(x)), xreg)
    }
    # Return errors
    if (is.null(xreg)) {
      return(x)
    } else {
      norder <- sum(object$arma[1:4])
      return(ts(
        c(
          x - xreg %*% as.matrix(object$coef[(norder + 1):length(object$coef)])
        ),
        frequency = frequency(x),
        start = start(x)
      ))
    }
  }
}

#' @export
residuals.forecast_ARIMA <- residuals.Arima

#' @rdname residuals.forecast
#' @export
residuals.bats <- function(
  object,
  type = c("innovation", "response"),
  h = 1,
  ...
) {
  type <- match.arg(type)
  if (type == "innovation") {
    object$errors
  } else {
    getResponse(object) - fitted(object, h = h)
  }
}

#' @rdname residuals.forecast
#' @aliases residuals.modelAR
#' @export
residuals.nnetar <- function(
  object,
  type = c("innovation", "response"),
  h = 1,
  ...
) {
  type <- match.arg(type)
  y <- getResponse(object)
  if (type == "response") {
    return(y - fitted(object, h = h))
  }
  # Don't use object$residuals, which is on the wrong scale for some models
  # saved by v9.0.0 to v9.1.0
  fits <- fitted(object)
  if (!is.null(object$lambda)) {
    y <- BoxCox(y, object$lambda)
    fits <- BoxCox(fits, object$lambda)
    attr(y, "lambda") <- attr(fits, "lambda") <- NULL
  }
  y - fits
}

#' @export
residuals.modelAR <- residuals.nnetar

#' @rdname residuals.forecast
#' @export
residuals.tslm <- function(
  object,
  type = c("innovation", "response", "working", "deviance"),
  ...
) {
  type <- match.arg(type)
  if (type == "deviance" && !is.null(object$weights)) {
    object$residuals * sqrt(naresid(object$na.action, object$weights))
  } else if (type %in% c("innovation", "deviance")) {
    object$residuals
  } else {
    getResponse(object) - fitted(object)
  }
}
