#' @title Quantile-Based Distribution Statistics
#' @description
#' Functions to compute moments and statistics from quantile forecasts
#' using trapezoidal numerical integration.
#'
#' @name quantile_stats
NULL

#' Erwartungswert und Varianz aus Quantilen (Trapez-Methode)
#'
#' Berechnet Momente einer Verteilung aus prognostizierten Quantilen
#' mittels Trapez-Regel für numerische Integration.
#'
#' @param tau Numeric vector of quantile levels (e.g., 0.01, 0.02, ..., 0.99)
#' @param quantiles Quantile values:
#'   - Vector: Single forecast (length = length(tau))
#'   - Matrix: Multiple forecasts (nrow = n_obs, ncol = length(tau))
#'
#' @return
#'   - For vector input: List with mean, var, sd
#'   - For matrix input: data.table with columns mean, var, sd (one row per observation)
#'
#' @details
#' Uses trapezoidal rule for integration over [0, 1]:
#' E[X] = ∫_0^1 Q(τ) dτ ≈ Σ (Q(τ_i) + Q(τ_{i+1}))/2 * (τ_{i+1} - τ_i)
#'
#' @export
#' @examples
#' tau <- seq(0.01, 0.99, by = 0.01)
#' q <- qnorm(tau, mean = 0.05, sd = 0.2)
#' moments_from_quantiles(tau, q)
#' # $mean: ~0.05, $sd: ~0.2
moments_from_quantiles <- function(tau, quantiles) {

  # Single forecast (vector)
  if (is.vector(quantiles)) {
    return(moments_trapezoid_single(tau, quantiles))
  }

  # Multiple forecasts (matrix)
  if (is.matrix(quantiles) || is.data.frame(quantiles)) {
    n_obs <- nrow(quantiles)

    # Apply to each row
    results <- lapply(1:n_obs, function(i) {
      moments_trapezoid_single(tau, as.numeric(quantiles[i, ]))
    })

    # Combine to data.table
    dt <- data.table::data.table(
      mean = sapply(results, `[[`, "mean"),
      var = sapply(results, `[[`, "var"),
      sd = sapply(results, `[[`, "sd")
    )

    return(dt)
  }

  stop("quantiles must be a vector or matrix")
}


#' Trapezoid integration for single forecast
#' @keywords internal
moments_trapezoid_single <- function(tau, q) {
  # Sort by tau (safety check)
  ord <- order(tau)
  tau <- tau[ord]
  q <- q[ord]

  # Extend to [0, 1] with constant extrapolation
  tau_ext <- c(0, tau, 1)
  q_ext <- c(q[1], q, q[length(q)])

  # Vectorized trapezoid rule
  h <- diff(tau_ext)  # Widths

  # E[X] = sum((q[i] + q[i+1])/2 * h[i])
  q_mid <- (q_ext[-length(q_ext)] + q_ext[-1]) / 2
  mu <- sum(q_mid * h)

  # E[X^2] = sum((q[i]^2 + q[i+1]^2)/2 * h[i])
  q2_mid <- (q_ext[-length(q_ext)]^2 + q_ext[-1]^2) / 2
  mu2 <- sum(q2_mid * h)

  # Variance: Var[X] = E[X^2] - E[X]^2
  var <- pmax(mu2 - mu^2, 0)  # Ensure non-negative
  sd <- sqrt(var)

  list(mean = mu, var = var, sd = sd)
}


#' Sharpe Ratio aus Quantilen
#'
#' @param tau Quantile levels
#' @param quantiles Quantile values (vector or matrix)
#' @param rf Risk-free rate (monthly, default = 0)
#' @param horizon Forecast horizon in months (default = 1)
#' @param annualize Annualize Sharpe? (default = TRUE)
#'
#' @return Sharpe ratio(s)
#' @export
sharpe_from_quantiles <- function(tau, quantiles, rf = 0,
                                   horizon = 1, annualize = TRUE) {

  mom <- moments_from_quantiles(tau, quantiles)

  # Single forecast
  if (is.list(mom) && !is.data.frame(mom)) {
    if (annualize) {
      annual_return <- mom$mean * (12 / horizon) - rf * 12
      annual_vol <- mom$sd * sqrt(12 / horizon)
    } else {
      annual_return <- mom$mean - rf
      annual_vol <- mom$sd
    }
    return(annual_return / annual_vol)
  }

  # Multiple forecasts
  if (annualize) {
    annual_return <- mom$mean * (12 / horizon) - rf * 12
    annual_vol <- mom$sd * sqrt(12 / horizon)
  } else {
    annual_return <- mom$mean - rf
    annual_vol <- mom$sd
  }

  sharpe <- annual_return / annual_vol
  return(sharpe)
}


#' Vollständige Verteilungs-Statistiken aus Quantilen
#'
#' @param tau Quantile levels
#' @param quantiles Quantile values (vector)
#' @param rf Risk-free rate (monthly, default = 0)
#'
#' @return List with distribution statistics
#' @export
distribution_stats <- function(tau, quantiles, rf = 0) {

  # Momente via Trapez
  mom <- moments_from_quantiles(tau, quantiles)

  # Helper function to find quantile index
  q_idx <- function(p) which.min(abs(tau - p))

  # Direkte Quantil-Statistiken
  q50 <- quantiles[q_idx(0.50)]  # Median
  q25 <- quantiles[q_idx(0.25)]
  q75 <- quantiles[q_idx(0.75)]
  q05 <- quantiles[q_idx(0.05)]
  q95 <- quantiles[q_idx(0.95)]
  q10 <- quantiles[q_idx(0.10)]
  q90 <- quantiles[q_idx(0.90)]

  # IQR
  iqr <- q75 - q25

  # Value at Risk (5%)
  var_05 <- q05

  # Conditional VaR (Expected Shortfall)
  tail_idx <- tau <= 0.05
  if (sum(tail_idx) > 0) {
    cvar_05 <- mean(quantiles[tail_idx])
  } else {
    cvar_05 <- q05
  }

  # Skewness (Bowley's approximation)
  skew <- (q90 + q10 - 2 * q50) / (q90 - q10)

  # Kurtosis proxy (tail weight)
  kurtosis_proxy <- (q95 - q05) / (q75 - q25)

  # Sharpe
  sharpe <- (mom$mean - rf) / mom$sd
  sharpe_annual <- (mom$mean * 12 - rf * 12) / (mom$sd * sqrt(12))

  list(
    mean = mom$mean,
    sd = mom$sd,
    var = mom$var,
    median = q50,
    q25 = q25,
    q75 = q75,
    iqr = iqr,
    q05 = q05,
    q95 = q95,
    var_05 = var_05,
    cvar_05 = cvar_05,
    skewness = skew,
    kurtosis_proxy = kurtosis_proxy,
    sharpe = sharpe,
    sharpe_annual = sharpe_annual
  )
}
