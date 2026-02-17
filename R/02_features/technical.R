#' Calculate historical/lagged features for modeling
#'
#' Calculates backward-looking features that can be used as predictors.
#'
#' @param dt data.table with columns: date, symbol, log_ret
#' @param windows Integer vector of lookback windows in trading days
#' @param annualize Annualize volatility (default: TRUE)
#'
#' @return data.table with added feature columns:
#'   - hist_ret_{w}: Historical return over past w days
#'   - hist_sd_{w}: Historical volatility over past w days
#'   - hist_skew_{w}: Historical skewness over past w days
#'   - hist_kurt_{w}: Historical kurtosis over past w days
#' @export
calc_historical_features <- function(dt, windows = c(21, 63, 126, 252), annualize = TRUE) {
  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  for (w in windows) {
    nm_ret <- paste0("hist_ret_", w)
    nm_sd <- paste0("hist_sd_", w)
    nm_skew <- paste0("hist_skew_", w)
    nm_kurt <- paste0("hist_kurt_", w)

    # Historical return: sum of past w log returns
    dt[, (nm_ret) := data.table::frollsum(log_ret, n = w, align = "right", fill = NA), by = symbol]

    # Historical volatility
    dt[, (nm_sd) := data.table::frollapply(log_ret, n = w, FUN = sd, align = "right", fill = NA), by = symbol]

    if (annualize) {
      dt[, (nm_sd) := get(nm_sd) * sqrt(252)]
    }

    # Skewness
    dt[, (nm_skew) := data.table::frollapply(log_ret, n = w, FUN = function(x) {
      if (anyNA(x) || length(x) < 3) return(NA_real_)
      n <- length(x)
      m <- mean(x)
      s <- sd(x)
      if (is.na(s) || s == 0) return(NA_real_)
      (sum((x - m)^3) / n) / (s^3)
    }, align = "right", fill = NA), by = symbol]

    # Kurtosis (excess kurtosis)
    dt[, (nm_kurt) := data.table::frollapply(log_ret, n = w, FUN = function(x) {
      if (anyNA(x) || length(x) < 4) return(NA_real_)
      n <- length(x)
      m <- mean(x)
      s <- sd(x)
      if (is.na(s) || s == 0) return(NA_real_)
      (sum((x - m)^4) / n) / (s^4) - 3  # Excess kurtosis
    }, align = "right", fill = NA), by = symbol]
  }

  dt
}


#' Calculate technical indicators
#'
#' @param dt data.table with OHLCV data
#' @param sma_windows Simple moving average windows (default: c(20, 50, 200))
#' @param rsi_window RSI lookback window (default: 14)
#'
#' @return data.table with added technical indicators
#' @export
calc_technical_features <- function(dt, sma_windows = c(20, 50, 200), rsi_window = 14) {
  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  # Simple Moving Averages
  for (w in sma_windows) {
    nm_sma <- paste0("sma_", w)
    nm_sma_ratio <- paste0("price_sma_", w, "_ratio")

    dt[, (nm_sma) := data.table::frollmean(adjusted, n = w, align = "right", fill = NA), by = symbol]
    dt[, (nm_sma_ratio) := adjusted / get(nm_sma)]
  }

  # RSI (Relative Strength Index)
  dt[, tmp_change := c(NA_real_, diff(adjusted)), by = symbol]
  dt[, tmp_gain := pmax(tmp_change, 0)]
  dt[, tmp_loss := pmax(-tmp_change, 0)]

  dt[, tmp_avg_gain := data.table::frollmean(tmp_gain, n = rsi_window, align = "right", fill = NA), by = symbol]
  dt[, tmp_avg_loss := data.table::frollmean(tmp_loss, n = rsi_window, align = "right", fill = NA), by = symbol]

  dt[, rsi := 100 - (100 / (1 + tmp_avg_gain / tmp_avg_loss))]
  dt[tmp_avg_loss == 0, rsi := 100]

  # Clean up temp columns
  dt[, c("tmp_change", "tmp_gain", "tmp_loss", "tmp_avg_gain", "tmp_avg_loss") := NULL]

  dt
}


#' Calculate forward-looking targets
#'
#' Calculates future returns for specified horizons (targets for prediction).
#' IMPORTANT: These are forward-looking and should NOT be used as features!
#'
#' @param dt data.table with columns: date, symbol, log_ret
#' @param horizons Integer vector of horizons in trading days (default: 21)
#'
#' @return data.table with added target columns:
#'   - fwd_ret_{h}: Forward log return over h days
#' @export
calc_forward_targets <- function(dt, horizons = c(21)) {
  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  for (h in horizons) {
    nm_ret <- paste0("fwd_ret_", h)

    # Forward return: sum of next h log returns
    # shift with negative n moves values "back", so current row gets future value
    dt[, (nm_ret) := data.table::shift(
      data.table::frollsum(log_ret, n = h, align = "left"),
      n = 1,
      type = "lag"
    ), by = symbol]
  }

  dt
}


#' Calculate forward-looking volatility targets
#'
#' Calculates future realized volatility for specified horizons.
#' IMPORTANT: These are forward-looking and should NOT be used as features!
#'
#' @param dt data.table with columns: date, symbol, log_ret
#' @param horizons Integer vector of horizons in trading days (default: 21)
#' @param annualize Annualize volatility by multiplying with sqrt(252) (default: FALSE)
#'                  Use FALSE for covariance matrix, TRUE for Black-Scholes
#'
#' @return data.table with added target columns:
#'   - fwd_sd_{h}: Forward realized volatility over h days (not annualized by default)
#' @export
calc_forward_volatility <- function(dt, horizons = c(21), annualize = FALSE) {
  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  for (h in horizons) {
    nm_sd <- paste0("fwd_sd_", h)

    # Forward volatility: sd of next h daily log returns
    dt[, (nm_sd) := data.table::shift(
      data.table::frollapply(log_ret, n = h, FUN = sd, align = "left", na.rm = TRUE),
      n = 1,
      type = "lag"
    ), by = symbol]

    # Annualize volatility
    if (annualize) {
      dt[, (nm_sd) := get(nm_sd) * sqrt(252)]
    }
  }

  dt
}
