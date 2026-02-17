#' Calculate Amihud Illiquidity Measure
#'
#' Amihud (2002): Average of |return| / dollar_volume
#' Higher values indicate lower liquidity.
#'
#' @param dt data.table with columns: date, symbol, log_ret, volume, adjusted
#' @param windows Lookback windows in trading days (default: c(21, 63))
#'
#' @return data.table with added amihud_{w} columns
#' @export
calc_amihud_illiquidity <- function(dt, windows = c(21, 63)) {
  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  # Dollar volume = price * volume
  dt[, dollar_volume := adjusted * volume]

  for (w in windows) {
    nm <- paste0("amihud_", w)

    # Daily illiquidity = |return| / dollar_volume
    dt[, tmp_daily_illiq := abs(log_ret) / (dollar_volume + 1e-10)]

    # Average over window
    dt[, (nm) := data.table::frollmean(tmp_daily_illiq, n = w, align = "right", fill = NA), by = symbol]
  }

  # Clean up temp columns
  dt[, c("dollar_volume", "tmp_daily_illiq") := NULL]

  dt
}


#' Calculate Turnover Ratio
#'
#' Turnover = volume / shares_outstanding (approximated as rolling mean volume)
#' Higher values indicate higher trading activity.
#'
#' @param dt data.table with columns: date, symbol, volume
#' @param windows Lookback windows (default: c(21, 63))
#' @param baseline_window Window for baseline volume (default: 252 = 1 year)
#'
#' @return data.table with added turnover_{w} columns
#' @export
calc_turnover_ratio <- function(dt, windows = c(21, 63), baseline_window = 252) {
  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  # Baseline: 1-year rolling average volume (proxy for shares outstanding)
  dt[, baseline_volume := data.table::frollmean(volume, n = baseline_window, align = "right", fill = NA), by = symbol]

  for (w in windows) {
    nm <- paste0("turnover_", w)

    # Recent volume / baseline volume
    dt[, recent_volume := data.table::frollmean(volume, n = w, align = "right", fill = NA), by = symbol]
    dt[, (nm) := recent_volume / (baseline_volume + 1e-10)]
  }

  # Clean up temp columns
  dt[, c("baseline_volume", "recent_volume") := NULL]

  dt
}


#' Calculate Roll Spread (Roll 1984)
#'
#' Estimates bid-ask spread from price changes.
#' Roll spread = 2 * sqrt(-cov(ret_t, ret_{t-1}))
#'
#' @param dt data.table with columns: date, symbol, log_ret
#' @param windows Lookback windows (default: c(21, 63))
#'
#' @return data.table with added roll_spread_{w} columns
#' @export
calc_roll_spread <- function(dt, windows = c(21, 63)) {
  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  # Lagged returns
  dt[, log_ret_lag1 := data.table::shift(log_ret, n = 1, type = "lag"), by = symbol]

  for (w in windows) {
    nm <- paste0("roll_spread_", w)

    # Rolling covariance
    dt[, (nm) := data.table::frollapply(
      cbind(log_ret, log_ret_lag1),
      n = w,
      FUN = function(x) {
        if (anyNA(x) || nrow(x) < 10) return(NA_real_)
        cov_val <- cov(x[, 1], x[, 2], use = "complete.obs")
        # Roll spread: 2 * sqrt(-cov)
        # If cov is NA or positive, spread is undefined
        if (is.na(cov_val)) return(NA_real_)
        if (cov_val >= 0) return(0)
        2 * sqrt(-cov_val)
      },
      align = "right",
      fill = NA
    ), by = symbol]
  }

  # Clean up temp columns
  dt[, log_ret_lag1 := NULL]

  dt
}


#' Calculate Volume Volatility
#'
#' Volatility of trading volume (coefficient of variation).
#' Higher values indicate more erratic trading patterns.
#'
#' @param dt data.table with columns: date, symbol, volume
#' @param windows Lookback windows (default: c(21, 63))
#'
#' @return data.table with added vol_volatility_{w} columns
#' @export
calc_volume_volatility <- function(dt, windows = c(21, 63)) {
  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  for (w in windows) {
    nm <- paste0("vol_volatility_", w)

    # Coefficient of variation: sd(volume) / mean(volume)
    dt[, (nm) := data.table::frollapply(volume, n = w, FUN = function(x) {
      if (anyNA(x) || length(x) < 2) return(NA_real_)
      m <- mean(x, na.rm = TRUE)
      if (is.na(m) || m == 0) return(NA_real_)
      sd(x, na.rm = TRUE) / m
    }, align = "right", fill = NA), by = symbol]
  }

  dt
}


#' Calculate all liquidity features
#'
#' Convenience wrapper for all liquidity measures.
#'
#' @param dt data.table with columns: date, symbol, log_ret, volume, adjusted
#' @param windows Lookback windows (default: c(21, 63))
#' @param include_roll_spread Include Roll spread? (default: FALSE, unstable)
#'
#' @return data.table with all liquidity features
#' @export
calc_liquidity_features <- function(dt, windows = c(21, 63), include_roll_spread = FALSE) {
  dt <- data.table::copy(dt)

  dt <- calc_amihud_illiquidity(dt, windows)
  dt <- calc_turnover_ratio(dt, windows)

  # Roll spread can be unstable with sparse data - disabled by default
  if (include_roll_spread) {
    dt <- calc_roll_spread(dt, windows)
  }

  dt <- calc_volume_volatility(dt, windows)

  dt
}
