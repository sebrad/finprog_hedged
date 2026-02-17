#' Calculate linear acceleration
#'
#' Measures the change in momentum (second derivative of price).
#' acceleration = momentum_today - momentum_yesterday
#'
#' @param dt data.table with columns: date, symbol, log_ret
#' @param windows Lookback windows for momentum (default: c(21, 63))
#'
#' @return data.table with added accel_linear_{w} columns
#' @export
calc_acceleration_linear <- function(dt, windows = c(21, 63)) {
  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  for (w in windows) {
    nm_accel <- paste0("accel_linear_", w)
    nm_mom <- paste0("tmp_mom_", w)

    # Momentum = cumulative return over window
    dt[, (nm_mom) := data.table::frollsum(log_ret, n = w, align = "right", fill = NA), by = symbol]

    # Acceleration = change in momentum
    dt[, (nm_accel) := c(NA_real_, diff(get(nm_mom))), by = symbol]
  }

  # Clean up temp columns
  tmp_cols <- grep("^tmp_mom_", names(dt), value = TRUE)
  dt[, (tmp_cols) := NULL]

  dt
}


#' Calculate exponential acceleration
#'
#' Uses exponentially weighted momentum for smoother acceleration estimates.
#' EMA-based momentum change.
#'
#' @param dt data.table with columns: date, symbol, log_ret
#' @param halflifes Halflife for EMA in days (default: c(21, 63))
#'
#' @return data.table with added accel_exp_{hl} columns
#' @export
calc_acceleration_exp <- function(dt, halflifes = c(21, 63)) {
  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  for (hl in halflifes) {
    nm_accel <- paste0("accel_exp_", hl)
    nm_ema <- paste0("tmp_ema_", hl)

    # EMA decay factor: alpha = 1 - exp(log(0.5) / halflife)
    alpha <- 1 - exp(log(0.5) / hl)

    # Exponential moving average of returns
    dt[, (nm_ema) := {
      ret <- log_ret
      ema <- numeric(length(ret))
      ema[1] <- ret[1]
      for (i in 2:length(ret)) {
        if (is.na(ret[i])) {
          ema[i] <- ema[i - 1]
        } else if (is.na(ema[i - 1])) {
          ema[i] <- ret[i]
        } else {
          ema[i] <- alpha * ret[i] + (1 - alpha) * ema[i - 1]
        }
      }
      ema
    }, by = symbol]

    # Acceleration = change in EMA
    dt[, (nm_accel) := c(NA_real_, diff(get(nm_ema))), by = symbol]
  }

  # Clean up temp columns
  tmp_cols <- grep("^tmp_ema_", names(dt), value = TRUE)
  dt[, (tmp_cols) := NULL]

  dt
}


#' Calculate momentum change (discrete differences)
#'
#' Compares momentum between two different windows.
#' momentum_change = momentum_short - momentum_long
#'
#' @param dt data.table with columns: date, symbol, log_ret
#' @param short_windows Short-term momentum windows (default: c(5, 21))
#' @param long_windows Long-term momentum windows (default: c(63, 126))
#'
#' @return data.table with added momentum_change_{short}_{long} columns
#' @export
calc_momentum_change <- function(dt, short_windows = c(5, 21), long_windows = c(63, 126)) {
  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  for (short in short_windows) {
    for (long in long_windows) {
      if (short >= long) next

      nm_change <- paste0("momentum_change_", short, "_", long)
      nm_short <- paste0("tmp_mom_short_", short)
      nm_long <- paste0("tmp_mom_long_", long)

      # Short-term momentum
      dt[, (nm_short) := data.table::frollsum(log_ret, n = short, align = "right", fill = NA), by = symbol]

      # Long-term momentum
      dt[, (nm_long) := data.table::frollsum(log_ret, n = long, align = "right", fill = NA), by = symbol]

      # Difference (scaled by time difference for comparability)
      dt[, (nm_change) := get(nm_short) - get(nm_long) * (short / long)]
    }
  }

  # Clean up temp columns
  tmp_cols <- grep("^tmp_mom_", names(dt), value = TRUE)
  dt[, (tmp_cols) := NULL]

  dt
}


#' Calculate all acceleration features
#'
#' Convenience wrapper for all acceleration measures.
#'
#' @param dt data.table with columns: date, symbol, log_ret
#' @param windows Lookback windows (default: c(21, 63))
#' @param short_windows Short-term windows for momentum change (default: c(5, 21))
#' @param long_windows Long-term windows for momentum change (default: c(63, 126))
#'
#' @return data.table with all acceleration features
#' @export
calc_acceleration_features <- function(dt, windows = c(21, 63),
                                        short_windows = c(5, 21),
                                        long_windows = c(63, 126)) {
  dt <- data.table::copy(dt)

  dt <- calc_acceleration_linear(dt, windows)
  dt <- calc_acceleration_exp(dt, halflifes = windows)
  dt <- calc_momentum_change(dt, short_windows, long_windows)

  dt
}
