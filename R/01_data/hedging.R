#' Compute rolling market beta
#'
#' Calculates beta for each stock relative to an index using rolling window regression.
#'
#' @param dt data.table with columns: date, symbol, log_ret
#' @param index_symbol Symbol of the market index (e.g., "^GDAXI" for DAX)
#' @param window Rolling window size in trading days (default: 126 = 6 months)
#' @param min_obs Minimum observations required (default: 63 = 3 months)
#'
#' @return data.table with added beta column
#' @export
compute_beta <- function(dt, index_symbol, window = 126, min_obs = 63) {

  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  # Extract index returns
  index_dt <- dt[symbol == index_symbol, .(date, index_ret = log_ret)]

  # Remove index from stock data
  dt <- dt[symbol != index_symbol]

  # Merge index returns with stock returns
  dt <- merge(dt, index_dt, by = "date", all.x = TRUE)

  # Compute rolling beta for each stock
  dt[, beta := {
    if (.N < min_obs) {
      rep(NA_real_, .N)
    } else {
      sapply(seq_len(.N), function(i) {
        start_idx <- max(1, i - window + 1)
        end_idx <- i

        if (end_idx - start_idx + 1 < min_obs) {
          return(NA_real_)
        }

        stock_ret <- log_ret[start_idx:end_idx]
        mkt_ret <- index_ret[start_idx:end_idx]

        # Remove NAs
        valid <- !is.na(stock_ret) & !is.na(mkt_ret)
        if (sum(valid) < min_obs) {
          return(NA_real_)
        }

        stock_ret <- stock_ret[valid]
        mkt_ret <- mkt_ret[valid]

        # OLS: beta = cov(stock, market) / var(market)
        if (sd(mkt_ret) == 0) {
          return(NA_real_)
        }

        cov(stock_ret, mkt_ret) / var(mkt_ret)
      })
    }
  }, by = symbol]

  # Remove temporary index_ret column
  dt[, index_ret := NULL]

  data.table::setkeyv(dt, c("symbol", "date"))
  dt
}


#' Compute hedged returns
#'
#' Calculates market-neutral returns by subtracting beta-weighted market returns.
#' hedged_ret = stock_ret - beta * market_ret
#'
#' @param dt data.table with columns: date, symbol, log_ret, beta
#' @param index_symbol Symbol of the market index
#'
#' @return data.table with added hedged_ret column
#' @export
compute_hedged_returns <- function(dt, index_symbol) {

  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  # Extract index returns
  index_dt <- dt[symbol == index_symbol, .(date, index_ret = log_ret)]

  # Merge
  dt <- merge(dt, index_dt, by = "date", all.x = TRUE)

  # Remove index from stock data
  dt <- dt[symbol != index_symbol]

  # Compute hedged returns
  dt[, hedged_ret := log_ret - beta * index_ret]

  # Remove temporary column
  dt[, index_ret := NULL]

  data.table::setkeyv(dt, c("symbol", "date"))
  dt
}


#' Full hedging pipeline
#'
#' Convenience function that computes beta and hedged returns in one step.
#'
#' @param dt data.table with columns: date, symbol, log_ret
#' @param index_symbol Symbol of the market index
#' @param beta_window Rolling window for beta estimation (default: 126)
#' @param min_obs Minimum observations for beta (default: 63)
#'
#' @return data.table with added beta and hedged_ret columns
#' @export
hedge_returns <- function(dt, index_symbol, beta_window = 126, min_obs = 63) {

  # Keep original data with index for hedged returns calculation
  dt_with_index <- data.table::copy(dt)

  # Compute beta (this removes index from result)
  dt <- compute_beta(dt, index_symbol, window = beta_window, min_obs = min_obs)

  # Extract index returns from original data
  index_dt <- dt_with_index[symbol == index_symbol, .(date, index_ret = log_ret)]

  # Merge index returns
  dt <- merge(dt, index_dt, by = "date", all.x = TRUE)

  # Compute hedged returns
  dt[, hedged_ret := log_ret - beta * index_ret]

  # Remove temporary column
  dt[, index_ret := NULL]

  data.table::setkeyv(dt, c("symbol", "date"))
  dt
}
