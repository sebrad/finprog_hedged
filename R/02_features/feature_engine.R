#' Compute all features for modeling
#'
#' Orchestrates the computation of all feature groups:
#' - Technical indicators (historical returns, volatility, skewness, kurtosis, SMA, RSI)
#' - Liquidity measures (Amihud, turnover, Roll spread, volume volatility)
#' - Acceleration features (linear, exponential, momentum change)
#'
#' @param dt data.table with OHLCV data (date, symbol, open, high, low, close, volume, adjusted, log_ret)
#' @param include_technical Include technical features? (default: TRUE)
#' @param include_liquidity Include liquidity features? (default: TRUE)
#' @param include_acceleration Include acceleration features? (default: TRUE)
#' @param windows Standard lookback windows (default: c(21, 63))
#' @param sma_windows Windows for simple moving averages (default: c(20, 50, 200))
#' @param rsi_window Window for RSI (default: 14)
#'
#' @return data.table with all features
#' @export
compute_all_features <- function(dt,
                                  include_technical = TRUE,
                                  include_liquidity = TRUE,
                                  include_acceleration = TRUE,
                                  windows = c(21, 63),
                                  sma_windows = c(20, 50, 200),
                                  rsi_window = 14) {

  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  message("Computing features...")

  # Technical indicators
  if (include_technical) {
    message("  - Technical indicators (historical stats, SMA, RSI)")
    dt <- calc_historical_features(dt, windows = windows)
    dt <- calc_technical_features(dt, sma_windows = sma_windows, rsi_window = rsi_window)
  }

  # Liquidity features
  if (include_liquidity) {
    message("  - Liquidity features (Amihud, turnover, Roll spread, volume volatility)")
    dt <- calc_liquidity_features(dt, windows = windows)
  }

  # Acceleration features
  if (include_acceleration) {
    message("  - Acceleration features (linear, exponential, momentum change)")
    dt <- calc_acceleration_features(dt, windows = windows)
  }

  message("Features computed successfully!")

  dt
}


#' Get list of all feature column names
#'
#' Returns all feature columns created by compute_all_features().
#' Useful for model training and feature selection.
#'
#' @param dt data.table with computed features
#' @param exclude_patterns Regex patterns to exclude (e.g., c("^tmp_", "^fwd_"))
#'
#' @return Character vector of feature names
#' @export
get_feature_names <- function(dt, exclude_patterns = c("^tmp_", "^fwd_", "^date$", "^symbol$")) {

  all_cols <- names(dt)

  # Exclude base columns and temporary columns
  base_cols <- c("date", "symbol", "open", "high", "low", "close", "volume", "adjusted",
                 "log_ret", "hedged_ret", "beta")

  feature_cols <- setdiff(all_cols, base_cols)

  # Apply exclude patterns
  for (pattern in exclude_patterns) {
    feature_cols <- feature_cols[!grepl(pattern, feature_cols)]
  }

  sort(feature_cols)
}


#' Prepare modeling dataset
#'
#' Creates a clean dataset ready for modeling by:
#' 1. Computing all features
#' 2. Computing forward targets
#' 3. Removing rows with NAs
#' 4. Selecting only feature + target columns
#'
#' @param dt data.table with OHLCV data
#' @param target_horizon Forward return horizon (default: 21 = 1 month)
#' @param min_date Minimum date to keep (to remove initial NA-heavy period)
#' @param ... Additional arguments passed to compute_all_features()
#'
#' @return List with:
#'   - data: Clean modeling dataset
#'   - features: Feature column names
#'   - target: Target column name
#' @export
prepare_modeling_data <- function(dt, target_horizon = 21, min_date = NULL, ...) {

  dt <- data.table::copy(dt)

  # Compute all features
  dt <- compute_all_features(dt, ...)

  # Compute forward target
  target_name <- paste0("fwd_ret_", target_horizon)
  dt <- calc_forward_targets(dt, horizons = target_horizon)

  # Get feature names
  features <- get_feature_names(dt)

  # Remove NAs (from rolling windows)
  if (!is.null(min_date)) {
    dt <- dt[date >= as.Date(min_date)]
  }

  # Keep only complete cases
  keep_cols <- c("date", "symbol", features, target_name)
  dt <- dt[, .SD, .SDcols = keep_cols]
  dt <- na.omit(dt)

  message(sprintf("Modeling data prepared: %d observations, %d features, target = %s",
                  nrow(dt), length(features), target_name))

  list(
    data = dt,
    features = features,
    target = target_name
  )
}
