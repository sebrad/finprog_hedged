#' Create pairwise panel data
#'
#' Creates all pairwise combinations of stocks for correlation modeling.
#' Each row represents a pair (stock_a, stock_b) at a given date.
#'
#' @param dt data.table with columns: date, symbol, and features
#' @param symbols Character vector of stock symbols (if NULL, uses all unique symbols)
#' @param include_self Include pairs where stock_a == stock_b? (default: FALSE)
#'
#' @return data.table with pairwise data
#' @export
create_pairwise_data <- function(dt, symbols = NULL, include_self = FALSE) {

  if (is.null(symbols)) {
    symbols <- unique(dt$symbol)
  }

  # Create all pairs
  pairs <- data.table::CJ(stock_a = symbols, stock_b = symbols)

  if (!include_self) {
    pairs <- pairs[stock_a != stock_b]
  }

  n_pairs <- nrow(pairs)
  n_symbols <- length(symbols)
  message(sprintf("Creating %d pairs from %d stocks", n_pairs, n_symbols))

  start_time <- Sys.time()

  # OPTIMIZED APPROACH: Use data.table joins instead of nested loops
  dt <- data.table::copy(dt)

  # Get columns to include (exclude date and symbol)
  value_cols <- setdiff(names(dt), c("date", "symbol"))

  message(sprintf("Using vectorized joins for %d value columns...", length(value_cols)))

  # Prepare data for merging (keep symbol column as is)
  dt_clean <- dt[, c("date", "symbol", value_cols), with = FALSE]

  message("Performing cross-join merge (this may take a moment)...")

  # Step 1: Create date × pairs combinations
  all_dates <- unique(dt_clean$date)
  date_pairs <- data.table::CJ(date = all_dates, stock_a = pairs$stock_a, stock_b = pairs$stock_b)

  message(sprintf("  Created %d date-pair combinations", nrow(date_pairs)))

  # Step 2: Merge with stock A data
  dt_a <- data.table::copy(dt_clean)
  data.table::setnames(dt_a, "symbol", "stock_a")
  data.table::setnames(dt_a, value_cols, paste0(value_cols, "_a"))
  data.table::setkey(dt_a, date, stock_a)
  data.table::setkey(date_pairs, date, stock_a)

  pairwise_dt <- merge(date_pairs, dt_a, by = c("date", "stock_a"))

  message(sprintf("  After joining stock_a: %d rows", nrow(pairwise_dt)))

  # Step 3: Merge with stock B data
  dt_b <- data.table::copy(dt_clean)
  data.table::setnames(dt_b, "symbol", "stock_b")
  data.table::setnames(dt_b, value_cols, paste0(value_cols, "_b"))
  data.table::setkey(dt_b, date, stock_b)
  data.table::setkey(pairwise_dt, date, stock_b)

  pairwise_dt <- merge(pairwise_dt, dt_b, by = c("date", "stock_b"))

  message(sprintf("  After joining stock_b: %d rows", nrow(pairwise_dt)))

  # Reorder columns: date, stock_a, stock_b, then all _a cols, then all _b cols
  col_order <- c("date", "stock_a", "stock_b",
                 paste0(value_cols, "_a"),
                 paste0(value_cols, "_b"))

  pairwise_dt <- pairwise_dt[, col_order, with = FALSE]

  # Set key for efficient filtering
  data.table::setkeyv(pairwise_dt, c("stock_a", "stock_b", "date"))

  total_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))

  message(sprintf("Pairwise data created: %d observations in %.1f seconds (%.0f obs/sec)",
                  nrow(pairwise_dt), total_time, nrow(pairwise_dt) / total_time))

  pairwise_dt
}


#' Calculate rolling correlation between two return series
#'
#' Helper function to compute rolling correlation.
#'
#' @param ret_a Numeric vector of returns for stock A
#' @param ret_b Numeric vector of returns for stock B
#' @param window Rolling window size
#' @param min_obs Minimum observations required
#'
#' @return Numeric vector of rolling correlations
#' @export
rolling_correlation <- function(ret_a, ret_b, window = 21, min_obs = 10) {

  n <- length(ret_a)
  if (length(ret_b) != n) {
    stop("ret_a and ret_b must have the same length")
  }

  corr <- numeric(n)
  corr[] <- NA_real_

  for (i in window:n) {
    start_idx <- i - window + 1
    end_idx <- i

    a <- ret_a[start_idx:end_idx]
    b <- ret_b[start_idx:end_idx]

    # Remove NAs
    valid <- !is.na(a) & !is.na(b)

    if (sum(valid) < min_obs) {
      corr[i] <- NA_real_
    } else {
      corr[i] <- cor(a[valid], b[valid])
    }
  }

  corr
}


#' Calculate forward correlation target
#'
#' Computes future realized correlation between pairs of stocks.
#'
#' @param dt data.table with pairwise data (from create_pairwise_data())
#' @param horizon Forward horizon in days (default: 21)
#' @param min_obs Minimum observations for correlation (default: 10)
#' @param return_col Return column to use for correlation ("hedged_ret" or "log_ret", default: "hedged_ret")
#'
#' @return data.table with added fwd_corr_{h} column
#' @export
calc_forward_correlation <- function(dt, horizon = 21, min_obs = 10, return_col = "hedged_ret") {

  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("stock_a", "stock_b", "date"))

  target_name <- paste0("fwd_corr_", horizon)
  ret_col_a <- paste0(return_col, "_a")
  ret_col_b <- paste0(return_col, "_b")

  # Check if columns exist
  if (!ret_col_a %in% names(dt) || !ret_col_b %in% names(dt)) {
    stop(sprintf("Columns %s and %s not found in data", ret_col_a, ret_col_b))
  }

  # Count pairs
  n_pairs_total <- nrow(unique(dt[, .(stock_a, stock_b)]))

  message(sprintf("Computing forward correlation (horizon = %d days, using %s)...", horizon, return_col))
  message(sprintf("Processing %d stock pairs...", n_pairs_total))

  start_time <- Sys.time()
  pair_counter <- 0

  # Compute forward correlation for each pair
  dt[, (target_name) := {

    pair_counter <<- pair_counter + 1

    # Progress message every 10 pairs or for first/last
    if (pair_counter %% 10 == 0 || pair_counter == 1 || pair_counter == n_pairs_total) {
      elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
      pct_complete <- pair_counter / n_pairs_total * 100
      message(sprintf("    [%3.0f%%] Pair %d/%d (%s-%s) - %.1fs elapsed",
                      pct_complete, pair_counter, n_pairs_total,
                      stock_a[1], stock_b[1], elapsed))
    }

    # Compute correlation for each time point
    sapply(seq_len(.N), function(i) {
      if (i + horizon > .N) {
        return(NA_real_)
      }

      # Get next 'horizon' returns for both stocks
      idx_start <- i + 1
      idx_end <- i + horizon

      a <- get(ret_col_a)[idx_start:idx_end]
      b <- get(ret_col_b)[idx_start:idx_end]

      # Remove NAs
      valid <- !is.na(a) & !is.na(b)

      if (sum(valid) < min_obs) {
        return(NA_real_)
      }

      cor(a[valid], b[valid])
    })

  }, by = .(stock_a, stock_b)]

  total_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  n_non_na <- sum(!is.na(dt[[target_name]]))
  pct_valid <- n_non_na / nrow(dt) * 100

  message(sprintf("  Forward correlation computed: %d non-NA values (%.1f%%) in %.1f seconds",
                  n_non_na, pct_valid, total_time))

  dt
}


#' Calculate historical correlation features
#'
#' Adds lagged/historical correlation features for each stock pair.
#' These features capture correlation persistence and dynamics.
#'
#' @param dt data.table with pairwise data (from create_pairwise_data())
#' @param windows Integer vector of lookback windows in days (default: c(21, 63, 126))
#' @param min_obs Minimum observations required for correlation (default: 10)
#' @param return_col Return column to use ("hedged_ret" or "log_ret", default: "hedged_ret")
#' @param add_momentum Add correlation change features? (default: TRUE)
#' @param add_volatility Add correlation volatility features? (default: TRUE)
#'
#' @return data.table with added historical correlation features:
#'   - hist_corr_{w}: Historical correlation over past w days
#'   - corr_change_{w}: Change in correlation over past w days (if add_momentum=TRUE)
#'   - corr_vol_{w}: Volatility of correlation over past w days (if add_volatility=TRUE)
#' @export
calc_historical_correlation_features <- function(dt, windows = c(21, 63, 126),
                                                   min_obs = 10,
                                                   return_col = "hedged_ret",
                                                   add_momentum = TRUE,
                                                   add_volatility = TRUE) {

  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("stock_a", "stock_b", "date"))

  ret_col_a <- paste0(return_col, "_a")
  ret_col_b <- paste0(return_col, "_b")

  # Check if columns exist
  if (!ret_col_a %in% names(dt) || !ret_col_b %in% names(dt)) {
    stop(sprintf("Columns %s and %s not found in data", ret_col_a, ret_col_b))
  }

  # Count pairs
  n_pairs_total <- nrow(unique(dt[, .(stock_a, stock_b)]))

  message(sprintf("Computing historical correlation features (windows = %s, using %s)...",
                  paste(windows, collapse = ", "), return_col))
  message(sprintf("Processing %d stock pairs...", n_pairs_total))

  start_time <- Sys.time()

  # Calculate features for each window
  for (w in windows) {
    message(sprintf("  Window %d days...", w))

    hist_corr_name <- paste0("hist_corr_", w)

    # Calculate rolling correlation
    dt[, (hist_corr_name) := {

      # For each date, calculate correlation of PAST w days
      sapply(seq_len(.N), function(i) {
        if (i < w) {
          return(NA_real_)
        }

        # Get PAST 'w' returns for both stocks (ending at current date)
        idx_start <- i - w + 1
        idx_end <- i

        a <- get(ret_col_a)[idx_start:idx_end]
        b <- get(ret_col_b)[idx_start:idx_end]

        # Remove NAs
        valid <- !is.na(a) & !is.na(b)

        if (sum(valid) < min_obs) {
          return(NA_real_)
        }

        cor(a[valid], b[valid])
      })

    }, by = .(stock_a, stock_b)]

    # Correlation change (momentum)
    if (add_momentum && w > 21) {
      corr_change_name <- paste0("corr_change_", w)
      dt[, (corr_change_name) := {
        c(rep(NA_real_, w), diff(get(hist_corr_name), lag = w))
      }, by = .(stock_a, stock_b)]
    }

    # Correlation volatility
    if (add_volatility && w >= 63) {
      corr_vol_name <- paste0("corr_vol_", w)
      dt[, (corr_vol_name) := data.table::frollapply(
        get(hist_corr_name),
        n = w,
        FUN = function(x) {
          if (sum(!is.na(x)) < min_obs) return(NA_real_)
          sd(x, na.rm = TRUE)
        },
        align = "right",
        fill = NA
      ), by = .(stock_a, stock_b)]
    }
  }

  total_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))

  # Count non-NA values for first window
  first_window <- windows[1]
  first_col <- paste0("hist_corr_", first_window)
  n_non_na <- sum(!is.na(dt[[first_col]]))
  pct_valid <- n_non_na / nrow(dt) * 100

  message(sprintf("  Historical correlation features computed: %.1f%% valid in %.1f seconds",
                  pct_valid, total_time))

  # Report feature counts
  new_features <- grep("^hist_corr_|^corr_change_|^corr_vol_", names(dt), value = TRUE)
  message(sprintf("  Added %d features: %s",
                  length(new_features),
                  paste(new_features, collapse = ", ")))

  dt
}
