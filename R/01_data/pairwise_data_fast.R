#' Fast Forward Correlation Calculation
#'
#' Optimized version using matrix-based correlation computation.

#' Calculate Forward Correlation (Matrix-Based - FASTEST!)
#'
#' Computes correlation matrix once per date instead of once per pair.
#' ~100x faster than original implementation.
#'
#' @param dt data.table with pairwise data
#' @param horizon Forward horizon in days (default: 21)
#' @param min_obs Minimum observations for correlation (default: 10)
#' @param return_col Return column to use ("hedged_ret" or "log_ret")
#'
#' @return data.table with added fwd_corr_{h} column
#' @export
calc_forward_correlation_fast <- function(dt, horizon = 21, min_obs = 10, return_col = "hedged_ret") {

  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("stock_a", "stock_b", "date"))

  target_name <- paste0("fwd_corr_", horizon)
  ret_col_a <- paste0(return_col, "_a")
  ret_col_b <- paste0(return_col, "_b")

  # Check if columns exist
  if (!ret_col_a %in% names(dt) || !ret_col_b %in% names(dt)) {
    stop(sprintf("Columns %s and %s not found in data", ret_col_a, ret_col_b))
  }

  # Get unique symbols
  symbols <- sort(unique(c(dt$stock_a, dt$stock_b)))
  n_symbols <- length(symbols)
  n_pairs_total <- nrow(unique(dt[, .(stock_a, stock_b)]))

  message(sprintf("Computing forward correlation (MATRIX method, horizon = %d days)...", horizon))
  message(sprintf("  Stocks: %d, Pairs: %d", n_symbols, n_pairs_total))
  message(sprintf("  Method: Matrix-based (1 cor() call per date)"))

  start_time <- Sys.time()

  # Get all unique dates across all pairs
  all_dates <- sort(unique(dt$date))
  n_dates <- length(all_dates)

  # Create return matrix: dates × stocks
  # For each stock, get returns aligned by date
  return_matrix_list <- lapply(symbols, function(sym) {
    # FIXED: Find this stock in ANY pair (not just with symbols[1])
    # Get returns where this symbol appears as stock_a
    stock_data_a <- dt[stock_a == sym, .(date, ret = get(ret_col_a))]
    # Get returns where this symbol appears as stock_b
    stock_data_b <- dt[stock_b == sym, .(date, ret = get(ret_col_b))]

    # Combine both (take first occurrence per date if duplicates)
    stock_data <- rbind(stock_data_a, stock_data_b)
    stock_data <- stock_data[, .(ret = ret[1]), by = date]  # Take first if multiple

    # Align with all_dates
    stock_data <- stock_data[match(all_dates, stock_data$date)]
    stock_data$ret
  })

  # Convert to matrix
  return_matrix <- do.call(cbind, return_matrix_list)
  colnames(return_matrix) <- symbols

  message(sprintf("  Return matrix: %d dates × %d stocks", nrow(return_matrix), ncol(return_matrix)))

  # Compute forward correlation for each date
  message("  Computing correlations...")

  # Initialize result storage
  corr_results <- list()

  for (t_idx in seq_len(n_dates - horizon)) {

    # Progress every 100 dates or at milestones
    if (t_idx %% 100 == 0 || t_idx == 1 || t_idx == (n_dates - horizon)) {
      elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
      pct_complete <- t_idx / (n_dates - horizon) * 100
      dates_per_sec <- t_idx / elapsed
      remaining_dates <- (n_dates - horizon) - t_idx
      eta_sec <- remaining_dates / dates_per_sec

      message(sprintf("    [%3.0f%%] Date %d/%d (%s) - %.1fs elapsed, ETA: %.1fs",
                      pct_complete, t_idx, n_dates - horizon,
                      all_dates[t_idx], elapsed, eta_sec))
    }

    # Get next 'horizon' days of returns for ALL stocks
    window_idx <- (t_idx + 1):(t_idx + horizon)
    returns_window <- return_matrix[window_idx, , drop = FALSE]

    # Check if we have enough valid observations
    n_valid <- colSums(!is.na(returns_window))

    if (all(n_valid >= min_obs)) {
      # Compute correlation matrix (ONE call for ALL pairs!)
      corr_matrix <- cor(returns_window, use = "pairwise.complete.obs")

      # Store result for this date
      corr_results[[t_idx]] <- data.table(
        date = all_dates[t_idx],
        corr_matrix = list(corr_matrix)
      )
    } else {
      # Not enough data
      corr_results[[t_idx]] <- data.table(
        date = all_dates[t_idx],
        corr_matrix = list(NULL)
      )
    }
  }

  # Combine results
  all_corr <- data.table::rbindlist(corr_results)

  # Join back to original data
  dt[, (target_name) := {

    # Find correlation matrix for this date
    date_corr <- all_corr[date == .BY$date]

    if (nrow(date_corr) == 0 || is.null(date_corr$corr_matrix[[1]])) {
      rep(NA_real_, .N)
    } else {
      corr_mat <- date_corr$corr_matrix[[1]]

      # Extract correlation for each pair
      sapply(1:.N, function(i) {
        stock_a_sym <- stock_a[i]
        stock_b_sym <- stock_b[i]

        a_idx <- which(colnames(corr_mat) == stock_a_sym)
        b_idx <- which(colnames(corr_mat) == stock_b_sym)

        if (length(a_idx) > 0 && length(b_idx) > 0) {
          corr_mat[a_idx, b_idx]
        } else {
          NA_real_
        }
      })
    }

  }, by = .(date)]

  total_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  n_non_na <- sum(!is.na(dt[[target_name]]))
  pct_valid <- n_non_na / nrow(dt) * 100

  message(sprintf("  ✓ Computed in %.1f seconds (%.0f obs/sec) 🚀",
                  total_time, nrow(dt) / total_time))
  message(sprintf("  Valid correlations: %d / %d (%.1f%%)",
                  n_non_na, nrow(dt), pct_valid))
  message(sprintf("  cor() calls: %d (vs %d with pair-based approach)",
                  n_dates - horizon, n_pairs_total * (n_dates - horizon)))

  dt
}


#' Calculate Forward Correlation (Fallback - Robust)
#'
#' Pair-based computation, handles edge cases robustly.
#' Use this if matrix method fails.
#'
#' @param dt data.table with pairwise data
#' @param horizon Forward horizon in days
#' @param min_obs Minimum observations for correlation
#' @param return_col Return column to use
#'
#' @return data.table with added fwd_corr_{h} column
#' @export
calc_forward_correlation_robust <- function(dt, horizon = 21, min_obs = 10, return_col = "hedged_ret") {

  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("stock_a", "stock_b", "date"))

  target_name <- paste0("fwd_corr_", horizon)
  ret_col_a <- paste0(return_col, "_a")
  ret_col_b <- paste0(return_col, "_b")

  if (!ret_col_a %in% names(dt) || !ret_col_b %in% names(dt)) {
    stop(sprintf("Columns %s and %s not found in data", ret_col_a, ret_col_b))
  }

  n_pairs_total <- nrow(unique(dt[, .(stock_a, stock_b)]))

  message(sprintf("Computing forward correlation (ROBUST method, horizon = %d days)...", horizon))
  message(sprintf("  Pairs: %d", n_pairs_total))
  message(sprintf("  Method: Pair-based (handles NAs robustly)"))

  start_time <- Sys.time()
  pair_counter <- 0

  dt[, (target_name) := {

    pair_counter <<- pair_counter + 1

    if (pair_counter %% 10 == 0 || pair_counter == 1 || pair_counter == n_pairs_total) {
      elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
      pct_complete <- pair_counter / n_pairs_total * 100
      pairs_per_sec <- pair_counter / elapsed
      remaining_pairs <- n_pairs_total - pair_counter
      eta_sec <- remaining_pairs / pairs_per_sec

      message(sprintf("    [%3.0f%%] Pair %d/%d (%s-%s) - %.1fs elapsed, ETA: %.1fs",
                      pct_complete, pair_counter, n_pairs_total,
                      stock_a[1], stock_b[1], elapsed, eta_sec))
    }

    n <- .N
    result <- rep(NA_real_, n)

    ret_a <- get(ret_col_a)
    ret_b <- get(ret_col_b)

    for (i in seq_len(n - horizon)) {
      idx_start <- i + 1
      idx_end <- i + horizon

      a <- ret_a[idx_start:idx_end]
      b <- ret_b[idx_start:idx_end]

      valid <- !is.na(a) & !is.na(b)

      if (sum(valid) >= min_obs) {
        result[i] <- cor(a[valid], b[valid])
      }
    }

    result

  }, by = .(stock_a, stock_b)]

  total_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  n_non_na <- sum(!is.na(dt[[target_name]]))
  pct_valid <- n_non_na / nrow(dt) * 100

  message(sprintf("  ✓ Computed in %.1f seconds (%.0f obs/sec)",
                  total_time, nrow(dt) / total_time))
  message(sprintf("  Valid correlations: %d / %d (%.1f%%)",
                  n_non_na, nrow(dt), pct_valid))

  dt
}
