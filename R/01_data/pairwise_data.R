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

  message(sprintf("Creating %d pairs from %d stocks", nrow(pairs), length(symbols)))

  # For each date, create all pairs
  all_dates <- sort(unique(dt$date))

  pairwise_data <- lapply(all_dates, function(d) {
    dt_date <- dt[date == d]

    result <- lapply(1:nrow(pairs), function(i) {
      stock_a <- pairs$stock_a[i]
      stock_b <- pairs$stock_b[i]

      data_a <- dt_date[symbol == stock_a]
      data_b <- dt_date[symbol == stock_b]

      if (nrow(data_a) == 0 || nrow(data_b) == 0) {
        return(NULL)
      }

      # Combine
      pair_data <- data.table::data.table(
        date = d,
        stock_a = stock_a,
        stock_b = stock_b
      )

      # Add stock A data with suffix
      for (col in setdiff(names(data_a), c("date", "symbol"))) {
        pair_data[[paste0(col, "_a")]] <- data_a[[col]]
      }

      # Add stock B data with suffix
      for (col in setdiff(names(data_b), c("date", "symbol"))) {
        pair_data[[paste0(col, "_b")]] <- data_b[[col]]
      }

      pair_data
    })

    data.table::rbindlist(result, fill = TRUE)
  })

  pairwise_dt <- data.table::rbindlist(pairwise_data, fill = TRUE)
  data.table::setkeyv(pairwise_dt, c("stock_a", "stock_b", "date"))

  message(sprintf("Pairwise data created: %d observations", nrow(pairwise_dt)))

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

  message(sprintf("Computing forward correlation (horizon = %d days, using %s)...", horizon, return_col))

  # Compute forward correlation for each pair
  dt[, (target_name) := {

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

  message(sprintf("  Forward correlation computed: %d non-NA values",
                  sum(!is.na(dt[[target_name]]))))

  dt
}
