#' Prepare panel data for modeling
#'
#' Creates a balanced panel of stock returns with proper date alignment.
#' Filters out stocks with insufficient data coverage.
#'
#' @param dt data.table with columns: date, symbol, adjusted
#' @param min_coverage Minimum proportion of trading days required (default: 0.95)
#'
#' @return data.table with balanced panel
#' @export
prepare_panel <- function(dt, min_coverage = 0.95) {

  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))

  # Get all trading days (union across all symbols)
  all_dates <- sort(unique(dt$date))
  n_dates <- length(all_dates)

  # Count observations per symbol
  counts <- dt[, .(n_obs = .N), by = symbol]
  counts[, coverage := n_obs / n_dates]

  # Filter symbols with sufficient coverage
  valid_symbols <- counts[coverage >= min_coverage, symbol]

  if (length(valid_symbols) == 0) {
    stop(sprintf("No symbols meet minimum coverage requirement of %.1f%%", min_coverage * 100))
  }

  message(sprintf("Keeping %d/%d symbols with >= %.1f%% coverage",
                  length(valid_symbols), nrow(counts), min_coverage * 100))

  # Filter data
  dt <- dt[symbol %in% valid_symbols]

  # Compute log returns
  if (!"log_ret" %in% names(dt)) {
    dt[, log_ret := c(NA_real_, diff(log(adjusted))), by = symbol]
  }

  data.table::setkeyv(dt, c("symbol", "date"))
  dt
}


#' Fill missing dates in panel
#'
#' Ensures all symbols have observations for all dates.
#' Missing values are filled with NA or forward-filled.
#'
#' @param dt data.table with columns: date, symbol, adjusted
#' @param method Fill method: "na" (default) or "locf" (last observation carried forward)
#'
#' @return data.table with complete panel
#' @export
fill_panel <- function(dt, method = "na") {

  dt <- data.table::copy(dt)

  # Create complete grid
  all_dates <- sort(unique(dt$date))
  all_symbols <- unique(dt$symbol)

  grid <- data.table::CJ(date = all_dates, symbol = all_symbols)

  # Merge
  dt <- merge(grid, dt, by = c("date", "symbol"), all.x = TRUE)

  if (method == "locf") {
    # Forward fill within each symbol
    data.table::setkeyv(dt, c("symbol", "date"))
    dt[, adjusted := zoo::na.locf(adjusted, na.rm = FALSE), by = symbol]
  }

  data.table::setkeyv(dt, c("symbol", "date"))
  dt
}
