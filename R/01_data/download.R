#' Download price data from Yahoo Finance
#'
#' Downloads OHLCV data for multiple symbols from Yahoo Finance.
#'
#' @param symbols Character vector of ticker symbols
#' @param from Start date (Date or character "YYYY-MM-DD")
#' @param to End date (Date or character "YYYY-MM-DD")
#' @param max_retries Maximum number of retry attempts per symbol
#' @param sleep_between Seconds to wait between symbols (rate limiting)
#'
#' @return data.table with columns: date, symbol, open, high, low, close, volume, adjusted
#' @export
download_yahoo <- function(symbols, from, to, max_retries = 3, sleep_between = 0.5) {

  from <- as.Date(from)
  to <- as.Date(to)

  lst <- lapply(seq_along(symbols), function(i) {
    sym <- symbols[i]

    for (attempt in seq_len(max_retries)) {
      result <- tryCatch({
        x <- quantmod::getSymbols(
          sym,
          src = "yahoo",
          from = from,
          to = to,
          auto.assign = FALSE
        )

        dt <- data.table::as.data.table(x, keep.rownames = "date")
        dt[, date := as.Date(date)]
        dt[, symbol := sym]

        # Standardize column names
        old_names <- names(dt)
        new_names <- tolower(gsub(".*\\.", "", old_names))
        new_names[1] <- "date"
        data.table::setnames(dt, new_names)

        # Reorder columns
        data.table::setcolorder(dt, c("date", "symbol"))

        dt
      }, error = function(e) {
        if (attempt < max_retries) {
          message(sprintf("[%s] Attempt %d failed: %s. Retrying...", sym, attempt, e$message))
          Sys.sleep(sleep_between * 2)
          NULL
        } else {
          warning(sprintf("[%s] All %d attempts failed: %s", sym, max_retries, e$message))
          NULL
        }
      })

      if (!is.null(result)) break
    }

    if (i < length(symbols) && sleep_between > 0) {
      Sys.sleep(sleep_between)
    }

    result
  })

  dt <- data.table::rbindlist(lst, fill = TRUE)

  if (nrow(dt) == 0) {
    warning("No data downloaded for any symbol")
    return(dt)
  }

  data.table::setkeyv(dt, c("symbol", "date"))
  dt
}


#' Calculate log returns
#'
#' @param dt data.table with columns: date, symbol, adjusted
#'
#' @return data.table with added log_ret column
#' @export
calc_log_returns <- function(dt) {
  dt <- data.table::copy(dt)
  data.table::setkeyv(dt, c("symbol", "date"))
  dt[, log_ret := c(NA_real_, diff(log(adjusted))), by = symbol]
  dt
}
