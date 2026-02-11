#' @title Helper Functions
#' @description
#' Utility functions used across the package
#' @name helpers
NULL

#' Generate unique run ID
#'
#' @param prefix Optional prefix for run ID
#' @return Character string with unique ID
#' @export
generate_run_id <- function(prefix = "run") {
  timestamp <- format(Sys.time(), "%Y%m%d%H%M%OS3")
  timestamp <- gsub("\\.", "", timestamp)  # Remove decimal point
  random_suffix <- substr(digest::digest(runif(1)), 1, 6)
  paste(prefix, timestamp, random_suffix, sep = "_")
}

#' Check if date is valid
#'
#' @param x Object to check
#' @return Logical
#' @export
is_valid_date <- function(x) {
  inherits(x, "Date") && !is.na(x)
}

#' Convert to data.table safely
#'
#' @param x Data frame or similar object
#' @return data.table
#' @export
as_dt <- function(x) {
  if (data.table::is.data.table(x)) {
    return(x)
  }
  data.table::as.data.table(x)
}

#' Annualize returns
#'
#' @param returns Vector of returns
#' @param horizon Horizon in months (default: 1)
#' @return Annualized return
#' @export
annualize_return <- function(returns, horizon = 1) {
  mean(returns, na.rm = TRUE) * (12 / horizon)
}

#' Annualize volatility
#'
#' @param returns Vector of returns
#' @param horizon Horizon in months (default: 1)
#' @return Annualized volatility
#' @export
annualize_volatility <- function(returns, horizon = 1) {
  sd(returns, na.rm = TRUE) * sqrt(12 / horizon)
}

#' Safe division (avoid division by zero)
#'
#' @param x Numerator
#' @param y Denominator
#' @param na_value Value to return if division by zero (default: NA)
#' @return Result of division
#' @export
safe_divide <- function(x, y, na_value = NA_real_) {
  result <- ifelse(y == 0 | is.na(y), na_value, x / y)
  result
}

#' Ensure directory exists
#'
#' @param path Path to directory
#' @return NULL (creates directory as side effect)
#' @export
ensure_dir <- function(path) {
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE)
  }
  invisible(NULL)
}

#' Print message with timestamp
#'
#' @param ... Messages to print
#' @return NULL
#' @export
msg <- function(...) {
  timestamp <- format(Sys.time(), "[%Y-%m-%d %H:%M:%S]")
  message(timestamp, " ", ...)
}

#' Progress bar wrapper
#'
#' @param n Number of iterations
#' @param label Label for progress bar
#' @return Progress bar object
#' @export
create_progress_bar <- function(n, label = "Progress") {
  if (requireNamespace("progress", quietly = TRUE)) {
    progress::progress_bar$new(
      format = paste0(label, " [:bar] :percent eta: :eta"),
      total = n,
      clear = FALSE
    )
  } else {
    NULL
  }
}
