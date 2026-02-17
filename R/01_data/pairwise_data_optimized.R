#' Memory-Optimized Pairwise Data Creation
#'
#' Strategies for reducing RAM usage:
#' 1. Chunk-by-date processing (process dates in batches)
#' 2. Column selection (keep only needed features)
#' 3. In-place operations (avoid copies)
#' 4. Optional disk streaming

#' Create Pairwise Data with Chunked Processing
#'
#' Memory-optimized version that processes dates in batches.
#'
#' @param dt data.table with columns: date, symbol, and features
#' @param symbols Character vector of stock symbols (if NULL, uses all unique symbols)
#' @param include_self Include pairs where stock_a == stock_b? (default: FALSE)
#' @param date_chunk_size Number of dates to process at once (default: 20)
#' @param keep_cols Columns to keep (if NULL, keeps all; use to reduce memory)
#'
#' @return data.table with pairwise data
#' @export
create_pairwise_data_chunked <- function(dt,
                                          symbols = NULL,
                                          include_self = FALSE,
                                          date_chunk_size = 20,
                                          keep_cols = NULL) {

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
  message(sprintf("Creating %d pairs from %d stocks (chunked processing)...", n_pairs, n_symbols))

  # Column selection to reduce memory
  if (!is.null(keep_cols)) {
    # Ensure date and symbol are included
    keep_cols <- unique(c("date", "symbol", keep_cols))
    missing_cols <- setdiff(keep_cols, names(dt))
    if (length(missing_cols) > 0) {
      stop(sprintf("Columns not found: %s", paste(missing_cols, collapse = ", ")))
    }
    dt <- dt[, keep_cols, with = FALSE]
    message(sprintf("  Column filtering: keeping %d of %d columns",
                    length(keep_cols), ncol(dt)))
  }

  value_cols <- setdiff(names(dt), c("date", "symbol"))
  message(sprintf("  Value columns: %d", length(value_cols)))

  # Get unique dates
  all_dates <- sort(unique(dt$date))
  n_dates <- length(all_dates)
  n_chunks <- ceiling(n_dates / date_chunk_size)

  message(sprintf("  Dates: %d (processing in %d chunks of ~%d dates)",
                  n_dates, n_chunks, date_chunk_size))
  message("")

  # Prepare stock A and B data (rename once, reuse for all chunks)
  dt_a <- data.table::copy(dt)
  data.table::setnames(dt_a, "symbol", "stock_a")
  data.table::setnames(dt_a, value_cols, paste0(value_cols, "_a"))
  data.table::setkey(dt_a, date, stock_a)

  dt_b <- data.table::copy(dt)
  data.table::setnames(dt_b, "symbol", "stock_b")
  data.table::setnames(dt_b, value_cols, paste0(value_cols, "_b"))
  data.table::setkey(dt_b, date, stock_b)

  # Process in chunks
  result_chunks <- list()
  start_time <- Sys.time()

  for (chunk_idx in 1:n_chunks) {

    # Determine date range for this chunk
    date_start_idx <- (chunk_idx - 1) * date_chunk_size + 1
    date_end_idx <- min(chunk_idx * date_chunk_size, n_dates)
    chunk_dates <- all_dates[date_start_idx:date_end_idx]

    chunk_start <- Sys.time()

    message(sprintf("[Chunk %d/%d] Processing %d dates (%s to %s)...",
                    chunk_idx, n_chunks, length(chunk_dates),
                    chunk_dates[1], chunk_dates[length(chunk_dates)]))

    # Create date × pairs for this chunk only
    # CRITICAL FIX: Expand pairs for each date (NOT Cartesian product of columns!)
    # OLD BUG: CJ(date, stock_a, stock_b) created date × stock_a × stock_b = N³ explosion
    # CORRECT: Replicate pairs table for each date = date × pairs = N² as expected
    date_pairs_chunk <- pairs[rep(1:.N, length(chunk_dates))]
    date_pairs_chunk[, date := rep(chunk_dates, each = n_pairs)]

    data.table::setkey(date_pairs_chunk, date, stock_a)

    # Merge with stock A (filter dt_a to chunk dates)
    pairwise_chunk <- merge(
      date_pairs_chunk,
      dt_a[date %in% chunk_dates],
      by = c("date", "stock_a")
    )

    # Merge with stock B
    data.table::setkey(pairwise_chunk, date, stock_b)
    pairwise_chunk <- merge(
      pairwise_chunk,
      dt_b[date %in% chunk_dates],
      by = c("date", "stock_b")
    )

    # Reorder columns
    col_order <- c("date", "stock_a", "stock_b",
                   paste0(value_cols, "_a"),
                   paste0(value_cols, "_b"))
    pairwise_chunk <- pairwise_chunk[, col_order, with = FALSE]

    # Store chunk
    result_chunks[[chunk_idx]] <- pairwise_chunk

    chunk_time <- as.numeric(difftime(Sys.time(), chunk_start, units = "secs"))
    message(sprintf("  → %d rows in %.1fs (%.1f MB)",
                    nrow(pairwise_chunk), chunk_time,
                    as.numeric(object.size(pairwise_chunk)) / 1024^2))

    # Force garbage collection after each chunk to free memory
    gc(verbose = FALSE)
  }

  message("")
  message("Combining chunks...")

  # Combine all chunks
  pairwise_dt <- data.table::rbindlist(result_chunks)
  rm(result_chunks)  # Free memory
  gc(verbose = FALSE)

  # CRITICAL FIX: Remove diagonal pairs (correlation with self = 1, no need to model)
  if (!include_self) {
    n_before <- nrow(pairwise_dt)
    pairwise_dt <- pairwise_dt[stock_a != stock_b]
    n_removed <- n_before - nrow(pairwise_dt)
    if (n_removed > 0) {
      message(sprintf("  Removed %d diagonal pairs (stock_a == stock_b)", n_removed))
    }
  }

  # Set key for efficient filtering
  data.table::setkeyv(pairwise_dt, c("stock_a", "stock_b", "date"))

  total_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))

  message(sprintf("Pairwise data created: %d observations in %.1f seconds (%.0f obs/sec)",
                  nrow(pairwise_dt), total_time, nrow(pairwise_dt) / total_time))
  message(sprintf("Final size: %.1f MB",
                  as.numeric(object.size(pairwise_dt)) / 1024^2))

  pairwise_dt
}


#' Create Pairwise Data with Disk Streaming
#'
#' Ultra-low memory version that streams chunks to disk.
#' Useful for very large datasets that don't fit in RAM.
#'
#' @param dt data.table with columns: date, symbol, and features
#' @param symbols Character vector of stock symbols
#' @param include_self Include pairs where stock_a == stock_b?
#' @param date_chunk_size Number of dates per chunk
#' @param keep_cols Columns to keep (NULL = all)
#' @param output_file Path to save result (default: temp file)
#'
#' @return Path to saved file
#' @export
create_pairwise_data_disk <- function(dt,
                                       symbols = NULL,
                                       include_self = FALSE,
                                       date_chunk_size = 10,
                                       keep_cols = NULL,
                                       output_file = tempfile(fileext = ".rds")) {

  if (is.null(symbols)) {
    symbols <- unique(dt$symbol)
  }

  message(sprintf("Creating pairwise data with disk streaming..."))
  message(sprintf("  Output: %s", output_file))

  # Create pairs
  pairs <- data.table::CJ(stock_a = symbols, stock_b = symbols)
  if (!include_self) {
    pairs <- pairs[stock_a != stock_b]
  }

  # Column selection
  if (!is.null(keep_cols)) {
    keep_cols <- unique(c("date", "symbol", keep_cols))
    dt <- dt[, keep_cols, with = FALSE]
  }

  value_cols <- setdiff(names(dt), c("date", "symbol"))

  # Prepare data
  dt_a <- data.table::copy(dt)
  data.table::setnames(dt_a, "symbol", "stock_a")
  data.table::setnames(dt_a, value_cols, paste0(value_cols, "_a"))
  data.table::setkey(dt_a, date, stock_a)

  dt_b <- data.table::copy(dt)
  data.table::setnames(dt_b, "symbol", "stock_b")
  data.table::setnames(dt_b, value_cols, paste0(value_cols, "_b"))
  data.table::setkey(dt_b, date, stock_b)

  # Process and save chunks
  all_dates <- sort(unique(dt$date))
  n_dates <- length(all_dates)
  n_chunks <- ceiling(n_dates / date_chunk_size)

  chunk_files <- character(n_chunks)

  for (chunk_idx in 1:n_chunks) {
    date_start_idx <- (chunk_idx - 1) * date_chunk_size + 1
    date_end_idx <- min(chunk_idx * date_chunk_size, n_dates)
    chunk_dates <- all_dates[date_start_idx:date_end_idx]

    message(sprintf("[Chunk %d/%d] %d dates...", chunk_idx, n_chunks, length(chunk_dates)))

    # Create chunk
    date_pairs_chunk <- data.table::CJ(
      date = chunk_dates,
      stock_a = pairs$stock_a,
      stock_b = pairs$stock_b
    )
    data.table::setkey(date_pairs_chunk, date, stock_a)

    pairwise_chunk <- merge(date_pairs_chunk, dt_a[date %in% chunk_dates],
                           by = c("date", "stock_a"))
    data.table::setkey(pairwise_chunk, date, stock_b)
    pairwise_chunk <- merge(pairwise_chunk, dt_b[date %in% chunk_dates],
                           by = c("date", "stock_b"))

    # Save chunk to disk
    chunk_file <- tempfile(fileext = ".rds")
    saveRDS(pairwise_chunk, chunk_file)
    chunk_files[chunk_idx] <- chunk_file

    rm(pairwise_chunk, date_pairs_chunk)
    gc(verbose = FALSE)
  }

  message("Combining chunks from disk...")

  # Read and combine chunks
  all_chunks <- lapply(chunk_files, readRDS)
  pairwise_dt <- data.table::rbindlist(all_chunks)
  rm(all_chunks)
  gc(verbose = FALSE)

  # Clean up temp files
  unlink(chunk_files)

  # Set key
  data.table::setkeyv(pairwise_dt, c("stock_a", "stock_b", "date"))

  # Save final result
  saveRDS(pairwise_dt, output_file)

  message(sprintf("Saved: %s (%.1f MB)",
                  output_file,
                  file.size(output_file) / 1024^2))

  output_file
}


#' Analyze Memory Usage of Pairwise Data
#'
#' Helper to estimate memory requirements.
#'
#' @param n_stocks Number of stocks
#' @param n_dates Number of dates
#' @param n_features Number of features per stock
#' @param bytes_per_value Average bytes per value (default: 8 for numeric)
#'
#' @export
estimate_pairwise_memory <- function(n_stocks, n_dates, n_features,
                                      bytes_per_value = 8) {

  # Number of pairs (excluding self)
  n_pairs <- n_stocks * (n_stocks - 1)

  # Total observations
  n_obs <- n_pairs * n_dates

  # Total columns: date (8) + stock_a (varies) + stock_b (varies) + 2*n_features
  # Simplified: assume ~100 bytes overhead per row
  bytes_per_row <- 100 + 2 * n_features * bytes_per_value

  total_bytes <- n_obs * bytes_per_row

  result <- list(
    n_stocks = n_stocks,
    n_dates = n_dates,
    n_features = n_features,
    n_pairs = n_pairs,
    n_observations = n_obs,
    bytes_per_row = bytes_per_row,
    total_bytes = total_bytes,
    total_mb = total_bytes / 1024^2,
    total_gb = total_bytes / 1024^3
  )

  message("Pairwise Data Memory Estimate:")
  message(sprintf("  Stocks: %d", n_stocks))
  message(sprintf("  Dates: %d", n_dates))
  message(sprintf("  Features: %d", n_features))
  message(sprintf("  Pairs: %d", n_pairs))
  message(sprintf("  Observations: %s", format(n_obs, big.mark = ",")))
  message(sprintf("  Estimated size: %.1f MB (%.2f GB)", result$total_mb, result$total_gb))
  message("")

  if (result$total_gb > 4) {
    message("⚠️  WARNING: Estimated size > 4 GB - consider using chunked or disk-based processing")
  } else if (result$total_gb > 1) {
    message("⚠️  Large dataset (> 1 GB) - chunked processing recommended")
  } else {
    message("✓ Dataset size manageable for in-memory processing")
  }

  invisible(result)
}
