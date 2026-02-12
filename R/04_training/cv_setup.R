#' Create Time-Series Cross-Validation Folds
#'
#' Creates folds for time-series cross-validation with respect for temporal ordering.
#' Supports expanding window (training set grows) and rolling window (fixed training size).
#'
#' @param data data.table with date column
#' @param n_folds Number of CV folds (default: 5)
#' @param window_type "expanding" (default) or "rolling"
#' @param min_train_obs Minimum observations in training set (default: 252 = 1 year)
#' @param test_size Number of observations in test set (default: 63 = ~3 months)
#' @param gap Gap between train and test sets in days (default: 21 = TARGET_HORIZON)
#'
#' @return List of folds, each with train_end, test_start, test_end dates
#' @export
create_ts_cv_folds <- function(data,
                                n_folds = 5,
                                window_type = "expanding",
                                min_train_obs = 252,
                                test_size = 63,
                                gap = 21) {

  # Extract unique sorted dates
  unique_dates <- sort(unique(data$date))
  n_dates <- length(unique_dates)

  message(sprintf("Creating %d time-series CV folds:", n_folds))
  message(sprintf("  Total dates: %d", n_dates))
  message(sprintf("  Window type: %s", window_type))
  message(sprintf("  Min train obs: %d", min_train_obs))
  message(sprintf("  Test size: %d", test_size))
  message(sprintf("  Gap: %d days", gap))

  # Check if we have enough data
  min_required <- min_train_obs + gap + test_size
  if (n_dates < min_required) {
    stop(sprintf("Insufficient data: need at least %d dates, have %d",
                 min_required, n_dates))
  }

  # Calculate fold split points
  # We need to leave room for: last test set + gap + min training before first fold
  max_split_idx <- n_dates - test_size - gap
  min_split_idx <- min_train_obs

  if (max_split_idx <= min_split_idx) {
    stop("Cannot create folds with given parameters")
  }

  # Create evenly spaced split points
  split_indices <- round(seq(from = min_split_idx,
                              to = max_split_idx,
                              length.out = n_folds))

  # Create folds
  folds <- lapply(seq_len(n_folds), function(i) {
    split_idx <- split_indices[i]

    # Training end date
    if (window_type == "expanding") {
      # Expanding window: start from beginning
      train_end <- unique_dates[split_idx]
    } else if (window_type == "rolling") {
      # Rolling window: fixed size training window
      train_start_idx <- max(1, split_idx - min_train_obs + 1)
      train_end <- unique_dates[split_idx]
    } else {
      stop("window_type must be 'expanding' or 'rolling'")
    }

    # Test start date (after gap)
    test_start_idx <- split_idx + gap
    if (test_start_idx > n_dates) {
      stop(sprintf("Fold %d: test_start_idx %d exceeds available dates %d",
                   i, test_start_idx, n_dates))
    }
    test_start <- unique_dates[test_start_idx]

    # Test end date
    test_end_idx <- min(test_start_idx + test_size - 1, n_dates)
    test_end <- unique_dates[test_end_idx]

    fold <- list(
      fold_id = i,
      train_end = train_end,
      test_start = test_start,
      test_end = test_end,
      train_n_dates = split_idx,
      test_n_dates = test_end_idx - test_start_idx + 1
    )

    message(sprintf("  Fold %d: train up to %s, test %s to %s (%d train dates, %d test dates)",
                    i, train_end, test_start, test_end,
                    fold$train_n_dates, fold$test_n_dates))

    fold
  })

  # Add metadata
  attr(folds, "n_folds") <- n_folds
  attr(folds, "window_type") <- window_type
  attr(folds, "min_train_obs") <- min_train_obs
  attr(folds, "test_size") <- test_size
  attr(folds, "gap") <- gap

  message("CV folds created successfully")

  folds
}


#' Print summary of CV folds
#'
#' @param folds List of CV folds from create_ts_cv_folds()
#' @export
print_cv_folds <- function(folds) {
  cat("Time-Series Cross-Validation Folds\n")
  cat(sprintf("Number of folds: %d\n", attr(folds, "n_folds")))
  cat(sprintf("Window type: %s\n", attr(folds, "window_type")))
  cat(sprintf("Min train observations: %d\n", attr(folds, "min_train_obs")))
  cat(sprintf("Test size: %d\n", attr(folds, "test_size")))
  cat(sprintf("Gap: %d days\n\n", attr(folds, "gap")))

  for (fold in folds) {
    cat(sprintf("Fold %d:\n", fold$fold_id))
    cat(sprintf("  Train: [start] to %s (%d dates)\n",
                fold$train_end, fold$train_n_dates))
    cat(sprintf("  Test:  %s to %s (%d dates)\n",
                fold$test_start, fold$test_end, fold$test_n_dates))
    cat(sprintf("  Gap:   %d days between train and test\n\n",
                as.numeric(fold$test_start - fold$train_end)))
  }

  invisible(folds)
}


#' Validate CV folds integrity
#'
#' Checks that folds respect temporal ordering and have no data leakage.
#'
#' @param folds List of CV folds from create_ts_cv_folds()
#' @param min_gap Minimum gap required (default: 21)
#' @return TRUE if valid, stops with error otherwise
#' @export
validate_cv_folds <- function(folds, min_gap = 21) {

  n_folds <- length(folds)

  for (i in seq_len(n_folds)) {
    fold <- folds[[i]]

    # Check temporal ordering
    if (fold$train_end >= fold$test_start) {
      stop(sprintf("Fold %d: train_end (%s) >= test_start (%s)",
                   i, fold$train_end, fold$test_start))
    }

    if (fold$test_start > fold$test_end) {
      stop(sprintf("Fold %d: test_start (%s) > test_end (%s)",
                   i, fold$test_start, fold$test_end))
    }

    # Check gap
    actual_gap <- as.numeric(fold$test_start - fold$train_end)
    if (actual_gap < min_gap) {
      stop(sprintf("Fold %d: gap (%d days) < minimum required (%d days)",
                   i, actual_gap, min_gap))
    }

    # Check that folds are ordered (test sets don't overlap)
    if (i < n_folds) {
      next_fold <- folds[[i + 1]]
      if (fold$test_end >= next_fold$test_start) {
        warning(sprintf("Fold %d and %d: overlapping test sets", i, i + 1))
      }
    }
  }

  message("CV folds validation passed")
  TRUE
}
