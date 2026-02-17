#' Train Returns Quantile Model
#'
#' Generic function to train quantile models for returns (hedged or total).
#'
#' @param data data.table with features
#' @param target_col Target column name ("hedged_ret" or "log_ret" + horizon)
#' @param feature_cols Feature column names
#' @param tau Quantile levels to predict
#' @param train_end Last date for training
#' @param test_start First date for testing
#' @param test_end Last date for testing (optional, default: all data from test_start)
#' @param model_type Model type (default: "ranger")
#' @param seed Random seed
#'
#' @return List with model, train_data, test_data, test_predictions
#' @export
train_returns_quantiles <- function(data, target_col, feature_cols, tau,
                                     train_end, test_start, test_end = NULL,
                                     model_type = "ranger", seed = 42) {

  message(sprintf("Training Returns model: %s", target_col))

  # Get indices (no copy!)
  train_idx <- which(data$date <= train_end)

  if (is.null(test_end)) {
    test_idx <- which(data$date >= test_start)
  } else {
    test_idx <- which(data$date >= test_start & data$date <= test_end)
  }

  message(sprintf("  Train: %d obs, Test: %d obs", length(train_idx), length(test_idx)))

  # Extract only needed columns once (minimal copy)
  keep_cols <- c("symbol", "date", target_col, feature_cols)
  train_data <- data[train_idx, keep_cols, with = FALSE]
  test_data <- data[test_idx, keep_cols, with = FALSE]

  # Train - DISPATCH by model_type
  result <- if (model_type == "ranger") {
    train_predict_quantiles(
      train_dt = train_data,
      test_dt = test_data,
      target_col = target_col,
      feature_cols = feature_cols,
      tau = tau,
      num_trees = 100,  # Minimum for OOB quantile regression
      min_node_size = 200,  # Larger nodes = less RAM
      seed = seed
    )
  } else if (model_type == "linear") {
    train_predict_linear_quantiles(
      train_dt = train_data,
      test_dt = test_data,
      target_col = target_col,
      feature_cols = feature_cols,
      tau = tau,
      seed = seed
    )
  } else {
    stop("Unknown model_type: ", model_type, ". Must be 'ranger' or 'linear'")
  }

  # Add metadata
  result$test_predictions[, symbol := test_data$symbol]
  result$test_predictions[, actual := test_data[[target_col]]]
  # Don't store train_data to save RAM (but keep test_data for diagnostics)
  result$train_data <- NULL
  result$test_data <- test_data

  # Model-specific metrics
  if (model_type == "ranger") {
    message(sprintf("  OOB R²: %.4f", result$model$r.squared))
  } else if (model_type == "linear") {
    message(sprintf("  Model: Linear QR with %d quantiles", length(tau)))
  }

  result
}


#' Train Volatility Quantile Model
#'
#' Generic function to train quantile models for realized volatility.
#'
#' @param data data.table with features
#' @param target_col Target column name (e.g., "fwd_sd_21")
#' @param feature_cols Feature column names
#' @param tau Quantile levels to predict
#' @param train_end Last date for training
#' @param test_start First date for testing
#' @param test_end Last date for testing (optional, default: all data from test_start)
#' @param model_type Model type (default: "ranger")
#' @param seed Random seed
#'
#' @return List with model, train_data, test_data, test_predictions
#' @export
train_volatility_quantiles <- function(data, target_col, feature_cols, tau,
                                        train_end, test_start, test_end = NULL,
                                        model_type = "ranger", seed = 42) {

  message(sprintf("Training Volatility model: %s", target_col))

  # Get indices (no copy!)
  train_idx <- which(data$date <= train_end)

  if (is.null(test_end)) {
    test_idx <- which(data$date >= test_start)
  } else {
    test_idx <- which(data$date >= test_start & data$date <= test_end)
  }

  message(sprintf("  Train: %d obs, Test: %d obs", length(train_idx), length(test_idx)))

  # Extract only needed columns once (minimal copy)
  keep_cols <- c("symbol", "date", target_col, feature_cols)
  train_data <- data[train_idx, keep_cols, with = FALSE]
  test_data <- data[test_idx, keep_cols, with = FALSE]

  # Train - DISPATCH by model_type
  result <- if (model_type == "ranger") {
    train_predict_quantiles(
      train_dt = train_data,
      test_dt = test_data,
      target_col = target_col,
      feature_cols = feature_cols,
      tau = tau,
      num_trees = 100,  # Minimum for OOB quantile regression
      min_node_size = 200,  # Larger nodes = less RAM
      seed = seed
    )
  } else if (model_type == "linear") {
    train_predict_linear_quantiles(
      train_dt = train_data,
      test_dt = test_data,
      target_col = target_col,
      feature_cols = feature_cols,
      tau = tau,
      seed = seed
    )
  } else {
    stop("Unknown model_type: ", model_type, ". Must be 'ranger' or 'linear'")
  }

  # Add metadata
  result$test_predictions[, symbol := test_data$symbol]
  result$test_predictions[, actual := test_data[[target_col]]]
  # Don't store train_data to save RAM (but keep test_data for diagnostics)
  result$train_data <- NULL
  result$test_data <- test_data

  # Model-specific metrics
  if (model_type == "ranger") {
    message(sprintf("  OOB R²: %.4f", result$model$r.squared))
  } else if (model_type == "linear") {
    message(sprintf("  Model: Linear QR with %d quantiles", length(tau)))
  }

  result
}


#' Train Correlation Quantile Model
#'
#' Generic function to train quantile models for pairwise correlations.
#'
#' @param pairwise_data Pairwise data.table with cross-features
#' @param target_col Target column name (e.g., "fwd_corr_21")
#' @param feature_cols Cross-feature column names
#' @param tau Quantile levels to predict
#' @param train_end Last date for training
#' @param test_start First date for testing
#' @param test_end Last date for testing (optional, default: all data from test_start)
#' @param model_type Model type (default: "ranger")
#' @param seed Random seed
#'
#' @return List with model, train_data, test_data, test_predictions
#' @export
train_correlation_quantiles <- function(pairwise_data, target_col, feature_cols, tau,
                                         train_end, test_start, test_end = NULL,
                                         model_type = "ranger", seed = 42) {

  message(sprintf("Training Correlation model: %s", target_col))

  # Get indices (no copy!)
  train_idx <- which(pairwise_data$date <= train_end)

  if (is.null(test_end)) {
    test_idx <- which(pairwise_data$date >= test_start)
  } else {
    test_idx <- which(pairwise_data$date >= test_start & pairwise_data$date <= test_end)
  }

  message(sprintf("  Train: %d obs, Test: %d obs", length(train_idx), length(test_idx)))

  # Extract only needed columns once (minimal copy)
  keep_cols <- c("stock_a", "stock_b", "date", target_col, feature_cols)
  train_data <- pairwise_data[train_idx, keep_cols, with = FALSE]
  test_data <- pairwise_data[test_idx, keep_cols, with = FALSE]

  # DEBUG: Check for duplicates in test_data
  test_dup_check <- test_data[, .N, by=.(stock_a, stock_b, date)]
  max_dups <- max(test_dup_check$N)
  if (max_dups > 1) {
    message(sprintf("  ⚠️ WARNING: Test data has DUPLICATES! Max: %dx", max_dups))
    message(sprintf("     Unique (pair,date): %d, Total rows: %d",
                    nrow(test_dup_check), nrow(test_data)))
  } else {
    message(sprintf("  ✓ Test data OK: No duplicates"))
  }

  # Train - DISPATCH by model_type
  result <- if (model_type == "ranger") {
    train_predict_quantiles(
      train_dt = train_data,
      test_dt = test_data,
      target_col = target_col,
      feature_cols = feature_cols,
      tau = tau,
      num_trees = 100,  # Minimum for OOB quantile regression
      min_node_size = 200,  # Larger nodes = less RAM
      seed = seed
    )
  } else if (model_type == "linear") {
    train_predict_linear_quantiles(
      train_dt = train_data,
      test_dt = test_data,
      target_col = target_col,
      feature_cols = feature_cols,
      tau = tau,
      seed = seed
    )
  } else {
    stop("Unknown model_type: ", model_type, ". Must be 'ranger' or 'linear'")
  }

  # Add metadata
  result$test_predictions[, stock_a := test_data$stock_a]
  result$test_predictions[, stock_b := test_data$stock_b]
  result$test_predictions[, pair := paste0(stock_a, "-", stock_b)]
  result$test_predictions[, actual := test_data[[target_col]]]

  # Don't store full train/test data to save RAM
  result$train_data <- NULL
  result$test_data <- NULL

  # Model-specific metrics
  if (model_type == "ranger") {
    message(sprintf("  OOB R²: %.4f", result$model$r.squared))
  } else if (model_type == "linear") {
    message(sprintf("  Model: Linear QR with %d quantiles", length(tau)))
  }

  result
}
