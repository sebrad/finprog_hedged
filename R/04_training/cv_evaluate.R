#' Compute Quantile Regression Metrics
#'
#' Computes coverage, pinball loss, and other metrics for quantile predictions.
#'
#' @param predictions data.table with actual values and quantile predictions (q_*)
#' @param tau Vector of quantile levels
#'
#' @return data.table with metrics for each quantile
#' @export
compute_quantile_metrics <- function(predictions, tau) {

  metrics_list <- lapply(tau, function(q) {
    q_col <- paste0("q_", q)

    if (!q_col %in% names(predictions)) {
      warning(sprintf("Quantile column %s not found in predictions", q_col))
      return(NULL)
    }

    # Remove NAs
    pred_clean <- predictions[!is.na(actual) & !is.na(get(q_col))]

    if (nrow(pred_clean) == 0) {
      warning(sprintf("No valid predictions for quantile %s", q))
      return(NULL)
    }

    actual <- pred_clean$actual
    predicted <- pred_clean[[q_col]]

    # Coverage: proportion of actuals below the quantile prediction
    coverage <- mean(actual <= predicted)

    # Pinball loss (also called quantile loss)
    residual <- actual - predicted
    pinball_loss <- mean(ifelse(residual >= 0,
                                 q * residual,
                                 (q - 1) * residual))

    # Coverage error (deviation from theoretical coverage)
    coverage_error <- coverage - q

    # Absolute coverage error
    abs_coverage_error <- abs(coverage_error)

    data.table::data.table(
      tau = q,
      coverage = coverage,
      coverage_error = coverage_error,
      abs_coverage_error = abs_coverage_error,
      pinball_loss = pinball_loss,
      n_obs = nrow(pred_clean)
    )
  })

  # Combine metrics
  metrics <- data.table::rbindlist(metrics_list)

  metrics
}


#' Run Cross-Validation for Quantile Regression
#'
#' Runs k-fold time-series cross-validation for quantile regression models.
#'
#' @param data data.table with features and target
#' @param target_col Target column name
#' @param feature_cols Feature column names
#' @param tau Quantile levels to predict
#' @param cv_folds List of CV folds from create_ts_cv_folds()
#' @param model_type Model type ("ranger" or "linear")
#' @param add_target_fn Optional function to add target column (e.g., calc_forward_targets)
#' @param seed Random seed (default: 42)
#'
#' @return List with predictions, metrics, and models
#' @export
run_cv_quantile <- function(data,
                             target_col,
                             feature_cols,
                             tau,
                             cv_folds,
                             model_type = "ranger",
                             add_target_fn = NULL,
                             seed = 42) {

  message(sprintf("Running CV with %d folds for %s model", length(cv_folds), model_type))

  # Apply target function if provided
  if (!is.null(add_target_fn)) {
    message("Applying target calculation function...")
    data <- add_target_fn(data)
  }

  # Check if target column exists
  if (!target_col %in% names(data)) {
    stop(sprintf("Target column '%s' not found in data", target_col))
  }

  # Storage for results
  all_predictions <- list()
  all_metrics <- list()
  all_models <- list()

  # Run CV for each fold
  for (i in seq_along(cv_folds)) {
    fold <- cv_folds[[i]]
    fold_id <- fold$fold_id

    message(sprintf("\nFold %d/%d: train up to %s, test %s to %s",
                    fold_id, length(cv_folds),
                    fold$train_end, fold$test_start, fold$test_end))

    # Split data
    train_data <- data[date <= fold$train_end]
    test_data <- data[date >= fold$test_start & date <= fold$test_end]

    message(sprintf("  Train: %d obs, Test: %d obs",
                    nrow(train_data), nrow(test_data)))

    # Train model based on type
    if (model_type == "ranger") {
      result <- train_predict_quantiles(
        train_dt = train_data,
        test_dt = test_data,
        target_col = target_col,
        feature_cols = feature_cols,
        tau = tau,
        num_trees = 500,
        min_node_size = 10,
        seed = seed
      )
    } else if (model_type == "linear") {
      result <- train_predict_linear_quantiles(
        train_dt = train_data,
        test_dt = test_data,
        target_col = target_col,
        feature_cols = feature_cols,
        tau = tau,
        seed = seed
      )
    } else {
      stop(sprintf("Unknown model_type: %s", model_type))
    }

    # Add fold metadata to predictions
    predictions <- result$test_predictions
    predictions[, fold := fold_id]

    # Compute metrics for this fold
    fold_metrics <- compute_quantile_metrics(predictions, tau)
    fold_metrics[, fold := fold_id]

    # Compute fold-level summaries
    mae_cov <- mean(fold_metrics$abs_coverage_error)
    mean_pb <- mean(fold_metrics$pinball_loss)

    message(sprintf("  Mean coverage error: %.4f", mae_cov))
    message(sprintf("  Mean pinball loss: %.4f", mean_pb))

    # Store results
    all_predictions[[i]] <- predictions
    all_metrics[[i]] <- fold_metrics
    all_models[[i]] <- result$model
  }

  # Combine all folds
  combined_predictions <- data.table::rbindlist(all_predictions)
  combined_metrics <- data.table::rbindlist(all_metrics)

  # Compute overall metrics
  overall_metrics <- compute_quantile_metrics(combined_predictions, tau)
  overall_metrics[, fold := 0]  # 0 indicates overall

  # Combine fold-specific and overall metrics
  all_metrics_combined <- rbind(combined_metrics, overall_metrics)

  # Compute overall summary statistics
  overall_mae_cov <- mean(overall_metrics$abs_coverage_error)
  overall_mean_pb <- mean(overall_metrics$pinball_loss)

  message("\n=== Overall CV Results ===")
  message(sprintf("Total predictions: %d", nrow(combined_predictions)))
  message(sprintf("Mean coverage error: %.4f", overall_mae_cov))
  message(sprintf("Mean pinball loss: %.4f", overall_mean_pb))

  list(
    predictions = combined_predictions,
    metrics = all_metrics_combined,
    models = all_models,
    cv_folds = cv_folds,
    model_type = model_type,
    target_col = target_col,
    feature_cols = feature_cols,
    tau = tau
  )
}


#' Run Cross-Validation for Returns Model
#'
#' Convenience wrapper for returns quantile CV.
#'
#' @param data data.table with features
#' @param target_col Target column name
#' @param feature_cols Feature column names
#' @param tau Quantile levels
#' @param cv_folds CV folds
#' @param model_type Model type
#' @param seed Random seed
#'
#' @return CV results
#' @export
run_cv_returns <- function(data, target_col, feature_cols, tau,
                            cv_folds, model_type = "ranger", seed = 42) {
  run_cv_quantile(
    data = data,
    target_col = target_col,
    feature_cols = feature_cols,
    tau = tau,
    cv_folds = cv_folds,
    model_type = model_type,
    seed = seed
  )
}


#' Run Cross-Validation for Volatility Model
#'
#' Convenience wrapper for volatility quantile CV.
#'
#' @param data data.table with features
#' @param target_col Target column name
#' @param feature_cols Feature column names
#' @param tau Quantile levels
#' @param cv_folds CV folds
#' @param model_type Model type
#' @param seed Random seed
#'
#' @return CV results
#' @export
run_cv_volatility <- function(data, target_col, feature_cols, tau,
                               cv_folds, model_type = "ranger", seed = 42) {
  run_cv_quantile(
    data = data,
    target_col = target_col,
    feature_cols = feature_cols,
    tau = tau,
    cv_folds = cv_folds,
    model_type = model_type,
    seed = seed
  )
}


#' Run Cross-Validation for Correlation Model
#'
#' Convenience wrapper for correlation quantile CV.
#'
#' @param pairwise_data Pairwise data.table
#' @param target_col Target column name
#' @param feature_cols Feature column names
#' @param tau Quantile levels
#' @param cv_folds CV folds
#' @param model_type Model type
#' @param seed Random seed
#'
#' @return CV results
#' @export
run_cv_correlation <- function(pairwise_data, target_col, feature_cols, tau,
                                cv_folds, model_type = "ranger", seed = 42) {
  run_cv_quantile(
    data = pairwise_data,
    target_col = target_col,
    feature_cols = feature_cols,
    tau = tau,
    cv_folds = cv_folds,
    model_type = model_type,
    seed = seed
  )
}


#' Compare Model Performance Across CV Folds
#'
#' Compares Ranger vs Linear model performance.
#'
#' @param cv_results_ranger CV results for Ranger model
#' @param cv_results_linear CV results for Linear model
#'
#' @return data.table with comparison metrics
#' @export
compare_cv_models <- function(cv_results_ranger, cv_results_linear) {

  # Extract overall metrics (fold = 0)
  metrics_ranger <- cv_results_ranger$metrics[fold == 0]
  metrics_linear <- cv_results_linear$metrics[fold == 0]

  # Merge by tau
  comparison <- merge(
    metrics_ranger[, .(tau, coverage_ranger = coverage,
                       pinball_ranger = pinball_loss)],
    metrics_linear[, .(tau, coverage_linear = coverage,
                       pinball_linear = pinball_loss)],
    by = "tau"
  )

  # Compute differences
  comparison[, coverage_diff := coverage_linear - coverage_ranger]
  comparison[, pinball_diff := pinball_linear - pinball_ranger]

  # Compute summary statistics
  mae_ranger <- mean(metrics_ranger$abs_coverage_error)
  mae_linear <- mean(metrics_linear$abs_coverage_error)
  pinball_ranger <- mean(metrics_ranger$pinball_loss)
  pinball_linear <- mean(metrics_linear$pinball_loss)

  message("\n=== Model Comparison ===")
  message(sprintf("Mean absolute coverage error - Ranger: %.4f", mae_ranger))
  message(sprintf("Mean absolute coverage error - Linear: %.4f", mae_linear))
  message(sprintf("Mean pinball loss - Ranger: %.4f", pinball_ranger))
  message(sprintf("Mean pinball loss - Linear: %.4f", pinball_linear))

  comparison
}
