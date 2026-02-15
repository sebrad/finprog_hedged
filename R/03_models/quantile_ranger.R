#' Train Quantile Ranger Model
#'
#' Uses Random Forest for quantile regression (Meinshausen 2006).
#' Predicts conditional quantiles of the target variable.
#'
#' @param dt data.table with features and target
#' @param target_col Name of target column
#' @param feature_cols Character vector of feature column names
#' @param tau Quantile level(s) to predict (default: 0.5)
#' @param num_trees Number of trees (default: 500)
#' @param mtry Number of features per split (default: NULL = sqrt(p))
#' @param min_node_size Minimum node size (default: 5)
#' @param sample_fraction Fraction of observations per tree (default: 1.0)
#' @param num_threads Number of threads (default: NULL = all available cores)
#' @param seed Random seed (default: NULL)
#'
#' @return ranger model object with quantile regression enabled
#' @export
train_quantile_ranger <- function(dt,
                                   target_col,
                                   feature_cols,
                                   tau = 0.5,
                                   num_trees = 100,
                                   mtry = NULL,
                                   min_node_size = 200,
                                   sample_fraction = 1.0,
                                   num_threads = NULL,
                                   seed = NULL) {

  # Set seed if provided
  if (!is.null(seed)) set.seed(seed)

  # Set threads (NULL = use all available cores)
  if (is.null(num_threads)) {
    num_threads <- parallel::detectCores()
  }

  message(sprintf("Using %d threads for training", num_threads))

  # Prepare data (assume columns already selected upstream)
  # Check for NAs efficiently (no copy)
  complete_idx <- complete.cases(dt)

  if (sum(complete_idx) == 0) {
    stop("No complete cases after removing NAs")
  }

  # Only copy if there are actually NAs
  if (all(complete_idx)) {
    dt_model <- dt  # No NAs - no copy needed!
  } else {
    dt_model <- dt[complete_idx]  # Has NAs - minimal copy
    message(sprintf("  Removed %d rows with NAs", sum(!complete_idx)))
  }

  # Limit observations per tree to max 10,000
  n_obs <- nrow(dt_model)
  max_obs_per_tree <- 1e4

  if (n_obs > max_obs_per_tree) {
    sample_fraction <- max_obs_per_tree / n_obs
    message(sprintf("  Limiting to %.0f obs/tree (%.1f%% of %d obs)",
                    max_obs_per_tree, sample_fraction * 100, n_obs))
  } else {
    # Use provided sample_fraction or default 1.0
    if (sample_fraction > 1.0) sample_fraction <- 1.0
  }

  # Create formula
  formula <- as.formula(paste(target_col, "~", paste(feature_cols, collapse = " + ")))

  # Train model
  message(sprintf("Training Quantile Ranger: %d obs, %d features, tau = %s",
                  nrow(dt_model), length(feature_cols), paste(tau, collapse = ", ")))

  model <- ranger::ranger(
    formula = formula,
    data = dt_model,
    num.trees = num_trees,
    mtry = mtry,
    min.node.size = min_node_size,
    sample.fraction = sample_fraction,
    num.threads = num_threads,
    quantreg = TRUE,  # Enable quantile regression
    keep.inbag = TRUE,  # Required for quantile prediction
    seed = seed
  )

  # Add metadata
  model$target_col <- target_col
  model$feature_cols <- feature_cols
  model$tau <- tau

  message(sprintf("Model trained: OOB R² = %.4f", model$r.squared))

  model
}


#' Predict Quantiles from Ranger Model
#'
#' @param model ranger model object from train_quantile_ranger()
#' @param newdata data.table with features (or NULL for training data)
#' @param tau Quantile level(s) to predict
#' @param num_threads Number of threads (default: NULL = use model's setting or all cores)
#'
#' @return data.table with quantile predictions
#' @export
predict_quantiles <- function(model, newdata = NULL, tau = 0.5, num_threads = NULL) {

  if (is.null(newdata)) {
    stop("newdata is required for quantile prediction")
  }

  # Set threads
  if (is.null(num_threads)) {
    num_threads <- parallel::detectCores()
  }

  # Select feature columns
  newdata_features <- newdata[, model$feature_cols, with = FALSE]

  # Check for NAs
  if (any(is.na(newdata_features))) {
    warning("NAs detected in newdata - predictions will be NA for those rows")
  }

  # Predict quantiles
  message(sprintf("Predicting %d quantiles for %d observations (%d threads)",
                  length(tau), nrow(newdata), num_threads))

  predictions <- lapply(tau, function(q) {
    pred <- predict(model, data = newdata_features, type = "quantiles",
                    quantiles = q, num.threads = num_threads)
    pred$predictions[, 1]  # Extract quantile predictions
  })

  # Combine into data.table
  pred_dt <- data.table::as.data.table(predictions)
  names(pred_dt) <- paste0("q_", tau)

  pred_dt
}


#' Train and Predict in One Step
#'
#' Convenience wrapper for training and immediate prediction.
#'
#' @param train_dt Training data
#' @param test_dt Test data (optional, if NULL returns training predictions)
#' @param target_col Target column name
#' @param feature_cols Feature column names
#' @param tau Quantile level(s)
#' @param ... Additional arguments passed to train_quantile_ranger()
#'
#' @return List with model, train_predictions, test_predictions
#' @export
train_predict_quantiles <- function(train_dt, test_dt = NULL,
                                     target_col, feature_cols, tau = 0.5, ...) {

  # Train model
  model <- train_quantile_ranger(
    dt = train_dt,
    target_col = target_col,
    feature_cols = feature_cols,
    tau = tau,
    ...
  )

  # Predict on test data if provided
  if (!is.null(test_dt)) {
    test_pred <- predict_quantiles(model, newdata = test_dt, tau = tau)

    # Add date if available
    if ("date" %in% names(test_dt)) {
      test_pred[, date := test_dt$date]
    }

    # Add symbol if available (not present in pairwise data)
    if ("symbol" %in% names(test_dt)) {
      test_pred[, symbol := test_dt$symbol]
    }

    # Add actual target values
    test_pred[, actual := test_dt[[target_col]]]
  } else {
    test_pred <- NULL
  }

  list(
    model = model,
    test_predictions = test_pred
  )
}
