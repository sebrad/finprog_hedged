#' Train Linear Quantile Regression Model
#'
#' Uses quantreg::rq() for quantile regression (Koenker & Bassett 1978).
#' Fits separate linear models for each quantile level.
#'
#' @param dt data.table with features and target
#' @param target_col Name of target column
#' @param feature_cols Character vector of feature column names
#' @param tau Quantile level(s) to predict (default: 0.5)
#' @param seed Random seed (default: NULL)
#'
#' @return List with models, target_col, feature_cols, tau, and class attribute
#' @export
train_quantile_linear <- function(dt,
                                   target_col,
                                   feature_cols,
                                   tau = 0.5,
                                   seed = NULL) {

  # Set seed if provided
  if (!is.null(seed)) set.seed(seed)

  # Prepare data
  message(sprintf("  Input data: %d rows, %d features + 1 target", nrow(dt), length(feature_cols)))

  dt_model <- dt[, c(feature_cols, target_col), with = FALSE]
  n_before_na <- nrow(dt_model)
  dt_model <- na.omit(dt_model)
  n_after_na <- nrow(dt_model)

  message(sprintf("  After na.omit: %d rows (removed %d rows with NAs)",
                  n_after_na, n_before_na - n_after_na))

  if (nrow(dt_model) == 0) {
    stop("No complete cases after removing NAs")
  }

  if (nrow(dt_model) < 10) {
    warning(sprintf("Very few training observations (%d). Consider reducing features or extending date range.",
                    nrow(dt_model)))
  }

  # Remove zero-variance features
  feature_vars <- sapply(dt_model[, feature_cols, with = FALSE], var, na.rm = TRUE)
  zero_var_features <- names(feature_vars[feature_vars == 0 | is.na(feature_vars)])

  if (length(zero_var_features) > 0) {
    message(sprintf("  Removing %d zero-variance features", length(zero_var_features)))
    feature_cols <- setdiff(feature_cols, zero_var_features)
  }

  # Check for collinearity and remove highly correlated features
  if (length(feature_cols) > 1) {
    X <- as.matrix(dt_model[, feature_cols, with = FALSE])

    # Remove features with correlation > 0.95 (more aggressive than 0.99)
    cor_matrix <- cor(X, use = "complete.obs")
    high_cor <- which(abs(cor_matrix) > 0.95 & upper.tri(cor_matrix, diag = FALSE), arr.ind = TRUE)

    if (nrow(high_cor) > 0) {
      # Remove second feature in each highly correlated pair
      features_to_remove <- unique(colnames(cor_matrix)[high_cor[, 2]])
      message(sprintf("  Removing %d highly correlated features (cor > 0.95)", length(features_to_remove)))
      feature_cols <- setdiff(feature_cols, features_to_remove)
    }

    # Check matrix rank and remove features if needed
    X_clean <- as.matrix(dt_model[, feature_cols, with = FALSE])
    X_rank <- qr(X_clean)$rank
    n_features <- ncol(X_clean)

    if (X_rank < n_features) {
      message(sprintf("  Warning: Matrix rank (%d) < features (%d). Removing %d redundant features.",
                      X_rank, n_features, n_features - X_rank))

      # Use QR decomposition to identify independent columns
      qr_decomp <- qr(X_clean, LAPACK = FALSE)
      keep_cols <- qr_decomp$pivot[1:qr_decomp$rank]
      feature_cols <- feature_cols[keep_cols]

      message(sprintf("  Kept %d linearly independent features", length(feature_cols)))
    }
  }

  if (length(feature_cols) == 0) {
    stop("No valid features remaining after preprocessing")
  }

  # Update dt_model to only include cleaned features
  dt_model <- dt_model[, c(feature_cols, target_col), with = FALSE]

  # Create formula
  formula <- as.formula(paste(target_col, "~", paste(feature_cols, collapse = " + ")))

  # Train models (one per tau)
  message(sprintf("Training Linear Quantile Regression: %d obs, %d features, tau = %s",
                  nrow(dt_model), length(feature_cols), paste(tau, collapse = ", ")))

  models <- lapply(tau, function(q) {
    # Try Barrodale-Roberts first, fallback to other methods if singular
    model <- tryCatch({
      quantreg::rq(
        formula = formula,
        data = dt_model,
        tau = q,
        method = "br"  # Barrodale-Roberts algorithm (robust for many quantiles)
      )
    }, error = function(e) {
      if (grepl("Singular design matrix", e$message)) {
        message(sprintf("  Warning: Singular matrix for tau=%.3f, trying method='fn'", q))
        tryCatch({
          quantreg::rq(
            formula = formula,
            data = dt_model,
            tau = q,
            method = "fn"  # Frisch-Newton interior point method
          )
        }, error = function(e2) {
          message(sprintf("  Warning: method='fn' also failed for tau=%.3f, trying method='pfn'", q))
          quantreg::rq(
            formula = formula,
            data = dt_model,
            tau = q,
            method = "pfn"  # Primal-dual interior point method
          )
        })
      } else {
        stop(e)
      }
    })
    model
  })

  # Name models by quantile
  names(models) <- paste0("q_", tau)

  # Create model object with metadata (use cleaned feature_cols)
  model_obj <- list(
    models = models,
    target_col = target_col,
    feature_cols = feature_cols,  # These are the cleaned features
    tau = tau,
    n_obs = nrow(dt_model),
    n_features = length(feature_cols)
  )

  class(model_obj) <- c("quantile_linear", "list")

  message(sprintf("Models trained: %d quantiles", length(tau)))

  model_obj
}


#' Predict Quantiles from Linear Quantile Regression Models
#'
#' @param model Model object from train_quantile_linear()
#' @param newdata data.table with features (or NULL for training data)
#' @param tau Quantile level(s) to predict (must match training tau)
#'
#' @return data.table with quantile predictions
#' @export
predict_linear_quantiles <- function(model, newdata = NULL, tau = 0.5) {

  if (is.null(newdata)) {
    stop("newdata is required for quantile prediction")
  }

  n_rows <- nrow(newdata)

  # Select feature columns - keep only those used in training
  newdata_features <- newdata[, model$feature_cols, with = FALSE]

  # Identify rows with complete data
  complete_rows <- complete.cases(newdata_features)
  n_complete <- sum(complete_rows)

  if (n_complete == 0) {
    warning("No complete cases in newdata - all predictions will be NA")
  } else if (n_complete < n_rows) {
    message(sprintf("  Note: %d/%d rows have missing features, predictions will be NA for those",
                    n_rows - n_complete, n_rows))
  }

  # Predict quantiles
  message(sprintf("Predicting %d quantiles for %d observations (%d complete cases)",
                  length(tau), n_rows, n_complete))

  # Check if requested tau matches trained tau
  if (!all(tau %in% model$tau)) {
    stop("Requested tau values must match trained tau values")
  }

  # Initialize prediction matrix with NAs
  pred_matrix <- matrix(NA_real_, nrow = n_rows, ncol = length(tau))
  colnames(pred_matrix) <- paste0("q_", tau)

  # Predict only for complete cases
  if (n_complete > 0) {
    for (j in seq_along(tau)) {
      q <- tau[j]
      model_name <- paste0("q_", q)
      rq_model <- model$models[[model_name]]

      # Predict using the quantreg model (only for complete cases)
      pred_complete <- predict(rq_model, newdata = newdata_features[complete_rows, ])

      # Fill in predictions for complete cases
      pred_matrix[complete_rows, j] <- pred_complete
    }
  }

  # Convert to data.table
  pred_dt <- data.table::as.data.table(pred_matrix)

  pred_dt
}


#' Train and Predict Linear Quantile Regression in One Step
#'
#' Convenience wrapper for training and immediate prediction.
#'
#' @param train_dt Training data
#' @param test_dt Test data (optional, if NULL returns training predictions)
#' @param target_col Target column name
#' @param feature_cols Feature column names
#' @param tau Quantile level(s)
#' @param seed Random seed (default: NULL)
#'
#' @return List with model and test_predictions
#' @export
train_predict_linear_quantiles <- function(train_dt, test_dt = NULL,
                                           target_col, feature_cols, tau = 0.5,
                                           seed = NULL) {

  # Train model
  model <- train_quantile_linear(
    dt = train_dt,
    target_col = target_col,
    feature_cols = feature_cols,
    tau = tau,
    seed = seed
  )

  # Predict on test data if provided
  if (!is.null(test_dt)) {
    test_pred <- predict_linear_quantiles(model, newdata = test_dt, tau = tau)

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
