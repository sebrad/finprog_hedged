#' Backtest Helper Functions
#'
#' Functions for managing yearly training artifacts and monthly optimization
#' in the walk-forward backtest framework.
#'
#' Key features:
#' - Separate directories per year (no overwrites)
#' - Model and prediction caching
#' - Resumable backtests (skip existing artifacts)
#' - Efficient monthly result aggregation

library(data.table)

# ==============================================================================
# DIRECTORY MANAGEMENT
# ==============================================================================

#' Ensure Year Directory Structure Exists
#'
#' Creates all subdirectories for a given year if they don't exist.
#'
#' @param year Year (integer)
#' @param base_dir Base directory (e.g., "output/backtest")
#' @return Character vector of created directory paths
ensure_year_directories <- function(year, base_dir) {

  year_dir <- file.path(base_dir, sprintf("year_%d", year))
  models_dir <- file.path(year_dir, "models")
  predictions_dir <- file.path(year_dir, "predictions")
  monthly_dir <- file.path(year_dir, "monthly")

  # Create all directories
  for (dir in c(year_dir, models_dir, predictions_dir, monthly_dir)) {
    if (!dir.exists(dir)) {
      dir.create(dir, recursive = TRUE)
    }
  }

  return(list(
    year_dir = year_dir,
    models_dir = models_dir,
    predictions_dir = predictions_dir,
    monthly_dir = monthly_dir
  ))
}

# ==============================================================================
# MODEL MANAGEMENT
# ==============================================================================

#' Save Yearly Models
#'
#' Saves all 5 trained models to disk for a given year.
#'
#' @param year Year (integer)
#' @param models_list Named list with model objects:
#'   - hedged_returns_model
#'   - hedged_volatility_model
#'   - hedged_correlation_model
#'   - total_returns_model
#'   - total_correlation_model
#' @param base_dir Base directory
#' @return Invisible TRUE on success
save_yearly_models <- function(year, models_list, base_dir) {

  dirs <- ensure_year_directories(year, base_dir)

  # Save each model
  model_names <- c(
    "hedged_returns_model",
    "hedged_volatility_model",
    "hedged_correlation_model",
    "total_returns_model",
    "total_correlation_model"
  )

  for (name in model_names) {
    if (name %in% names(models_list)) {
      file_path <- file.path(dirs$models_dir, paste0(name, ".rds"))
      saveRDS(models_list[[name]], file_path)
    } else {
      warning(sprintf("Model '%s' not found in models_list", name))
    }
  }

  invisible(TRUE)
}

#' Load Yearly Models
#'
#' Loads all 5 trained models from disk for a given year.
#'
#' @param year Year (integer)
#' @param base_dir Base directory
#' @return Named list with 5 model objects
load_yearly_models <- function(year, base_dir) {

  year_dir <- file.path(base_dir, sprintf("year_%d", year))
  models_dir <- file.path(year_dir, "models")

  if (!dir.exists(models_dir)) {
    stop(sprintf("Models directory not found: %s", models_dir))
  }

  # Load each model
  models_list <- list()

  model_names <- c(
    "hedged_returns_model",
    "hedged_volatility_model",
    "hedged_correlation_model",
    "total_returns_model",
    "total_correlation_model"
  )

  for (name in model_names) {
    file_path <- file.path(models_dir, paste0(name, ".rds"))
    if (file.exists(file_path)) {
      models_list[[name]] <- readRDS(file_path)
    } else {
      stop(sprintf("Model file not found: %s", file_path))
    }
  }

  return(models_list)
}

#' Check if Models Exist
#'
#' Checks if all 5 model files exist for a given year.
#'
#' @param year_dir Year directory path
#' @return Logical
models_exist <- function(year_dir) {

  models_dir <- file.path(year_dir, "models")

  if (!dir.exists(models_dir)) {
    return(FALSE)
  }

  # Check all 5 model files
  model_names <- c(
    "hedged_returns_model.rds",
    "hedged_volatility_model.rds",
    "hedged_correlation_model.rds",
    "total_returns_model.rds",
    "total_correlation_model.rds"
  )

  all_exist <- all(sapply(model_names, function(name) {
    file.exists(file.path(models_dir, name))
  }))

  return(all_exist)
}

# ==============================================================================
# PREDICTION MANAGEMENT
# ==============================================================================

#' Save Yearly Predictions
#'
#' Saves all 5 prediction data.tables to disk for a given year.
#'
#' @param year Year (integer)
#' @param predictions_list Named list with prediction data.tables:
#'   - hedged_returns_pred
#'   - hedged_volatility_pred
#'   - hedged_correlation_pred
#'   - total_returns_pred
#'   - total_correlation_pred
#' @param base_dir Base directory
#' @return Invisible TRUE on success
save_yearly_predictions <- function(year, predictions_list, base_dir) {

  dirs <- ensure_year_directories(year, base_dir)

  # Save each prediction set
  pred_names <- c(
    "hedged_returns_pred",
    "hedged_volatility_pred",
    "hedged_correlation_pred",
    "total_returns_pred",
    "total_correlation_pred"
  )

  for (name in pred_names) {
    if (name %in% names(predictions_list)) {
      file_path <- file.path(dirs$predictions_dir, paste0(name, ".rds"))
      saveRDS(predictions_list[[name]], file_path)
    } else {
      warning(sprintf("Predictions '%s' not found in predictions_list", name))
    }
  }

  invisible(TRUE)
}

#' Load Yearly Predictions
#'
#' Loads all 5 prediction data.tables from disk for a given year.
#'
#' @param year Year (integer)
#' @param base_dir Base directory
#' @return Named list with 5 prediction data.tables
load_yearly_predictions <- function(year, base_dir) {

  year_dir <- file.path(base_dir, sprintf("year_%d", year))
  predictions_dir <- file.path(year_dir, "predictions")

  if (!dir.exists(predictions_dir)) {
    stop(sprintf("Predictions directory not found: %s", predictions_dir))
  }

  # Load each prediction set
  predictions_list <- list()

  pred_names <- c(
    "hedged_returns_pred",
    "hedged_volatility_pred",
    "hedged_correlation_pred",
    "total_returns_pred",
    "total_correlation_pred"
  )

  for (name in pred_names) {
    file_path <- file.path(predictions_dir, paste0(name, ".rds"))
    if (file.exists(file_path)) {
      predictions_list[[name]] <- readRDS(file_path)
    } else {
      stop(sprintf("Prediction file not found: %s", file_path))
    }
  }

  return(predictions_list)
}

#' Check if Predictions Exist
#'
#' Checks if all 5 prediction files exist for a given year.
#'
#' @param year_dir Year directory path
#' @return Logical
predictions_exist <- function(year_dir) {

  predictions_dir <- file.path(year_dir, "predictions")

  if (!dir.exists(predictions_dir)) {
    return(FALSE)
  }

  # Check all 5 prediction files
  pred_names <- c(
    "hedged_returns_pred.rds",
    "hedged_volatility_pred.rds",
    "hedged_correlation_pred.rds",
    "total_returns_pred.rds",
    "total_correlation_pred.rds"
  )

  all_exist <- all(sapply(pred_names, function(name) {
    file.exists(file.path(predictions_dir, name))
  }))

  return(all_exist)
}

# ==============================================================================
# MONTHLY DATA EXTRACTION
# ==============================================================================

#' Extract Month Predictions
#'
#' Subsets full-year predictions to a specific month's date range.
#'
#' @param returns_predictions Full-year returns predictions (data.table)
#' @param correlation_predictions Full-year correlation predictions (data.table)
#' @param month_start First day of month (Date)
#' @param month_end Last day of month (Date)
#' @return Named list with month-specific predictions
extract_month_predictions <- function(returns_predictions,
                                      correlation_predictions,
                                      month_start,
                                      month_end) {

  # Filter returns to month
  month_returns <- returns_predictions[date >= month_start & date <= month_end]

  # Filter correlations to month
  month_correlations <- correlation_predictions[date >= month_start & date <= month_end]

  return(list(
    returns = month_returns,
    correlation = month_correlations
  ))
}

# ==============================================================================
# RESULTS MANAGEMENT
# ==============================================================================

#' Save Monthly Results
#'
#' Saves monthly portfolio results to disk.
#'
#' @param month_result List with monthly results
#' @param year_dir Year directory path
#' @param month Month number (1-12)
#' @return Invisible TRUE on success
save_monthly_results <- function(month_result, year_dir, month) {

  monthly_dir <- file.path(year_dir, "monthly")

  if (!dir.exists(monthly_dir)) {
    dir.create(monthly_dir, recursive = TRUE)
  }

  file_path <- file.path(monthly_dir, sprintf("month_%02d.rds", month))
  saveRDS(month_result, file_path)

  invisible(TRUE)
}

#' Load Monthly Results
#'
#' Loads monthly portfolio results from disk.
#'
#' @param year_dir Year directory path
#' @param month Month number (1-12)
#' @return List with monthly results
load_monthly_results <- function(year_dir, month) {

  file_path <- file.path(year_dir, "monthly", sprintf("month_%02d.rds", month))

  if (!file.exists(file_path)) {
    stop(sprintf("Monthly result file not found: %s", file_path))
  }

  return(readRDS(file_path))
}

#' Save Year Summary
#'
#' Aggregates and saves summary statistics for a full year.
#'
#' @param monthly_results List of 12 monthly result lists
#' @param year_dir Year directory path
#' @return Invisible TRUE on success
save_year_summary <- function(monthly_results, year_dir) {

  # Convert to data.table
  results_dt <- rbindlist(monthly_results, fill = TRUE)

  # Calculate year-level metrics
  successful_months <- results_dt[success == TRUE]

  summary <- list(
    year = unique(results_dt$year),
    n_months = nrow(results_dt),
    n_successful = nrow(successful_months),
    capital_start = results_dt[1, capital_start],
    capital_end = results_dt[nrow(results_dt), capital_end],
    total_pnl = sum(successful_months$net_pnl, na.rm = TRUE),
    total_return_pct = if (nrow(successful_months) > 0) {
      ((results_dt[nrow(results_dt), capital_end] - results_dt[1, capital_start]) /
        results_dt[1, capital_start]) * 100
    } else {
      NA_real_
    },
    avg_monthly_return_pct = if (nrow(successful_months) > 0) {
      mean(successful_months$net_pnl / successful_months$capital_start * 100, na.rm = TRUE)
    } else {
      NA_real_
    },
    total_transaction_costs = sum(successful_months$transaction_costs, na.rm = TRUE),
    total_tax = sum(successful_months$tax, na.rm = TRUE),
    monthly_results = results_dt
  )

  # Save summary
  saveRDS(summary, file.path(year_dir, "year_summary.rds"))

  invisible(TRUE)
}

#' Load Year Summary
#'
#' Loads year summary from disk.
#'
#' @param year_dir Year directory path
#' @return List with year summary
load_year_summary <- function(year_dir) {

  file_path <- file.path(year_dir, "year_summary.rds")

  if (!file.exists(file_path)) {
    stop(sprintf("Year summary file not found: %s", file_path))
  }

  return(readRDS(file_path))
}

# ==============================================================================
# FINAL AGGREGATION
# ==============================================================================

#' Aggregate All Results
#'
#' Combines all yearly results into a single data.table.
#'
#' @param base_dir Base directory (e.g., "output/backtest")
#' @return data.table with all periods
aggregate_all_results <- function(base_dir) {

  # Find all year directories
  year_dirs <- list.dirs(base_dir, recursive = FALSE, full.names = TRUE)
  year_dirs <- year_dirs[grepl("year_\\d{4}", basename(year_dirs))]

  if (length(year_dirs) == 0) {
    warning("No year directories found")
    return(data.table())
  }

  # Load all year summaries
  all_monthly_results <- list()

  for (year_dir in year_dirs) {

    summary_file <- file.path(year_dir, "year_summary.rds")

    if (file.exists(summary_file)) {
      summary <- readRDS(summary_file)
      all_monthly_results[[length(all_monthly_results) + 1]] <- summary$monthly_results
    } else {
      # If no summary, try to load individual monthly files
      monthly_dir <- file.path(year_dir, "monthly")

      if (dir.exists(monthly_dir)) {
        monthly_files <- list.files(monthly_dir, pattern = "month_\\d{2}\\.rds",
                                     full.names = TRUE)

        for (file in monthly_files) {
          month_result <- readRDS(file)
          all_monthly_results[[length(all_monthly_results) + 1]] <-
            as.data.table(list(month_result))
        }
      }
    }
  }

  # Combine all results
  if (length(all_monthly_results) > 0) {
    final_results <- rbindlist(all_monthly_results, fill = TRUE)

    # Sort by year and month
    if (all(c("year", "month") %in% names(final_results))) {
      setorder(final_results, year, month)
    }

    return(final_results)
  } else {
    return(data.table())
  }
}

#' Save Backtest Configuration
#'
#' Saves backtest configuration to disk for reproducibility.
#'
#' @param config Named list with configuration parameters
#' @param output_dir Output directory
#' @return Invisible TRUE on success
save_backtest_config <- function(config, output_dir) {

  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  file_path <- file.path(output_dir, "config.rds")
  saveRDS(config, file_path)

  invisible(TRUE)
}

#' Load Backtest Configuration
#'
#' Loads backtest configuration from disk.
#'
#' @param output_dir Output directory
#' @return Named list with configuration parameters
load_backtest_config <- function(output_dir) {

  file_path <- file.path(output_dir, "config.rds")

  if (!file.exists(file_path)) {
    stop(sprintf("Config file not found: %s", file_path))
  }

  return(readRDS(file_path))
}
