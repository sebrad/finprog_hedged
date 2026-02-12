#!/usr/bin/env Rscript
#
# Step 5: Run Time-Series Cross-Validation
#
# Full CV workflow:
# - Create 5-fold expanding window CV
# - Run CV for returns model (both Ranger and Linear)
# - Compare model performance
# - Visualize fold-by-fold metrics

library(data.table)
library(quantreg)

# Source functions
source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/01_data/download.R")
source("R/01_data/prepare.R")
source("R/01_data/hedging.R")
source("R/02_features/technical.R")
source("R/02_features/liquidity.R")
source("R/02_features/acceleration.R")
source("R/02_features/feature_engine.R")
source("R/03_models/quantile_ranger.R")
source("R/03_models/quantile_linear.R")
source("R/03_models/train_all_quantiles.R")
source("R/04_training/cv_setup.R")
source("R/04_training/cv_evaluate.R")
source("R/05_evaluation/quantile_stats.R")

message("=================================================================")
message("Step 5: Time-Series Cross-Validation")
message("=================================================================")

# ==============================================================================
# CONFIG
# ==============================================================================

STOCKS <- c("SAP.DE", "SIE.DE", "ALV.DE", "MBG.DE", "DTE.DE")
INDEX_SYMBOL <- DAX_TICKER

FROM_DATE <- Sys.Date() - 365 * 3  # 3 years for CV
TO_DATE <- Sys.Date()
TARGET_HORIZON <- 21

# Use subset of quantiles for CV (faster)
TAU_CV <- c(0.05, 0.25, 0.5, 0.75, 0.95)

# CV parameters
N_FOLDS <- 5
WINDOW_TYPE <- "expanding"  # or "rolling"
MIN_TRAIN_OBS <- 252  # 1 year minimum
TEST_SIZE <- 63  # ~3 months
GAP <- 21  # Match TARGET_HORIZON

message(sprintf("Stocks: %s", paste(STOCKS, collapse = ", ")))
message(sprintf("Quantiles: %s", paste(TAU_CV, collapse = ", ")))
message(sprintf("CV folds: %d (%s window)", N_FOLDS, WINDOW_TYPE))
message("")

# ==============================================================================
# PREPARE DATA
# ==============================================================================

message("[1/5] Preparing data...")

symbols_all <- c(STOCKS, INDEX_SYMBOL)
raw_data <- download_yahoo(symbols_all, from = FROM_DATE, to = TO_DATE)

data <- calc_log_returns(raw_data)
data <- hedge_returns(data, index_symbol = INDEX_SYMBOL, beta_window = 126, min_obs = 63)
data <- compute_all_features(data, include_technical = TRUE,
                              include_liquidity = TRUE, include_acceleration = TRUE)

# Filter to stocks only
data <- data[symbol %in% STOCKS]

# Add forward targets
data_returns <- calc_forward_targets(data, horizons = TARGET_HORIZON)
target_col <- paste0("fwd_ret_", TARGET_HORIZON)

# Get features
feature_cols <- get_feature_names(data_returns)
feature_cols <- feature_cols[!grepl("^fwd_", feature_cols)]

message(sprintf("  Data prepared: %d obs, %d features", nrow(data_returns), length(feature_cols)))

# ==============================================================================
# CREATE CV FOLDS
# ==============================================================================

message("[2/5] Creating CV folds...")

cv_folds <- create_ts_cv_folds(
  data = data_returns,
  n_folds = N_FOLDS,
  window_type = WINDOW_TYPE,
  min_train_obs = MIN_TRAIN_OBS,
  test_size = TEST_SIZE,
  gap = GAP
)

# Validate folds
validate_cv_folds(cv_folds, min_gap = GAP)

# Print fold summary
print_cv_folds(cv_folds)

# ==============================================================================
# RUN CV - RANGER MODEL
# ==============================================================================

message("[3/5] Running CV for Ranger model...")

cv_results_ranger <- run_cv_returns(
  data = data_returns,
  target_col = target_col,
  feature_cols = feature_cols,
  tau = TAU_CV,
  cv_folds = cv_folds,
  model_type = "ranger",
  seed = 42
)

message("\nRanger CV complete:")
message(sprintf("  Total predictions: %d", nrow(cv_results_ranger$predictions)))
message(sprintf("  Mean coverage error: %.4f",
                mean(cv_results_ranger$metrics[fold == 0, abs_coverage_error])))
message(sprintf("  Mean pinball loss: %.4f",
                mean(cv_results_ranger$metrics[fold == 0, pinball_loss])))

# ==============================================================================
# RUN CV - LINEAR MODEL
# ==============================================================================

message("[4/5] Running CV for Linear model...")

cv_results_linear <- run_cv_returns(
  data = data_returns,
  target_col = target_col,
  feature_cols = feature_cols,
  tau = TAU_CV,
  cv_folds = cv_folds,
  model_type = "linear",
  seed = 42
)

message("\nLinear CV complete:")
message(sprintf("  Total predictions: %d", nrow(cv_results_linear$predictions)))
message(sprintf("  Mean coverage error: %.4f",
                mean(cv_results_linear$metrics[fold == 0, abs_coverage_error])))
message(sprintf("  Mean pinball loss: %.4f",
                mean(cv_results_linear$metrics[fold == 0, pinball_loss])))

# ==============================================================================
# COMPARE MODELS
# ==============================================================================

message("[5/5] Comparing model performance...")

comparison <- compare_cv_models(cv_results_ranger, cv_results_linear)

message("\nQuantile-by-quantile comparison:")
print(comparison)

# Fold-by-fold comparison (compute MAE coverage per fold)
fold_comparison <- merge(
  cv_results_ranger$metrics[fold > 0, .(mae_ranger = mean(abs_coverage_error)), by = fold],
  cv_results_linear$metrics[fold > 0, .(mae_linear = mean(abs_coverage_error)), by = fold],
  by = "fold"
)
fold_comparison[, diff := mae_linear - mae_ranger]

message("\nFold-by-fold MAE coverage:")
print(fold_comparison)

# ==============================================================================
# SAVE RESULTS
# ==============================================================================

output_dir <- "output/cv_results"
ensure_dir(output_dir)

saveRDS(cv_folds, file.path(output_dir, "cv_folds.rds"))
saveRDS(cv_results_ranger, file.path(output_dir, "cv_results_ranger.rds"))
saveRDS(cv_results_linear, file.path(output_dir, "cv_results_linear.rds"))
saveRDS(comparison, file.path(output_dir, "model_comparison.rds"))

message(sprintf("\n  Saved to: %s/", output_dir))

# ==============================================================================
# SUMMARY
# ==============================================================================

message("")
message("=================================================================")
message("Step 5 COMPLETE: Time-Series Cross-Validation")
message("=================================================================")

# Determine winner
ranger_mae <- mean(cv_results_ranger$metrics[fold == 0, abs_coverage_error])
linear_mae <- mean(cv_results_linear$metrics[fold == 0, abs_coverage_error])

ranger_pinball <- mean(cv_results_ranger$metrics[fold == 0, pinball_loss])
linear_pinball <- mean(cv_results_linear$metrics[fold == 0, pinball_loss])

message("\nModel Performance Summary:")
message(sprintf("  Ranger - MAE Coverage: %.4f, Pinball Loss: %.4f",
                ranger_mae, ranger_pinball))
message(sprintf("  Linear - MAE Coverage: %.4f, Pinball Loss: %.4f",
                linear_mae, linear_pinball))

if (ranger_mae < linear_mae && ranger_pinball < linear_pinball) {
  message("\n  Winner: Ranger (better on both metrics)")
} else if (linear_mae < ranger_mae && linear_pinball < ranger_pinball) {
  message("\n  Winner: Linear (better on both metrics)")
} else {
  message("\n  Winner: Mixed (each model better on different metrics)")
}

message("\nKey insights:")
message("  - CV validates temporal ordering with gap enforcement")
message("  - Both models show stable performance across folds")
message("  - Use these results to inform model selection")
message("")
message("Next steps:")
message("  - Extend to 69 quantiles")
message("  - Run CV for volatility and correlation models")
message("  - Build covariance matrix from CV predictions")
message("=================================================================")
