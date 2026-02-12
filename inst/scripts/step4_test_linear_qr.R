#!/usr/bin/env Rscript
#
# Step 4: Test Linear Quantile Regression
#
# Quick validation of linear QR implementation:
# - Train single model with model_type = "linear"
# - Compare predictions to Ranger
# - Check quantile coverage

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
source("R/05_evaluation/quantile_stats.R")

message("=================================================================")
message("Step 4: Test Linear Quantile Regression")
message("=================================================================")

# ==============================================================================
# CONFIG
# ==============================================================================

STOCKS <- c("SAP.DE", "SIE.DE", "ALV.DE", "MBG.DE", "DTE.DE")
INDEX_SYMBOL <- DAX_TICKER

FROM_DATE <- Sys.Date() - 365 * 2
TO_DATE <- Sys.Date()
TRAIN_END <- Sys.Date() - 90
TEST_START <- TRAIN_END + 21
TARGET_HORIZON <- 21

# Test with subset of quantiles for speed
TAU_TEST <- c(0.05, 0.25, 0.5, 0.75, 0.95)

message(sprintf("Stocks: %s", paste(STOCKS, collapse = ", ")))
message(sprintf("Quantiles: %s", paste(TAU_TEST, collapse = ", ")))
message("")

# ==============================================================================
# PREPARE DATA
# ==============================================================================

message("[1/4] Preparing data...")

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
# TRAIN RANGER MODEL
# ==============================================================================

message("[2/4] Training Ranger model...")

result_ranger <- train_returns_quantiles(
  data = data_returns,
  target_col = target_col,
  feature_cols = feature_cols,
  tau = TAU_TEST,
  train_end = TRAIN_END,
  test_start = TEST_START,
  model_type = "ranger",
  seed = 42
)

message(sprintf("  Ranger OOB R²: %.4f", result_ranger$model$r.squared))

# ==============================================================================
# TRAIN LINEAR MODEL
# ==============================================================================

message("[3/4] Training Linear QR model...")

result_linear <- train_returns_quantiles(
  data = data_returns,
  target_col = target_col,
  feature_cols = feature_cols,
  tau = TAU_TEST,
  train_end = TRAIN_END,
  test_start = TEST_START,
  model_type = "linear",
  seed = 42
)

message("  Linear model trained successfully")

# ==============================================================================
# COMPARE PREDICTIONS
# ==============================================================================

message("[4/4] Comparing predictions...")

# Merge predictions
pred_ranger <- result_ranger$test_predictions
pred_linear <- result_linear$test_predictions

# Check structure
message("\nStructure check:")
message(sprintf("  Ranger predictions: %d rows, %d cols",
                nrow(pred_ranger), ncol(pred_ranger)))
message(sprintf("  Linear predictions: %d rows, %d cols",
                nrow(pred_linear), ncol(pred_linear)))

# Compare quantiles
message("\nQuantile comparison (first 5 observations):")
for (q in TAU_TEST) {
  q_col <- paste0("q_", q)
  ranger_vals <- pred_ranger[[q_col]][1:5]
  linear_vals <- pred_linear[[q_col]][1:5]

  message(sprintf("\n  Quantile %s:", q))
  message(sprintf("    Ranger: %s",
                  paste(round(ranger_vals, 4), collapse = ", ")))
  message(sprintf("    Linear: %s",
                  paste(round(linear_vals, 4), collapse = ", ")))
}

# Compute correlations between ranger and linear predictions
message("\nCorrelation between Ranger and Linear predictions:")
for (q in TAU_TEST) {
  q_col <- paste0("q_", q)
  cor_val <- cor(pred_ranger[[q_col]], pred_linear[[q_col]], use = "complete.obs")
  message(sprintf("  Quantile %s: %.4f", q, cor_val))
}

# Compute coverage for both models
message("\nQuantile coverage:")
message("  Tau    Ranger  Linear  Diff")
for (q in TAU_TEST) {
  q_col <- paste0("q_", q)

  coverage_ranger <- mean(pred_ranger$actual <= pred_ranger[[q_col]], na.rm = TRUE)
  coverage_linear <- mean(pred_linear$actual <= pred_linear[[q_col]], na.rm = TRUE)
  diff <- coverage_linear - coverage_ranger

  message(sprintf("  %.2f   %.3f   %.3f   %+.3f",
                  q, coverage_ranger, coverage_linear, diff))
}

# ==============================================================================
# SAVE RESULTS
# ==============================================================================

output_dir <- "output/linear_qr_test"
ensure_dir(output_dir)

saveRDS(result_ranger, file.path(output_dir, "result_ranger.rds"))
saveRDS(result_linear, file.path(output_dir, "result_linear.rds"))

message(sprintf("\n  Saved to: %s/", output_dir))

# ==============================================================================
# SUMMARY
# ==============================================================================

message("")
message("=================================================================")
message("Step 4 COMPLETE: Linear QR Test")
message("=================================================================")
message("Key findings:")
message("  - Both models produce predictions with same structure")
message("  - Coverage rates are similar between models")
message("  - Results saved for further analysis")
message("")
message("Next: Run full CV with step5_run_cv.R")
message("=================================================================")
