#!/usr/bin/env Rscript
#
# Step 2b: 69 Quantiles - TOTAL RETURNS (Use Case 2)
#
# Total returns approach (with market exposure):
# - Target: log_ret (includes beta/market exposure)
# - Correlation: log_ret correlations
# - Stocks: Stocks + Index
# - Use: Asset Allocation, Portfolio Optimization, Market Timing

library(data.table)

# Source functions
source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/01_data/download.R")
source("R/01_data/prepare.R")
source("R/01_data/hedging.R")
source("R/01_data/pairwise_data.R")
source("R/02_features/technical.R")
source("R/02_features/liquidity.R")
source("R/02_features/acceleration.R")
source("R/02_features/feature_engine.R")
source("R/02_features/cross_features.R")
source("R/03_models/quantile_ranger.R")
source("R/03_models/train_all_quantiles.R")

# ==============================================================================
# CONFIG - USE CASE 2: TOTAL (With Market Exposure)
# ==============================================================================

USE_CASE <- "total"
STOCKS <- c("SAP.DE", "SIE.DE", "ALV.DE", "MBG.DE", "DTE.DE")
INDEX_SYMBOL <- DAX_TICKER

FROM_DATE <- Sys.Date() - 365 * 2
TO_DATE <- Sys.Date()
TRAIN_END <- Sys.Date() - 90
TEST_START <- TRAIN_END + 21
TARGET_HORIZON <- 21
TAU <- DEFAULT_TAU

# Use Case specific settings
TARGET_RETURN_COL <- "log_ret"  # Total returns!
CORRELATION_RETURN_COL <- "log_ret"
ALL_SYMBOLS <- c(STOCKS, INDEX_SYMBOL)  # Include index!

message("=================================================================")
message("Step 2b: 69 Quantiles - TOTAL RETURNS (Use Case 2)")
message("=================================================================")
message(sprintf("Use Case: %s (With Market Exposure)", USE_CASE))
message(sprintf("Target: %s", TARGET_RETURN_COL))
message(sprintf("Assets: %s (INCLUDING INDEX)", paste(ALL_SYMBOLS, collapse = ", ")))
message(sprintf("Quantiles: %d", length(TAU)))
message("")

# ==============================================================================
# PREPARE BASE DATA
# ==============================================================================

message("[1/5] Preparing base data...")

raw_data <- download_yahoo(ALL_SYMBOLS, from = FROM_DATE, to = TO_DATE)

data <- calc_log_returns(raw_data)
# Note: Still compute hedging for beta feature, but target is log_ret
data <- hedge_returns(data, index_symbol = INDEX_SYMBOL, beta_window = 126, min_obs = 63)
data <- compute_all_features(data, include_technical = TRUE,
                               include_liquidity = TRUE, include_acceleration = TRUE)

# Keep ALL symbols (stocks + index)
message(sprintf("  Base data prepared: %d obs (stocks + index)", nrow(data)))

# ==============================================================================
# MODEL 1: RETURNS (log_ret)
# ==============================================================================

message("[2/5] Training Returns model (log_ret, 69 quantiles)...")

data_returns <- calc_forward_targets(data, horizons = TARGET_HORIZON)
target_returns <- paste0("fwd_ret_", TARGET_HORIZON)

features_returns <- get_feature_names(data_returns)
features_returns <- features_returns[!grepl("^fwd_", features_returns)]

result_returns <- train_returns_quantiles(
  data = data_returns,
  target_col = target_returns,
  feature_cols = features_returns,
  tau = TAU,
  train_end = TRAIN_END,
  test_start = TEST_START,
  model_type = "ranger",
  seed = 42
)

# ==============================================================================
# MODEL 2: VOLATILITY (fwd_sd)
# ==============================================================================

message("[3/5] Training Volatility model (fwd_sd, 69 quantiles)...")

data_volatility <- calc_forward_volatility(data, horizons = TARGET_HORIZON, annualize = FALSE)
target_volatility <- paste0("fwd_sd_", TARGET_HORIZON)

result_volatility <- train_volatility_quantiles(
  data = data_volatility,
  target_col = target_volatility,
  feature_cols = features_returns,  # Same features as returns
  tau = TAU,
  train_end = TRAIN_END,
  test_start = TEST_START,
  model_type = "ranger",
  seed = 42
)

# ==============================================================================
# MODEL 3: CORRELATION (log_ret correlations)
# ==============================================================================

message("[4/5] Training Correlation model (log_ret corr, 69 quantiles)...")

# Recreate data for pairwise
data_for_pairs <- calc_log_returns(raw_data)
data_for_pairs <- hedge_returns(data_for_pairs, index_symbol = INDEX_SYMBOL,
                                  beta_window = 126, min_obs = 63)
data_for_pairs <- compute_all_features(data_for_pairs, include_technical = TRUE,
                                        include_liquidity = TRUE, include_acceleration = TRUE)

# Include ALL symbols for pairwise (stocks + index)
pairwise_data <- create_pairwise_data(data_for_pairs, symbols = ALL_SYMBOLS, include_self = FALSE)
pairwise_data <- calc_forward_correlation(pairwise_data, horizon = TARGET_HORIZON,
                                           min_obs = 10, return_col = CORRELATION_RETURN_COL)
pairwise_data <- create_cross_features(pairwise_data)

target_correlation <- paste0("fwd_corr_", TARGET_HORIZON)
features_correlation <- get_cross_feature_names(pairwise_data)

result_correlation <- train_correlation_quantiles(
  pairwise_data = pairwise_data,
  target_col = target_correlation,
  feature_cols = features_correlation,
  tau = TAU,
  train_end = TRAIN_END,
  test_start = TEST_START,
  model_type = "ranger",
  seed = 42
)

# ==============================================================================
# SAVE RESULTS
# ==============================================================================

message("[5/5] Saving results...")

output_dir <- "output/total_69q"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

saveRDS(result_returns$test_predictions, file.path(output_dir, "returns_predictions.rds"))
saveRDS(result_volatility$test_predictions, file.path(output_dir, "volatility_predictions.rds"))
saveRDS(result_correlation$test_predictions, file.path(output_dir, "correlation_predictions.rds"))

message(sprintf("  Saved to: %s/", output_dir))

# ==============================================================================
# SUMMARY
# ==============================================================================

message("")
message("=================================================================")
message("Step 2b COMPLETE: TOTAL RETURNS (69 Quantiles)")
message("=================================================================")
message(sprintf("Returns model (log_ret) OOB R²: %.4f", result_returns$model$r.squared))
message(sprintf("Volatility model (fwd_sd) OOB R²: %.4f", result_volatility$model$r.squared))
message(sprintf("Correlation model (log_ret corr) OOB R²: %.4f", result_correlation$model$r.squared))
message("")
message("Saved predictions:")
message(sprintf("  - %s/returns_predictions.rds", output_dir))
message(sprintf("  - %s/volatility_predictions.rds", output_dir))
message(sprintf("  - %s/correlation_predictions.rds", output_dir))
message("")
message("Next: Plausi checks, then Covariance Matrix derivation")
message("=================================================================")
