#!/usr/bin/env Rscript
#
# Step 2: Extend to 69 Quantiles
#
# Train all 3 models (Returns, Volatility, Correlation) with 69 quantiles
# and create comprehensive visualizations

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

# ==============================================================================
# CONFIG
# ==============================================================================

TEST_STOCKS <- c("SAP.DE", "SIE.DE", "ALV.DE", "MBG.DE", "DTE.DE")
INDEX_SYMBOL <- DAX_TICKER

FROM_DATE <- Sys.Date() - 365 * 2
TO_DATE <- Sys.Date()

TRAIN_END <- Sys.Date() - 90
TEST_START <- TRAIN_END + 21

TARGET_HORIZON <- 21

# Use DEFAULT_TAU (69 quantiles)
TAU <- DEFAULT_TAU

message("=================================================================")
message("Step 2: Extend to 69 Quantiles")
message("=================================================================")
message(sprintf("Stocks: %s", paste(TEST_STOCKS, collapse = ", ")))
message(sprintf("Quantiles: %d (from DEFAULT_TAU)", length(TAU)))
message(sprintf("Training period: %s to %s", FROM_DATE, TRAIN_END))
message(sprintf("Test period: %s to %s", TEST_START, TO_DATE))
message("")

# ==============================================================================
# PREPARE BASE DATA (shared by all models)
# ==============================================================================

message("[1/4] Preparing base data...")

symbols_all <- c(TEST_STOCKS, INDEX_SYMBOL)
raw_data <- download_yahoo(symbols_all, from = FROM_DATE, to = TO_DATE)

data <- calc_log_returns(raw_data)
data <- hedge_returns(data, index_symbol = INDEX_SYMBOL, beta_window = 126, min_obs = 63)

data <- compute_all_features(
  data,
  include_technical = TRUE,
  include_liquidity = TRUE,
  include_acceleration = TRUE
)

message(sprintf("  Base data prepared: %d obs", nrow(data)))

# ==============================================================================
# MODEL 1: RETURNS (69 QUANTILES)
# ==============================================================================

message("[2/4] Training Returns model (69 quantiles)...")

# Add target
data_returns <- calc_forward_targets(data, horizons = TARGET_HORIZON)
target_returns <- paste0("fwd_ret_", TARGET_HORIZON)

# Split
train_returns <- data_returns[date <= TRAIN_END]
test_returns <- data_returns[date >= TEST_START]

# Features
features_returns <- get_feature_names(data_returns)
features_returns <- features_returns[!grepl("^fwd_", features_returns)]

# Train
result_returns <- train_predict_quantiles(
  train_dt = train_returns,
  test_dt = test_returns,
  target_col = target_returns,
  feature_cols = features_returns,
  tau = TAU,
  num_trees = 500,
  min_node_size = 10,
  seed = 42
)

predictions_returns <- result_returns$test_predictions
predictions_returns[, symbol := test_returns$symbol]

message(sprintf("  Returns model OOB R²: %.4f", result_returns$model$r.squared))

# ==============================================================================
# MODEL 2: VOLATILITY (69 QUANTILES)
# ==============================================================================

message("[3/4] Training Volatility model (69 quantiles)...")

# Add target
data_volatility <- calc_forward_volatility(data, horizons = TARGET_HORIZON, annualize = FALSE)
target_volatility <- paste0("fwd_sd_", TARGET_HORIZON)

# Split
train_volatility <- data_volatility[date <= TRAIN_END]
test_volatility <- data_volatility[date >= TEST_START]

# Features (same as returns)
features_volatility <- features_returns

# Train
result_volatility <- train_predict_quantiles(
  train_dt = train_volatility,
  test_dt = test_volatility,
  target_col = target_volatility,
  feature_cols = features_volatility,
  tau = TAU,
  num_trees = 500,
  min_node_size = 10,
  seed = 42
)

predictions_volatility <- result_volatility$test_predictions
predictions_volatility[, symbol := test_volatility$symbol]

message(sprintf("  Volatility model OOB R²: %.4f", result_volatility$model$r.squared))

# ==============================================================================
# MODEL 3: CORRELATION (69 QUANTILES)
# ==============================================================================

message("[4/4] Training Correlation model (69 quantiles)...")

# Create pairwise data
pairwise_data <- create_pairwise_data(data, symbols = TEST_STOCKS, include_self = FALSE)
pairwise_data <- calc_forward_correlation(pairwise_data, horizon = TARGET_HORIZON,
                                           min_obs = 10, return_col = "hedged_ret")
pairwise_data <- create_cross_features(pairwise_data)

target_correlation <- paste0("fwd_corr_", TARGET_HORIZON)

# Split
train_correlation <- pairwise_data[date <= TRAIN_END]
test_correlation <- pairwise_data[date >= TEST_START]

# Features
features_correlation <- get_cross_feature_names(pairwise_data)

# Train
result_correlation <- train_predict_quantiles(
  train_dt = train_correlation,
  test_dt = test_correlation,
  target_col = target_correlation,
  feature_cols = features_correlation,
  tau = TAU,
  num_trees = 500,
  min_node_size = 10,
  seed = 42
)

predictions_correlation <- result_correlation$test_predictions
predictions_correlation[, stock_a := test_correlation$stock_a]
predictions_correlation[, stock_b := test_correlation$stock_b]
predictions_correlation[, pair := paste0(stock_a, "-", stock_b)]

message(sprintf("  Correlation model OOB R²: %.4f", result_correlation$model$r.squared))

# ==============================================================================
# SAVE PREDICTIONS
# ==============================================================================

message("Saving predictions...")

dir.create("output/models_69q", showWarnings = FALSE, recursive = TRUE)

saveRDS(predictions_returns, "output/models_69q/returns_predictions.rds")
saveRDS(predictions_volatility, "output/models_69q/volatility_predictions.rds")
saveRDS(predictions_correlation, "output/models_69q/correlation_predictions.rds")

message("  Saved: output/models_69q/*.rds")

# ==============================================================================
# VISUALIZATIONS
# ==============================================================================

message("Creating visualizations...")

dir.create("output/step2_69quantiles", showWarnings = FALSE, recursive = TRUE)

# Helper: Get actual values
predictions_returns[, actual := test_returns[[target_returns]]]
predictions_volatility[, actual := test_volatility[[target_volatility]]]
predictions_correlation[, actual := test_correlation[[target_correlation]]]

# ============================================================
# VIZ 1: FAN CHARTS (Returns)
# ============================================================

pdf("output/step2_69quantiles/returns_fan_chart.pdf", width = 12, height = 8)

for (stock in TEST_STOCKS) {
  stock_pred <- predictions_returns[symbol == stock]

  if (nrow(stock_pred) > 0) {
    par(mfrow = c(1, 1), mar = c(4, 4, 3, 1))

    # Get quantile columns
    q_cols <- grep("^q_", names(stock_pred), value = TRUE)
    q_values <- as.numeric(gsub("q_", "", q_cols))

    # Plot setup
    plot(stock_pred$date, stock_pred$actual,
         type = "n",
         main = sprintf("%s - Returns Fan Chart (69 Quantiles)", stock),
         xlab = "Date", ylab = "Hedged Returns (1M forward)",
         ylim = range(c(stock_pred$actual, as.matrix(stock_pred[, ..q_cols])), na.rm = TRUE))

    # Add fan (quantile bands)
    colors <- colorRampPalette(c("lightblue", "blue", "darkblue"))(length(q_cols))
    for (i in seq_along(q_cols)) {
      lines(stock_pred$date, stock_pred[[q_cols[i]]], col = colors[i], lwd = 0.5)
    }

    # Highlight key quantiles
    lines(stock_pred$date, stock_pred$q_0.05, col = "red", lwd = 2, lty = 2)
    lines(stock_pred$date, stock_pred$q_0.5, col = "blue", lwd = 2)
    lines(stock_pred$date, stock_pred$q_0.95, col = "red", lwd = 2, lty = 2)

    # Add actual
    points(stock_pred$date, stock_pred$actual, pch = 16, cex = 0.5, col = "black")

    abline(h = 0, col = "gray", lty = 2)

    legend("topleft",
           legend = c("Actual", "Q(0.05)", "Q(0.5)", "Q(0.95)", "All quantiles"),
           col = c("black", "red", "blue", "red", "lightblue"),
           pch = c(16, NA, NA, NA, NA),
           lty = c(NA, 2, 1, 2, 1),
           lwd = c(NA, 2, 2, 2, 0.5),
           cex = 0.7)
    grid()
  }
}

dev.off()
message("  Saved: output/step2_69quantiles/returns_fan_chart.pdf")

# ============================================================
# VIZ 2: FAN CHARTS (Volatility)
# ============================================================

pdf("output/step2_69quantiles/volatility_fan_chart.pdf", width = 12, height = 8)

for (stock in TEST_STOCKS) {
  stock_pred <- predictions_volatility[symbol == stock]

  if (nrow(stock_pred) > 0) {
    par(mfrow = c(1, 1), mar = c(4, 4, 3, 1))

    q_cols <- grep("^q_", names(stock_pred), value = TRUE)

    plot(stock_pred$date, stock_pred$actual,
         type = "n",
         main = sprintf("%s - Volatility Fan Chart (69 Quantiles)", stock),
         xlab = "Date", ylab = "Realized Volatility (1M, not annualized)",
         ylim = range(c(stock_pred$actual, as.matrix(stock_pred[, ..q_cols])), na.rm = TRUE))

    colors <- colorRampPalette(c("lightblue", "blue", "darkblue"))(length(q_cols))
    for (i in seq_along(q_cols)) {
      lines(stock_pred$date, stock_pred[[q_cols[i]]], col = colors[i], lwd = 0.5)
    }

    lines(stock_pred$date, stock_pred$q_0.05, col = "red", lwd = 2, lty = 2)
    lines(stock_pred$date, stock_pred$q_0.5, col = "blue", lwd = 2)
    lines(stock_pred$date, stock_pred$q_0.95, col = "red", lwd = 2, lty = 2)

    points(stock_pred$date, stock_pred$actual, pch = 16, cex = 0.5, col = "black")

    legend("topleft",
           legend = c("Actual", "Q(0.05)", "Q(0.5)", "Q(0.95)"),
           col = c("black", "red", "blue", "red"),
           pch = c(16, NA, NA, NA),
           lty = c(NA, 2, 1, 2),
           lwd = c(NA, 2, 2, 2),
           cex = 0.7)
    grid()
  }
}

dev.off()
message("  Saved: output/step2_69quantiles/volatility_fan_chart.pdf")

# ============================================================
# VIZ 3: QUANTILE COVERAGE (all 69 quantiles)
# ============================================================

pdf("output/step2_69quantiles/quantile_coverage_all.pdf", width = 14, height = 10)

par(mfrow = c(3, 1), mar = c(4, 4, 3, 1))

# Returns coverage
q_cols_ret <- grep("^q_", names(predictions_returns), value = TRUE)
tau_values <- as.numeric(gsub("q_", "", q_cols_ret))

coverage_ret <- sapply(q_cols_ret, function(qcol) {
  mean(predictions_returns$actual <= predictions_returns[[qcol]], na.rm = TRUE)
})

plot(tau_values, coverage_ret,
     type = "l", col = "blue", lwd = 2,
     main = "Returns - Quantile Coverage (All 69 Quantiles)",
     xlab = "Theoretical Quantile (tau)", ylab = "Empirical Coverage",
     ylim = c(0, 1))
abline(a = 0, b = 1, col = "red", lwd = 2, lty = 2)
grid()
legend("topleft", legend = c("Actual", "Ideal (45° line)"),
       col = c("blue", "red"), lwd = 2, lty = c(1, 2))

# Volatility coverage
coverage_vol <- sapply(q_cols_ret, function(qcol) {
  mean(predictions_volatility$actual <= predictions_volatility[[qcol]], na.rm = TRUE)
})

plot(tau_values, coverage_vol,
     type = "l", col = "blue", lwd = 2,
     main = "Volatility - Quantile Coverage (All 69 Quantiles)",
     xlab = "Theoretical Quantile (tau)", ylab = "Empirical Coverage",
     ylim = c(0, 1))
abline(a = 0, b = 1, col = "red", lwd = 2, lty = 2)
grid()

# Correlation coverage
coverage_corr <- sapply(q_cols_ret, function(qcol) {
  mean(predictions_correlation$actual <= predictions_correlation[[qcol]], na.rm = TRUE)
})

plot(tau_values, coverage_corr,
     type = "l", col = "blue", lwd = 2,
     main = "Correlation - Quantile Coverage (All 69 Quantiles)",
     xlab = "Theoretical Quantile (tau)", ylab = "Empirical Coverage",
     ylim = c(0, 1))
abline(a = 0, b = 1, col = "red", lwd = 2, lty = 2)
grid()

dev.off()
message("  Saved: output/step2_69quantiles/quantile_coverage_all.pdf")

# ==============================================================================
# SUMMARY STATISTICS
# ==============================================================================

message("")
message("=================================================================")
message("Step 2 COMPLETE: Extended to 69 Quantiles")
message("=================================================================")
message(sprintf("Returns model OOB R²: %.4f", result_returns$model$r.squared))
message(sprintf("Volatility model OOB R²: %.4f", result_volatility$model$r.squared))
message(sprintf("Correlation model OOB R²: %.4f", result_correlation$model$r.squared))
message("")
message("Quantile Coverage (MAE from ideal):")
message(sprintf("  Returns: %.4f", mean(abs(coverage_ret - tau_values))))
message(sprintf("  Volatility: %.4f", mean(abs(coverage_vol - tau_values))))
message(sprintf("  Correlation: %.4f", mean(abs(coverage_corr - tau_values))))
message("")
message("Predictions saved:")
message("  - output/models_69q/returns_predictions.rds")
message("  - output/models_69q/volatility_predictions.rds")
message("  - output/models_69q/correlation_predictions.rds")
message("")
message("Visualizations:")
message("  - output/step2_69quantiles/returns_fan_chart.pdf")
message("  - output/step2_69quantiles/volatility_fan_chart.pdf")
message("  - output/step2_69quantiles/quantile_coverage_all.pdf")
message("")
message("Next: Derive Covariance Matrix from quantiles")
message("=================================================================")
