#!/usr/bin/env Rscript
#
# Step 1b: Volatility-Quantile Modeling
#
# Train Ranger quantile model for realized volatility prediction
# with 2 quantiles (0.5, 0.9) as initial test
#
# IMPORTANT: Uses NON-annualized volatility for covariance matrix consistency

library(data.table)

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

# ==============================================================================
# CONFIG
# ==============================================================================

# Test stocks (5 large caps)
TEST_STOCKS <- c("SAP.DE", "SIE.DE", "ALV.DE", "MBG.DE", "DTE.DE")
INDEX_SYMBOL <- DAX_TICKER  # "^GDAXI"

# Date range: 2 years for better hedging estimates
FROM_DATE <- Sys.Date() - 365 * 2
TO_DATE <- Sys.Date()

# Train/Test split
TRAIN_END <- Sys.Date() - 90  # Last 3 months as test
TEST_START <- TRAIN_END + 21  # Gap to avoid lookahead bias

# Target horizon
TARGET_HORIZON <- 21  # 1 month forward volatility

# Quantiles to predict
TAU <- c(0.5, 0.9)  # Median and 90th percentile

message("=================================================================")
message("Step 1b: Volatility-Quantile Modeling")
message("=================================================================")
message(sprintf("Stocks: %s", paste(TEST_STOCKS, collapse = ", ")))
message(sprintf("Training period: %s to %s", FROM_DATE, TRAIN_END))
message(sprintf("Test period: %s to %s", TEST_START, TO_DATE))
message(sprintf("Target: fwd_sd_%d (NOT annualized)", TARGET_HORIZON))
message(sprintf("Quantiles: %s", paste(TAU, collapse = ", ")))
message("")

# ==============================================================================
# 1. DATA PREPARATION
# ==============================================================================

message("[1/5] Preparing data...")

# Download data
symbols_all <- c(TEST_STOCKS, INDEX_SYMBOL)
raw_data <- download_yahoo(symbols_all, from = FROM_DATE, to = TO_DATE)

# Compute returns & hedging
data <- calc_log_returns(raw_data)
data <- hedge_returns(data, index_symbol = INDEX_SYMBOL, beta_window = 126, min_obs = 63)

# Compute all features (SAME as for returns!)
data <- compute_all_features(
  data,
  include_technical = TRUE,
  include_liquidity = TRUE,
  include_acceleration = TRUE
)

# Add forward volatility target (NOT annualized for covariance matrix!)
target_name <- paste0("fwd_sd_", TARGET_HORIZON)
data <- calc_forward_volatility(data, horizons = TARGET_HORIZON, annualize = FALSE)

message(sprintf("  Data prepared: %d obs, %d columns", nrow(data), ncol(data)))

# ==============================================================================
# 2. TRAIN/TEST SPLIT
# ==============================================================================

message("[2/5] Splitting data...")

train_data <- data[date <= TRAIN_END]
test_data <- data[date >= TEST_START]

message(sprintf("  Train: %d obs (%s to %s)",
                nrow(train_data), min(train_data$date), max(train_data$date)))
message(sprintf("  Test: %d obs (%s to %s)",
                nrow(test_data), min(test_data$date), max(test_data$date)))

# ==============================================================================
# 3. FEATURE SELECTION
# ==============================================================================

message("[3/5] Selecting features...")

# Get all feature names
all_features <- get_feature_names(data)

# Remove forward-looking features and targets
features <- all_features[!grepl("^fwd_", all_features)]

# Ensure we have hist_sd_21 (historical volatility - important predictor!)
if (!"hist_sd_21" %in% features) {
  stop("hist_sd_21 (historical volatility) not found in features!")
}

message(sprintf("  Selected %d features", length(features)))
message(sprintf("  Key features: %s", paste(head(features, 5), collapse = ", ")))

# ==============================================================================
# 4. TRAIN MODEL
# ==============================================================================

message("[4/5] Training Ranger quantile model...")

result <- train_predict_quantiles(
  train_dt = train_data,
  test_dt = test_data,
  target_col = target_name,
  feature_cols = features,
  tau = TAU,
  num_trees = 500,
  min_node_size = 10,
  seed = 42
)

model <- result$model
test_pred <- result$test_predictions

message(sprintf("  Model OOB R²: %.4f", model$r.squared))

# ==============================================================================
# 5. VISUALIZATION
# ==============================================================================

message("[5/5] Creating visualizations...")

dir.create("output/step1b_volatility", showWarnings = FALSE, recursive = TRUE)

# Plot 1: Quantile predictions over time (per stock)
pdf("output/step1b_volatility/quantile_predictions.pdf", width = 12, height = 8)

for (stock in TEST_STOCKS) {
  stock_pred <- test_pred[symbol == stock]

  if (nrow(stock_pred) > 0) {
    par(mfrow = c(1, 1), mar = c(4, 4, 3, 1))

    plot(stock_pred$date, stock_pred$actual,
         type = "p", pch = 16, col = "black", cex = 0.5,
         main = sprintf("%s - Volatility Quantile Predictions vs Actual", stock),
         xlab = "Date", ylab = "Realized Volatility (1M, not annualized)",
         ylim = range(c(stock_pred$actual, stock_pred$q_0.5, stock_pred$q_0.9), na.rm = TRUE))

    # Add quantile predictions
    lines(stock_pred$date, stock_pred$q_0.5, col = "blue", lwd = 2)
    lines(stock_pred$date, stock_pred$q_0.9, col = "red", lwd = 2)

    legend("topleft",
           legend = c("Actual", "Q(0.5) - Median", "Q(0.9) - 90th pct"),
           col = c("black", "blue", "red"),
           pch = c(16, NA, NA),
           lty = c(NA, 1, 1),
           lwd = c(NA, 2, 2),
           cex = 0.8)
    grid()
  }
}

dev.off()
message("  Saved: output/step1b_volatility/quantile_predictions.pdf")

# Plot 2: Distribution of predictions vs actuals
pdf("output/step1b_volatility/prediction_distributions.pdf", width = 10, height = 6)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))

# Histogram of actuals
hist(test_pred$actual, breaks = 30, col = "lightgray", border = "white",
     main = "Distribution of Actual Volatility",
     xlab = "Realized Volatility (1M, not annualized)")

# Histogram of median predictions
hist(test_pred$q_0.5, breaks = 30, col = "lightblue", border = "white",
     main = "Distribution of Median Predictions",
     xlab = "Predicted Volatility (Q=0.5)")

dev.off()
message("  Saved: output/step1b_volatility/prediction_distributions.pdf")

# Plot 3: Quantile coverage check
pdf("output/step1b_volatility/quantile_coverage.pdf", width = 10, height = 6)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))

# Q(0.5) coverage: 50% should be below
below_median <- mean(test_pred$actual <= test_pred$q_0.5, na.rm = TRUE)
barplot(c(below_median, 1 - below_median),
        names.arg = c("Below", "Above"),
        col = c("steelblue", "coral"),
        main = sprintf("Q(0.5) Coverage: %.1f%% below (target: 50%%)", below_median * 100),
        ylab = "Proportion")
abline(h = 0.5, col = "red", lwd = 2, lty = 2)

# Q(0.9) coverage: 90% should be below
below_q90 <- mean(test_pred$actual <= test_pred$q_0.9, na.rm = TRUE)
barplot(c(below_q90, 1 - below_q90),
        names.arg = c("Below", "Above"),
        col = c("steelblue", "coral"),
        main = sprintf("Q(0.9) Coverage: %.1f%% below (target: 90%%)", below_q90 * 100),
        ylab = "Proportion")
abline(h = 0.9, col = "red", lwd = 2, lty = 2)

dev.off()
message("  Saved: output/step1b_volatility/quantile_coverage.pdf")

# Plot 4: High-vol vs Low-vol regimes
pdf("output/step1b_volatility/volatility_regimes.pdf", width = 12, height = 6)
par(mfrow = c(1, 1), mar = c(4, 4, 3, 1))

# Combine all stocks
plot(test_pred$date, test_pred$actual,
     type = "n",
     main = "Volatility Regimes: Actual vs Predicted Quantiles",
     xlab = "Date", ylab = "Realized Volatility (not annualized)",
     ylim = range(c(test_pred$actual, test_pred$q_0.5, test_pred$q_0.9), na.rm = TRUE))

# Add shaded region between quantiles
for (stock in TEST_STOCKS) {
  stock_pred <- test_pred[symbol == stock]
  if (nrow(stock_pred) > 0) {
    points(stock_pred$date, stock_pred$actual, pch = 16, cex = 0.3, col = "gray")
    lines(stock_pred$date, stock_pred$q_0.5, col = "blue", lwd = 1)
    lines(stock_pred$date, stock_pred$q_0.9, col = "red", lwd = 1)
  }
}

legend("topleft",
       legend = c("Actual (all stocks)", "Q(0.5)", "Q(0.9)"),
       col = c("gray", "blue", "red"),
       pch = c(16, NA, NA),
       lty = c(NA, 1, 1),
       cex = 0.8)
grid()

dev.off()
message("  Saved: output/step1b_volatility/volatility_regimes.pdf")

# ==============================================================================
# SUMMARY
# ==============================================================================

message("")
message("=================================================================")
message("Step 1b COMPLETE: Volatility-Quantile")
message("=================================================================")
message(sprintf("Model OOB R²: %.4f", model$r.squared))
message(sprintf("Q(0.5) coverage: %.1f%% (target: 50%%)", below_median * 100))
message(sprintf("Q(0.9) coverage: %.1f%% (target: 90%%)", below_q90 * 100))
message(sprintf("Features used: %d", length(features)))
message("")
message("Output:")
message("  - output/step1b_volatility/quantile_predictions.pdf")
message("  - output/step1b_volatility/prediction_distributions.pdf")
message("  - output/step1b_volatility/quantile_coverage.pdf")
message("  - output/step1b_volatility/volatility_regimes.pdf")
message("")
message("Note: Volatility is NOT annualized (for covariance matrix consistency)")
message("Next: Step 1c - Correlation-Quantile")
message("=================================================================")
