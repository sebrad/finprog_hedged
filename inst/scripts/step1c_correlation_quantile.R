#!/usr/bin/env Rscript
#
# Step 1c: Correlation-Quantile Modeling
#
# Train Ranger quantile model for pairwise correlation prediction
# with 2 quantiles (0.5, 0.9) as initial test
#
# Uses cross-features that combine information from both stocks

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
TARGET_HORIZON <- 21  # 1 month forward correlation

# Quantiles to predict
TAU <- c(0.5, 0.9)  # Median and 90th percentile

message("=================================================================")
message("Step 1c: Correlation-Quantile Modeling")
message("=================================================================")
message(sprintf("Stocks: %s", paste(TEST_STOCKS, collapse = ", ")))
message(sprintf("Pairs: %d (excluding self-pairs)", length(TEST_STOCKS) * (length(TEST_STOCKS) - 1)))
message(sprintf("Training period: %s to %s", FROM_DATE, TRAIN_END))
message(sprintf("Test period: %s to %s", TEST_START, TO_DATE))
message(sprintf("Target: fwd_corr_%d", TARGET_HORIZON))
message(sprintf("Quantiles: %s", paste(TAU, collapse = ", ")))
message("")

# ==============================================================================
# 1. DATA PREPARATION
# ==============================================================================

message("[1/6] Preparing single-stock data...")

# Download data
symbols_all <- c(TEST_STOCKS, INDEX_SYMBOL)
raw_data <- download_yahoo(symbols_all, from = FROM_DATE, to = TO_DATE)

# Compute returns & hedging
data <- calc_log_returns(raw_data)
data <- hedge_returns(data, index_symbol = INDEX_SYMBOL, beta_window = 126, min_obs = 63)

# Compute all features
data <- compute_all_features(
  data,
  include_technical = TRUE,
  include_liquidity = TRUE,
  include_acceleration = TRUE
)

message(sprintf("  Single-stock data prepared: %d obs", nrow(data)))

# ==============================================================================
# 2. CREATE PAIRWISE DATA
# ==============================================================================

message("[2/6] Creating pairwise data...")

pairwise_data <- create_pairwise_data(data, symbols = TEST_STOCKS, include_self = FALSE)

message(sprintf("  Pairwise data created: %d obs", nrow(pairwise_data)))

# ==============================================================================
# 3. FORWARD CORRELATION TARGET
# ==============================================================================

message("[3/6] Computing forward correlation target...")

# Use HEDGED returns for market-neutral correlations
pairwise_data <- calc_forward_correlation(
  pairwise_data,
  horizon = TARGET_HORIZON,
  min_obs = 10,
  return_col = "hedged_ret"  # Market-neutral correlations
)

target_name <- paste0("fwd_corr_", TARGET_HORIZON)

message(sprintf("  Forward correlation computed: %d non-NA values",
                sum(!is.na(pairwise_data[[target_name]]))))

# ==============================================================================
# 4. CREATE CROSS-FEATURES
# ==============================================================================

message("[4/6] Creating cross-features...")

pairwise_data <- create_cross_features(pairwise_data)

# Get cross-feature names
cross_features <- get_cross_feature_names(pairwise_data)

message(sprintf("  Cross-features created: %d features", length(cross_features)))
message(sprintf("  Sample features: %s", paste(head(cross_features, 5), collapse = ", ")))

# ==============================================================================
# 5. TRAIN/TEST SPLIT
# ==============================================================================

message("[5/6] Splitting data...")

train_data <- pairwise_data[date <= TRAIN_END]
test_data <- pairwise_data[date >= TEST_START]

message(sprintf("  Train: %d obs (%s to %s)",
                nrow(train_data), min(train_data$date), max(train_data$date)))
message(sprintf("  Test: %d obs (%s to %s)",
                nrow(test_data), min(test_data$date), max(test_data$date)))

# ==============================================================================
# 6. TRAIN MODEL
# ==============================================================================

message("[6/6] Training Ranger quantile model...")

result <- train_predict_quantiles(
  train_dt = train_data,
  test_dt = test_data,
  target_col = target_name,
  feature_cols = cross_features,
  tau = TAU,
  num_trees = 500,
  min_node_size = 10,
  seed = 42
)

model <- result$model
test_pred <- result$test_predictions

message(sprintf("  Model OOB R²: %.4f", model$r.squared))

# ==============================================================================
# 7. VISUALIZATION
# ==============================================================================

message("[7/7] Creating visualizations...")

dir.create("output/step1c_correlation", showWarnings = FALSE, recursive = TRUE)

# Add pair labels
test_pred[, pair := paste0(test_data$stock_a, "-", test_data$stock_b)]

# Plot 1: Quantile predictions for selected pairs
pdf("output/step1c_correlation/quantile_predictions.pdf", width = 12, height = 10)

# Select a few representative pairs
sample_pairs <- unique(test_pred$pair)[1:min(6, length(unique(test_pred$pair)))]

par(mfrow = c(3, 2), mar = c(4, 4, 3, 1))

for (samp_pair in sample_pairs) {
  pair_pred <- test_pred[pair == samp_pair]

  if (nrow(pair_pred) > 0) {
    plot(pair_pred$date, pair_pred$actual,
         type = "p", pch = 16, col = "black", cex = 0.5,
         main = sprintf("%s - Correlation Quantile Predictions", samp_pair),
         xlab = "Date", ylab = "Realized Correlation (1M)",
         ylim = c(-1, 1))

    # Add quantile predictions
    lines(pair_pred$date, pair_pred$q_0.5, col = "blue", lwd = 2)
    lines(pair_pred$date, pair_pred$q_0.9, col = "red", lwd = 2)

    # Add zero line
    abline(h = 0, col = "gray", lty = 2)
    abline(h = c(-1, 1), col = "gray", lty = 3)

    legend("topleft",
           legend = c("Actual", "Q(0.5)", "Q(0.9)"),
           col = c("black", "blue", "red"),
           pch = c(16, NA, NA),
           lty = c(NA, 1, 1),
           lwd = c(NA, 2, 2),
           cex = 0.7)
    grid()
  }
}

dev.off()
message("  Saved: output/step1c_correlation/quantile_predictions.pdf")

# Plot 2: Distribution of correlations
pdf("output/step1c_correlation/correlation_distributions.pdf", width = 10, height = 6)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))

# Histogram of actuals
hist(test_pred$actual, breaks = 30, col = "lightgray", border = "white",
     main = "Distribution of Actual Correlations",
     xlab = "Realized Correlation (1M)",
     xlim = c(-1, 1))
abline(v = 0, col = "red", lwd = 2, lty = 2)

# Histogram of median predictions
hist(test_pred$q_0.5, breaks = 30, col = "lightblue", border = "white",
     main = "Distribution of Median Predictions",
     xlab = "Predicted Correlation (Q=0.5)",
     xlim = c(-1, 1))
abline(v = 0, col = "red", lwd = 2, lty = 2)

dev.off()
message("  Saved: output/step1c_correlation/correlation_distributions.pdf")

# Plot 3: Quantile coverage check
pdf("output/step1c_correlation/quantile_coverage.pdf", width = 10, height = 6)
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
message("  Saved: output/step1c_correlation/quantile_coverage.pdf")

# Plot 4: Correlation matrix (median quantile)
pdf("output/step1c_correlation/correlation_matrix.pdf", width = 10, height = 8)

# Average correlation per pair over test period
avg_corr <- test_pred[, .(
  actual = mean(actual, na.rm = TRUE),
  q_0.5 = mean(q_0.5, na.rm = TRUE),
  q_0.9 = mean(q_0.9, na.rm = TRUE)
), by = pair]

# Create correlation matrix from pairs
corr_matrix <- matrix(1, nrow = length(TEST_STOCKS), ncol = length(TEST_STOCKS))
rownames(corr_matrix) <- TEST_STOCKS
colnames(corr_matrix) <- TEST_STOCKS

for (i in 1:nrow(avg_corr)) {
  stocks <- strsplit(avg_corr$pair[i], "-")[[1]]
  stock_a <- stocks[1]
  stock_b <- stocks[2]

  corr_matrix[stock_a, stock_b] <- avg_corr$q_0.5[i]
  corr_matrix[stock_b, stock_a] <- avg_corr$q_0.5[i]  # Symmetric
}

# Plot heatmap
par(mar = c(8, 8, 3, 2))
image(1:nrow(corr_matrix), 1:ncol(corr_matrix), corr_matrix,
      col = colorRampPalette(c("blue", "white", "red"))(100),
      xlab = "", ylab = "",
      main = "Predicted Correlation Matrix (Median Quantile)",
      axes = FALSE,
      zlim = c(-1, 1))
axis(1, at = 1:nrow(corr_matrix), labels = rownames(corr_matrix), las = 2, cex.axis = 0.8)
axis(2, at = 1:ncol(corr_matrix), labels = colnames(corr_matrix), las = 2, cex.axis = 0.8)

# Add values
for (i in 1:nrow(corr_matrix)) {
  for (j in 1:ncol(corr_matrix)) {
    text(i, j, sprintf("%.2f", corr_matrix[i, j]), cex = 0.7)
  }
}

dev.off()
message("  Saved: output/step1c_correlation/correlation_matrix.pdf")

# ==============================================================================
# SUMMARY
# ==============================================================================

message("")
message("=================================================================")
message("Step 1c COMPLETE: Correlation-Quantile")
message("=================================================================")
message(sprintf("Model OOB R²: %.4f", model$r.squared))
message(sprintf("Q(0.5) coverage: %.1f%% (target: 50%%)", below_median * 100))
message(sprintf("Q(0.9) coverage: %.1f%% (target: 90%%)", below_q90 * 100))
message(sprintf("Cross-features used: %d", length(cross_features)))
message("")
message("Output:")
message("  - output/step1c_correlation/quantile_predictions.pdf")
message("  - output/step1c_correlation/correlation_distributions.pdf")
message("  - output/step1c_correlation/quantile_coverage.pdf")
message("  - output/step1c_correlation/correlation_matrix.pdf")
message("")
message("Next: Extend to 69 quantiles + Derive Covariance Matrix")
message("=================================================================")
