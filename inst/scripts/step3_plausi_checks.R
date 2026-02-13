#!/usr/bin/env Rscript
#
# Step 3: Plausibility Checks & Visualizations
#
# Comprehensive validation of 69-quantile predictions:
# - Fan Charts (uncertainty visualization)
# - Coverage Checks (calibration)
# - Quantile Crossing Check
# - Distribution Analysis

library(data.table)

# ==============================================================================
# CONFIG - SELECT USE CASE
# ==============================================================================

USE_CASE <- "hedged"  # "hedged" or "total"

if (USE_CASE == "hedged") {
  INPUT_DIR <- "output/hedged_69q"
  OUTPUT_DIR <- "output/plausi_hedged"
  TITLE_PREFIX <- "HEDGED (Market-Neutral)"
} else {
  INPUT_DIR <- "output/total_69q"
  OUTPUT_DIR <- "output/plausi_total"
  TITLE_PREFIX <- "TOTAL (With Market Exposure)"
}

message("=================================================================")
message("Step 3: Plausibility Checks")
message("=================================================================")
message(sprintf("Use Case: %s", TITLE_PREFIX))
message(sprintf("Input: %s/", INPUT_DIR))
message(sprintf("Output: %s/", OUTPUT_DIR))
message("")

dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

# ==============================================================================
# LOAD PREDICTIONS
# ==============================================================================

message("[1/6] Loading predictions...")

pred_returns <- readRDS(file.path(INPUT_DIR, "returns_predictions.rds"))
pred_volatility <- readRDS(file.path(INPUT_DIR, "volatility_predictions.rds"))
pred_correlation <- readRDS(file.path(INPUT_DIR, "correlation_predictions.rds"))

message(sprintf("  Returns: %d obs", nrow(pred_returns)))
message(sprintf("  Volatility: %d obs", nrow(pred_volatility)))
message(sprintf("  Correlation: %d obs", nrow(pred_correlation)))

# Get quantile columns
q_cols <- grep("^q_", names(pred_returns), value = TRUE)
tau_values <- as.numeric(gsub("q_", "", q_cols))

# Find closest quantiles to key values (5%, 50%, 95%)
q_05_col <- q_cols[which.min(abs(tau_values - 0.05))]
q_50_col <- q_cols[which.min(abs(tau_values - 0.50))]
q_95_col <- q_cols[which.min(abs(tau_values - 0.95))]

message(sprintf("  Quantiles: %d", length(q_cols)))
message(sprintf("  Key quantiles: %s, %s, %s", q_05_col, q_50_col, q_95_col))

# ==============================================================================
# VIZ 1: FAN CHARTS (Returns & Volatility)
# ==============================================================================

message("[2/6] Creating Fan Charts...")

# Get unique stocks
stocks <- unique(pred_returns$symbol)

# --- Returns Fan Charts ---
pdf(file.path(OUTPUT_DIR, "fan_chart_returns.pdf"), width = 14, height = 10)
par(mfrow = c(2, 3), mar = c(4, 4, 3, 1))

for (stock in stocks) {
  stock_pred <- pred_returns[symbol == stock]

  if (nrow(stock_pred) == 0) next

  # Get quantile matrix
  q_matrix <- as.matrix(stock_pred[, ..q_cols])

  # Plot setup
  ylim <- range(c(stock_pred$actual, q_matrix), na.rm = TRUE)

  plot(stock_pred$date, stock_pred$actual,
       type = "n",
       main = sprintf("%s - Returns Fan Chart\n%s", stock, TITLE_PREFIX),
       xlab = "Date", ylab = "Returns (1M forward)",
       ylim = ylim)

  # Add fan (all quantiles)
  colors <- colorRampPalette(c("lightblue", "steelblue", "darkblue"))(length(q_cols))
  for (i in seq_along(q_cols)) {
    lines(stock_pred$date, q_matrix[, i], col = colors[i], lwd = 0.5)
  }

  # Highlight key quantiles
  lines(stock_pred$date, stock_pred[[q_05_col]], col = "red", lwd = 2, lty = 2)
  lines(stock_pred$date, stock_pred[[q_50_col]], col = "blue", lwd = 2.5)
  lines(stock_pred$date, stock_pred[[q_95_col]], col = "red", lwd = 2, lty = 2)

  # Add actual values (prominent!)
  points(stock_pred$date, stock_pred$actual, pch = 19, cex = 0.7, col = "darkorange")

  abline(h = 0, col = "gray30", lty = 2)

  legend("topleft",
         legend = c("Actual", "Q(0.05)", "Q(0.5)", "Q(0.95)", "All Q"),
         col = c("darkorange", "red", "blue", "red", "lightblue"),
         pch = c(19, NA, NA, NA, NA),
         lty = c(NA, 2, 1, 2, 1),
         lwd = c(NA, 2, 2.5, 2, 0.5),
         cex = 0.6)
  grid()
}

dev.off()
message(sprintf("  Saved: %s/fan_chart_returns.pdf", OUTPUT_DIR))

# --- Volatility Fan Charts ---
pdf(file.path(OUTPUT_DIR, "fan_chart_volatility.pdf"), width = 14, height = 10)
par(mfrow = c(2, 3), mar = c(4, 4, 3, 1))

for (stock in stocks) {
  stock_pred <- pred_volatility[symbol == stock]

  if (nrow(stock_pred) == 0) next

  q_matrix <- as.matrix(stock_pred[, ..q_cols])
  ylim <- range(c(stock_pred$actual, q_matrix), na.rm = TRUE)

  plot(stock_pred$date, stock_pred$actual,
       type = "n",
       main = sprintf("%s - Volatility Fan Chart\n%s", stock, TITLE_PREFIX),
       xlab = "Date", ylab = "Volatility (1M, not annualized)",
       ylim = ylim)

  colors <- colorRampPalette(c("lightgreen", "green", "darkgreen"))(length(q_cols))
  for (i in seq_along(q_cols)) {
    lines(stock_pred$date, q_matrix[, i], col = colors[i], lwd = 0.5)
  }

  lines(stock_pred$date, stock_pred[[q_05_col]], col = "red", lwd = 2, lty = 2)
  lines(stock_pred$date, stock_pred[[q_50_col]], col = "darkgreen", lwd = 2.5)
  lines(stock_pred$date, stock_pred[[q_95_col]], col = "red", lwd = 2, lty = 2)

  points(stock_pred$date, stock_pred$actual, pch = 19, cex = 0.7, col = "darkorange")

  legend("topleft",
         legend = c("Actual", "Q(0.05)", "Q(0.5)", "Q(0.95)"),
         col = c("darkorange", "red", "darkgreen", "red"),
         pch = c(19, NA, NA, NA),
         lty = c(NA, 2, 1, 2),
         lwd = c(NA, 2, 2.5, 2),
         cex = 0.6)
  grid()
}

dev.off()
message(sprintf("  Saved: %s/fan_chart_volatility.pdf", OUTPUT_DIR))

# ==============================================================================
# VIZ 2: QUANTILE COVERAGE (Calibration Check)
# ==============================================================================

message("[3/6] Checking Quantile Coverage...")

# Coverage for Returns
coverage_returns <- sapply(q_cols, function(qcol) {
  mean(pred_returns$actual <= pred_returns[[qcol]], na.rm = TRUE)
})

# Coverage for Volatility
coverage_volatility <- sapply(q_cols, function(qcol) {
  mean(pred_volatility$actual <= pred_volatility[[qcol]], na.rm = TRUE)
})

# Coverage for Correlation
coverage_correlation <- sapply(q_cols, function(qcol) {
  mean(pred_correlation$actual <= pred_correlation[[qcol]], na.rm = TRUE)
})

# Compute MAE from ideal
mae_returns <- mean(abs(coverage_returns - tau_values))
mae_volatility <- mean(abs(coverage_volatility - tau_values))
mae_correlation <- mean(abs(coverage_correlation - tau_values))

message(sprintf("  Returns Coverage MAE: %.4f", mae_returns))
message(sprintf("  Volatility Coverage MAE: %.4f", mae_volatility))
message(sprintf("  Correlation Coverage MAE: %.4f", mae_correlation))

# Plot
pdf(file.path(OUTPUT_DIR, "coverage_check.pdf"), width = 14, height = 5)
par(mfrow = c(1, 3), mar = c(4, 4, 3, 1))

# Returns
plot(tau_values, coverage_returns,
     type = "l", col = "blue", lwd = 2,
     main = sprintf("Returns Coverage\n%s\nMAE = %.4f", TITLE_PREFIX, mae_returns),
     xlab = "Theoretical Quantile (tau)", ylab = "Empirical Coverage",
     ylim = c(0, 1))
abline(a = 0, b = 1, col = "red", lwd = 2, lty = 2)
grid()

# Volatility
plot(tau_values, coverage_volatility,
     type = "l", col = "darkgreen", lwd = 2,
     main = sprintf("Volatility Coverage\nMAE = %.4f", mae_volatility),
     xlab = "Theoretical Quantile (tau)", ylab = "Empirical Coverage",
     ylim = c(0, 1))
abline(a = 0, b = 1, col = "red", lwd = 2, lty = 2)
grid()

# Correlation
plot(tau_values, coverage_correlation,
     type = "l", col = "purple", lwd = 2,
     main = sprintf("Correlation Coverage\nMAE = %.4f", mae_correlation),
     xlab = "Theoretical Quantile (tau)", ylab = "Empirical Coverage",
     ylim = c(0, 1))
abline(a = 0, b = 1, col = "red", lwd = 2, lty = 2)
grid()

dev.off()
message(sprintf("  Saved: %s/coverage_check.pdf", OUTPUT_DIR))

# ==============================================================================
# VIZ 3: QUANTILE CROSSING CHECK
# ==============================================================================

message("[4/6] Checking Quantile Crossings...")

# Check for crossings in Returns
check_crossings <- function(pred_dt, q_cols) {
  q_matrix <- as.matrix(pred_dt[, ..q_cols])

  # Check if quantiles are monotonic (no crossings)
  crossings <- 0
  for (i in 1:nrow(q_matrix)) {
    if (any(diff(q_matrix[i, ]) < 0, na.rm = TRUE)) {
      crossings <- crossings + 1
    }
  }

  list(
    total_obs = nrow(q_matrix),
    crossings = crossings,
    pct_crossings = crossings / nrow(q_matrix) * 100
  )
}

cross_returns <- check_crossings(pred_returns, q_cols)
cross_volatility <- check_crossings(pred_volatility, q_cols)
cross_correlation <- check_crossings(pred_correlation, q_cols)

message(sprintf("  Returns: %d crossings (%.2f%%)",
                cross_returns$crossings, cross_returns$pct_crossings))
message(sprintf("  Volatility: %d crossings (%.2f%%)",
                cross_volatility$crossings, cross_volatility$pct_crossings))
message(sprintf("  Correlation: %d crossings (%.2f%%)",
                cross_correlation$crossings, cross_correlation$pct_crossings))

# ==============================================================================
# VIZ 4: DISTRIBUTION ANALYSIS
# ==============================================================================

message("[5/6] Analyzing Distributions...")

pdf(file.path(OUTPUT_DIR, "distribution_analysis.pdf"), width = 14, height = 10)
par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))

# Returns: Actual vs key quantiles
hist(pred_returns$actual, breaks = 50, col = "gray80", border = "white",
     main = sprintf("Returns - Actual\n%s", TITLE_PREFIX),
     xlab = "Returns")
abline(v = 0, col = "red", lwd = 2, lty = 2)

hist(pred_returns[[q_05_col]], breaks = 50, col = "lightblue", border = "white",
     main = sprintf("Returns - %s", q_05_col), xlab = sprintf("Predicted %s", q_05_col))
abline(v = 0, col = "red", lwd = 2, lty = 2)

hist(pred_returns[[q_50_col]], breaks = 50, col = "steelblue", border = "white",
     main = sprintf("Returns - %s Median", q_50_col), xlab = sprintf("Predicted %s", q_50_col))
abline(v = 0, col = "red", lwd = 2, lty = 2)

# Volatility
hist(pred_volatility$actual, breaks = 50, col = "gray80", border = "white",
     main = "Volatility - Actual", xlab = "Volatility")

hist(pred_volatility[[q_05_col]], breaks = 50, col = "lightgreen", border = "white",
     main = sprintf("Volatility - %s", q_05_col), xlab = sprintf("Predicted %s", q_05_col))

hist(pred_volatility[[q_50_col]], breaks = 50, col = "darkgreen", border = "white",
     main = sprintf("Volatility - %s Median", q_50_col), xlab = sprintf("Predicted %s", q_50_col))

# Correlation
hist(pred_correlation$actual, breaks = 50, col = "gray80", border = "white",
     main = "Correlation - Actual", xlab = "Correlation", xlim = c(-1, 1))
abline(v = 0, col = "red", lwd = 2, lty = 2)

hist(pred_correlation[[q_05_col]], breaks = 50, col = "plum", border = "white",
     main = sprintf("Correlation - %s", q_05_col), xlab = sprintf("Predicted %s", q_05_col), xlim = c(-1, 1))
abline(v = 0, col = "red", lwd = 2, lty = 2)

hist(pred_correlation[[q_50_col]], breaks = 50, col = "purple", border = "white",
     main = sprintf("Correlation - %s Median", q_50_col), xlab = sprintf("Predicted %s", q_50_col), xlim = c(-1, 1))
abline(v = 0, col = "red", lwd = 2, lty = 2)

dev.off()
message(sprintf("  Saved: %s/distribution_analysis.pdf", OUTPUT_DIR))

# ==============================================================================
# VIZ 5: UNCERTAINTY BANDS
# ==============================================================================

message("[6/6] Creating Uncertainty Band Plots...")

pdf(file.path(OUTPUT_DIR, "uncertainty_bands.pdf"), width = 14, height = 10)

# Aggregate all stocks for overview
par(mfrow = c(2, 1), mar = c(4, 4, 3, 1))

# Returns uncertainty
plot(pred_returns$date, pred_returns$actual,
     type = "n",
     main = sprintf("Returns - Uncertainty Bands (All Stocks)\n%s", TITLE_PREFIX),
     xlab = "Date", ylab = "Returns",
     ylim = range(c(pred_returns$actual, pred_returns[[q_05_col]], pred_returns[[q_95_col]]), na.rm = TRUE))

# Add polygon between Q(~0.05) and Q(~0.95)
for (stock in stocks) {
  stock_pred <- pred_returns[symbol == stock]
  if (nrow(stock_pred) > 0) {
    polygon(c(stock_pred$date, rev(stock_pred$date)),
            c(stock_pred[[q_05_col]], rev(stock_pred[[q_95_col]])),
            col = adjustcolor("steelblue", alpha = 0.2),
            border = NA)
  }
}

# Add median and actuals
for (stock in stocks) {
  stock_pred <- pred_returns[symbol == stock]
  if (nrow(stock_pred) > 0) {
    lines(stock_pred$date, stock_pred[[q_50_col]], col = "blue", lwd = 1)
    points(stock_pred$date, stock_pred$actual, pch = 19, cex = 0.6, col = "darkorange")
  }
}

abline(h = 0, col = "red", lty = 2)
legend("topleft",
       legend = c("Actual", "Q(0.5)", "90% Interval"),
       col = c("darkorange", "blue", "steelblue"),
       pch = c(19, NA, 15),
       lty = c(NA, 1, NA),
       cex = 0.8)
grid()

# Volatility uncertainty
plot(pred_volatility$date, pred_volatility$actual,
     type = "n",
     main = "Volatility - Uncertainty Bands (All Stocks)",
     xlab = "Date", ylab = "Volatility",
     ylim = range(c(pred_volatility$actual, pred_volatility[[q_05_col]], pred_volatility[[q_95_col]]), na.rm = TRUE))

for (stock in stocks) {
  stock_pred <- pred_volatility[symbol == stock]
  if (nrow(stock_pred) > 0) {
    polygon(c(stock_pred$date, rev(stock_pred$date)),
            c(stock_pred[[q_05_col]], rev(stock_pred[[q_95_col]])),
            col = adjustcolor("darkgreen", alpha = 0.2),
            border = NA)
  }
}

for (stock in stocks) {
  stock_pred <- pred_volatility[symbol == stock]
  if (nrow(stock_pred) > 0) {
    lines(stock_pred$date, stock_pred[[q_50_col]], col = "darkgreen", lwd = 1)
    points(stock_pred$date, stock_pred$actual, pch = 19, cex = 0.6, col = "darkorange")
  }
}

legend("topleft",
       legend = c("Actual", "Q(0.5)", "90% Interval"),
       col = c("darkorange", "darkgreen", "darkgreen"),
       pch = c(19, NA, 15),
       lty = c(NA, 1, NA),
       cex = 0.8)
grid()

dev.off()
message(sprintf("  Saved: %s/uncertainty_bands.pdf", OUTPUT_DIR))

# ==============================================================================
# SUMMARY REPORT
# ==============================================================================

message("")
message("=================================================================")
message("Step 3 COMPLETE: Plausibility Checks")
message("=================================================================")
message(sprintf("Use Case: %s", TITLE_PREFIX))
message("")
message("Coverage Quality (MAE from ideal):")
message(sprintf("  Returns:     %.4f %s", mae_returns,
                ifelse(mae_returns < 0.05, "(GOOD)", ifelse(mae_returns < 0.10, "(OK)", "(POOR)"))))
message(sprintf("  Volatility:  %.4f %s", mae_volatility,
                ifelse(mae_volatility < 0.05, "(GOOD)", ifelse(mae_volatility < 0.10, "(OK)", "(POOR)"))))
message(sprintf("  Correlation: %.4f %s", mae_correlation,
                ifelse(mae_correlation < 0.05, "(GOOD)", ifelse(mae_correlation < 0.10, "(OK)", "(POOR)"))))
message("")
message("Quantile Crossings:")
message(sprintf("  Returns:     %d (%.2f%%)", cross_returns$crossings, cross_returns$pct_crossings))
message(sprintf("  Volatility:  %d (%.2f%%)", cross_volatility$crossings, cross_volatility$pct_crossings))
message(sprintf("  Correlation: %d (%.2f%%)", cross_correlation$crossings, cross_correlation$pct_crossings))
message("")
message("Visualizations saved:")
message(sprintf("  - %s/fan_chart_returns.pdf", OUTPUT_DIR))
message(sprintf("  - %s/fan_chart_volatility.pdf", OUTPUT_DIR))
message(sprintf("  - %s/coverage_check.pdf", OUTPUT_DIR))
message(sprintf("  - %s/distribution_analysis.pdf", OUTPUT_DIR))
message(sprintf("  - %s/uncertainty_bands.pdf", OUTPUT_DIR))
message("")
message("Next: Covariance Matrix derivation")
message("=================================================================")
