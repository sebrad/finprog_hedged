#!/usr/bin/env Rscript
#
# Proof of Concept: DAX Beta-Hedging + Features
#
# Tests the full pipeline with a small subset of DAX stocks:
# 1. Download data (3-5 stocks + DAX index)
# 2. Compute beta hedging
# 3. Compute all features
# 4. Visual checks

library(data.table)

# Source all functions (assuming working directory is package root)
source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/01_data/download.R")
source("R/01_data/prepare.R")
source("R/01_data/hedging.R")
source("R/02_features/technical.R")
source("R/02_features/liquidity.R")
source("R/02_features/acceleration.R")
source("R/02_features/feature_engine.R")

# ==============================================================================
# CONFIG
# ==============================================================================

# Test stocks (large caps with good liquidity)
TEST_STOCKS <- c("SAP.DE", "SIE.DE", "ALV.DE", "MBG.DE", "DTE.DE")
INDEX_SYMBOL <- DAX_TICKER  # "^GDAXI"

# Date range: 2 years of data
FROM_DATE <- Sys.Date() - 365 * 2
TO_DATE <- Sys.Date()

message("=================================================================")
message("DAX Beta-Hedging POC")
message("=================================================================")
message(sprintf("Stocks: %s", paste(TEST_STOCKS, collapse = ", ")))
message(sprintf("Index: %s", INDEX_SYMBOL))
message(sprintf("Period: %s to %s", FROM_DATE, TO_DATE))
message("")

# ==============================================================================
# 1. DOWNLOAD DATA
# ==============================================================================

message("[1/4] Downloading data...")

symbols_all <- c(TEST_STOCKS, INDEX_SYMBOL)

raw_data <- download_yahoo(
  symbols = symbols_all,
  from = FROM_DATE,
  to = TO_DATE,
  sleep_between = 0.5
)

message(sprintf("  Downloaded %d observations for %d symbols",
                nrow(raw_data), length(unique(raw_data$symbol))))

# ==============================================================================
# 2. COMPUTE RETURNS & HEDGING
# ==============================================================================

message("[2/4] Computing log returns and beta hedging...")

# Log returns
data <- calc_log_returns(raw_data)

# Beta hedging
data <- hedge_returns(
  data,
  index_symbol = INDEX_SYMBOL,
  beta_window = 126*2,
  min_obs = 63*2
)

message(sprintf("  Computed beta for %d stocks", length(TEST_STOCKS)))

# Summary stats
beta_summary <- data[!is.na(beta), .(
  mean_beta = mean(beta),
  sd_beta = sd(beta),
  min_beta = min(beta),
  max_beta = max(beta)
), by = symbol]

print(beta_summary)

# ==============================================================================
# 3. COMPUTE FEATURES
# ==============================================================================

message("[3/4] Computing features...")

data <- compute_all_features(
  data,
  include_technical = TRUE,
  include_liquidity = TRUE,
  include_acceleration = TRUE,
  windows = c(21, 63),
  sma_windows = c(20, 50, 200),
  rsi_window = 14
)

features <- get_feature_names(data)
message(sprintf("  Computed %d features: %s", length(features), paste(head(features, 5), collapse = ", ")))

# ==============================================================================
# 4. VISUAL CHECKS
# ==============================================================================

message("[4/4] Visual checks...")

# Plot 1: Beta over time
pdf("output/poc_beta_over_time.pdf", width = 10, height = 6)
par(mfrow = c(1, 1), mar = c(4, 4, 2, 1))

for (stock in TEST_STOCKS) {
  stock_data <- data[symbol == stock & !is.na(beta)]
  if (nrow(stock_data) > 0) {
    plot(stock_data$date, stock_data$beta,
         type = "l", col = "blue", lwd = 1.5,
         main = paste("Beta over time:", stock),
         xlab = "Date", ylab = "Beta",
         ylim = c(0, 2))
    abline(h = 1, col = "red", lty = 2)
    grid()
  }
}

dev.off()
message("  Saved: output/poc_beta_over_time.pdf")

# Plot 2: Returns vs Hedged Returns
pdf("output/poc_returns_comparison.pdf", width = 12, height = 8)
par(mfrow = c(2, 1), mar = c(4, 4, 2, 1))

# Cumulative returns (raw)
for (stock in TEST_STOCKS) {
  stock_data <- data[symbol == stock & !is.na(log_ret)]
  if (nrow(stock_data) > 0) {
    cum_ret <- cumsum(stock_data$log_ret[!is.na(stock_data$log_ret)])
    if (stock == TEST_STOCKS[1]) {
      plot(stock_data$date[!is.na(stock_data$log_ret)], cum_ret,
           type = "l", col = 1, lwd = 1.5,
           main = "Cumulative Returns (Raw)",
           xlab = "Date", ylab = "Cumulative Log Return",
           ylim = range(cum_ret, na.rm = TRUE))
      grid()
    } else {
      lines(stock_data$date[!is.na(stock_data$log_ret)], cum_ret, col = which(TEST_STOCKS == stock), lwd = 1.5)
    }
  }
}
legend("topleft", legend = TEST_STOCKS, col = 1:length(TEST_STOCKS), lwd = 1.5, cex = 0.8)

# Cumulative returns (hedged)
for (stock in TEST_STOCKS) {
  stock_data <- data[symbol == stock & !is.na(hedged_ret)]
  if (nrow(stock_data) > 0) {
    cum_hedged <- cumsum(stock_data$hedged_ret[!is.na(stock_data$hedged_ret)])
    if (stock == TEST_STOCKS[1]) {
      plot(stock_data$date[!is.na(stock_data$hedged_ret)], cum_hedged,
           type = "l", col = 1, lwd = 1.5,
           main = "Cumulative Returns (Beta-Hedged)",
           xlab = "Date", ylab = "Cumulative Hedged Return",
           ylim = range(cum_hedged, na.rm = TRUE))
      grid()
      abline(h = 0, col = "gray", lty = 2)
    } else {
      lines(stock_data$date[!is.na(stock_data$hedged_ret)], cum_hedged, col = which(TEST_STOCKS == stock), lwd = 1.5)
    }
  }
}
legend("topleft", legend = TEST_STOCKS, col = 1:length(TEST_STOCKS), lwd = 1.5, cex = 0.8)

dev.off()
message("  Saved: output/poc_returns_comparison.pdf")

# Plot 3: Feature distribution (example: hist_sd_21)
pdf("output/poc_feature_hist_sd_21.pdf", width = 10, height = 6)
par(mfrow = c(2, 3), mar = c(4, 4, 2, 1))

for (stock in TEST_STOCKS) {
  stock_data <- data[symbol == stock & !is.na(hist_sd_21)]
  if (nrow(stock_data) > 0) {
    hist(stock_data$hist_sd_21, breaks = 30, col = "lightblue", border = "white",
         main = paste(stock, "- hist_sd_21"),
         xlab = "Volatility (annualized)")
  }
}

dev.off()
message("  Saved: output/poc_feature_hist_sd_21.pdf")

# ==============================================================================
# SUMMARY
# ==============================================================================

message("")
message("=================================================================")
message("POC COMPLETE")
message("=================================================================")
message(sprintf("Data shape: %d rows x %d columns", nrow(data), ncol(data)))
message(sprintf("Features: %d", length(features)))
message(sprintf("Date range: %s to %s", min(data$date), max(data$date)))
message("")
message("Next steps:")
message("  1. Prepare modeling data: prepare_modeling_data()")
message("  2. Train quantile models (to be implemented)")
message("  3. Evaluate with trapezoid integration (already implemented!)")
message("=================================================================")
