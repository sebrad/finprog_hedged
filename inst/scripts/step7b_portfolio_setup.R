#!/usr/bin/env Rscript
#
# Step 7b: Portfolio Setup & Beta Hedging
#
# Prepares portfolio for Monte Carlo simulation:
# 1. Calculate portfolio beta (weighted average)
# 2. Determine hedge ratio and effective beta
# 3. Package all inputs for MC sampling (Step 7c)
#
# Output: portfolio_setup.rds for Monte Carlo simulation

library(data.table)

# Source functions
source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/06_portfolio/portfolio_setup.R")

message("=================================================================")
message("Step 7b: Portfolio Setup & Beta Hedging")
message("=================================================================")
message("")

# ==============================================================================
# CONFIG
# ==============================================================================

# Portfolio parameters
PORTFOLIO_VALUE <- 100000  # $100k starting capital
HEDGE_RATIO <- 1.0         # 100% beta hedge (full beta-neutral)

# Use equal weights (1/N)
WEIGHTS <- NULL

# Quantile levels
TAU <- DEFAULT_TAU

message(sprintf("Portfolio Configuration:"))
message(sprintf("  Portfolio Value:  $%.0f", PORTFOLIO_VALUE))
message(sprintf("  Hedge Ratio:      %.0f%%", HEDGE_RATIO * 100))
message(sprintf("  Weights:          Equal (1/N)"))
message("")

# ==============================================================================
# LOAD INPUTS FROM PREVIOUS STEPS
# ==============================================================================

message("[1/3] Loading inputs from previous steps...")

# Step 7a: Selected stocks
selected_stocks <- readRDS("output/stock_selection/selected_stocks.rds")
correlation_matrix <- readRDS("output/stock_selection/correlation_matrix.rds")

message(sprintf("  Selected stocks: %d", nrow(selected_stocks)))
message(sprintf("  Symbols: %s", paste(selected_stocks$symbol, collapse = ", ")))

# Step 6: TOTAL (non-hedged) predictions (for MC simulation!)
# IMPORTANT: Use total returns for simulation, not hedged returns!
non_hedged_returns <- readRDS("output/total_full/returns_predictions.rds")
non_hedged_corr <- readRDS("output/total_full/correlation_predictions.rds")

message(sprintf("  Non-hedged return predictions: %d obs", nrow(non_hedged_returns)))
message(sprintf("  Non-hedged correlation predictions: %d pairs", nrow(non_hedged_corr)))

# Calculate Beta on-the-fly
message("  Calculating Beta for selected stocks...")

# Load data preparation functions
source("R/01_data/download.R")
source("R/01_data/prepare.R")
source("R/01_data/hedging.R")

# Download recent data for beta calculation
selected_symbols <- selected_stocks$symbol
FROM_DATE <- Sys.Date() - 365 * 2  # 2 years history
TO_DATE <- Sys.Date()

raw_data <- download_yahoo(c(selected_symbols, DAX_TICKER), FROM_DATE, TO_DATE)
raw_data <- calc_log_returns(raw_data)

# Keep full history for beta calculation (need all dates, not just latest!)
# Include DAX for regression
stock_data <- raw_data[symbol %in% c(selected_symbols, DAX_TICKER)]

message(sprintf("  Downloaded %d stocks + DAX, %d total observations",
                length(selected_symbols), nrow(stock_data)))
message("")

# ==============================================================================
# VERIFY DATA CONSISTENCY
# ==============================================================================

message("[2/3] Verifying data consistency...")

# Check that selected stocks exist in predictions
missing_in_returns <- setdiff(selected_symbols, unique(non_hedged_returns$symbol))
missing_in_stock_data <- setdiff(selected_symbols, unique(stock_data$symbol))

if (length(missing_in_returns) > 0) {
  stop(sprintf("Selected stocks missing in non_hedged_returns: %s",
               paste(missing_in_returns, collapse = ", ")))
}

if (length(missing_in_stock_data) > 0) {
  stop(sprintf("Selected stocks missing in stock_data: %s",
               paste(missing_in_stock_data, collapse = ", ")))
}

message(sprintf("  ✓ All %d selected stocks found in predictions", length(selected_symbols)))
message(sprintf("  ✓ All %d selected stocks found in stock data", length(selected_symbols)))
message("")

# ==============================================================================
# SETUP PORTFOLIO
# ==============================================================================

message("[3/3] Setting up portfolio...")

portfolio <- setup_portfolio_for_mc(
  selected_stocks = selected_stocks,
  stock_data = stock_data,
  returns_predictions = non_hedged_returns,
  correlation_predictions = non_hedged_corr,
  correlation_matrix = correlation_matrix,
  portfolio_value = PORTFOLIO_VALUE,
  weights = WEIGHTS,
  hedge_ratio = HEDGE_RATIO,
  tau = TAU
)

message("")

# ==============================================================================
# DISPLAY SUMMARY
# ==============================================================================

message("=================================================================")
message("Portfolio Setup Summary")
message("=================================================================")
message("")

print(portfolio)

# ==============================================================================
# SAVE RESULTS
# ==============================================================================

message("")
message("Saving results...")

output_dir <- "output/portfolio_setup"
ensure_dir(output_dir)

# Save portfolio setup
saveRDS(portfolio, file.path(output_dir, "portfolio_setup.rds"))

# Save summary table
summary_table <- data.table(
  Symbol = portfolio$symbols,
  Weight = portfolio$weights,
  `P(Win)` = selected_stocks[match(portfolio$symbols, symbol)]$p_win,
  `Info Ratio` = selected_stocks[match(portfolio$symbols, symbol)]$information_ratio,
  `Avg Corr` = selected_stocks[match(portfolio$symbols, symbol)]$avg_correlation
)

fwrite(summary_table, file.path(output_dir, "portfolio_summary.csv"))

# Save metadata
metadata <- list(
  portfolio_value = PORTFOLIO_VALUE,
  hedge_ratio = HEDGE_RATIO,
  n_stocks = portfolio$n_stocks,
  symbols = portfolio$symbols,
  portfolio_beta = portfolio$portfolio_beta,
  effective_beta = portfolio$effective_beta,
  hedge_notional = portfolio$hedge_notional,
  avg_correlation = mean(portfolio$correlation_matrix[upper.tri(portfolio$correlation_matrix)]),
  created = Sys.time()
)

saveRDS(metadata, file.path(output_dir, "metadata.rds"))

message(sprintf("  Saved: %s/portfolio_setup.rds", output_dir))
message(sprintf("  Saved: %s/portfolio_summary.csv", output_dir))
message(sprintf("  Saved: %s/metadata.rds", output_dir))
message("")

# ==============================================================================
# SUMMARY
# ==============================================================================

message("=================================================================")
message("STEP 7b COMPLETE: Portfolio Setup & Beta Hedging")
message("=================================================================")
message("")

message("Portfolio Composition:")
for (i in seq_along(portfolio$symbols)) {
  s <- portfolio$symbols[i]
  message(sprintf("  %s: %.2f%%", s, portfolio$weights[i] * 100))
}
message("")

message("Hedging Strategy:")
message(sprintf("  Portfolio Value:   $%.0f", portfolio$portfolio_value))
message(sprintf("  Portfolio Beta:    %.4f", portfolio$portfolio_beta))
message(sprintf("  Hedge Ratio:       %.0f%%", portfolio$hedge_ratio * 100))
message(sprintf("  Hedge Notional:    $%.0f", portfolio$hedge_notional))
message(sprintf("  Effective Beta:    %.4f (target: ~0.0 for beta-neutral)", portfolio$effective_beta))
message("")

message("Next Steps:")
message("  → Step 7c: Monte Carlo Sampling (Gaussian Copula)")
message("  → Step 7d: Options Pricing (Black-Scholes)")
message("  → Step 7e: Single Simulation Run")
message("  → Step 7f: Parameter Optimization")
message("=================================================================")
