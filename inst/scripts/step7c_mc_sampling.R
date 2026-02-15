#!/usr/bin/env Rscript
#
# Step 7c: Monte Carlo Sampling
#
# Generates correlated return scenarios using Gaussian Copula:
# 1. Load portfolio setup from Step 7b
# 2. Extract FIRST prediction (realistic trading day at TEST_START)
# 3. Sample N scenarios via Copula (preserve correlation structure)
# 4. Calculate portfolio returns for each scenario
#
# Output: scenario_matrix.rds for options pricing (Step 7d)

library(data.table)

# Source functions
source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/06_portfolio/mc_sampling.R")

message("=================================================================")
message("Step 7c: Monte Carlo Sampling (Gaussian Copula)")
message("=================================================================")
message("")

# ==============================================================================
# CONFIG
# ==============================================================================

# Number of scenarios to generate
N_SCENARIOS <- 1e4

# Random seed for reproducibility
SEED <- 42

message(sprintf("Monte Carlo Configuration:"))
message(sprintf("  Number of scenarios: %d", N_SCENARIOS))
message(sprintf("  Random seed:         %d", SEED))
message("")

# ==============================================================================
# LOAD INPUTS FROM STEP 7b
# ==============================================================================

message("[1/5] Loading portfolio setup from Step 7b...")

portfolio <- readRDS("output/portfolio_setup/portfolio_setup.rds")

message(sprintf("  Portfolio: %d stocks", portfolio$n_stocks))
message(sprintf("  Symbols: %s", paste(portfolio$symbols, collapse = ", ")))
message(sprintf("  Portfolio Beta: %.4f", portfolio$portfolio_beta))
message(sprintf("  Effective Beta: %.4f (after %.0f%% hedge)",
                portfolio$effective_beta, portfolio$hedge_ratio * 100))
message("")

# ==============================================================================
# EXTRACT FIRST PREDICTION (Realistic Trading Day)
# ==============================================================================

message("[2/5] Extracting FIRST prediction (realistic trading day)...")

# Load ALL total returns (stocks + DAX)
all_returns_predictions <- readRDS("output/total_full/returns_predictions.rds")

# Get first test date (realistic: we're at TEST_START, looking 21 days ahead)
first_date <- min(all_returns_predictions$date)

# Extract predictions for first date (stocks + DAX)
first_returns_all <- all_returns_predictions[date == first_date]

# Separate: Portfolio stocks + DAX
first_returns_stocks <- first_returns_all[symbol %in% portfolio$symbols]
first_returns_dax <- first_returns_all[symbol == DAX_TICKER]

message(sprintf("  Prediction date: %s", first_date))
message(sprintf("  Using FIRST test point (realistic: end of training, 1 forward look)"))
message(sprintf("  Portfolio stocks: %d", nrow(first_returns_stocks)))
message(sprintf("  DAX index: %s", ifelse(nrow(first_returns_dax) > 0, "✓", "✗")))

# Verify all stocks present
if (nrow(first_returns_stocks) != portfolio$n_stocks) {
  stop(sprintf("Expected %d stocks, got %d", portfolio$n_stocks, nrow(first_returns_stocks)))
}

if (nrow(first_returns_dax) == 0) {
  stop("DAX index (^GDAXI) not found in predictions")
}

# Order by portfolio symbols
first_returns_stocks <- first_returns_stocks[match(portfolio$symbols, symbol)]

# Combine: Stocks + DAX
first_returns <- rbind(first_returns_stocks, first_returns_dax)
symbols_with_dax <- c(portfolio$symbols, DAX_TICKER)

message(sprintf("  ✓ All %d stocks + DAX found in first prediction", portfolio$n_stocks))
message("")

# ==============================================================================
# GENERATE SCENARIOS VIA GAUSSIAN COPULA
# ==============================================================================

message("[3/5] Generating scenarios via Gaussian Copula with correlation uncertainty...")

# Load full correlation predictions (stocks + DAX)
corr_predictions_all <- readRDS("output/total_full/correlation_predictions.rds")

# Filter to first date (same as returns)
corr_predictions_first <- corr_predictions_all[date == first_date]

# CRITICAL FIX: Remove duplicates from Step 6 bug
corr_predictions_first <- unique(corr_predictions_first, by = c("stock_a", "stock_b", "date"))

message(sprintf("  Correlation predictions: %d pairs (after deduplication)", nrow(corr_predictions_first)))

# Sample scenarios with UNCERTAIN correlations + TRACKING
# Each scenario gets independently sampled correlation matrix!
# Track sampled correlations for validation
mc_result <- sample_scenarios_with_tracking(
  returns_predictions = first_returns,
  correlation_predictions = corr_predictions_first,
  tau = portfolio$tau,
  n_scenarios = N_SCENARIOS,
  seed = SEED,
  track_correlations = TRUE  # Enable validation
)

scenarios <- mc_result$scenarios
clamping_stats <- mc_result$clamping_stats

message("")
message(sprintf("  Eigenvalue Clamping Summary:"))
message(sprintf("    Scenarios requiring correction: %d / %d (%.1f%%)",
                clamping_stats$n_clamped,
                clamping_stats$n_scenarios,
                clamping_stats$clamping_rate * 100))
message(sprintf("    Avg minimum eigenvalue: %.6f", clamping_stats$avg_min_eigenvalue))
message("")

# ==============================================================================
# VALIDATE SAMPLED DISTRIBUTIONS
# ==============================================================================

message("[4/7] Validating sampled correlations vs predictions...")

validation_dir <- "output/mc_scenarios/validation"
validation_results <- validate_sampled_distributions(
  sampled_correlations = mc_result$sampled_correlations,
  correlation_predictions = corr_predictions_first,
  tau = portfolio$tau,
  symbols = c(portfolio$symbols, DAX_TICKER),
  plot_dir = validation_dir,
  max_plots = 15  # Generate Q-Q plots for first 15 pairs
)

message("")

# ==============================================================================
# CALCULATE PORTFOLIO RETURNS
# ==============================================================================

message("[5/7] Separating stock and DAX returns...")

# Separate stock scenarios from DAX scenarios
stock_scenarios <- scenarios[, 1:portfolio$n_stocks, drop = FALSE]
dax_scenarios <- scenarios[, portfolio$n_stocks + 1]

message(sprintf("  Stock scenarios: %d × %d", nrow(stock_scenarios), ncol(stock_scenarios)))
message(sprintf("  DAX scenarios: %d", length(dax_scenarios)))

# Calculate portfolio returns (stocks only)
portfolio_returns <- calc_portfolio_returns(
  scenarios = stock_scenarios,
  weights = portfolio$weights
)

message(sprintf("  Portfolio returns calculated: %d scenarios", length(portfolio_returns)))
message("")

# ==============================================================================
# SUMMARY STATISTICS
# ==============================================================================

message("[6/7] Computing summary statistics...")

summary_stats <- summarize_scenarios(
  scenarios = stock_scenarios,  # Only portfolio stocks (not DAX)
  weights = portfolio$weights
)

message("")
message("Stock-Level Statistics:")
print(summary_stats$stock_stats)
message("")

message("Portfolio-Level Statistics:")
message(sprintf("  Mean return:        %.4f (%.2f%%)",
                summary_stats$portfolio_stats$mean,
                summary_stats$portfolio_stats$mean * 100))
message(sprintf("  Std deviation:      %.4f (%.2f%%)",
                summary_stats$portfolio_stats$sd,
                summary_stats$portfolio_stats$sd * 100))
message(sprintf("  5th percentile:     %.4f (%.2f%%)",
                summary_stats$portfolio_stats$q05,
                summary_stats$portfolio_stats$q05 * 100))
message(sprintf("  Median (50th):      %.4f (%.2f%%)",
                summary_stats$portfolio_stats$q50,
                summary_stats$portfolio_stats$q50 * 100))
message(sprintf("  95th percentile:    %.4f (%.2f%%)",
                summary_stats$portfolio_stats$q95,
                summary_stats$portfolio_stats$q95 * 100))
message(sprintf("  P(Return > 0):      %.2f%%",
                summary_stats$portfolio_stats$p_positive * 100))
message("")

# ==============================================================================
# SAVE RESULTS
# ==============================================================================

message("[7/7] Saving results...")

output_dir <- "output/mc_scenarios"
ensure_dir(output_dir)

# Save stock scenarios matrix
saveRDS(stock_scenarios, file.path(output_dir, "stock_scenarios.rds"))

# Save DAX scenarios
dax_scenarios_dt <- data.table(
  scenario_id = seq_len(N_SCENARIOS),
  dax_return = dax_scenarios
)
saveRDS(dax_scenarios_dt, file.path(output_dir, "dax_scenarios.rds"))
fwrite(dax_scenarios_dt, file.path(output_dir, "dax_scenarios.csv"))

# Save portfolio returns
portfolio_returns_dt <- data.table(
  scenario_id = seq_len(N_SCENARIOS),
  portfolio_return = portfolio_returns
)
saveRDS(portfolio_returns_dt, file.path(output_dir, "portfolio_returns.rds"))
fwrite(portfolio_returns_dt, file.path(output_dir, "portfolio_returns.csv"))

# Save summary statistics
saveRDS(summary_stats, file.path(output_dir, "summary_stats.rds"))
fwrite(summary_stats$stock_stats, file.path(output_dir, "stock_stats.csv"))

# Save validation results
saveRDS(validation_results, file.path(output_dir, "validation_results.rds"))
fwrite(validation_results, file.path(output_dir, "validation_results.csv"))

# Save clamping statistics
saveRDS(clamping_stats, file.path(output_dir, "clamping_stats.rds"))

# Save metadata (extended with validation info)
metadata <- list(
  n_scenarios = N_SCENARIOS,
  n_stocks = portfolio$n_stocks,
  symbols = portfolio$symbols,
  prediction_date = first_date,
  portfolio_beta = portfolio$portfolio_beta,
  effective_beta = portfolio$effective_beta,
  avg_correlation = mean(portfolio$correlation_matrix[upper.tri(portfolio$correlation_matrix)]),
  seed = SEED,
  clamping_rate = clamping_stats$clamping_rate,
  avg_min_eigenvalue = clamping_stats$avg_min_eigenvalue,
  validation_mean_mad = mean(validation_results$mad_quantiles, na.rm = TRUE),
  created = Sys.time()
)
saveRDS(metadata, file.path(output_dir, "metadata.rds"))

message(sprintf("  Saved: %s/stock_scenarios.rds", output_dir))
message(sprintf("  Saved: %s/dax_scenarios.rds", output_dir))
message(sprintf("  Saved: %s/dax_scenarios.csv", output_dir))
message(sprintf("  Saved: %s/portfolio_returns.rds", output_dir))
message(sprintf("  Saved: %s/portfolio_returns.csv", output_dir))
message(sprintf("  Saved: %s/summary_stats.rds", output_dir))
message(sprintf("  Saved: %s/stock_stats.csv", output_dir))
message(sprintf("  Saved: %s/validation_results.rds", output_dir))
message(sprintf("  Saved: %s/validation_results.csv", output_dir))
message(sprintf("  Saved: %s/clamping_stats.rds", output_dir))
message(sprintf("  Saved: %s/metadata.rds", output_dir))
message(sprintf("  Saved: %s/validation/*.png (Q-Q plots)", output_dir))
message("")

# ==============================================================================
# SUMMARY
# ==============================================================================

message("=================================================================")
message("STEP 7c COMPLETE: Monte Carlo Sampling")
message("=================================================================")
message("")

message(sprintf("Scenarios Generated:     %d", N_SCENARIOS))
message(sprintf("Stocks:                  %d", portfolio$n_stocks))
message(sprintf("Prediction Date:         %s (FIRST test point)", first_date))
message("")

message("Portfolio Return Distribution:")
message(sprintf("  Mean:                %.2f%%", summary_stats$portfolio_stats$mean * 100))
message(sprintf("  Volatility:          %.2f%%", summary_stats$portfolio_stats$sd * 100))
message(sprintf("  5%% - 95%% Range:      %.2f%% to %.2f%%",
                summary_stats$portfolio_stats$q05 * 100,
                summary_stats$portfolio_stats$q95 * 100))
message(sprintf("  P(Positive Return):  %.1f%%", summary_stats$portfolio_stats$p_positive * 100))
message("")

message("Eigenvalue Clamping Performance:")
message(sprintf("  Clamping Rate:       %.1f%% (%d / %d scenarios)",
                clamping_stats$clamping_rate * 100,
                clamping_stats$n_clamped,
                clamping_stats$n_scenarios))
message(sprintf("  Avg Min Eigenvalue:  %.6f", clamping_stats$avg_min_eigenvalue))
message("")

message("Distribution Validation (Predicted vs Empirical):")
message(sprintf("  Mean MAD (Quantiles):       %.4f", mean(validation_results$mad_quantiles, na.rm = TRUE)))
message(sprintf("  KS Test Failures (p<0.05):  %d / %d pairs (%.1f%%)",
                sum(validation_results$ks_pvalue < 0.05, na.rm = TRUE),
                nrow(validation_results),
                sum(validation_results$ks_pvalue < 0.05, na.rm = TRUE) / nrow(validation_results) * 100))
message(sprintf("  Q-Q Plots saved:            %s/validation/", output_dir))
message("")

message("Next Steps:")
message("  → Step 7d: Options Pricing (Black-Scholes)")
message("  → Step 7e: Single Simulation Run")
message("  → Step 7f: Parameter Optimization")
message("=================================================================")
