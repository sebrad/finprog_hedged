#!/usr/bin/env Rscript
#
# Step 7e: Single Simulation Run
#
# Simulates portfolio + option strategy:
# 1. Load MC scenarios and option prices
# 2. Select ONE option configuration (e.g., ATM, 21 days)
# 3. Calculate P&L for each scenario (Portfolio + Option)
# 4. Compare: Portfolio-only vs. Portfolio+Option
# 5. Compute risk metrics (VaR, CVaR, Sharpe)
#
# Output: simulation_results.rds for analysis

library(data.table)

# Source functions
source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/06_portfolio/simulation.R")

message("=================================================================")
message("Step 7e: Single Simulation Run")
message("=================================================================")
message("")

# ==============================================================================
# CONFIG
# ==============================================================================

# Select option configuration for this simulation
SELECT_STRIKE_PCT <- 1.00  # ATM (100%)
SELECT_MATURITY <- 21      # 21 days
OPTION_TYPE <- "call"

# Risk metrics
CONFIDENCE_LEVEL <- 0.95   # 95% confidence for VaR/CVaR

message(sprintf("Simulation Configuration:"))
message(sprintf("  Option: %s", OPTION_TYPE))
message(sprintf("  Strike: %.0f%% (ATM)", SELECT_STRIKE_PCT * 100))
message(sprintf("  Maturity: %d days", SELECT_MATURITY))
message(sprintf("  Risk Confidence: %.0f%%", CONFIDENCE_LEVEL * 100))
message("")

# ==============================================================================
# LOAD INPUTS
# ==============================================================================

message("[1/4] Loading inputs...")

# Portfolio returns from MC
portfolio_returns_dt <- readRDS("output/mc_scenarios/portfolio_returns.rds")
portfolio_returns <- portfolio_returns_dt$portfolio_return

# Option prices
option_prices <- readRDS("output/option_prices/option_prices.rds")
pricing_params <- readRDS("output/option_prices/pricing_params.rds")

message(sprintf("  Scenarios: %d", length(portfolio_returns)))
message(sprintf("  Available options: %d", nrow(option_prices)))
message("")

# ==============================================================================
# SELECT OPTION
# ==============================================================================

message("[2/4] Selecting option...")

# Filter to selected configuration
selected_option <- option_prices[
  strike_pct == SELECT_STRIKE_PCT & maturity_days == SELECT_MATURITY
]

if (nrow(selected_option) == 0) {
  stop(sprintf("No option found with strike=%.0f%%, maturity=%d days",
               SELECT_STRIKE_PCT * 100, SELECT_MATURITY))
}

if (nrow(selected_option) > 1) {
  warning("Multiple options matched, using first")
  selected_option <- selected_option[1]
}

message(sprintf("  Selected Option:"))
message(sprintf("    Strike: %.0f%% (K = $%.0f)",
                selected_option$strike_pct * 100, selected_option$K))
message(sprintf("    Maturity: %d days", selected_option$maturity_days))
message(sprintf("    Moneyness: %s", selected_option$moneyness))
message(sprintf("    Premium: $%.2f (%.2f%% of portfolio)",
                selected_option$market_price, selected_option$cost_pct_S0))
message(sprintf("    Breakeven: %.2f%% return needed", selected_option$breakeven_return_pct))
message("")

# ==============================================================================
# RUN SIMULATION
# ==============================================================================

message("[3/4] Running simulation...")

simulation <- run_single_simulation(
  S0 = pricing_params$S0,
  portfolio_returns = portfolio_returns,
  option = selected_option,
  option_type = OPTION_TYPE
)

message("")

# ==============================================================================
# ANALYZE RESULTS
# ==============================================================================

message("[4/4] Analyzing results...")
message("")

# Strategy comparison
comparison <- compare_strategies(simulation)

message("Strategy Comparison:")
print(comparison, digits = 2)
message("")

# Risk metrics
message("Risk Metrics (95% Confidence):")

risk_portfolio <- calc_risk_metrics(simulation$results$portfolio_only_pnl, CONFIDENCE_LEVEL)
risk_combined <- calc_risk_metrics(simulation$results$combined_pnl, CONFIDENCE_LEVEL)

message(sprintf("  Portfolio Only:"))
message(sprintf("    VaR (95%%):  $%.2f", risk_portfolio$var))
message(sprintf("    CVaR (95%%): $%.2f", risk_portfolio$cvar))

message(sprintf("  Portfolio + Option:"))
message(sprintf("    VaR (95%%):  $%.2f", risk_combined$var))
message(sprintf("    CVaR (95%%): $%.2f", risk_combined$cvar))

message(sprintf("  Improvement:"))
message(sprintf("    VaR:  $%.2f (%.1f%%)",
                risk_combined$var - risk_portfolio$var,
                (risk_combined$var / risk_portfolio$var - 1) * 100))
message(sprintf("    CVaR: $%.2f (%.1f%%)",
                risk_combined$cvar - risk_portfolio$cvar,
                (risk_combined$cvar / risk_portfolio$cvar - 1) * 100))
message("")

# Option statistics
message("Option Performance:")
message(sprintf("  Avg Payoff:      $%.2f", simulation$stats_option$mean_payoff))
message(sprintf("  Payoff Std Dev:  $%.2f", simulation$stats_option$sd_payoff))
message(sprintf("  P(In-The-Money): %.1f%%", simulation$stats_option$p_itm * 100))
message(sprintf("  Avg ITM Payoff:  $%.2f", simulation$stats_option$avg_itm_payoff))
message("")

# ==============================================================================
# SAVE RESULTS
# ==============================================================================

message("Saving results...")

output_dir <- "output/simulation"
ensure_dir(output_dir)

# Save full simulation
saveRDS(simulation, file.path(output_dir, "simulation_results.rds"))

# Save comparison table
fwrite(comparison, file.path(output_dir, "strategy_comparison.csv"))

# Save scenario-level results
fwrite(simulation$results, file.path(output_dir, "scenario_results.csv"))

# Save risk metrics
risk_summary <- data.table(
  Strategy = c("Portfolio Only", "Portfolio + Option"),
  VaR_95 = c(risk_portfolio$var, risk_combined$var),
  CVaR_95 = c(risk_portfolio$cvar, risk_combined$cvar),
  Mean_PnL = c(simulation$stats_portfolio$mean, simulation$stats_combined$mean),
  SD_PnL = c(simulation$stats_portfolio$sd, simulation$stats_combined$sd),
  Sharpe = c(simulation$stats_portfolio$sharpe, simulation$stats_combined$sharpe)
)
fwrite(risk_summary, file.path(output_dir, "risk_metrics.csv"))

message(sprintf("  Saved: %s/simulation_results.rds", output_dir))
message(sprintf("  Saved: %s/strategy_comparison.csv", output_dir))
message(sprintf("  Saved: %s/scenario_results.csv", output_dir))
message(sprintf("  Saved: %s/risk_metrics.csv", output_dir))
message("")

# ==============================================================================
# SUMMARY
# ==============================================================================

message("=================================================================")
message("STEP 7e COMPLETE: Single Simulation Run")
message("=================================================================")
message("")

message(sprintf("Option Strategy:         %s %.0f%% Strike, %d days",
                OPTION_TYPE, SELECT_STRIKE_PCT * 100, SELECT_MATURITY))
message(sprintf("Premium Paid:            $%.2f (%.2f%% of portfolio)",
                selected_option$market_price, selected_option$cost_pct_S0))
message("")

message("Results (Portfolio Only):")
message(sprintf("  Mean P&L:              $%.2f", simulation$stats_portfolio$mean))
message(sprintf("  Sharpe Ratio:          %.3f", simulation$stats_portfolio$sharpe))
message(sprintf("  P(Profit):             %.1f%%", simulation$stats_portfolio$p_positive * 100))
message("")

message("Results (Portfolio + Option):")
message(sprintf("  Mean P&L:              $%.2f", simulation$stats_combined$mean))
message(sprintf("  Sharpe Ratio:          %.3f", simulation$stats_combined$sharpe))
message(sprintf("  P(Profit):             %.1f%%", simulation$stats_combined$p_positive * 100))
message("")

improvement_sharpe <- simulation$stats_combined$sharpe - simulation$stats_portfolio$sharpe
improvement_mean <- simulation$stats_combined$mean - simulation$stats_portfolio$mean

message("Option Impact:")
message(sprintf("  Mean P&L Change:       $%.2f", improvement_mean))
message(sprintf("  Sharpe Change:         %.3f", improvement_sharpe))
message(sprintf("  VaR Improvement:       $%.2f", risk_combined$var - risk_portfolio$var))
message("")

message("Next Step:")
message("  → Step 7f: Parameter Optimization (Grid Search)")
message("=================================================================")
