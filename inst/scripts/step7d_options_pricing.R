#!/usr/bin/env Rscript
#
# Step 7d: Options Pricing (Black-Scholes)
#
# Prices call options across different strikes and maturities:
# 1. Load MC scenarios from Step 7c
# 2. Estimate portfolio volatility from scenarios
# 3. Generate option price grid (multiple K, t combinations)
# 4. Apply 7% market markup
# 5. Calculate breakeven returns
#
# Output: option_prices.rds for simulation (Step 7e)

library(data.table)

# Source functions
source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/06_portfolio/options_pricing.R")

message("=================================================================")
message("Step 7d: Options Pricing (Black-Scholes)")
message("=================================================================")
message("")

# ==============================================================================
# CONFIG
# ==============================================================================

# Risk-free rate (annualized)
# TODO: Fetch from financial_monitor project or use constant
RISK_FREE_RATE <- 0.03  # 3% annualized

# Option parameters
OPTION_TYPE <- "call"  # Focus on call options
MARKUP <- 1.07         # 7% above theoretical price

# Strike prices (as % of current portfolio value)
STRIKE_PCTS <- c(0.90, 0.95, 1.00, 1.05, 1.10)

# Maturities (in days)
MATURITIES_DAYS <- c(21, 30, 60)

message(sprintf("Options Configuration:"))
message(sprintf("  Option Type:         %s", OPTION_TYPE))
message(sprintf("  Risk-Free Rate:      %.2f%% (annualized)", RISK_FREE_RATE * 100))
message(sprintf("  Market Markup:       %.0f%% above Black-Scholes", (MARKUP - 1) * 100))
message(sprintf("  Strike Prices:       %s (as %% of S0)",
                paste(sprintf("%.0f%%", STRIKE_PCTS * 100), collapse = ", ")))
message(sprintf("  Maturities:          %s days",
                paste(MATURITIES_DAYS, collapse = ", ")))
message("")

# ==============================================================================
# LOAD INPUTS FROM STEP 7c
# ==============================================================================

message("[1/4] Loading MC scenarios from Step 7c...")

portfolio_returns <- readRDS("output/mc_scenarios/portfolio_returns.rds")
summary_stats <- readRDS("output/mc_scenarios/summary_stats.rds")
metadata <- readRDS("output/mc_scenarios/metadata.rds")

message(sprintf("  Scenarios: %d", nrow(portfolio_returns)))
message(sprintf("  Portfolio mean return: %.2f%%", summary_stats$portfolio_stats$mean * 100))
message(sprintf("  Portfolio volatility: %.2f%% (21-day)", summary_stats$portfolio_stats$sd * 100))
message("")

# ==============================================================================
# CALCULATE PORTFOLIO VOLATILITY (Annualized)
# ==============================================================================

message("[2/4] Estimating volatility...")

# Current 21-day volatility from MC scenarios
vol_21day <- summary_stats$portfolio_stats$sd

# Annualize: σ_annual = σ_21day × sqrt(365/21)
vol_annual <- vol_21day * sqrt(365 / 21)

message(sprintf("  21-day volatility:   %.2f%%", vol_21day * 100))
message(sprintf("  Annualized volatility: %.2f%%", vol_annual * 100))
message("")

# ==============================================================================
# GENERATE OPTION PRICE GRID
# ==============================================================================

message("[3/4] Pricing options across strikes and maturities...")

# Current portfolio value (from metadata or use default)
# Assume portfolio starts at configured value
S0 <- 100000  # $100k portfolio

message(sprintf("  Current portfolio value (S0): $%.0f", S0))

# Generate price grid
option_prices <- generate_option_price_grid(
  S0 = S0,
  r = RISK_FREE_RATE,
  sigma = vol_annual,
  strike_pcts = STRIKE_PCTS,
  maturities_days = MATURITIES_DAYS,
  type = OPTION_TYPE,
  markup = MARKUP
)

# Add breakeven analysis
option_prices <- summarize_option_grid(
  price_grid = option_prices,
  S0 = S0,
  type = OPTION_TYPE
)

message(sprintf("  Generated %d option contracts", nrow(option_prices)))
message("")

message("Option Price Summary:")
print(option_prices[, .(strike_pct, K, maturity_days, moneyness,
                        market_price, cost_pct_S0, breakeven_return_pct)])
message("")

# ==============================================================================
# SUMMARY STATISTICS
# ==============================================================================

message("[4/4] Computing summary statistics...")

# Find cheapest and most expensive options
cheapest <- option_prices[which.min(market_price)]
most_expensive <- option_prices[which.max(market_price)]

message("Cheapest Option:")
message(sprintf("  Strike: %.0f%% (K = $%.0f), Maturity: %d days",
                cheapest$strike_pct * 100, cheapest$K, cheapest$maturity_days))
message(sprintf("  Price: $%.2f (%.2f%% of portfolio)",
                cheapest$market_price, cheapest$cost_pct_S0))
message(sprintf("  Breakeven: %.2f%% return needed", cheapest$breakeven_return_pct))
message("")

message("Most Expensive Option:")
message(sprintf("  Strike: %.0f%% (K = $%.0f), Maturity: %d days",
                most_expensive$strike_pct * 100, most_expensive$K, most_expensive$maturity_days))
message(sprintf("  Price: $%.2f (%.2f%% of portfolio)",
                most_expensive$market_price, most_expensive$cost_pct_S0))
message(sprintf("  Breakeven: %.2f%% return needed", most_expensive$breakeven_return_pct))
message("")

# ==============================================================================
# SAVE RESULTS
# ==============================================================================

message("Saving results...")

output_dir <- "output/option_prices"
ensure_dir(output_dir)

# Save option prices
saveRDS(option_prices, file.path(output_dir, "option_prices.rds"))
fwrite(option_prices, file.path(output_dir, "option_prices.csv"))

# Save pricing parameters
pricing_params <- list(
  S0 = S0,
  r = RISK_FREE_RATE,
  sigma_21day = vol_21day,
  sigma_annual = vol_annual,
  option_type = OPTION_TYPE,
  markup = MARKUP,
  strike_pcts = STRIKE_PCTS,
  maturities_days = MATURITIES_DAYS,
  n_options = nrow(option_prices),
  created = Sys.time()
)
saveRDS(pricing_params, file.path(output_dir, "pricing_params.rds"))

message(sprintf("  Saved: %s/option_prices.rds", output_dir))
message(sprintf("  Saved: %s/option_prices.csv", output_dir))
message(sprintf("  Saved: %s/pricing_params.rds", output_dir))
message("")

# ==============================================================================
# SUMMARY
# ==============================================================================

message("=================================================================")
message("STEP 7d COMPLETE: Options Pricing")
message("=================================================================")
message("")

message(sprintf("Portfolio Value:         $%.0f", S0))
message(sprintf("Annualized Volatility:   %.2f%%", vol_annual * 100))
message(sprintf("Risk-Free Rate:          %.2f%%", RISK_FREE_RATE * 100))
message("")

message(sprintf("Options Priced:          %d contracts", nrow(option_prices)))
message(sprintf("  Strikes:               %s", paste(sprintf("%.0f%%", STRIKE_PCTS * 100), collapse = ", ")))
message(sprintf("  Maturities:            %s days", paste(MATURITIES_DAYS, collapse = ", ")))
message(sprintf("  Market Markup:         %.0f%%", (MARKUP - 1) * 100))
message("")

message("Price Range:")
message(sprintf("  Cheapest:              $%.2f (%.2f%% of portfolio)",
                cheapest$market_price, cheapest$cost_pct_S0))
message(sprintf("  Most Expensive:        $%.2f (%.2f%% of portfolio)",
                most_expensive$market_price, most_expensive$cost_pct_S0))
message("")

message("Next Steps:")
message("  → Step 7e: Single Simulation Run (Portfolio + Options)")
message("  → Step 7f: Parameter Optimization (Grid Search over K, t)")
message("=================================================================")
