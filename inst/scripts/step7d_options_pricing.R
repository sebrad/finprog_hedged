#!/usr/bin/env Rscript
#
# Step 7d: Options Pricing (Black-Scholes)
#
# Prices call options for stocks and put option for DAX
# Strategy:
# - k Call Options (one per stock, equal $ amount)
# - 1 DAX Put Option (index hedge via beta)
# - Black-Scholes + 7% Markup
# - Grid search over K (strike %) and t (maturity: 1-12 months)

library(data.table)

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

# Capital
INITIAL_CAPITAL <- 5000  # $5k starting capital

# Risk-free rate (annualized)
RISK_FREE_RATE <- 0.02  # 2% (can be updated from financial_monitor)

# Options markup
MARKUP <- 1.07  # 7% above Black-Scholes theoretical price

# Grid search parameters (extended range for optimization)
STRIKE_PCTS_CALL <- seq(0.5, 1.5, by = 0.1)    # 50% - 150% (11 values)
STRIKE_PCTS_PUT <- seq(0.5, 1.5, by = 0.1)     # 50% - 150% (11 values)
MATURITIES_MONTHS <- c(1, 3, 6, 9, 12)         # Months to expiration

message("Configuration:")
message(sprintf("  Initial Capital:  $%.0f", INITIAL_CAPITAL))
message(sprintf("  Risk-free Rate:   %.2f%%", RISK_FREE_RATE * 100))
message(sprintf("  Options Markup:   %.0f%%", (MARKUP - 1) * 100))
message(sprintf("  Call Strikes:     %s", paste(STRIKE_PCTS_CALL, collapse = ", ")))
message(sprintf("  Put Strikes:      %s", paste(STRIKE_PCTS_PUT, collapse = ", ")))
message(sprintf("  Maturities:       %s months", paste(MATURITIES_MONTHS, collapse = ", ")))
message("")

# ==============================================================================
# LOAD INPUTS
# ==============================================================================

message("[1/5] Loading inputs from previous steps...")

# Portfolio setup
portfolio <- readRDS("output/portfolio_setup/portfolio_setup.rds")
symbols <- portfolio$symbols
n_stocks <- portfolio$n_stocks

message(sprintf("  Portfolio: %d stocks", n_stocks))
message(sprintf("  Symbols: %s", paste(symbols, collapse = ", ")))

# MC scenarios (for current prices and volatility estimation)
stock_scenarios <- readRDS("output/mc_scenarios/stock_scenarios.rds")
dax_scenarios_dt <- readRDS("output/mc_scenarios/dax_scenarios.rds")

message(sprintf("  Scenarios: %d", nrow(stock_scenarios)))
message("")

# ==============================================================================
# ESTIMATE CURRENT PRICES & VOLATILITY
# ==============================================================================

message("[2/5] Estimating current prices and volatilities...")

# For pricing, we need current stock prices and volatilities
# Use S0 = 100 for all stocks (absolute pricing, normalized)
# Use SD of scenarios as volatility estimate (21-day horizon)

current_prices <- rep(100, n_stocks)  # S0 = $100 for all stocks
names(current_prices) <- symbols
volatilities_21d <- apply(stock_scenarios, 2, sd)

# Annualize volatility (21 trading days → 252 trading days)
volatilities_annual <- volatilities_21d * sqrt(252 / 21)

# DAX
dax_current <- median(dax_scenarios_dt$dax_return)  # Median return
dax_vol_21d <- sd(dax_scenarios_dt$dax_return)
dax_vol_annual <- dax_vol_21d * sqrt(252 / 21)

# Assume DAX "price" = 1 (we'll use returns)
# For put option, we price protection on portfolio beta exposure
dax_notional <- portfolio$portfolio_beta * INITIAL_CAPITAL

message("Stock Estimates:")
for (i in seq_along(symbols)) {
  message(sprintf("  %s: Price (median) = %.4f, Vol (annual) = %.2f%%",
                  symbols[i], current_prices[i], volatilities_annual[i] * 100))
}
message(sprintf("\nDAX: Vol (annual) = %.2f%%", dax_vol_annual * 100))
message(sprintf("DAX Notional (Beta × Capital): $%.0f", dax_notional))
message("")

# ==============================================================================
# PRICE CALL OPTIONS (STOCKS)
# ==============================================================================

message("[3/5] Pricing call options for stocks...")

call_grids <- list()

for (i in seq_along(symbols)) {

  sym <- symbols[i]
  S0 <- current_prices[i]
  sigma <- volatilities_annual[i]

  message(sprintf("  Pricing %s calls...", sym))

  # Generate price grid
  grid <- generate_option_price_grid(
    S0 = S0,
    r = RISK_FREE_RATE,
    sigma = sigma,
    strike_pcts = STRIKE_PCTS_CALL,
    maturities_days = MATURITIES_MONTHS * 30,  # Approx days
    type = "call",
    markup = MARKUP
  )

  # Add breakeven analysis
  grid <- summarize_option_grid(grid, S0 = S0, type = "call")

  # Add symbol
  grid[, symbol := sym]

  call_grids[[sym]] <- grid
}

# Combine all call grids
call_options_all <- rbindlist(call_grids)

message(sprintf("  Generated %d call option configurations", nrow(call_options_all)))
message("")

# ==============================================================================
# PRICE PUT OPTION (DAX)
# ==============================================================================

message("[4/5] Pricing DAX put option...")

# For DAX put, we price based on protecting the beta exposure
# S0 = 100 (consistent with stocks)

dax_put_grid <- generate_option_price_grid(
  S0 = 100,  # S0 = $100 (consistent with stocks)
  r = RISK_FREE_RATE,
  sigma = dax_vol_annual,
  strike_pcts = STRIKE_PCTS_PUT,
  maturities_days = MATURITIES_MONTHS * 30,
  type = "put",
  markup = MARKUP
)

# Add breakeven
dax_put_grid <- summarize_option_grid(dax_put_grid, S0 = 100, type = "put")

# Scale prices by notional (beta exposure)
# Price is per-unit ($100 notional), scale to actual portfolio beta exposure
dax_put_grid[, market_price_scaled := market_price * (dax_notional / 100)]
dax_put_grid[, theoretical_price_scaled := theoretical_price * (dax_notional / 100)]

message(sprintf("  Generated %d DAX put configurations", nrow(dax_put_grid)))
message("")

# ==============================================================================
# SAVE RESULTS
# ==============================================================================

message("[5/5] Saving results...")

output_dir <- "output/options_pricing"
ensure_dir(output_dir)

# Save grids
saveRDS(call_options_all, file.path(output_dir, "call_options_grid.rds"))
fwrite(call_options_all, file.path(output_dir, "call_options_grid.csv"))

saveRDS(dax_put_grid, file.path(output_dir, "dax_put_grid.rds"))
fwrite(dax_put_grid, file.path(output_dir, "dax_put_grid.csv"))

# Save metadata
metadata <- list(
  initial_capital = INITIAL_CAPITAL,
  risk_free_rate = RISK_FREE_RATE,
  markup = MARKUP,
  n_stocks = n_stocks,
  symbols = symbols,
  current_prices = current_prices,
  volatilities_annual = volatilities_annual,
  dax_vol_annual = dax_vol_annual,
  dax_notional = dax_notional,
  portfolio_beta = portfolio$portfolio_beta,
  n_call_configs = nrow(call_options_all),
  n_put_configs = nrow(dax_put_grid),
  strike_pcts_call = STRIKE_PCTS_CALL,
  strike_pcts_put = STRIKE_PCTS_PUT,
  maturities_months = MATURITIES_MONTHS,
  created = Sys.time()
)
saveRDS(metadata, file.path(output_dir, "metadata.rds"))

message(sprintf("  Saved: %s/call_options_grid.rds", output_dir))
message(sprintf("  Saved: %s/call_options_grid.csv", output_dir))
message(sprintf("  Saved: %s/dax_put_grid.rds", output_dir))
message(sprintf("  Saved: %s/dax_put_grid.csv", output_dir))
message(sprintf("  Saved: %s/metadata.rds", output_dir))
message("")

# ==============================================================================
# SUMMARY
# ==============================================================================

message("=================================================================")
message("STEP 7d COMPLETE: Options Pricing")
message("=================================================================")
message("")

message(sprintf("Initial Capital:       $%.0f", INITIAL_CAPITAL))
message(sprintf("Risk-free Rate:        %.2f%%", RISK_FREE_RATE * 100))
message(sprintf("Options Markup:        %.0f%%", (MARKUP - 1) * 100))
message("")

message("Call Options (Stocks):")
message(sprintf("  Stocks:              %d", n_stocks))
message(sprintf("  Configurations:      %d", nrow(call_options_all)))
message(sprintf("  Price range:         $%.4f - $%.4f",
                min(call_options_all$market_price),
                max(call_options_all$market_price)))
message("")

message("Put Option (DAX):")
message(sprintf("  DAX Notional:        $%.0f", dax_notional))
message(sprintf("  Configurations:      %d", nrow(dax_put_grid)))
message(sprintf("  Price range:         $%.2f - $%.2f",
                min(dax_put_grid$market_price_scaled),
                max(dax_put_grid$market_price_scaled)))
message("")

message("Next Steps:")
message("  → Step 7e: Single Simulation Run")
message("  → Step 7f: Parameter Optimization (K, t)")
message("=================================================================")
