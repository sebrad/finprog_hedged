#!/usr/bin/env Rscript
#
# Step 7e: Single Simulation Run
#
# Simulates portfolio performance for a specific options configuration
# - Buys k call options (equal $ amount per stock)
# - Buys 1 DAX put option (beta hedge)
# - Calculates payoffs across all MC scenarios
# - Reports performance metrics

library(data.table)
library(ggplot2)

source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/06_portfolio/options_pricing.R")

message("=================================================================")
message("Step 7e: Single Simulation Run")
message("=================================================================")
message("")

# ==============================================================================
# CONFIG - CHOOSE SPECIFIC CONFIGURATION
# ==============================================================================

# Capital
INITIAL_CAPITAL <- 5000

# Option parameters (choose from step7d grids)
CALL_STRIKE_PCT <- 1.00  # ATM
CALL_MATURITY_MONTHS <- 6
PUT_STRIKE_PCT <- 0.95   # 5% OTM
PUT_MATURITY_MONTHS <- 6

message("Configuration:")
message(sprintf("  Initial Capital:        $%.0f", INITIAL_CAPITAL))
message(sprintf("  Call Strike:            %.0f%% (%.0f%% OTM)", CALL_STRIKE_PCT * 100, (CALL_STRIKE_PCT - 1) * 100))
message(sprintf("  Call Maturity:          %d months", CALL_MATURITY_MONTHS))
message(sprintf("  Put Strike:             %.0f%% (%.0f%% OTM)", PUT_STRIKE_PCT * 100, (1 - PUT_STRIKE_PCT) * 100))
message(sprintf("  Put Maturity:           %d months", PUT_MATURITY_MONTHS))
message("")

# ==============================================================================
# LOAD INPUTS
# ==============================================================================

message("[1/6] Loading inputs...")

# Portfolio & scenarios
portfolio <- readRDS("output/portfolio_setup/portfolio_setup.rds")
stock_scenarios <- readRDS("output/mc_scenarios/stock_scenarios.rds")
dax_scenarios_dt <- readRDS("output/mc_scenarios/dax_scenarios.rds")

# Options pricing
call_options_grid <- readRDS("output/options_pricing/call_options_grid.rds")
dax_put_grid <- readRDS("output/options_pricing/dax_put_grid.rds")
pricing_meta <- readRDS("output/options_pricing/metadata.rds")

n_scenarios <- nrow(stock_scenarios)
symbols <- portfolio$symbols
n_stocks <- portfolio$n_stocks

message(sprintf("  Portfolio: %d stocks", n_stocks))
message(sprintf("  Scenarios: %d", n_scenarios))
message("")

# ==============================================================================
# SELECT OPTIONS
# ==============================================================================

message("[2/6] Selecting options from pricing grid...")

# Select call options for each stock
call_maturity_days <- CALL_MATURITY_MONTHS * 30

selected_calls <- call_options_grid[
  strike_pct == CALL_STRIKE_PCT & 
  maturity_days == call_maturity_days
]

if (nrow(selected_calls) != n_stocks) {
  stop("Could not find call options for all stocks with specified parameters")
}

message("Selected Call Options:")
for (i in 1:nrow(selected_calls)) {
  message(sprintf("  %s: K=%.4f, Price=$%.6f, Breakeven=%.2f%%",
                  selected_calls$symbol[i],
                  selected_calls$K[i],
                  selected_calls$market_price[i],
                  selected_calls$breakeven_return_pct[i]))
}

# Select DAX put
put_maturity_days <- PUT_MATURITY_MONTHS * 30

selected_put <- dax_put_grid[
  strike_pct == PUT_STRIKE_PCT & 
  maturity_days == put_maturity_days
]

if (nrow(selected_put) != 1) {
  stop("Could not find DAX put with specified parameters")
}

message(sprintf("\nSelected DAX Put:"))
message(sprintf("  K=%.4f, Price=$%.2f, Breakeven=%.2f%%",
                selected_put$K,
                selected_put$market_price_scaled,
                selected_put$breakeven_return_pct))
message("")

# ==============================================================================
# ALLOCATE CAPITAL
# ==============================================================================

message("[3/6] Allocating capital...")

# Total premium for calls + put
total_call_premium <- sum(selected_calls$market_price)
put_premium <- selected_put$market_price_scaled

total_premium <- total_call_premium + put_premium

# Check if we have enough capital
if (total_premium > INITIAL_CAPITAL) {
  stop(sprintf("Insufficient capital! Need $%.2f but have $%.0f", 
               total_premium, INITIAL_CAPITAL))
}

# Calculate number of contracts (equal $ amount per call)
# We'll buy as many "sets" of options as possible
capital_per_call <- INITIAL_CAPITAL * 0.8 / n_stocks  # 80% for calls
capital_for_put <- INITIAL_CAPITAL * 0.2              # 20% for put

# Contracts per call (equal $ amount)
n_contracts_per_call <- capital_per_call / selected_calls$market_price
n_contracts_put <- capital_for_put / put_premium

# Round down to whole contracts
n_contracts_per_call <- floor(n_contracts_per_call)
n_contracts_put <- floor(n_contracts_put)

# Actual capital used
actual_call_cost <- sum(selected_calls$market_price * n_contracts_per_call)
actual_put_cost <- put_premium * n_contracts_put
actual_total_cost <- actual_call_cost + actual_put_cost

message("Capital Allocation:")
message(sprintf("  Call Options:    $%.2f (%.1f%% of capital)", 
                actual_call_cost, actual_call_cost / INITIAL_CAPITAL * 100))
message(sprintf("  Put Option:      $%.2f (%.1f%% of capital)", 
                actual_put_cost, actual_put_cost / INITIAL_CAPITAL * 100))
message(sprintf("  Total Invested:  $%.2f (%.1f%% of capital)", 
                actual_total_cost, actual_total_cost / INITIAL_CAPITAL * 100))
message(sprintf("  Remaining Cash:  $%.2f", INITIAL_CAPITAL - actual_total_cost))
message("")

message("Number of Contracts:")
for (i in 1:nrow(selected_calls)) {
  message(sprintf("  %s: %d contracts", 
                  selected_calls$symbol[i], 
                  n_contracts_per_call[i]))
}
message(sprintf("  DAX Put: %d contracts", n_contracts_put))
message("")

# ==============================================================================
# CALCULATE PAYOFFS
# ==============================================================================

message("[4/6] Calculating payoffs across scenarios...")

# Initialize payoff matrix
call_payoffs <- matrix(0, nrow = n_scenarios, ncol = n_stocks)
colnames(call_payoffs) <- symbols

# Calculate call payoffs for each stock
# stock_scenarios contains RETURNS (not 1+return), convert to absolute prices
S0 <- 100  # Current stock price (consistent with pricing in step7d)

for (i in 1:n_stocks) {
  sym <- symbols[i]
  returns <- stock_scenarios[, sym]  # These are returns (e.g., 0.05 = 5%)
  S_final <- S0 * (1 + returns)      # Convert to final prices (e.g., 100 * 1.05 = 105)
  K <- selected_calls$K[i]
  premium <- selected_calls$market_price[i]
  n_contracts <- n_contracts_per_call[i]

  call_payoffs[, i] <- calc_option_payoff(
    S_final = S_final,
    K = K,
    premium = premium,
    type = "call",
    n_contracts = n_contracts
  )
}

# Calculate put payoff for DAX
# dax_scenarios_dt$dax_return are RETURNS (e.g., -0.05 = -5%), convert to prices
dax_returns <- dax_scenarios_dt$dax_return
S0_dax <- 100  # Consistent with pricing
S_final_dax <- S0_dax * (1 + dax_returns)  # Convert returns to final prices
K_dax <- selected_put$K
premium_dax <- selected_put$market_price  # Per $100 notional
n_contracts <- n_contracts_put

put_payoff <- calc_option_payoff(
  S_final = S_final_dax,
  K = K_dax,
  premium = premium_dax,
  type = "put",
  n_contracts = n_contracts
) * (pricing_meta$dax_notional / 100)  # Scale to actual beta exposure

# Total payoff per scenario
total_call_payoff <- rowSums(call_payoffs)
total_portfolio_payoff <- total_call_payoff + put_payoff

# Calculate returns
portfolio_return <- total_portfolio_payoff / actual_total_cost

message(sprintf("  Payoffs calculated for %d scenarios", n_scenarios))
message("")

# ==============================================================================
# PERFORMANCE METRICS
# ==============================================================================

message("[5/6] Computing performance metrics...")

# Basic statistics
mean_payoff <- mean(total_portfolio_payoff)
sd_payoff <- sd(total_portfolio_payoff)
mean_return <- mean(portfolio_return)
sd_return <- sd(portfolio_return)

# Probability of profit
p_profit <- mean(total_portfolio_payoff > 0)
p_total_loss <- mean(total_portfolio_payoff <= -actual_total_cost)

# Sharpe ratio (assuming rf = 2% annualized)
rf_daily <- 0.02 / 252
rf_21d <- rf_daily * 21
sharpe <- (mean_return - rf_21d) / sd_return

# VaR and CVaR (5% level)
var_95 <- quantile(total_portfolio_payoff, 0.05)
cvar_95 <- mean(total_portfolio_payoff[total_portfolio_payoff <= var_95])

# Quantiles
q05 <- quantile(total_portfolio_payoff, 0.05)
q25 <- quantile(total_portfolio_payoff, 0.25)
q50 <- quantile(total_portfolio_payoff, 0.50)
q75 <- quantile(total_portfolio_payoff, 0.75)
q95 <- quantile(total_portfolio_payoff, 0.95)

results <- data.table(
  scenario_id = seq_len(n_scenarios),
  call_payoff = total_call_payoff,
  put_payoff = put_payoff,
  total_payoff = total_portfolio_payoff,
  return_pct = portfolio_return * 100
)

message("Performance Metrics:")
message(sprintf("  Mean Payoff:        $%.2f", mean_payoff))
message(sprintf("  SD Payoff:          $%.2f", sd_payoff))
message(sprintf("  Mean Return:        %.2f%%", mean_return * 100))
message(sprintf("  SD Return:          %.2f%%", sd_return * 100))
message(sprintf("  Sharpe Ratio:       %.3f", sharpe))
message(sprintf("  P(Profit):          %.1f%%", p_profit * 100))
message(sprintf("  P(Total Loss):      %.1f%%", p_total_loss * 100))
message(sprintf("  VaR (95%%):          $%.2f", var_95))
message(sprintf("  CVaR (95%%):         $%.2f", cvar_95))
message(sprintf("  5th Percentile:     $%.2f", q05))
message(sprintf("  Median:             $%.2f", q50))
message(sprintf("  95th Percentile:    $%.2f", q95))
message("")

# ==============================================================================
# VISUALIZATIONS
# ==============================================================================

message("[6/6] Creating visualizations...")

output_dir <- "output/single_simulation"
ensure_dir(output_dir)

# 1. Payoff distribution
p1 <- ggplot(results, aes(x = total_payoff)) +
  geom_histogram(bins = 50, fill = "steelblue", alpha = 0.7) +
  geom_vline(xintercept = 0, color = "red", linetype = "dashed", size = 1) +
  geom_vline(xintercept = mean_payoff, color = "darkgreen", linetype = "dashed", size = 1) +
  labs(title = "Portfolio Payoff Distribution",
       subtitle = sprintf("Mean: $%.2f, P(Profit): %.1f%%", mean_payoff, p_profit * 100),
       x = "Payoff ($)",
       y = "Count") +
  theme_minimal()

ggsave(file.path(output_dir, "payoff_distribution.png"), p1, width = 10, height = 6, dpi = 120)

# 2. Return distribution
p2 <- ggplot(results, aes(x = return_pct)) +
  geom_histogram(bins = 50, fill = "darkgreen", alpha = 0.7) +
  geom_vline(xintercept = 0, color = "red", linetype = "dashed", size = 1) +
  geom_vline(xintercept = mean_return * 100, color = "blue", linetype = "dashed", size = 1) +
  labs(title = "Return Distribution",
       subtitle = sprintf("Mean: %.2f%%, Sharpe: %.3f", mean_return * 100, sharpe),
       x = "Return (%)",
       y = "Count") +
  theme_minimal()

ggsave(file.path(output_dir, "return_distribution.png"), p2, width = 10, height = 6, dpi = 120)

# 3. Call vs Put contribution
contribution <- data.table(
  type = c("Calls", "Put"),
  mean_payoff = c(mean(total_call_payoff), mean(put_payoff))
)

p3 <- ggplot(contribution, aes(x = type, y = mean_payoff, fill = type)) +
  geom_col(alpha = 0.7) +
  geom_text(aes(label = sprintf("$%.2f", mean_payoff)), vjust = -0.5) +
  labs(title = "Average Payoff Contribution",
       x = "",
       y = "Mean Payoff ($)") +
  theme_minimal() +
  theme(legend.position = "none")

ggsave(file.path(output_dir, "payoff_contribution.png"), p3, width = 8, height = 6, dpi = 120)

message(sprintf("  Saved: %s/payoff_distribution.png", output_dir))
message(sprintf("  Saved: %s/return_distribution.png", output_dir))
message(sprintf("  Saved: %s/payoff_contribution.png", output_dir))
message("")

# ==============================================================================
# SAVE RESULTS
# ==============================================================================

# Save detailed results
saveRDS(results, file.path(output_dir, "simulation_results.rds"))
fwrite(results, file.path(output_dir, "simulation_results.csv"))

# Save summary
summary <- list(
  config = list(
    initial_capital = INITIAL_CAPITAL,
    call_strike_pct = CALL_STRIKE_PCT,
    call_maturity_months = CALL_MATURITY_MONTHS,
    put_strike_pct = PUT_STRIKE_PCT,
    put_maturity_months = PUT_MATURITY_MONTHS
  ),
  allocation = list(
    call_cost = actual_call_cost,
    put_cost = actual_put_cost,
    total_cost = actual_total_cost,
    n_contracts_calls = n_contracts_per_call,
    n_contracts_put = n_contracts_put
  ),
  performance = list(
    mean_payoff = mean_payoff,
    sd_payoff = sd_payoff,
    mean_return = mean_return,
    sd_return = sd_return,
    sharpe = sharpe,
    p_profit = p_profit,
    p_total_loss = p_total_loss,
    var_95 = var_95,
    cvar_95 = cvar_95,
    q05 = q05,
    q50 = q50,
    q95 = q95
  ),
  created = Sys.time()
)

saveRDS(summary, file.path(output_dir, "summary.rds"))

message(sprintf("  Saved: %s/simulation_results.rds", output_dir))
message(sprintf("  Saved: %s/simulation_results.csv", output_dir))
message(sprintf("  Saved: %s/summary.rds", output_dir))
message("")

# ==============================================================================
# SUMMARY
# ==============================================================================

message("=================================================================")
message("STEP 7e COMPLETE: Single Simulation")
message("=================================================================")
message("")

message("Configuration:")
message(sprintf("  Capital Invested:   $%.2f (%.1f%% of $%.0f)", 
                actual_total_cost, 
                actual_total_cost / INITIAL_CAPITAL * 100,
                INITIAL_CAPITAL))
message(sprintf("  Call Options:       %d contracts ($%.2f)", 
                sum(n_contracts_per_call), actual_call_cost))
message(sprintf("  Put Option:         %d contracts ($%.2f)", 
                n_contracts_put, actual_put_cost))
message("")

message("Performance:")
message(sprintf("  Mean Return:        %.2f%%", mean_return * 100))
message(sprintf("  Volatility:         %.2f%%", sd_return * 100))
message(sprintf("  Sharpe Ratio:       %.3f", sharpe))
message(sprintf("  P(Profit):          %.1f%%", p_profit * 100))
message(sprintf("  VaR (95%%):          $%.2f (%.1f%% of capital)", 
                var_95, var_95 / actual_total_cost * 100))
message("")

message("Next Steps:")
message("  → Step 7f: Parameter Optimization (grid search K, t)")
message("  → Analyze: Which strike/maturity combination is optimal?")
message("=================================================================")
