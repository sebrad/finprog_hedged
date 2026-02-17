#!/usr/bin/env Rscript
#
# Step 7f: Parameter Optimization (Grid Search)
#
# Optimizes options strategy parameters:
# - Call Strike (K_call): 95%, 100%, 105%, 110%
# - Put Strike (K_put): 90%, 95%, 100%, 105%
# - Maturity (t): 1, 3, 6, 9, 12 months
#
# Strategy: k call options (equal $ amount) + 1 DAX put (beta hedge)
# Capital: $5,000
# Metric: Sharpe Ratio (primary), P(Profit) (secondary)

library(data.table)
library(ggplot2)

source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/06_portfolio/options_pricing.R")

message("=================================================================")
message("Step 7f: Parameter Optimization (Grid Search)")
message("=================================================================")
message("")

# ==============================================================================
# CONFIG
# ==============================================================================

# Capital
INITIAL_CAPITAL <- 5000

# Tax rate (Austria: Kapitalertragssteuer)
TAX_RATE <- 0.275  # = 27.5%

# Strike ranges (extended for better coverage)
STRIKE_RANGE <- seq(0.5, 1.5, by = 0.1)  # 0.5, 0.6, ..., 1.5 (11 values)

message("Configuration:")
message(sprintf("  Initial Capital:    $%.0f", INITIAL_CAPITAL))
message(sprintf("  Tax Rate:           %.1f%% (Austria)", TAX_RATE * 100))
message(sprintf("  Strike Range:       %.1f%% - %.0f%% (11 values)",
                min(STRIKE_RANGE) * 100, max(STRIKE_RANGE) * 100))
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
message(sprintf("  Portfolio Beta: %.4f", portfolio$portfolio_beta))
message(sprintf("  Scenarios: %d", n_scenarios))
message(sprintf("  Call configs: %d", nrow(call_options_grid)))
message(sprintf("  Put configs: %d", nrow(dax_put_grid)))
message("")

# ==============================================================================
# CALCULATE BETA-BASED ALLOCATION RATIOS
# ==============================================================================

message("[2/6] Calculating beta-based allocation ratios...")

# Beta-optimal allocation (exactly beta-hedged)
beta <- portfolio$portfolio_beta
put_alloc <- beta / (beta + 1)
call_alloc <- 1 - put_alloc

# Single allocation ratio (beta-optimal only)
ALLOCATION_RATIOS <- list(
  list(call = call_alloc, put = put_alloc, label = "Beta-optimal")
)

message(sprintf("  Portfolio Beta:     %.4f", beta))
message(sprintf("  Beta-optimal Allocation:"))
message(sprintf("    Call: %.1f%%", call_alloc * 100))
message(sprintf("    Put:  %.1f%%", put_alloc * 100))
message(sprintf("    (Put = %.4f / %.4f)", beta, beta + 1))
message("")

# ==============================================================================
# CREATE PARAMETER GRID
# ==============================================================================

message("[3/6] Creating parameter grid...")

# Extract unique parameter values from pricing grids
call_strikes <- sort(unique(call_options_grid$strike_pct))
put_strikes <- sort(unique(dax_put_grid$strike_pct))
maturities <- sort(unique(call_options_grid$maturity_days))

# Verify we have the extended strike range
if (length(call_strikes) < 10) {
  warning("Call strikes not fully extended! Run step7d with new strike range first.")
}
if (length(put_strikes) < 10) {
  warning("Put strikes not fully extended! Run step7d with new strike range first.")
}

# Create grid (all combinations including allocation ratios)
param_grid <- CJ(
  call_strike_pct = call_strikes,
  put_strike_pct = put_strikes,
  maturity_days = maturities,
  ratio_id = seq_along(ALLOCATION_RATIOS)
)

# Add allocation percentages
param_grid[, call_alloc_pct := sapply(ratio_id, function(i) ALLOCATION_RATIOS[[i]]$call)]
param_grid[, put_alloc_pct := sapply(ratio_id, function(i) ALLOCATION_RATIOS[[i]]$put)]

n_configs <- nrow(param_grid)

message(sprintf("  Call Strikes:     %s", paste(call_strikes, collapse = ", ")))
message(sprintf("  Put Strikes:      %s", paste(put_strikes, collapse = ", ")))
message(sprintf("  Maturities:       %s days", paste(maturities, collapse = ", ")))
message(sprintf("  Allocation Ratios: %d", length(ALLOCATION_RATIOS)))
message(sprintf("  Total configs:    %d", n_configs))
message("")

# ==============================================================================
# GRID SEARCH
# ==============================================================================

message("[4/6] Running grid search...")
message(sprintf("  Evaluating %d configurations...", n_configs))

# Pre-convert stock scenarios to absolute prices (S0 = 100)
S0 <- 100
stock_prices <- S0 * (1 + stock_scenarios)  # Matrix operation (10000 x 5)

# Pre-convert DAX scenarios to absolute prices
S0_dax <- 100
dax_prices <- S0_dax * (1 + dax_scenarios_dt$dax_return)

# Storage for results
results_list <- vector("list", n_configs)

# Progress tracking
start_time <- Sys.time()
print_every <- max(1, floor(n_configs / 20))  # Print ~20 updates

for (idx in seq_len(n_configs)) {

  # Get parameters
  call_strike <- param_grid$call_strike_pct[idx]
  put_strike <- param_grid$put_strike_pct[idx]
  maturity <- param_grid$maturity_days[idx]
  call_alloc <- param_grid$call_alloc_pct[idx]
  put_alloc <- param_grid$put_alloc_pct[idx]

  # Select call options for all stocks
  selected_calls <- call_options_grid[
    strike_pct == call_strike &
    maturity_days == maturity
  ]

  # Select DAX put
  selected_put <- dax_put_grid[
    strike_pct == put_strike &
    maturity_days == maturity
  ]

  # Skip if options not found (shouldn't happen)
  if (nrow(selected_calls) != n_stocks || nrow(selected_put) != 1) {
    next
  }

  # Calculate capital allocation
  capital_per_call <- INITIAL_CAPITAL * call_alloc / n_stocks
  capital_for_put <- INITIAL_CAPITAL * put_alloc

  # Number of contracts (equal $ amount per call)
  n_contracts_per_call <- floor(capital_per_call / selected_calls$market_price)
  n_contracts_put <- floor(capital_for_put / selected_put$market_price_scaled)

  # Actual costs
  actual_call_cost <- sum(selected_calls$market_price * n_contracts_per_call)
  actual_put_cost <- selected_put$market_price_scaled * n_contracts_put
  actual_total_cost <- actual_call_cost + actual_put_cost

  # Skip if no capital allocated (shouldn't happen)
  if (actual_total_cost == 0) {
    next
  }

  # Calculate payoffs for each scenario
  # Calls
  call_payoffs <- matrix(0, nrow = n_scenarios, ncol = n_stocks)
  for (i in seq_len(n_stocks)) {
    sym <- symbols[i]
    S_final <- stock_prices[, sym]  # Extract column from matrix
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

  total_call_payoff <- rowSums(call_payoffs)

  # Put
  S_final_dax <- dax_prices
  K_dax <- selected_put$K
  premium_dax <- selected_put$market_price
  n_contracts <- n_contracts_put

  put_payoff <- calc_option_payoff(
    S_final = S_final_dax,
    K = K_dax,
    premium = premium_dax,
    type = "put",
    n_contracts = n_contracts
  ) * (pricing_meta$dax_notional / 100)

  # Total payoff
  total_payoff <- total_call_payoff + put_payoff
  portfolio_return <- total_payoff / actual_total_cost

  # Performance metrics
  mean_payoff <- mean(total_payoff)
  sd_payoff <- sd(total_payoff)
  mean_return <- mean(portfolio_return)
  sd_return <- sd(portfolio_return)

  # Probability of profit
  p_profit <- mean(total_payoff > 0)
  p_total_loss <- mean(total_payoff <= -actual_total_cost)

  # Sharpe ratio (rf = 2% annualized, 21 days)
  rf_daily <- 0.02 / 252
  rf_21d <- rf_daily * 21
  sharpe <- (mean_return - rf_21d) / sd_return

  # VaR and CVaR (5% level)
  var_95 <- quantile(total_payoff, 0.05)
  cvar_95 <- mean(total_payoff[total_payoff <= var_95])

  # Maximum Drawdown (worst case loss)
  max_drawdown <- min(total_payoff)
  max_drawdown_pct <- max_drawdown / actual_total_cost  # As % of invested capital

  # Store results
  results_list[[idx]] <- data.table(
    config_id = idx,
    call_strike_pct = call_strike,
    put_strike_pct = put_strike,
    maturity_days = maturity,
    maturity_months = maturity / 30,
    call_alloc_pct = call_alloc,
    put_alloc_pct = put_alloc,
    total_cost = actual_total_cost,
    call_cost = actual_call_cost,
    put_cost = actual_put_cost,
    n_call_contracts = sum(n_contracts_per_call),
    n_put_contracts = n_contracts_put,
    mean_payoff = mean_payoff,
    sd_payoff = sd_payoff,
    mean_return = mean_return,
    sd_return = sd_return,
    sharpe = sharpe,
    p_profit = p_profit,
    p_total_loss = p_total_loss,
    var_95 = var_95,
    cvar_95 = cvar_95,
    max_drawdown = max_drawdown,
    max_drawdown_pct = max_drawdown_pct
  )

  # Progress update
  if (idx %% print_every == 0 || idx == n_configs) {
    elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
    eta <- elapsed / idx * (n_configs - idx)
    pct <- idx / n_configs * 100
    message(sprintf("  [%3.0f%%] %d/%d configs | ETA: %.0fs",
                    pct, idx, n_configs, eta))
  }
}

# Combine results
results <- rbindlist(results_list)

elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
message(sprintf("  ✓ Completed %d configs in %.1fs (%.2f configs/sec)",
                n_configs, elapsed, n_configs / elapsed))
message("")

# ==============================================================================
# IDENTIFY OPTIMAL CONFIGURATIONS
# ==============================================================================

message("[5/6] Identifying optimal configurations...")

# Rank by different metrics
results[, rank_sharpe := frank(-sharpe, ties.method = "min")]
results[, rank_p_profit := frank(-p_profit, ties.method = "min")]
results[, rank_mean_return := frank(-mean_return, ties.method = "min")]
results[, rank_max_dd := frank(-max_drawdown, ties.method = "min")]  # Higher (less negative) is better

# Multi-objective score (primary: min drawdown, secondary: sharpe & p_profit)
# STEP 1: Replace -Inf Sharpe with a very low value (before normalization)
finite_sharpe_vals <- results$sharpe[is.finite(results$sharpe)]
if (length(finite_sharpe_vals) > 0) {
  min_finite_sharpe <- min(finite_sharpe_vals)
  replacement_value <- min_finite_sharpe - 1  # Slightly worse than worst finite
  results[!is.finite(sharpe), sharpe := replacement_value]
  message(sprintf("  Replaced %d -Inf Sharpe with %.4f", sum(!is.finite(results$sharpe)), replacement_value))
}

# STEP 2: Normalize metrics to [0, 1]
min_sharpe <- min(results$sharpe)
max_sharpe <- max(results$sharpe)
sharpe_range <- max_sharpe - min_sharpe

min_dd <- min(results$max_drawdown)
max_dd <- max(results$max_drawdown)
dd_range <- max_dd - min_dd

message(sprintf("  Sharpe range: %.4f to %.4f (range: %.4f)", min_sharpe, max_sharpe, sharpe_range))
message(sprintf("  Max DD range: $%.2f to $%.2f (range: $%.2f)", min_dd, max_dd, dd_range))

# Normalize Sharpe
if (sharpe_range > 0) {
  results[, norm_sharpe := (sharpe - min_sharpe) / sharpe_range]
  message(sprintf("  ✓ Normalized Sharpe"))
} else {
  results[, norm_sharpe := 0]
  message(sprintf("  ⚠ Sharpe range = 0"))
}

# Normalize P(Profit) - already [0, 1]
results[, norm_p_profit := p_profit]

# Normalize Max Drawdown (higher is better = less negative)
if (dd_range > 0) {
  results[, norm_max_dd := (max_drawdown - min_dd) / dd_range]
  message(sprintf("  ✓ Normalized Max DD"))
} else {
  results[, norm_max_dd := 0]
  message(sprintf("  ⚠ DD range = 0"))
}

# Weighted score: 50% drawdown, 30% sharpe, 20% p_profit
results[, multi_objective_score := 0.5 * norm_max_dd + 0.3 * norm_sharpe + 0.2 * norm_p_profit]
results[, rank_multi := frank(-multi_objective_score, ties.method = "min")]

# Best configurations by different criteria
best_multi <- results[rank_multi == 1][1]  # Take first if ties
best_sharpe <- results[rank_sharpe == 1][1]
best_p_profit <- results[rank_p_profit == 1][1]
best_max_dd <- results[rank_max_dd == 1][1]  # Minimal drawdown only
best_mean_return <- results[rank_mean_return == 1][1]

message("Optimal Configurations:")
message("")

message("BEST: Multi-Objective (Min Drawdown + High Sharpe + High P(Profit)):")
message(sprintf("  Call Strike:     %.0f%%", best_multi$call_strike_pct * 100))
message(sprintf("  Put Strike:      %.0f%%", best_multi$put_strike_pct * 100))
message(sprintf("  Maturity:        %d months", best_multi$maturity_months))
message(sprintf("  Allocation:      %.1f%% / %.1f%% (Call/Put)",
                best_multi$call_alloc_pct * 100, best_multi$put_alloc_pct * 100))
message(sprintf("  Multi Score:     %.3f", best_multi$multi_objective_score))
message(sprintf("  Sharpe:          %.3f", best_multi$sharpe))
message(sprintf("  Mean Return:     %.2f%%", best_multi$mean_return * 100))
message(sprintf("  P(Profit):       %.1f%%", best_multi$p_profit * 100))
message(sprintf("  Max Drawdown:    $%.2f (%.1f%%)", best_multi$max_drawdown,
                best_multi$max_drawdown_pct * 100))
message("")

message("Best by Minimal Drawdown Only:")
message(sprintf("  Call Strike:     %.0f%%", best_max_dd$call_strike_pct * 100))
message(sprintf("  Put Strike:      %.0f%%", best_max_dd$put_strike_pct * 100))
message(sprintf("  Maturity:        %d months", best_max_dd$maturity_months))
message(sprintf("  Max Drawdown:    $%.2f (%.1f%%)", best_max_dd$max_drawdown,
                best_max_dd$max_drawdown_pct * 100))
message(sprintf("  Sharpe:          %.3f", best_max_dd$sharpe))
message(sprintf("  P(Profit):       %.1f%%", best_max_dd$p_profit * 100))
message("")

message("Best by Sharpe Ratio:")
message(sprintf("  Call Strike:     %.0f%%", best_sharpe$call_strike_pct * 100))
message(sprintf("  Put Strike:      %.0f%%", best_sharpe$put_strike_pct * 100))
message(sprintf("  Maturity:        %d months", best_sharpe$maturity_months))
message(sprintf("  Sharpe:          %.3f", best_sharpe$sharpe))
message(sprintf("  P(Profit):       %.1f%%", best_sharpe$p_profit * 100))
message(sprintf("  Max Drawdown:    $%.2f (%.1f%%)", best_sharpe$max_drawdown,
                best_sharpe$max_drawdown_pct * 100))
message("")

message("Best by P(Profit):")
message(sprintf("  Call Strike:     %.0f%%", best_p_profit$call_strike_pct * 100))
message(sprintf("  Put Strike:      %.0f%%", best_p_profit$put_strike_pct * 100))
message(sprintf("  Maturity:        %d months", best_p_profit$maturity_months))
message(sprintf("  P(Profit):       %.1f%%", best_p_profit$p_profit * 100))
message(sprintf("  Mean Return:     %.2f%%", best_p_profit$mean_return * 100))
message(sprintf("  Sharpe:          %.3f", best_p_profit$sharpe))
message("")

message("Best by Mean Return:")
message(sprintf("  Call Strike:     %.0f%%", best_mean_return$call_strike_pct * 100))
message(sprintf("  Put Strike:      %.0f%%", best_mean_return$put_strike_pct * 100))
message(sprintf("  Maturity:        %d months", best_mean_return$maturity_months))
message(sprintf("  Mean Return:     %.2f%%", best_mean_return$mean_return * 100))
message(sprintf("  P(Profit):       %.1f%%", best_mean_return$p_profit * 100))
message(sprintf("  Sharpe:          %.3f", best_mean_return$sharpe))
message("")

# ==============================================================================
# DETAILED STOCK-BY-STOCK ANALYSIS (Best Config)
# ==============================================================================

message("[6/6] Detailed analysis of best configuration...")

# Re-simulate best config (multi-objective) to get detailed breakdown
best_config <- best_multi
call_strike_best <- best_config$call_strike_pct
put_strike_best <- best_config$put_strike_pct
maturity_best <- best_config$maturity_days
call_alloc_best <- best_config$call_alloc_pct
put_alloc_best <- best_config$put_alloc_pct

# Select options
selected_calls_best <- call_options_grid[
  strike_pct == call_strike_best &
  maturity_days == maturity_best
]

selected_put_best <- dax_put_grid[
  strike_pct == put_strike_best &
  maturity_days == maturity_best
]

# Capital allocation
capital_per_call_best <- INITIAL_CAPITAL * call_alloc_best / n_stocks
capital_for_put_best <- INITIAL_CAPITAL * put_alloc_best

# Number of contracts
n_contracts_per_call_best <- floor(capital_per_call_best / selected_calls_best$market_price)
n_contracts_put_best <- floor(capital_for_put_best / selected_put_best$market_price_scaled)

# Stock-by-stock breakdown
stock_details_list <- list()

for (i in seq_len(n_stocks)) {
  sym <- symbols[i]

  # Option details
  premium <- selected_calls_best$market_price[i]
  K <- selected_calls_best$K[i]
  n_contracts <- n_contracts_per_call_best[i]
  total_premium <- premium * n_contracts

  # Final prices across scenarios
  S_final <- stock_prices[, sym]

  # Intrinsic values
  intrinsic <- pmax(S_final - K, 0)

  # Payoffs (per contract)
  payoff_per_contract <- intrinsic - premium

  # Total payoff
  total_payoff_stock <- payoff_per_contract * n_contracts

  # Statistics
  avg_final_price <- mean(S_final)
  avg_intrinsic <- mean(intrinsic)
  avg_payoff_per_contract <- mean(payoff_per_contract)
  avg_total_payoff <- mean(total_payoff_stock)
  p_itm <- mean(S_final > K)

  # Profit/loss
  gross_profit <- avg_total_payoff
  taxes <- ifelse(gross_profit > 0, gross_profit * TAX_RATE, 0)
  net_profit <- gross_profit - taxes

  stock_details_list[[i]] <- data.table(
    symbol = sym,
    n_contracts = n_contracts,
    premium_per_contract = premium,
    strike = K,
    breakeven = K + premium,
    total_premium_paid = total_premium,
    avg_final_price = avg_final_price,
    avg_intrinsic_value = avg_intrinsic,
    avg_payoff_per_contract = avg_payoff_per_contract,
    avg_total_payoff = avg_total_payoff,
    p_itm = p_itm,
    gross_profit = gross_profit,
    taxes = taxes,
    net_profit = net_profit
  )
}

stock_details <- rbindlist(stock_details_list)

# DAX Put breakdown
premium_put <- selected_put_best$market_price
K_put <- selected_put_best$K
n_contracts_put <- n_contracts_put_best
total_premium_put <- selected_put_best$market_price_scaled * n_contracts_put

S_final_dax <- dax_prices
intrinsic_put <- pmax(K_put - S_final_dax, 0)
payoff_per_contract_put <- intrinsic_put - premium_put
total_payoff_put <- payoff_per_contract_put * n_contracts_put * (pricing_meta$dax_notional / 100)

avg_final_price_dax <- mean(S_final_dax)
avg_intrinsic_put <- mean(intrinsic_put)
avg_payoff_per_contract_put <- mean(payoff_per_contract_put)
avg_total_payoff_put <- mean(total_payoff_put)
p_itm_put <- mean(S_final_dax < K_put)

gross_profit_put <- avg_total_payoff_put
taxes_put <- ifelse(gross_profit_put > 0, gross_profit_put * TAX_RATE, 0)
net_profit_put <- gross_profit_put - taxes_put

put_details <- data.table(
  symbol = "^GDAXI (PUT)",
  n_contracts = n_contracts_put,
  premium_per_contract = premium_put,
  strike = K_put,
  breakeven = K_put - premium_put,
  total_premium_paid = total_premium_put,
  avg_final_price = avg_final_price_dax,
  avg_intrinsic_value = avg_intrinsic_put * (pricing_meta$dax_notional / 100),
  avg_payoff_per_contract = avg_payoff_per_contract_put * (pricing_meta$dax_notional / 100),
  avg_total_payoff = avg_total_payoff_put,
  p_itm = p_itm_put,
  gross_profit = gross_profit_put,
  taxes = taxes_put,
  net_profit = net_profit_put
)

# Combine
all_details <- rbind(stock_details, put_details)

# Print summary
message("")
message("Stock-by-Stock Breakdown (Best Configuration):")
message("")
message(sprintf("%-15s %10s %10s %10s %10s %10s %10s",
                "Symbol", "Contracts", "Premium", "Strike", "P(ITM)", "Gross P/L", "Net P/L"))
message(paste(rep("-", 85), collapse = ""))

for (i in seq_len(nrow(all_details))) {
  row <- all_details[i]
  message(sprintf("%-15s %10.0f $%9.2f $%9.2f %9.1f%% $%9.2f $%9.2f",
                  row$symbol,
                  as.numeric(row$n_contracts),
                  row$premium_per_contract,
                  row$strike,
                  row$p_itm * 100,
                  row$gross_profit,
                  row$net_profit))
}

message(paste(rep("-", 85), collapse = ""))
total_gross <- sum(all_details$gross_profit)
total_taxes <- sum(all_details$taxes)
total_net <- sum(all_details$net_profit)
message(sprintf("%-15s %10s %10s %10s %10s $%9.2f $%9.2f",
                "TOTAL", "", "", "", "", total_gross, total_net))
message("")

# Save detailed breakdown
output_dir <- "output/parameter_optimization"
ensure_dir(output_dir)
fwrite(all_details, file.path(output_dir, "best_config_stock_details.csv"))
message(sprintf("  Saved: %s/best_config_stock_details.csv", output_dir))
message("")

# ==============================================================================
# VISUALIZATIONS
# ==============================================================================

message("[7/7] Creating visualizations...")

# Helper: Create heatmap for a given metric
create_heatmap <- function(data, metric_col, metric_name, filename) {

  # Average over put strike (show call_strike vs maturity)
  heatmap_data <- data[, .(
    value = mean(get(metric_col))
  ), by = .(call_strike_pct, maturity_months)]

  p <- ggplot(heatmap_data, aes(x = factor(maturity_months),
                                 y = factor(call_strike_pct * 100),
                                 fill = value)) +
    geom_tile(color = "white") +
    geom_text(aes(label = sprintf("%.2f", value)), color = "black", size = 3) +
    scale_fill_gradient2(low = "red", mid = "white", high = "green",
                         midpoint = ifelse(metric_col == "sharpe", 0,
                                         ifelse(metric_col == "p_profit", 0.5, 0))) +
    labs(title = sprintf("%s by Call Strike & Maturity", metric_name),
         subtitle = "Averaged over all Put Strikes",
         x = "Maturity (months)",
         y = "Call Strike (%)",
         fill = metric_name) +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold"))

  ggsave(filename, p, width = 10, height = 6, dpi = 120)
}

# 1. Sharpe Ratio heatmap
create_heatmap(results, "sharpe", "Sharpe Ratio",
               file.path(output_dir, "heatmap_sharpe.png"))

# 2. P(Profit) heatmap
create_heatmap(results, "p_profit", "P(Profit)",
               file.path(output_dir, "heatmap_p_profit.png"))

# 3. Mean Return heatmap
create_heatmap(results, "mean_return", "Mean Return",
               file.path(output_dir, "heatmap_mean_return.png"))

# 4. Parameter sensitivity plot (Sharpe by maturity)
sensitivity_data <- results[, .(
  mean_sharpe = mean(sharpe),
  sd_sharpe = sd(sharpe)
), by = maturity_months]

p4 <- ggplot(sensitivity_data, aes(x = maturity_months, y = mean_sharpe)) +
  geom_line(size = 1, color = "steelblue") +
  geom_point(size = 3, color = "steelblue") +
  geom_errorbar(aes(ymin = mean_sharpe - sd_sharpe,
                    ymax = mean_sharpe + sd_sharpe),
                width = 0.2, alpha = 0.5) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Sharpe Ratio Sensitivity to Maturity",
       subtitle = "Mean ± SD across all strike combinations",
       x = "Maturity (months)",
       y = "Sharpe Ratio") +
  theme_minimal()

ggsave(file.path(output_dir, "sensitivity_maturity.png"), p4,
       width = 10, height = 6, dpi = 120)

# 5. Top 10 configurations (by multi-objective score)
top10 <- results[order(-multi_objective_score)][1:10]

p5 <- ggplot(top10, aes(x = reorder(config_id, multi_objective_score), y = multi_objective_score)) +
  geom_col(aes(fill = multi_objective_score), alpha = 0.8) +
  geom_text(aes(label = sprintf("%.3f", multi_objective_score)),
            hjust = -0.2, size = 3) +
  scale_fill_gradient2(low = "red", mid = "yellow", high = "green",
                       midpoint = 0.5) +
  coord_flip() +
  labs(title = "Top 10 Configurations by Multi-Objective Score",
       subtitle = sprintf("Best: Call %.0f%%, Put %.0f%%, %d months (DD: %.1f%%, Sharpe: %.2f, P(Profit): %.1f%%)",
                         best_multi$call_strike_pct * 100,
                         best_multi$put_strike_pct * 100,
                         best_multi$maturity_months,
                         best_multi$max_drawdown_pct * 100,
                         best_multi$sharpe,
                         best_multi$p_profit * 100),
       x = "Config ID",
       y = "Multi-Objective Score (50% DD + 30% Sharpe + 20% P(Profit))",
       fill = "Score") +
  theme_minimal() +
  theme(legend.position = "none")

ggsave(file.path(output_dir, "top10_configs.png"), p5,
       width = 10, height = 6, dpi = 120)

message(sprintf("  Saved: %s/heatmap_sharpe.png", output_dir))
message(sprintf("  Saved: %s/heatmap_p_profit.png", output_dir))
message(sprintf("  Saved: %s/heatmap_mean_return.png", output_dir))
message(sprintf("  Saved: %s/sensitivity_maturity.png", output_dir))
message(sprintf("  Saved: %s/top10_configs.png", output_dir))
message("")

# ==============================================================================
# SAVE RESULTS
# ==============================================================================

# Save full results
saveRDS(results, file.path(output_dir, "optimization_results.rds"))
fwrite(results, file.path(output_dir, "optimization_results.csv"))

# Save summary
summary <- list(
  best_multi = best_multi,
  best_sharpe = best_sharpe,
  best_p_profit = best_p_profit,
  best_mean_return = best_mean_return,
  best_max_dd = best_max_dd,
  n_configs = n_configs,
  n_scenarios = n_scenarios,
  capital = INITIAL_CAPITAL,
  created = Sys.time()
)

saveRDS(summary, file.path(output_dir, "summary.rds"))

message(sprintf("  Saved: %s/optimization_results.rds", output_dir))
message(sprintf("  Saved: %s/optimization_results.csv", output_dir))
message(sprintf("  Saved: %s/summary.rds", output_dir))
message("")

# ==============================================================================
# SUMMARY
# ==============================================================================

message("=================================================================")
message("STEP 7f COMPLETE: Parameter Optimization")
message("=================================================================")
message("")

message(sprintf("Configurations Evaluated: %d", n_configs))
message(sprintf("Scenarios per Config:     %d", n_scenarios))
message(sprintf("Computation Time:         %.1fs", elapsed))
message("")

message("Optimal Strategy (Multi-Objective: Min Drawdown + High Sharpe + High P(Profit)):")
message(sprintf("  Call Strike:            %.0f%%", best_multi$call_strike_pct * 100))
message(sprintf("  Put Strike:             %.0f%%", best_multi$put_strike_pct * 100))
message(sprintf("  Maturity:               %d months", best_multi$maturity_months))
message(sprintf("  Allocation (Call/Put):  %.1f%% / %.1f%% (Beta-optimal)",
                best_multi$call_alloc_pct * 100, best_multi$put_alloc_pct * 100))
message(sprintf("  Capital Invested:       $%.2f", best_multi$total_cost))
message("")

message("Expected Performance:")
message(sprintf("  Mean Return:            %.2f%%", best_multi$mean_return * 100))
message(sprintf("  Volatility:             %.2f%%", best_multi$sd_return * 100))
message(sprintf("  Sharpe Ratio:           %.3f", best_multi$sharpe))
message(sprintf("  P(Profit):              %.1f%%", best_multi$p_profit * 100))
message(sprintf("  VaR (95%%):              $%.2f (%.1f%%)",
                best_multi$var_95, best_multi$var_95 / best_multi$total_cost * 100))
message(sprintf("  Max Drawdown:           $%.2f (%.1f%%)",
                best_multi$max_drawdown, best_multi$max_drawdown_pct * 100))
message(sprintf("  Multi-Obj Score:        %.3f", best_multi$multi_objective_score))
message("")

message("Key Insights:")
message(sprintf("  Best Multi-Obj Score:   %.3f (config %d)",
                max(results$multi_objective_score), best_multi$config_id))
message(sprintf("  Best Sharpe:            %.3f", max(results$sharpe)))
message(sprintf("  Minimal Drawdown:       $%.2f (%.1f%%)",
                max(results$max_drawdown), max(results$max_drawdown) / mean(results$total_cost) * 100))
message(sprintf("  Max P(Profit):          %.1f%%", max(results$p_profit) * 100))
message(sprintf("  Configs with Sharpe>0:  %d/%d",
                sum(results$sharpe > 0), n_configs))
message("")

message("Next Steps:")
message("  → Implement optimal strategy in live trading")
message("  → Monitor performance and re-optimize periodically")
message("  → Consider transaction costs and slippage")
message("=================================================================")
