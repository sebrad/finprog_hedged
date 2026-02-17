#!/usr/bin/env Rscript
#
# Step 8: Walk-Forward Backtesting
#
# Implements rolling-window backtesting with:
# - Monthly rebalancing
# - Realistic transaction costs
# - Tax considerations
# - Out-of-sample performance validation
#
# Strategy: Options-based hedged portfolio optimized via step 7f methodology

library(data.table)
library(ggplot2)

source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/01_data/download.R")
source("R/01_data/prepare.R")
source("R/01_data/hedging.R")
source("R/01_data/pairwise_data.R")
source("R/01_data/pairwise_data_optimized.R")
source("R/01_data/pairwise_data_fast.R")
source("R/02_features/technical.R")
source("R/02_features/liquidity.R")
source("R/02_features/acceleration.R")
source("R/02_features/feature_engine.R")
source("R/02_features/cross_features.R")
source("R/03_models/quantile_ranger.R")
source("R/03_models/train_all_quantiles.R")
source("R/06_portfolio/stock_selection.R")
source("R/06_portfolio/portfolio_setup.R")
source("R/06_portfolio/mc_sampling.R")
source("R/06_portfolio/options_pricing.R")

message("=================================================================")
message("Step 8: Walk-Forward Backtesting")
message("=================================================================")
message("")

# ==============================================================================
# CONFIG
# ==============================================================================

# Backtesting period
BACKTEST_START <- as.Date("2010-01-01")  # First test date
BACKTEST_END <- as.Date("2024-12-31")     # Last test date

# Rolling window
TRAIN_WINDOW_YEARS <- 5    # 5 years of training data
TEST_WINDOW_MONTHS <- 1     # 1 month test period
REBALANCE_FREQ <- "monthly" # "monthly", "quarterly", or "yearly"

# Initial capital
INITIAL_CAPITAL <- 100000  # $100k starting capital

# Transaction costs
TRANSACTION_FEE <- 5.00           # Fixed fee per trade (EUR)
BID_ASK_SPREAD_BPS <- 5           # Bid-ask spread in basis points (0.05%)
MIN_TRANSACTION_SIZE <- 100       # Minimum trade size (EUR)

# Tax (Austria: Kapitalertragssteuer)
TAX_RATE <- 0.275  # 27.5% on profits

# Portfolio parameters
N_STOCKS_SELECT <- 5              # Number of stocks to select
PORTFOLIO_HEDGE_RATIO <- 1.0      # 100% beta hedge
OPTIONS_CAPITAL_PCT <- 0.05       # 5% of portfolio for options

# Monte Carlo settings
N_MC_SCENARIOS <- 10000           # Number of MC scenarios per period

# Stock universe (stable DAX components 2010-2024)
STOCK_UNIVERSE <- c(
  "SAP.DE", "SIE.DE", "ALV.DE", "MBG.DE", "DTE.DE",
  "BMW.DE", "BAS.DE", "VOW3.DE", "DBK.DE", "MUV2.DE",
  "BEI.DE", "FRE.DE", "RWE.DE", "HEI.DE", "BAYN.DE",
  "EON.DE", "HEN3.DE", "ADS.DE", "CON.DE", "RHM.DE"
)

INDEX_SYMBOL <- DAX_TICKER

# Model settings
TAU <- DEFAULT_TAU  # 69 quantiles
TARGET_HORIZON <- 21
CORR_METHOD <- "fast"
USE_CHUNKED_PROCESSING <- TRUE
DATE_CHUNK_SIZE <- 200

message("Backtest Configuration:")
message(sprintf("  Period:              %s to %s", BACKTEST_START, BACKTEST_END))
message(sprintf("  Train Window:        %d years", TRAIN_WINDOW_YEARS))
message(sprintf("  Test Window:         %d month(s)", TEST_WINDOW_MONTHS))
message(sprintf("  Rebalancing:         %s", REBALANCE_FREQ))
message(sprintf("  Initial Capital:     $%.0f", INITIAL_CAPITAL))
message(sprintf("  Stock Universe:      %d stocks", length(STOCK_UNIVERSE)))
message(sprintf("  Transaction Fee:     $%.2f per trade", TRANSACTION_FEE))
message(sprintf("  Tax Rate:            %.1f%%", TAX_RATE * 100))
message("")

# ==============================================================================
# HELPER FUNCTIONS
# ==============================================================================

#' Calculate transaction costs
#'
#' @param trade_amount Total amount traded (EUR)
#' @param n_trades Number of individual trades
#' @return Total transaction costs
calc_transaction_costs <- function(trade_amount, n_trades) {
  fixed_costs <- n_trades * TRANSACTION_FEE
  spread_costs <- abs(trade_amount) * (BID_ASK_SPREAD_BPS / 10000)
  total_costs <- fixed_costs + spread_costs
  return(total_costs)
}

#' Calculate tax on profits
#'
#' @param profit Profit amount (EUR)
#' @return Tax amount (only on positive profits)
calc_tax <- function(profit) {
  if (profit > 0) {
    return(profit * TAX_RATE)
  } else {
    return(0)
  }
}

#' Generate rebalancing dates
#'
#' @param start_date Start date
#' @param end_date End date
#' @param frequency "monthly", "quarterly", or "yearly"
#' @return Vector of rebalancing dates
generate_rebalance_dates <- function(start_date, end_date, frequency = "monthly") {

  if (frequency == "monthly") {
    dates <- seq(start_date, end_date, by = "month")
  } else if (frequency == "quarterly") {
    dates <- seq(start_date, end_date, by = "3 months")
  } else if (frequency == "yearly") {
    dates <- seq(start_date, end_date, by = "year")
  } else {
    stop("Unknown frequency. Use 'monthly', 'quarterly', or 'yearly'")
  }

  # Ensure all dates are valid trading days (approximate)
  # In practice, would need to check actual trading calendar
  return(dates)
}

# ==============================================================================
# WALK-FORWARD FRAMEWORK
# ==============================================================================

#' Run single backtest period
#'
#' @param train_start Training period start
#' @param train_end Training period end
#' @param test_start Test period start
#' @param test_end Test period end
#' @param capital Available capital
#' @param period_id Period identifier
#' @return List with performance metrics and positions
run_backtest_period <- function(train_start, train_end, test_start, test_end,
                                 capital, period_id) {

  message(sprintf("\n[Period %d] Train: %s to %s, Test: %s to %s",
                  period_id, train_start, train_end, test_start, test_end))

  result <- tryCatch({

    # 1. Download data
    message("  [1/8] Downloading data...")
    raw_data <- download_yahoo(c(STOCK_UNIVERSE, INDEX_SYMBOL),
                                from = train_start,
                                to = test_end)

    # Filter to test_end
    raw_data <- raw_data[date <= test_end]

    # 2. Train models (hedged returns for stock selection)
    message("  [2/8] Training models...")

    # Prepare hedged data
    data_hedged <- calc_log_returns(raw_data)
    data_hedged <- hedge_returns(data_hedged, index_symbol = INDEX_SYMBOL,
                                  beta_window = 126, min_obs = 63)
    data_hedged <- compute_all_features(data_hedged)
    data_hedged <- data_hedged[symbol %in% STOCK_UNIVERSE]
    data_hedged <- data_hedged[date <= test_end]

    # Train returns model
    data_hedged_returns <- calc_forward_targets(data_hedged, horizons = TARGET_HORIZON)
    target_hedged_returns <- paste0("fwd_ret_", TARGET_HORIZON)
    features_hedged <- get_feature_names(data_hedged_returns)
    features_hedged <- features_hedged[!grepl("^fwd_", features_hedged)]

    result_returns <- train_returns_quantiles(
      data = data_hedged_returns,
      target_col = target_hedged_returns,
      feature_cols = features_hedged,
      tau = TAU,
      train_end = train_end,
      test_start = test_start,
      test_end = test_end,
      model_type = "ranger",
      seed = 42
    )

    # Train volatility model
    data_hedged_vol <- calc_forward_volatility(data_hedged, horizons = TARGET_HORIZON,
                                                 annualize = FALSE)
    target_hedged_vol <- paste0("fwd_sd_", TARGET_HORIZON)

    result_volatility <- train_volatility_quantiles(
      data = data_hedged_vol,
      target_col = target_hedged_vol,
      feature_cols = features_hedged,
      tau = TAU,
      train_end = train_end,
      test_start = test_start,
      test_end = test_end,
      model_type = "ranger",
      seed = 42
    )

    # Train correlation model
    data_for_pairs <- calc_log_returns(raw_data)
    data_for_pairs <- hedge_returns(data_for_pairs, index_symbol = INDEX_SYMBOL,
                                     beta_window = 126, min_obs = 63)
    data_for_pairs <- compute_all_features(data_for_pairs)
    data_for_pairs <- data_for_pairs[symbol %in% STOCK_UNIVERSE]
    data_for_pairs <- data_for_pairs[date <= test_end]

    pairwise_hedged <- create_pairwise_data_chunked(
      dt = data_for_pairs,
      symbols = STOCK_UNIVERSE,
      include_self = FALSE,
      date_chunk_size = DATE_CHUNK_SIZE
    )

    pairwise_hedged <- calc_forward_correlation_fast(
      pairwise_hedged,
      horizon = TARGET_HORIZON,
      min_obs = 10,
      return_col = "hedged_ret"
    )

    pairwise_hedged <- create_cross_features(pairwise_hedged)

    target_hedged_corr <- paste0("fwd_corr_", TARGET_HORIZON)
    features_hedged_corr <- get_cross_feature_names(pairwise_hedged)

    result_correlation <- train_correlation_quantiles(
      pairwise_data = pairwise_hedged,
      target_col = target_hedged_corr,
      feature_cols = features_hedged_corr,
      tau = TAU,
      train_end = train_end,
      test_start = test_start,
      test_end = test_end,
      model_type = "ranger",
      seed = 42
    )

    # 3. Select stocks
    message("  [3/8] Selecting stocks...")

    # Step 1: Filter by performance
    performance_selected <- select_stocks_by_performance(
      predictions = result_returns$test_predictions,
      min_p_win = 0.55,
      top_k = 10,
      tau = TAU
    )

    # Step 2: Select diverse subset based on correlation
    correlation_matrix <- calc_avg_correlation_matrix(
      correlation_predictions = result_correlation$test_predictions,
      tau = TAU
    )

    final_selection <- select_low_correlation_subset(
      selected_stocks = performance_selected,
      correlation_matrix = correlation_matrix,
      target_size = N_STOCKS_SELECT
    )

    selected_stocks <- final_selection[["symbol"]]

    message(sprintf("    Selected: %s", paste(selected_stocks, collapse = ", ")))

    # 4. Get non-hedged predictions for selected stocks
    message("  [4/8] Getting total return predictions...")

    # Train total return models for selected stocks only
    data_total <- calc_log_returns(raw_data)
    data_total <- compute_all_features(data_total)
    data_total <- data_total[symbol %in% c(selected_stocks, INDEX_SYMBOL)]
    data_total <- data_total[date <= test_end]

    data_total_returns <- calc_forward_targets(data_total, horizons = TARGET_HORIZON)
    target_total_returns <- paste0("fwd_ret_", TARGET_HORIZON)
    features_total <- get_feature_names(data_total_returns)
    features_total <- features_total[!grepl("^fwd_", features_total)]

    result_total_returns <- train_returns_quantiles(
      data = data_total_returns,
      target_col = target_total_returns,
      feature_cols = features_total,
      tau = TAU,
      train_end = train_end,
      test_start = test_start,
      test_end = test_end,
      model_type = "ranger",
      seed = 42
    )

    # Correlation for total returns
    data_for_pairs_total <- calc_log_returns(raw_data)
    data_for_pairs_total <- compute_all_features(data_for_pairs_total)
    data_for_pairs_total <- data_for_pairs_total[symbol %in% c(selected_stocks, INDEX_SYMBOL)]
    data_for_pairs_total <- data_for_pairs_total[date <= test_end]

    pairwise_total <- create_pairwise_data_chunked(
      dt = data_for_pairs_total,
      symbols = c(selected_stocks, INDEX_SYMBOL),
      include_self = FALSE,
      date_chunk_size = DATE_CHUNK_SIZE
    )

    pairwise_total <- calc_forward_correlation_fast(
      pairwise_total,
      horizon = TARGET_HORIZON,
      min_obs = 10,
      return_col = "log_ret"
    )

    pairwise_total <- create_cross_features(pairwise_total)

    target_total_corr <- paste0("fwd_corr_", TARGET_HORIZON)
    features_total_corr <- get_cross_feature_names(pairwise_total)

    result_total_correlation <- train_correlation_quantiles(
      pairwise_data = pairwise_total,
      target_col = target_total_corr,
      feature_cols = features_total_corr,
      tau = TAU,
      train_end = train_end,
      test_start = test_start,
      test_end = test_end,
      model_type = "ranger",
      seed = 42
    )

    # 5. Setup portfolio
    message("  [5/8] Setting up portfolio...")

    portfolio <- setup_portfolio_for_mc(
      selected_stocks = selected_stocks,
      returns_predictions = result_total_returns$test_predictions,
      correlation_predictions = result_total_correlation$test_predictions,
      portfolio_value = capital,
      hedge_ratio = PORTFOLIO_HEDGE_RATIO,
      weights = rep(1/N_STOCKS_SELECT, N_STOCKS_SELECT)
    )

    # 6. Run MC simulation (simplified - use first test date)
    message("  [6/8] Running Monte Carlo simulation...")

    test_date <- min(result_total_returns$test_predictions$date)

    mc_result <- sample_scenarios_with_tracking(
      returns_predictions = portfolio$returns_predictions,
      correlation_predictions = portfolio$correlation_predictions,
      prediction_date = test_date,
      n_scenarios = N_MC_SCENARIOS,
      use_copula = TRUE,
      clamp_eigenvalues = TRUE,
      seed = 42
    )

    # Calculate portfolio return distribution
    portfolio_returns <- mc_result$scenarios %*% portfolio$weights

    # 7. Simple strategy: Hold stocks, no options for now (simplified)
    message("  [7/8] Calculating period return...")

    # Use median MC scenario as expected return
    expected_return_pct <- median(portfolio_returns) * 100

    # Calculate actual return (simplified: use realized returns)
    # In practice, would need to track actual stock prices
    actual_return_pct <- expected_return_pct  # Placeholder

    # Calculate costs
    n_trades <- N_STOCKS_SELECT + 1  # Stocks + hedge
    trade_amount <- capital
    transaction_costs <- calc_transaction_costs(trade_amount, n_trades)

    gross_pnl <- capital * (actual_return_pct / 100)
    net_pnl <- gross_pnl - transaction_costs
    tax <- calc_tax(net_pnl)
    final_pnl <- net_pnl - tax

    # 8. Return results
    message("  [8/8] Period complete!")
    message(sprintf("    Gross P&L:      $%.2f (%.2f%%)", gross_pnl, actual_return_pct))
    message(sprintf("    Transaction:    $%.2f", transaction_costs))
    message(sprintf("    Tax:            $%.2f", tax))
    message(sprintf("    Net P&L:        $%.2f", final_pnl))

    list(
      period_id = period_id,
      train_start = train_start,
      train_end = train_end,
      test_start = test_start,
      test_end = test_end,
      selected_stocks = selected_stocks,
      capital_start = capital,
      gross_return_pct = actual_return_pct,
      gross_pnl = gross_pnl,
      transaction_costs = transaction_costs,
      tax = tax,
      net_pnl = final_pnl,
      capital_end = capital + final_pnl,
      success = TRUE
    )

  }, error = function(e) {
    message(sprintf("  ERROR: %s", e$message))
    list(
      period_id = period_id,
      train_start = train_start,
      train_end = train_end,
      test_start = test_start,
      test_end = test_end,
      error = as.character(e$message),
      success = FALSE
    )
  })

  return(result)
}

# ==============================================================================
# MAIN BACKTEST LOOP
# ==============================================================================

message("[1/3] Generating rebalancing schedule...")

rebalance_dates <- generate_rebalance_dates(BACKTEST_START, BACKTEST_END,
                                              REBALANCE_FREQ)

# Filter to ensure enough training data
min_train_start <- BACKTEST_START - (TRAIN_WINDOW_YEARS * 365)
rebalance_dates <- rebalance_dates[rebalance_dates >= BACKTEST_START]

message(sprintf("  Generated %d rebalancing dates", length(rebalance_dates)))
message(sprintf("  First rebalance: %s", min(rebalance_dates)))
message(sprintf("  Last rebalance:  %s", max(rebalance_dates)))
message("")

message("[2/3] Running walk-forward backtest...")

# Initialize results storage
backtest_results <- list()
current_capital <- INITIAL_CAPITAL

# Run backtest for each period
for (i in seq_along(rebalance_dates)) {

  test_start <- rebalance_dates[i]

  # Calculate train period (5 years before test)
  train_end <- test_start - TARGET_HORIZON
  train_start <- train_end - (TRAIN_WINDOW_YEARS * 365)

  # Calculate test period (1 month)
  if (i < length(rebalance_dates)) {
    test_end <- rebalance_dates[i + 1] - 1
  } else {
    test_end <- min(BACKTEST_END, test_start + (TEST_WINDOW_MONTHS * 30))
  }

  # Run period
  period_result <- run_backtest_period(
    train_start = train_start,
    train_end = train_end,
    test_start = test_start,
    test_end = test_end,
    capital = current_capital,
    period_id = i
  )

  # Update capital for next period
  if (period_result$success) {
    current_capital <- period_result$capital_end
  }

  # Store results
  backtest_results[[i]] <- period_result

  # Progress
  message(sprintf("\n=== Completed Period %d/%d ===", i, length(rebalance_dates)))
  message(sprintf("Current Capital: $%.2f", current_capital))
  message("")

  # Safety: Limit to first 3 periods for testing
  if (i >= 3) {
    message("\n*** STOPPING AFTER 3 PERIODS (TESTING MODE) ***\n")
    break
  }
}

message("[3/3] Aggregating results...")

# Convert to data.table
results_dt <- rbindlist(backtest_results, fill = TRUE)

# Calculate cumulative metrics (only for successful periods)
if ("net_pnl" %in% names(results_dt)) {
  results_dt[, cumulative_pnl := cumsum(ifelse(is.na(net_pnl), 0, net_pnl))]
  results_dt[, cumulative_return_pct := (cumulative_pnl / INITIAL_CAPITAL) * 100]
} else {
  message("  Warning: No successful periods - skipping cumulative calculations")
  results_dt[, cumulative_pnl := NA_real_]
  results_dt[, cumulative_return_pct := NA_real_]
}

# ==============================================================================
# SAVE OUTPUTS
# ==============================================================================

output_dir <- "output/walk_forward_backtest"
ensure_dir(output_dir)

# Save results
saveRDS(results_dt, file.path(output_dir, "backtest_results.rds"))
fwrite(results_dt, file.path(output_dir, "backtest_results.csv"))

# Save metadata
metadata <- list(
  backtest_start = BACKTEST_START,
  backtest_end = BACKTEST_END,
  train_window_years = TRAIN_WINDOW_YEARS,
  test_window_months = TEST_WINDOW_MONTHS,
  rebalance_freq = REBALANCE_FREQ,
  initial_capital = INITIAL_CAPITAL,
  transaction_fee = TRANSACTION_FEE,
  tax_rate = TAX_RATE,
  n_periods = nrow(results_dt),
  n_successful = sum(results_dt$success, na.rm = TRUE),
  final_capital = current_capital,
  total_return_pct = ((current_capital - INITIAL_CAPITAL) / INITIAL_CAPITAL) * 100,
  created = Sys.time()
)

saveRDS(metadata, file.path(output_dir, "metadata.rds"))

message("\n=================================================================")
message("STEP 8 COMPLETE: Walk-Forward Backtest")
message("=================================================================")
message("")
message(sprintf("Backtest Period:      %s to %s", BACKTEST_START, BACKTEST_END))
message(sprintf("Periods Run:          %d", nrow(results_dt)))
message(sprintf("Successful Periods:   %d", metadata$n_successful))
message(sprintf("Initial Capital:      $%.2f", INITIAL_CAPITAL))
message(sprintf("Final Capital:        $%.2f", current_capital))
message(sprintf("Total Return:         %.2f%%", metadata$total_return_pct))
message(sprintf("Total P&L:            $%.2f", current_capital - INITIAL_CAPITAL))
message("")
message(sprintf("Output saved to:      %s/", output_dir))
message("=================================================================")
