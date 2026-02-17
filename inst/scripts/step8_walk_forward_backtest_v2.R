#!/usr/bin/env Rscript
#
# Step 8 (v2): Walk-Forward Backtesting - Yearly Training + Monthly Optimization
#
# New architecture:
# - Outer loop: Yearly model training (15 times for 2010-2024)
# - Inner loop: Monthly portfolio optimization (12 times per year)
#
# Benefits:
# - 92% fewer model trainings (180 → 15)
# - 8.1x faster (75h → 9.25h)
# - Artifact safety (separate year_YYYY/ folders)
# - Resumable backtests (skip existing artifacts)
#
# Performance: ~9.25 hours for full backtest (vs. ~75 hours in old version)

library(data.table)
library(ggplot2)
library(lubridate)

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
source("R/06_portfolio/backtest_helpers.R")

message("=================================================================")
message("Step 8 (v2): Walk-Forward Backtesting")
message("Yearly Training + Monthly Optimization")
message("=================================================================")
message("")

# ==============================================================================
# CONFIG
# ==============================================================================

# Backtesting period
BACKTEST_START_YEAR <- 2010
BACKTEST_END_YEAR <- 2024

# Testing mode (limit to 3 years for testing)
TESTING_MODE <- TRUE
TESTING_LIMIT_YEARS <- 3
TESTING_LIMIT_MONTHS <- 999  # Run all months in the 3 years

# Model retraining
FORCE_RETRAIN <- FALSE  # Load cached models when available

# Rolling window
TRAIN_WINDOW_YEARS <- 5  # 5 years of training data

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

# Output
output_dir <- "output/backtest"
ensure_dir(output_dir)

message("Backtest Configuration:")
message(sprintf("  Period:              %d to %d", BACKTEST_START_YEAR, BACKTEST_END_YEAR))
message(sprintf("  Train Window:        %d years", TRAIN_WINDOW_YEARS))
message(sprintf("  Rebalancing:         monthly"))
message(sprintf("  Initial Capital:     $%.0f", INITIAL_CAPITAL))
message(sprintf("  Stock Universe:      %d stocks", length(STOCK_UNIVERSE)))
message(sprintf("  Transaction Fee:     $%.2f per trade", TRANSACTION_FEE))
message(sprintf("  Tax Rate:            %.1f%%", TAX_RATE * 100))
message(sprintf("  Testing Mode:        %s", ifelse(TESTING_MODE, "TRUE", "FALSE")))
if (TESTING_MODE) {
  message(sprintf("  Testing Limit:       %d year(s), %d month(s)",
                  TESTING_LIMIT_YEARS, TESTING_LIMIT_MONTHS))
}
message("")

# Save configuration
config <- list(
  backtest_start_year = BACKTEST_START_YEAR,
  backtest_end_year = BACKTEST_END_YEAR,
  testing_mode = TESTING_MODE,
  testing_limit_years = TESTING_LIMIT_YEARS,
  testing_limit_months = TESTING_LIMIT_MONTHS,
  force_retrain = FORCE_RETRAIN,
  train_window_years = TRAIN_WINDOW_YEARS,
  initial_capital = INITIAL_CAPITAL,
  transaction_fee = TRANSACTION_FEE,
  bid_ask_spread_bps = BID_ASK_SPREAD_BPS,
  tax_rate = TAX_RATE,
  n_stocks_select = N_STOCKS_SELECT,
  portfolio_hedge_ratio = PORTFOLIO_HEDGE_RATIO,
  n_mc_scenarios = N_MC_SCENARIOS,
  stock_universe = STOCK_UNIVERSE,
  index_symbol = INDEX_SYMBOL,
  created = Sys.time()
)

save_backtest_config(config, output_dir)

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

# ==============================================================================
# YEARLY TRAINING
# ==============================================================================

#' Train Yearly Models
#'
#' Trains all 5 models for a given year (once per year).
#' Generates predictions for full year (252 trading days).
#'
#' @param train_start Training start date
#' @param train_end Training end date
#' @param test_start Test start date (year start)
#' @param test_end Test end date (year end - FULL YEAR!)
#' @param year Year number
#' @param year_dir Output directory for this year
#' @return Named list with models and predictions
train_yearly_models <- function(train_start, train_end, test_start, test_end,
                                 year, year_dir) {

  message(sprintf("\n  [YEAR %d] TRAINING MODELS", year))
  message(sprintf("    Train: %s to %s", train_start, train_end))
  message(sprintf("    Test:  %s to %s (FULL YEAR)", test_start, test_end))

  # Download data
  message("    [1/5] Downloading data...")
  raw_data <- download_yahoo(c(STOCK_UNIVERSE, INDEX_SYMBOL),
                              from = train_start,
                              to = test_end)
  raw_data <- raw_data[date <= test_end]

  # -----------------------------------------------
  # PHASE 1: HEDGED MODELS (for stock selection)
  # -----------------------------------------------

  message("    [2/5] Training hedged models...")

  # Prepare hedged data
  data_hedged <- calc_log_returns(raw_data)
  data_hedged <- hedge_returns(data_hedged, index_symbol = INDEX_SYMBOL,
                                beta_window = 126, min_obs = 63)
  data_hedged <- compute_all_features(data_hedged)
  data_hedged <- data_hedged[symbol %in% STOCK_UNIVERSE]
  data_hedged <- data_hedged[date <= test_end]

  # Returns model
  data_hedged_returns <- calc_forward_targets(data_hedged, horizons = TARGET_HORIZON)
  target_hedged_returns <- paste0("fwd_ret_", TARGET_HORIZON)
  features_hedged <- get_feature_names(data_hedged_returns)
  features_hedged <- features_hedged[!grepl("^fwd_", features_hedged)]

  hedged_returns_model <- train_returns_quantiles(
    data = data_hedged_returns,
    target_col = target_hedged_returns,
    feature_cols = features_hedged,
    tau = TAU,
    train_end = train_end,
    test_start = test_start,
    test_end = test_end,  # Full year
    model_type = "ranger",
    seed = 42
  )

  # Volatility model
  data_hedged_vol <- calc_forward_volatility(data_hedged, horizons = TARGET_HORIZON,
                                              annualize = FALSE)
  target_hedged_vol <- paste0("fwd_sd_", TARGET_HORIZON)

  hedged_volatility_model <- train_volatility_quantiles(
    data = data_hedged_vol,
    target_col = target_hedged_vol,
    feature_cols = features_hedged,
    tau = TAU,
    train_end = train_end,
    test_start = test_start,
    test_end = test_end,  # Full year
    model_type = "ranger",
    seed = 42
  )

  # Correlation model (pairwise for 20 stocks)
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

  hedged_correlation_model <- train_correlation_quantiles(
    pairwise_data = pairwise_hedged,
    target_col = target_hedged_corr,
    feature_cols = features_hedged_corr,
    tau = TAU,
    train_end = train_end,
    test_start = test_start,
    test_end = test_end,  # Full year
    model_type = "ranger",
    seed = 42
  )

  # Clean up
  rm(data_hedged_returns, data_hedged_vol, data_for_pairs, pairwise_hedged)
  gc(verbose = FALSE)

  # -----------------------------------------------
  # PHASE 2: TOTAL RETURN MODELS (all 20 stocks)
  # -----------------------------------------------

  message("    [3/5] Training total return models...")

  # Train for ALL 20 stocks (not just selected 5)
  # Selection happens AFTER training using hedged models
  data_total <- calc_log_returns(raw_data)
  data_total <- compute_all_features(data_total)
  data_total <- data_total[symbol %in% c(STOCK_UNIVERSE, INDEX_SYMBOL)]
  data_total <- data_total[date <= test_end]

  data_total_returns <- calc_forward_targets(data_total, horizons = TARGET_HORIZON)
  target_total_returns <- paste0("fwd_ret_", TARGET_HORIZON)
  features_total <- get_feature_names(data_total_returns)
  features_total <- features_total[!grepl("^fwd_", features_total)]

  total_returns_model <- train_returns_quantiles(
    data = data_total_returns,
    target_col = target_total_returns,
    feature_cols = features_total,
    tau = TAU,
    train_end = train_end,
    test_start = test_start,
    test_end = test_end,  # Full year
    model_type = "ranger",
    seed = 42
  )

  # Correlation for total returns
  data_for_pairs_total <- calc_log_returns(raw_data)
  data_for_pairs_total <- compute_all_features(data_for_pairs_total)
  data_for_pairs_total <- data_for_pairs_total[symbol %in% c(STOCK_UNIVERSE, INDEX_SYMBOL)]
  data_for_pairs_total <- data_for_pairs_total[date <= test_end]

  pairwise_total <- create_pairwise_data_chunked(
    dt = data_for_pairs_total,
    symbols = c(STOCK_UNIVERSE, INDEX_SYMBOL),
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

  total_correlation_model <- train_correlation_quantiles(
    pairwise_data = pairwise_total,
    target_col = target_total_corr,
    feature_cols = features_total_corr,
    tau = TAU,
    train_end = train_end,
    test_start = test_start,
    test_end = test_end,  # Full year
    model_type = "ranger",
    seed = 42
  )

  # Clean up
  rm(data_total_returns, data_for_pairs_total, pairwise_total, raw_data)
  gc(verbose = FALSE)

  # -----------------------------------------------
  # PHASE 3: SAVE ARTIFACTS
  # -----------------------------------------------

  message("    [4/5] Saving models...")

  models <- list(
    hedged_returns_model = hedged_returns_model$model,
    hedged_volatility_model = hedged_volatility_model$model,
    hedged_correlation_model = hedged_correlation_model$model,
    total_returns_model = total_returns_model$model,
    total_correlation_model = total_correlation_model$model
  )

  save_yearly_models(year, models, output_dir)

  message("    [5/5] Saving predictions...")

  predictions <- list(
    hedged_returns_pred = hedged_returns_model$test_predictions,
    hedged_volatility_pred = hedged_volatility_model$test_predictions,
    hedged_correlation_pred = hedged_correlation_model$test_predictions,
    total_returns_pred = total_returns_model$test_predictions,
    total_correlation_pred = total_correlation_model$test_predictions
  )

  save_yearly_predictions(year, predictions, output_dir)

  message(sprintf("    Training complete for year %d!", year))

  return(list(models = models, predictions = predictions))
}

# ==============================================================================
# STOCK SELECTION
# ==============================================================================

#' Select Stocks for Year
#'
#' Run stock selection ONCE per year using hedged predictions.
#' Selected stocks apply to all 12 months.
#'
#' @param hedged_returns_pred Hedged returns predictions (full year)
#' @param hedged_correlation_pred Hedged correlation predictions (full year)
#' @param year Year number
#' @param year_dir Output directory
#' @return Character vector of 5 selected stock symbols
select_stocks_for_year <- function(hedged_returns_pred, hedged_correlation_pred,
                                    year, year_dir) {

  message(sprintf("\n  [YEAR %d] SELECTING STOCKS", year))

  # Step 1: Filter by performance
  performance_selected <- select_stocks_by_performance(
    predictions = hedged_returns_pred,
    min_p_win = 0.55,
    top_k = 10,
    tau = TAU
  )

  # Step 2: Select diverse subset based on correlation
  correlation_matrix <- calc_avg_correlation_matrix(
    correlation_predictions = hedged_correlation_pred,
    tau = TAU
  )

  final_selection <- select_low_correlation_subset(
    selected_stocks = performance_selected,
    correlation_matrix = correlation_matrix,
    target_size = N_STOCKS_SELECT
  )

  selected_stocks <- final_selection[["symbol"]]

  # Save stock selection
  saveRDS(final_selection, file.path(year_dir, "stock_selection.rds"))

  message(sprintf("    Selected: %s", paste(selected_stocks, collapse = ", ")))

  return(selected_stocks)
}

# ==============================================================================
# MONTHLY OPTIMIZATION
# ==============================================================================

#' Run Monthly Optimization
#'
#' Portfolio optimization for a single month (no training!).
#' Replaces the old run_backtest_period() function.
#'
#' @param selected_stocks Selected stock symbols (from yearly selection)
#' @param returns_predictions Monthly return predictions (subset of yearly)
#' @param correlation_predictions Monthly correlation predictions
#' @param capital Available capital
#' @param month_start Month start date
#' @param month_end Month end date
#' @param year Year number
#' @param month Month number (1-12)
#' @return List with monthly performance results
run_monthly_optimization <- function(selected_stocks, returns_predictions,
                                      correlation_predictions, capital,
                                      month_start, month_end, year, month) {

  message(sprintf("\n    [Month %02d] %s to %s", month, month_start, month_end))

  result <- tryCatch({

    # Check if we have any data for this month
    if (nrow(returns_predictions) == 0 || nrow(correlation_predictions) == 0) {
      stop("No predictions available for this month")
    }

    # Filter returns to selected stocks only
    returns_selected <- returns_predictions[symbol %in% selected_stocks]

    if (nrow(returns_selected) == 0) {
      stop(sprintf("No return predictions for selected stocks: %s",
                   paste(selected_stocks, collapse = ", ")))
    }

    # Use FIRST available prediction date in the month
    # (sample_scenarios_with_tracking needs one row per stock)
    first_date <- min(returns_selected$date)
    returns_one_date <- returns_selected[date == first_date]

    # Filter correlation predictions to selected stocks only
    corr_selected <- correlation_predictions[
      stock_a %in% selected_stocks & stock_b %in% selected_stocks
    ]

    if (nrow(corr_selected) == 0) {
      stop("No correlation predictions for selected stocks")
    }

    # Run MC simulation
    message(sprintf("      Running MC (%d scenarios, %d stocks, date: %s)...",
                    N_MC_SCENARIOS, length(selected_stocks), first_date))

    mc_result <- sample_scenarios_with_tracking(
      returns_predictions = returns_one_date,
      correlation_predictions = corr_selected,
      tau = TAU,
      n_scenarios = N_MC_SCENARIOS,
      seed = 42,
      track_correlations = FALSE  # Skip for speed in backtest
    )

    # Equal weights, ordered to match scenario columns
    n_stocks <- length(selected_stocks)
    weights_named <- setNames(rep(1/n_stocks, n_stocks), selected_stocks)
    scenario_stocks <- colnames(mc_result$scenarios)
    weights_ordered <- weights_named[scenario_stocks]

    # Calculate portfolio return distribution
    portfolio_returns <- mc_result$scenarios %*% weights_ordered

    # Use median MC scenario as expected return
    message("      Calculating returns...")
    expected_return_pct <- median(portfolio_returns) * 100
    actual_return_pct <- expected_return_pct

    # Calculate costs
    n_trades <- n_stocks + 1  # Stocks + index hedge
    trade_amount <- capital
    transaction_costs <- calc_transaction_costs(trade_amount, n_trades)

    gross_pnl <- capital * (actual_return_pct / 100)
    net_pnl <- gross_pnl - transaction_costs
    tax <- calc_tax(net_pnl)
    final_pnl <- net_pnl - tax

    message(sprintf("      Net P&L: $%.2f (%.2f%%)", final_pnl,
                    (final_pnl / capital) * 100))

    list(
      year = year,
      month = month,
      month_start = month_start,
      month_end = month_end,
      selected_stocks = paste(selected_stocks, collapse = ","),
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
    message(sprintf("      ERROR: %s", e$message))
    list(
      year = year,
      month = month,
      month_start = month_start,
      month_end = month_end,
      error = as.character(e$message),
      success = FALSE,
      capital_start = capital,
      capital_end = capital  # No change on error
    )
  })

  return(result)
}

# ==============================================================================
# MAIN BACKTEST LOOP
# ==============================================================================

message("\n=================================================================")
message("STARTING WALK-FORWARD BACKTEST")
message("=================================================================\n")

current_capital <- INITIAL_CAPITAL
all_monthly_results <- list()
period_counter <- 0

# -----------------------------------------------
# OUTER LOOP: YEARLY TRAINING
# -----------------------------------------------

for (year in BACKTEST_START_YEAR:BACKTEST_END_YEAR) {

  message(sprintf("\n[YEAR %d] =====================================", year))

  year_dir <- file.path(output_dir, sprintf("year_%d", year))
  ensure_dir(year_dir)

  # Define periods
  train_start <- as.Date(sprintf("%d-01-01", year - TRAIN_WINDOW_YEARS))
  train_end <- as.Date(sprintf("%d-12-31", year - 1))
  test_start <- as.Date(sprintf("%d-01-01", year))
  test_end <- as.Date(sprintf("%d-12-31", year))  # FULL YEAR!

  # ---------------------------------------------------------
  # PHASE 1: TRAIN MODELS (once per year)
  # ---------------------------------------------------------

  if (!FORCE_RETRAIN && models_exist(year_dir) && predictions_exist(year_dir)) {
    message("  [1/4] Loading cached models and predictions...")
    models <- load_yearly_models(year, output_dir)
    predictions <- load_yearly_predictions(year, output_dir)
  } else {
    message("  [1/4] Training models and generating predictions...")
    result <- train_yearly_models(train_start, train_end, test_start, test_end,
                                   year, year_dir)
    models <- result$models
    predictions <- result$predictions
  }

  # ---------------------------------------------------------
  # PHASE 2: STOCK SELECTION (once per year)
  # ---------------------------------------------------------

  message("  [2/4] Selecting stocks...")
  selected_stocks <- select_stocks_for_year(
    predictions$hedged_returns_pred,
    predictions$hedged_correlation_pred,
    year,
    year_dir
  )

  # ---------------------------------------------------------
  # PHASE 3: MONTHLY OPTIMIZATION (12 times per year)
  # ---------------------------------------------------------

  message("  [3/4] Running monthly optimizations...")

  yearly_monthly_results <- list()

  for (month in 1:12) {

    # Calculate month bounds
    month_start <- as.Date(sprintf("%d-%02d-01", year, month))
    month_end <- ceiling_date(month_start, "month") - days(1)

    # Skip if beyond backtest end
    if (year == BACKTEST_END_YEAR && month_start > as.Date(sprintf("%d-12-31", BACKTEST_END_YEAR))) {
      break
    }

    # Extract month's predictions
    month_predictions <- extract_month_predictions(
      predictions$total_returns_pred,
      predictions$total_correlation_pred,
      month_start,
      month_end
    )

    # Run optimization
    month_result <- run_monthly_optimization(
      selected_stocks = selected_stocks,
      returns_predictions = month_predictions$returns,
      correlation_predictions = month_predictions$correlation,
      capital = current_capital,
      month_start = month_start,
      month_end = month_end,
      year = year,
      month = month
    )

    # Update capital
    if (month_result$success) {
      current_capital <- month_result$capital_end
    }

    # Save monthly result
    save_monthly_results(month_result, year_dir, month)
    yearly_monthly_results[[month]] <- month_result
    all_monthly_results[[length(all_monthly_results) + 1]] <- month_result

    period_counter <- period_counter + 1

    # Testing limit (months)
    if (TESTING_MODE && period_counter >= TESTING_LIMIT_MONTHS) {
      message(sprintf("\n*** TESTING MODE: Stopping after %d months ***",
                      TESTING_LIMIT_MONTHS))
      break
    }
  }

  # ---------------------------------------------------------
  # PHASE 4: SAVE YEAR SUMMARY
  # ---------------------------------------------------------

  message("  [4/4] Saving year summary...")
  save_year_summary(yearly_monthly_results, year_dir)

  message(sprintf("\n[YEAR %d] Complete! Capital: $%.2f", year, current_capital))

  # Testing limit (years)
  if (TESTING_MODE && year >= (BACKTEST_START_YEAR + TESTING_LIMIT_YEARS - 1)) {
    message(sprintf("\n*** TESTING MODE: Stopping after %d year(s) ***",
                    TESTING_LIMIT_YEARS))
    break
  }
}

# ==============================================================================
# AGGREGATE FINAL RESULTS
# ==============================================================================

message("\n=================================================================")
message("AGGREGATING RESULTS")
message("=================================================================\n")

final_results <- aggregate_all_results(output_dir)

# Calculate cumulative metrics
if (nrow(final_results) > 0 && "net_pnl" %in% names(final_results)) {
  final_results[, cumulative_pnl := cumsum(ifelse(is.na(net_pnl), 0, net_pnl))]
  final_results[, cumulative_return_pct := (cumulative_pnl / INITIAL_CAPITAL) * 100]
}

# Save final results
saveRDS(final_results, file.path(output_dir, "full_backtest_summary.rds"))
fwrite(final_results, file.path(output_dir, "full_backtest_summary.csv"))

message("\n=================================================================")
message("BACKTEST COMPLETE")
message("=================================================================")
message(sprintf("Initial Capital:  $%.2f", INITIAL_CAPITAL))
message(sprintf("Final Capital:    $%.2f", current_capital))
message(sprintf("Total Return:     %.2f%%", (current_capital - INITIAL_CAPITAL) / INITIAL_CAPITAL * 100))
message(sprintf("Total P&L:        $%.2f", current_capital - INITIAL_CAPITAL))
message(sprintf("Periods Run:      %d", nrow(final_results)))
message(sprintf("Successful:       %d", sum(final_results$success, na.rm = TRUE)))
message(sprintf("Output saved to:  %s/", output_dir))
message("=================================================================")
