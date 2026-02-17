#!/usr/bin/env Rscript
#
# Step 6: Full Predictions for Portfolio Optimization
#
# Generates comprehensive quantile predictions for both use cases:
# - USE CASE 1 (HEDGED): Market-neutral, alpha-focused
# - USE CASE 2 (TOTAL): Market-directional, options-pricing
#
# Models trained:
# - Returns (69 quantiles)
# - Volatility (69 quantiles)
# - Correlations (69 quantiles)
#
# Data: 2005-present for robust backtesting

library(data.table)

# Source functions
source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/01_data/download.R")
source("R/01_data/prepare.R")
source("R/01_data/hedging.R")
source("R/01_data/pairwise_data.R")
source("R/01_data/pairwise_data_optimized.R")  # Memory-optimized versions
source("R/01_data/pairwise_data_fast.R")       # Fast correlation computation
source("R/02_features/technical.R")
source("R/02_features/liquidity.R")
source("R/02_features/acceleration.R")
source("R/02_features/feature_engine.R")
source("R/02_features/cross_features.R")
source("R/03_models/quantile_ranger.R")
source("R/03_models/train_all_quantiles.R")
source("R/05_evaluation/quantile_stats.R")

message("=================================================================")
message("Step 6: Full Predictions for Portfolio Optimization")
message("=================================================================")
message("")

# ==============================================================================
# GLOBAL CONFIG
# ==============================================================================

# 38 DAX stocks (verified Yahoo Finance tickers)
STOCKS <- c(
  # Original 10 (verified)
  "SAP.DE",    # SAP
  "SIE.DE",    # Siemens
  "ALV.DE",    # Allianz
  "MBG.DE",    # Mercedes-Benz
  "DTE.DE",    # Deutsche Telekom
  "BMW.DE",    # BMW
  "BAS.DE",    # BASF
  "VNA.DE",    # Vonovia
  "ADS.DE",    # Adidas
  "HEN3.DE",   # Henkel

  # Additional 10 (verified)
  "VOW3.DE",   # Volkswagen
  "DBK.DE",    # Deutsche Bank
  "DB1.DE",    # Deutsche Börse
  "MUV2.DE",   # Munich Re
  "BEI.DE",    # Beiersdorf
  "FRE.DE",    # Fresenius
  "RWE.DE",    # RWE
  "HEI.DE",    # HeidelbergCement
  "IFX.DE",    # Infineon
  "CON.DE",    # Continental

  # Next 18 (verified tickers only)
  "BAYN.DE",   # Bayer
  "BNR.DE",    # Brenntag
  "DTG.DE",    # Daimler Truck
  "DHL.DE",    # Deutsche Post (= DHL Group, NOT DPW.DE!)
  "EOAN.DE",   # E.ON
  "HNR1.DE",   # Hannover Rück
  "MRK.DE",    # Merck
  "MTX.DE",    # MTU Aero Engines
  "PUM.DE",    # Puma
  "QIA.DE",    # Qiagen
  "SRT3.DE",   # Sartorius
  "ENR.DE",    # Siemens Energy
  "SHL.DE",    # Siemens Healthineers
  "SY1.DE",    # Symrise
  "ZAL.DE",    # Zalando
  "RHM.DE",    # Rheinmetall
  "LHA.DE",    # Lufthansa
  "FME.DE"     # Fresenius Medical Care

  # Note: Excluded tickers with Yahoo Finance issues:
  # - 1COV.DE (Covestro) - invalid ticker format
  # - P911.DE (Porsche AG) - 400 error
  # - AIR.xx (Airbus) - trades in Paris (AIR.PA), not DAX-specific
  # - LIN.xx (Linde) - trades in US (LIN), not DAX-specific
)

INDEX_SYMBOL <- DAX_TICKER

# Extended date range for robust predictions
FROM_DATE <- as.Date("2005-01-01")
TO_DATE <- Sys.Date()

# Train/Test split
TRAIN_END <- as.Date("2007-01-01")  # Ende der Trainingsperiode
TEST_START <- TRAIN_END + 21         # Gap von 21 Tagen
TEST_END <- TEST_START + 1          # Test nur für TARGET_HORIZON

# Forecast horizon
TARGET_HORIZON <- 21

# All 69 quantiles
TAU <- DEFAULT_TAU

# Feature windows (must match compute_all_features defaults)
FEATURE_WINDOWS <- c(21, 63)      # Historical features
SMA_WINDOWS <- c(20, 50, 200)     # Simple moving averages
MAX_WINDOW <- max(c(FEATURE_WINDOWS, SMA_WINDOWS))  # = 200 days

# Memory optimization
USE_CHUNKED_PROCESSING <- TRUE   # Use memory-optimized pairwise data creation
DATE_CHUNK_SIZE <- 200            # Process N dates at a time (lower = less RAM)
PAIRWISE_KEEP_COLS <- NULL       # NULL = keep all, or c("hedged_ret", "log_ret", "beta")

# Performance optimization
CORR_METHOD <- "fast"            # "original", "fast", or "robust"
# "fast" = Matrix-based (100x faster! 1 cor() per date)
# "robust" = Pair-based fallback (handles edge cases)

# Correlation modeling features
USE_HISTORICAL_CORR <- TRUE      # Add lagged correlation features (improves R²)
# TRUE = Add hist_corr_*, corr_change_*, corr_vol_* features
# FALSE = Use only cross-features (stock-specific differences/ratios)

message(sprintf("Stocks: %d (%s)", length(STOCKS), paste(STOCKS, collapse = ", ")))
message(sprintf("Date range: %s to %s (%.1f years)",
                FROM_DATE, TO_DATE,
                as.numeric(difftime(TO_DATE, FROM_DATE, units = "days")) / 365))
message(sprintf("Train end: %s", TRAIN_END))
message(sprintf("Test: %s to %s (gap: %d days, duration: %d days)",
                TEST_START, TEST_END,
                as.numeric(TEST_START - TRAIN_END),
                as.numeric(TEST_END - TEST_START + 1)))
message(sprintf("Quantiles: %d", length(TAU)))
message("")

# ==============================================================================
# DATA QUALITY FUNCTIONS
# ==============================================================================

#' Filter stocks with insufficient observations for feature calculation
#'
#' Ensures all stocks have enough historical data for the longest lookback window.
#' This prevents NA features and ensures model quality.
#'
#' @param dt data.table with stock data (must have 'symbol' and 'date' columns)
#' @param max_window Maximum lookback window used in features (days)
#' @param verbose Print detailed information about filtered stocks
#' @return Filtered data.table with only stocks having sufficient observations
filter_stocks_by_observations <- function(dt, max_window = 200, verbose = TRUE) {

  min_required <- max_window + 1  # +1 for safe margin

  # Count observations per stock
  obs_counts <- dt[, .(n_obs = .N), by = symbol]

  # Identify valid stocks
  valid_symbols <- obs_counts[n_obs >= min_required, symbol]

  # Report removals
  insufficient <- obs_counts[n_obs < min_required]
  if (nrow(insufficient) > 0 && verbose) {
    message(sprintf("\n⚠️  Removing %d stock(s) with insufficient observations:",
                    nrow(insufficient)))
    message(sprintf("   Minimum required: %d observations (max window: %d days)",
                    min_required, max_window))
    for (i in seq_len(nrow(insufficient))) {
      message(sprintf("   - %s: only %d observations (%.1f%% of required)",
                      insufficient[i, symbol],
                      insufficient[i, n_obs],
                      insufficient[i, n_obs] / min_required * 100))
    }
    message(sprintf("   ✓ Keeping %d stock(s) with sufficient data\n",
                    length(valid_symbols)))
  } else if (verbose) {
    message(sprintf("✓ All stocks have sufficient observations (min: %d required)",
                    min_required))
  }

  # Filter data
  dt_filtered <- dt[symbol %in% valid_symbols]

  return(dt_filtered)
}

# ==============================================================================
# DOWNLOAD DATA
# ==============================================================================

message("[1/7] Downloading data...")

symbols_all <- c(STOCKS, INDEX_SYMBOL)
raw_data <- download_yahoo(symbols_all, from = FROM_DATE, to = TO_DATE)

message(sprintf("  Downloaded: %d observations for %d symbols",
                nrow(raw_data), length(symbols_all)))

# *** CRITICAL: Filter to TEST_END immediately to save RAM ***
# We need history for feature computation, but nothing beyond TEST_END
n_downloaded <- nrow(raw_data)
raw_data <- raw_data[date <= TEST_END]
n_kept <- nrow(raw_data)
message(sprintf("  Filtered to TEST_END (%s): %d → %d obs (%.1f%% reduction)",
                TEST_END, n_downloaded, n_kept,
                (n_downloaded - n_kept) / n_downloaded * 100))
message(sprintf("  → Saves ~%.0f MB RAM immediately!",
                (n_downloaded - n_kept) * ncol(raw_data) * 8 / 1024^2))

message("")
message("Filtering stocks by data quality...")
raw_data <- filter_stocks_by_observations(
  dt = raw_data,
  max_window = MAX_WINDOW,
  verbose = TRUE
)

# Update STOCKS list to only include stocks that passed the filter
STOCKS <- intersect(STOCKS, unique(raw_data$symbol))
message(sprintf("✓ Final stock count: %d stocks", length(STOCKS)))

# ==============================================================================
# USE CASE 1: HEDGED (Market-Neutral)
# ==============================================================================

message("")
message("=================================================================")
message("USE CASE 1: HEDGED (Market-Neutral)")
message("=================================================================")
message("")

message("[2/7] Preparing hedged data...")

# Calculate returns and hedge
data_hedged <- calc_log_returns(raw_data)
data_hedged <- hedge_returns(data_hedged, index_symbol = INDEX_SYMBOL,
                              beta_window = 126, min_obs = 63)
data_hedged <- compute_all_features(data_hedged, include_technical = TRUE,
                                     include_liquidity = TRUE,
                                     include_acceleration = TRUE)

# Filter to stocks only (no index in hedged modeling)
data_hedged <- data_hedged[symbol %in% STOCKS]

# *** CRITICAL RAM OPTIMIZATION: Only keep data up to TEST_END ***
# We don't need future data for training/testing - this saves massive RAM!
n_before_filter <- nrow(data_hedged)
data_hedged <- data_hedged[date <= TEST_END]
n_after_filter <- nrow(data_hedged)
message(sprintf("  Filtered to TEST_END: %d → %d obs (removed %d future obs, %.1f%% reduction)",
                n_before_filter, n_after_filter, n_before_filter - n_after_filter,
                (n_before_filter - n_after_filter) / n_before_filter * 100))

message(sprintf("  Hedged data prepared: %d obs (%d stocks)",
                nrow(data_hedged), length(unique(data_hedged$symbol))))

# --- Returns Model (Hedged) ---

message("[3/7] Training hedged returns model...")

data_hedged_returns <- calc_forward_targets(data_hedged, horizons = TARGET_HORIZON)
target_hedged_returns <- paste0("fwd_ret_", TARGET_HORIZON)

features_hedged <- get_feature_names(data_hedged_returns)
features_hedged <- features_hedged[!grepl("^fwd_", features_hedged)]

result_hedged_returns <- train_returns_quantiles(
  data = data_hedged_returns,
  target_col = target_hedged_returns,
  feature_cols = features_hedged,
  tau = TAU,
  train_end = TRAIN_END,
  test_start = TEST_START,
  test_end = TEST_END,
  model_type = "ranger",
  seed = 42
)

message(sprintf("  Returns model trained: OOB R² = %.4f",
                result_hedged_returns$model$r.squared))

# Cleanup: Returns data no longer needed
message("  Cleaning up memory...")
rm(data_hedged_returns)
gc(verbose = FALSE)

# --- Volatility Model (Hedged) ---

message("[4/7] Training hedged volatility model...")

data_hedged_vol <- calc_forward_volatility(data_hedged, horizons = TARGET_HORIZON,
                                            annualize = FALSE)
target_hedged_vol <- paste0("fwd_sd_", TARGET_HORIZON)

result_hedged_volatility <- train_volatility_quantiles(
  data = data_hedged_vol,
  target_col = target_hedged_vol,
  feature_cols = features_hedged,
  tau = TAU,
  train_end = TRAIN_END,
  test_start = TEST_START,
  test_end = TEST_END,
  model_type = "ranger",
  seed = 42
)

message(sprintf("  Volatility model trained: OOB R² = %.4f",
                result_hedged_volatility$model$r.squared))

# Cleanup: Volatility data and base hedged data no longer needed
message("  Cleaning up memory...")
rm(data_hedged_vol, data_hedged)
gc(verbose = FALSE)

# --- Correlation Model (Hedged) ---

message("[5/7] Training hedged correlation model...")

# Recreate data for pairwise with hedged_ret
data_for_pairs_hedged <- calc_log_returns(raw_data)
data_for_pairs_hedged <- hedge_returns(data_for_pairs_hedged,
                                        index_symbol = INDEX_SYMBOL,
                                        beta_window = 126, min_obs = 63)
data_for_pairs_hedged <- compute_all_features(data_for_pairs_hedged,
                                               include_technical = TRUE,
                                               include_liquidity = TRUE,
                                               include_acceleration = TRUE)
data_for_pairs_hedged <- data_for_pairs_hedged[symbol %in% STOCKS]

# *** Filter to TEST_END before pairwise expansion (critical for RAM!) ***
data_for_pairs_hedged <- data_for_pairs_hedged[date <= TEST_END]
message(sprintf("  Filtered to TEST_END: %d obs", nrow(data_for_pairs_hedged)))

# DEBUG: Check for duplicates BEFORE pairwise
dup_check_input <- data_for_pairs_hedged[, .N, by=.(date, symbol)]
if (max(dup_check_input$N) > 1) {
  message(sprintf("  ⚠️ WARNING: Input data has DUPLICATES! Max: %dx", max(dup_check_input$N)))
  message(sprintf("     Unique (date,symbol): %d, Total rows: %d",
                  nrow(dup_check_input), nrow(data_for_pairs_hedged)))
} else {
  message(sprintf("  ✓ Input data OK: No duplicates"))
}

# Create pairwise data (memory-optimized if enabled)
if (USE_CHUNKED_PROCESSING) {
  message("  Using chunked processing for memory optimization...")
  pairwise_hedged <- create_pairwise_data_chunked(
    dt = data_for_pairs_hedged,
    symbols = STOCKS,
    include_self = FALSE,
    date_chunk_size = DATE_CHUNK_SIZE,
    keep_cols = PAIRWISE_KEEP_COLS
  )
} else {
  pairwise_hedged <- create_pairwise_data(data_for_pairs_hedged, symbols = STOCKS,
                                           include_self = FALSE)
}

# Cleanup: Pairwise input data no longer needed
message("  Cleaning up memory...")
rm(data_for_pairs_hedged)
gc(verbose = FALSE)

# Calculate forward correlation (dispatch to optimized version)
message(sprintf("  Computing forward correlation (method: %s)...", CORR_METHOD))
if (CORR_METHOD == "fast") {
  pairwise_hedged <- calc_forward_correlation_fast(pairwise_hedged, horizon = TARGET_HORIZON,
                                                    min_obs = 10, return_col = "hedged_ret")
} else if (CORR_METHOD == "robust") {
  pairwise_hedged <- calc_forward_correlation_robust(pairwise_hedged, horizon = TARGET_HORIZON,
                                                      min_obs = 10, return_col = "hedged_ret")
} else {
  pairwise_hedged <- calc_forward_correlation(pairwise_hedged, horizon = TARGET_HORIZON,
                                               min_obs = 10, return_col = "hedged_ret")
}

# Add historical correlation features (lagged features for better predictions)
# NOTE: Set USE_HISTORICAL_CORR = FALSE to disable and use only cross-features
USE_HISTORICAL_CORR <- TRUE  # Config: Enable historical correlation features
if (USE_HISTORICAL_CORR) {
  message("  Adding historical correlation features...")
  pairwise_hedged <- calc_historical_correlation_features(
    dt = pairwise_hedged,
    windows = c(21, 63, 126),
    min_obs = 10,
    return_col = "hedged_ret",
    add_momentum = TRUE,
    add_volatility = TRUE
  )
}

pairwise_hedged <- create_cross_features(pairwise_hedged)

target_hedged_corr <- paste0("fwd_corr_", TARGET_HORIZON)
features_hedged_corr <- get_cross_feature_names(pairwise_hedged)

# Remove irrelevant columns - keep identifiers, date, target + features
message("  Removing irrelevant columns...")
keep_cols <- c("stock_a", "stock_b", "date", target_hedged_corr, features_hedged_corr)
remove_cols <- setdiff(names(pairwise_hedged), keep_cols)
pairwise_hedged[, (remove_cols) := NULL]
message(sprintf("    Removed %d columns, kept %d (identifiers + date + target + features)",
                length(remove_cols), length(keep_cols)))
gc(verbose = FALSE)

result_hedged_correlation <- train_correlation_quantiles(
  pairwise_data = pairwise_hedged,
  target_col = target_hedged_corr,
  feature_cols = features_hedged_corr,
  tau = TAU,
  train_end = TRAIN_END,
  test_start = TEST_START,
  test_end = TEST_END,
  model_type = "ranger",
  seed = 42
)

message(sprintf("  Correlation model trained: OOB R² = %.4f",
                result_hedged_correlation$model$r.squared))

# Save metadata before cleanup
n_pairs_hedged <- nrow(unique(pairwise_hedged[, .(stock_a, stock_b)]))

# Cleanup: Pairwise data no longer needed
message("  Cleaning up memory...")
rm(pairwise_hedged)
gc(verbose = FALSE)

# --- Save Hedged Results ---

output_hedged <- "output/hedged_full"
ensure_dir(output_hedged)

saveRDS(result_hedged_returns$test_predictions,
        file.path(output_hedged, "returns_predictions.rds"))
saveRDS(result_hedged_volatility$test_predictions,
        file.path(output_hedged, "volatility_predictions.rds"))
saveRDS(result_hedged_correlation$test_predictions,
        file.path(output_hedged, "correlation_predictions.rds"))

# Save metadata
metadata_hedged <- list(
  stocks = STOCKS,
  n_stocks = length(STOCKS),
  from_date = FROM_DATE,
  to_date = TO_DATE,
  train_end = TRAIN_END,
  test_start = TEST_START,
  test_end = TEST_END,
  target_horizon = TARGET_HORIZON,
  tau = TAU,
  n_quantiles = length(TAU),
  use_case = "hedged",
  models = list(
    returns = list(
      target = target_hedged_returns,
      n_features = length(features_hedged),
      oob_r2 = result_hedged_returns$model$r.squared
    ),
    volatility = list(
      target = target_hedged_vol,
      n_features = length(features_hedged),
      oob_r2 = result_hedged_volatility$model$r.squared
    ),
    correlation = list(
      target = target_hedged_corr,
      n_pairs = n_pairs_hedged,
      n_features = length(features_hedged_corr),
      oob_r2 = result_hedged_correlation$model$r.squared
    )
  ),
  created = Sys.time()
)

saveRDS(metadata_hedged, file.path(output_hedged, "metadata.rds"))

message(sprintf("  Saved hedged predictions to: %s/", output_hedged))

# ==============================================================================
# USE CASE 2: TOTAL (Market-Directional)
# ==============================================================================

message("")
message("=================================================================")
message("USE CASE 2: TOTAL (Market-Directional)")
message("=================================================================")
message("")

message("[6/7] Preparing total returns data...")

# Calculate returns (no hedging)
data_total <- calc_log_returns(raw_data)
data_total <- compute_all_features(data_total, include_technical = TRUE,
                                    include_liquidity = TRUE,
                                    include_acceleration = TRUE)

# Include BOTH stocks AND index
data_total <- data_total[symbol %in% c(STOCKS, INDEX_SYMBOL)]

# *** Filter to TEST_END (RAM optimization) ***
n_before_filter <- nrow(data_total)
data_total <- data_total[date <= TEST_END]
n_after_filter <- nrow(data_total)
message(sprintf("  Filtered to TEST_END: %d → %d obs (removed %d future obs, %.1f%% reduction)",
                n_before_filter, n_after_filter, n_before_filter - n_after_filter,
                (n_before_filter - n_after_filter) / n_before_filter * 100))

message(sprintf("  Total returns data prepared: %d obs (%d symbols incl. index)",
                nrow(data_total), length(unique(data_total$symbol))))

# --- Returns Model (Total) ---

message("[7/7] Training total returns model...")

data_total_returns <- calc_forward_targets(data_total, horizons = TARGET_HORIZON)
target_total_returns <- paste0("fwd_ret_", TARGET_HORIZON)

features_total <- get_feature_names(data_total_returns)
features_total <- features_total[!grepl("^fwd_", features_total)]

result_total_returns <- train_returns_quantiles(
  data = data_total_returns,
  target_col = target_total_returns,
  feature_cols = features_total,
  tau = TAU,
  train_end = TRAIN_END,
  test_start = TEST_START,
  test_end = TEST_END,
  model_type = "ranger",
  seed = 42
)

message(sprintf("  Returns model trained: OOB R² = %.4f",
                result_total_returns$model$r.squared))

# Cleanup: Total returns data no longer needed
message("  Cleaning up memory...")
rm(data_total_returns)
gc(verbose = FALSE)

# --- Volatility Model (Total) ---

message("    Training total volatility model...")

data_total_vol <- calc_forward_volatility(data_total, horizons = TARGET_HORIZON,
                                           annualize = FALSE)
target_total_vol <- paste0("fwd_sd_", TARGET_HORIZON)

result_total_volatility <- train_volatility_quantiles(
  data = data_total_vol,
  target_col = target_total_vol,
  feature_cols = features_total,
  tau = TAU,
  train_end = TRAIN_END,
  test_start = TEST_START,
  test_end = TEST_END,
  model_type = "ranger",
  seed = 42
)

message(sprintf("  Volatility model trained: OOB R² = %.4f",
                result_total_volatility$model$r.squared))

# Cleanup: Volatility data and base total data no longer needed
message("  Cleaning up memory...")
rm(data_total_vol, data_total)
gc(verbose = FALSE)

# --- Correlation Model (Total) ---

message("    Training total correlation model...")

# Recreate data for pairwise (stocks + index)
data_for_pairs_total <- calc_log_returns(raw_data)
data_for_pairs_total <- compute_all_features(data_for_pairs_total,
                                              include_technical = TRUE,
                                              include_liquidity = TRUE,
                                              include_acceleration = TRUE)
data_for_pairs_total <- data_for_pairs_total[symbol %in% c(STOCKS, INDEX_SYMBOL)]

# *** Filter to TEST_END before pairwise expansion (critical for RAM!) ***
data_for_pairs_total <- data_for_pairs_total[date <= TEST_END]
message(sprintf("  Filtered to TEST_END: %d obs", nrow(data_for_pairs_total)))

# DEBUG: Check for duplicates BEFORE pairwise
dup_check_input_total <- data_for_pairs_total[, .N, by=.(date, symbol)]
if (max(dup_check_input_total$N) > 1) {
  message(sprintf("  ⚠️ WARNING: Input data has DUPLICATES! Max: %dx", max(dup_check_input_total$N)))
  message(sprintf("     Unique (date,symbol): %d, Total rows: %d",
                  nrow(dup_check_input_total), nrow(data_for_pairs_total)))
} else {
  message(sprintf("  ✓ Input data OK: No duplicates"))
}

# Create pairwise data (memory-optimized if enabled)
if (USE_CHUNKED_PROCESSING) {
  message("  Using chunked processing for memory optimization...")
  pairwise_total <- create_pairwise_data_chunked(
    dt = data_for_pairs_total,
    symbols = c(STOCKS, INDEX_SYMBOL),
    include_self = FALSE,
    date_chunk_size = DATE_CHUNK_SIZE,
    keep_cols = PAIRWISE_KEEP_COLS
  )
} else {
  pairwise_total <- create_pairwise_data(data_for_pairs_total,
                                          symbols = c(STOCKS, INDEX_SYMBOL),
                                          include_self = FALSE)
}

# Cleanup: Pairwise input data and raw_data no longer needed
message("  Cleaning up memory...")
rm(data_for_pairs_total, raw_data)
gc(verbose = FALSE)

# Calculate forward correlation (dispatch to optimized version)
message(sprintf("  Computing forward correlation (method: %s)...", CORR_METHOD))
if (CORR_METHOD == "fast") {
  pairwise_total <- calc_forward_correlation_fast(pairwise_total, horizon = TARGET_HORIZON,
                                                   min_obs = 10, return_col = "log_ret")
} else if (CORR_METHOD == "robust") {
  pairwise_total <- calc_forward_correlation_robust(pairwise_total, horizon = TARGET_HORIZON,
                                                     min_obs = 10, return_col = "log_ret")
} else {
  pairwise_total <- calc_forward_correlation(pairwise_total, horizon = TARGET_HORIZON,
                                              min_obs = 10, return_col = "log_ret")
}

# Add historical correlation features (lagged features for better predictions)
if (USE_HISTORICAL_CORR) {
  message("  Adding historical correlation features...")
  pairwise_total <- calc_historical_correlation_features(
    dt = pairwise_total,
    windows = c(21, 63, 126),
    min_obs = 10,
    return_col = "log_ret",
    add_momentum = TRUE,
    add_volatility = TRUE
  )
}

pairwise_total <- create_cross_features(pairwise_total)

target_total_corr <- paste0("fwd_corr_", TARGET_HORIZON)
features_total_corr <- get_cross_feature_names(pairwise_total)

# Remove irrelevant columns - keep identifiers, date, target + features
message("  Removing irrelevant columns...")
keep_cols <- c("stock_a", "stock_b", "date", target_total_corr, features_total_corr)
remove_cols <- setdiff(names(pairwise_total), keep_cols)
pairwise_total[, (remove_cols) := NULL]
message(sprintf("    Removed %d columns, kept %d (identifiers + date + target + features)",
                length(remove_cols), length(keep_cols)))
gc(verbose = FALSE)

result_total_correlation <- train_correlation_quantiles(
  pairwise_data = pairwise_total,
  target_col = target_total_corr,
  feature_cols = features_total_corr,
  tau = TAU,
  train_end = TRAIN_END,
  test_start = TEST_START,
  test_end = TEST_END,
  model_type = "ranger",
  seed = 42
)

message(sprintf("  Correlation model trained: OOB R² = %.4f",
                result_total_correlation$model$r.squared))

# Save metadata before cleanup
n_pairs_total <- nrow(unique(pairwise_total[, .(stock_a, stock_b)]))

# Cleanup: Pairwise data no longer needed
message("  Cleaning up memory...")
rm(pairwise_total)
gc(verbose = FALSE)

# --- Save Total Results ---

output_total <- "output/total_full"
ensure_dir(output_total)

saveRDS(result_total_returns$test_predictions,
        file.path(output_total, "returns_predictions.rds"))
saveRDS(result_total_volatility$test_predictions,
        file.path(output_total, "volatility_predictions.rds"))
saveRDS(result_total_correlation$test_predictions,
        file.path(output_total, "correlation_predictions.rds"))

# Save metadata
metadata_total <- list(
  symbols = c(STOCKS, INDEX_SYMBOL),
  stocks = STOCKS,
  index = INDEX_SYMBOL,
  n_stocks = length(STOCKS),
  n_symbols = length(STOCKS) + 1,
  from_date = FROM_DATE,
  to_date = TO_DATE,
  train_end = TRAIN_END,
  test_start = TEST_START,
  test_end = TEST_END,
  target_horizon = TARGET_HORIZON,
  tau = TAU,
  n_quantiles = length(TAU),
  use_case = "total",
  models = list(
    returns = list(
      target = target_total_returns,
      n_features = length(features_total),
      oob_r2 = result_total_returns$model$r.squared
    ),
    volatility = list(
      target = target_total_vol,
      n_features = length(features_total),
      oob_r2 = result_total_volatility$model$r.squared
    ),
    correlation = list(
      target = target_total_corr,
      n_pairs = n_pairs_total,
      n_features = length(features_total_corr),
      oob_r2 = result_total_correlation$model$r.squared
    )
  ),
  created = Sys.time()
)

saveRDS(metadata_total, file.path(output_total, "metadata.rds"))

message(sprintf("  Saved total predictions to: %s/", output_total))

# ==============================================================================
# SUMMARY
# ==============================================================================

message("")
message("=================================================================")
message("STEP 6 COMPLETE: Full Predictions Generated")
message("=================================================================")
message("")

message("USE CASE 1 (HEDGED - Market-Neutral):")
message(sprintf("  Returns:     OOB R² = %.4f (%d stocks, %d quantiles)",
                metadata_hedged$models$returns$oob_r2,
                metadata_hedged$n_stocks,
                metadata_hedged$n_quantiles))
message(sprintf("  Volatility:  OOB R² = %.4f",
                metadata_hedged$models$volatility$oob_r2))
message(sprintf("  Correlation: OOB R² = %.4f (%d pairs)",
                metadata_hedged$models$correlation$oob_r2,
                metadata_hedged$models$correlation$n_pairs))
message(sprintf("  Output: %s/", output_hedged))
message("")

message("USE CASE 2 (TOTAL - Market-Directional):")
message(sprintf("  Returns:     OOB R² = %.4f (%d symbols incl. index, %d quantiles)",
                metadata_total$models$returns$oob_r2,
                metadata_total$n_symbols,
                metadata_total$n_quantiles))
message(sprintf("  Volatility:  OOB R² = %.4f",
                metadata_total$models$volatility$oob_r2))
message(sprintf("  Correlation: OOB R² = %.4f (%d pairs)",
                metadata_total$models$correlation$oob_r2,
                metadata_total$models$correlation$n_pairs))
message(sprintf("  Output: %s/", output_total))
message("")

message("Data Range:")
message(sprintf("  From: %s", FROM_DATE))
message(sprintf("  To:   %s", TO_DATE))
message(sprintf("  Train end:  %s", TRAIN_END))
message(sprintf("  Test period: %s to %s (%d days)", TEST_START, TEST_END,
                as.numeric(TEST_END - TEST_START + 1)))
message("")

message("Next Steps:")
message("  → Phase 2: Black-Scholes options pricing (step7)")
message("  → Phase 3: Portfolio simulations (step8)")
message("  → Phase 4: Walk-forward backtesting")
message("=================================================================")
