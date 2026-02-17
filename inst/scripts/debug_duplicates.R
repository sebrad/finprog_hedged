#!/usr/bin/env Rscript
#
# Debug Script: Find Duplicate Source
#
# Only runs data preparation (no model training) to identify where duplicates originate

library(data.table)

source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/01_data/download.R")
source("R/01_data/prepare.R")
source("R/01_data/hedging.R")
source("R/01_data/pairwise_data.R")
source("R/01_data/pairwise_data_optimized.R")
source("R/02_features/technical.R")
source("R/02_features/liquidity.R")
source("R/02_features/acceleration.R")
source("R/02_features/feature_engine.R")
source("R/02_features/cross_features.R")

message("=================================================================")
message("DEBUG: Finding Duplicate Source")
message("=================================================================")
message("")

# Minimal config (same as step6)
STOCKS <- c("SAP.DE", "SIE.DE", "ALV.DE", "MBG.DE", "DTE.DE",
            "BMW.DE", "BAS.DE", "VNA.DE", "ADS.DE", "HEN3.DE")
INDEX_SYMBOL <- DAX_TICKER
FROM_DATE <- as.Date("2005-01-01")
TO_DATE <- Sys.Date()
TRAIN_END <- as.Date("2007-01-01")
TEST_START <- TRAIN_END + 21
TEST_END <- TEST_START + 1

message("[1/4] Downloading data...")
raw_data <- download_yahoo(c(STOCKS, INDEX_SYMBOL), from = FROM_DATE, to = TO_DATE)
message(sprintf("  Downloaded: %d rows", nrow(raw_data)))
message("")

# Check 1: Raw data
message("[2/4] Checking raw data for duplicates...")
dup_raw <- raw_data[, .N, by=.(date, symbol)]
message(sprintf("  Total rows: %d", nrow(raw_data)))
message(sprintf("  Unique (date,symbol): %d", nrow(dup_raw)))
message(sprintf("  Max duplicates: %dx", max(dup_raw$N)))
if (max(dup_raw$N) > 1) {
  message("  ⚠️ RAW DATA HAS DUPLICATES!")
  dups <- dup_raw[N > 1]
  message(sprintf("     %d (date,symbol) pairs have duplicates", nrow(dups)))
  print(head(dups, 10))
} else {
  message("  ✓ Raw data OK")
}
message("")

# Check 2: After features (HEDGED)
message("[3/4] Processing hedged data...")
data_hedged <- calc_log_returns(raw_data)
message("  After log returns:")
dup_log <- data_hedged[, .N, by=.(date, symbol)]
message(sprintf("    Unique (date,symbol): %d, Total: %d, Max dup: %dx",
                nrow(dup_log), nrow(data_hedged), max(dup_log$N)))

data_hedged <- hedge_returns(data_hedged, index_symbol = INDEX_SYMBOL,
                              beta_window = 126, min_obs = 63)
message("  After hedge_returns:")
dup_hedge <- data_hedged[, .N, by=.(date, symbol)]
message(sprintf("    Unique (date,symbol): %d, Total: %d, Max dup: %dx",
                nrow(dup_hedge), nrow(data_hedged), max(dup_hedge$N)))

data_hedged <- compute_all_features(data_hedged,
                                    include_technical = TRUE,
                                    include_liquidity = TRUE,
                                    include_acceleration = TRUE)
message("  After compute_all_features:")
dup_features <- data_hedged[, .N, by=.(date, symbol)]
message(sprintf("    Unique (date,symbol): %d, Total: %d, Max dup: %dx",
                nrow(dup_features), nrow(data_hedged), max(dup_features$N)))

data_hedged <- data_hedged[symbol %in% STOCKS]
data_hedged <- data_hedged[date <= TEST_END]

message("  After filtering (stocks + TEST_END):")
dup_filtered <- data_hedged[, .N, by=.(date, symbol)]
message(sprintf("    Unique (date,symbol): %d, Total: %d, Max dup: %dx",
                nrow(dup_filtered), nrow(data_hedged), max(dup_filtered$N)))

if (max(dup_filtered$N) > 1) {
  message("  ⚠️ HEDGED DATA HAS DUPLICATES BEFORE PAIRWISE!")
  dups <- dup_filtered[N > 1]
  message(sprintf("     %d (date,symbol) pairs have duplicates", nrow(dups)))
  print(head(dups, 10))

  # Show example
  example <- dups[1]
  message("\n  Example duplicate rows:")
  print(data_hedged[date == example$date & symbol == example$symbol])
} else {
  message("  ✓ Hedged data OK before pairwise")
}
message("")

# Check 3: After features (TOTAL)
message("[4/4] Processing total data...")
data_total <- calc_log_returns(raw_data)
data_total <- compute_all_features(data_total,
                                   include_technical = TRUE,
                                   include_liquidity = TRUE,
                                   include_acceleration = TRUE)
data_total <- data_total[symbol %in% c(STOCKS, INDEX_SYMBOL)]
data_total <- data_total[date <= TEST_END]

message("  After filtering:")
dup_total <- data_total[, .N, by=.(date, symbol)]
message(sprintf("    Unique (date,symbol): %d, Total: %d, Max dup: %dx",
                nrow(dup_total), nrow(data_total), max(dup_total$N)))

if (max(dup_total$N) > 1) {
  message("  ⚠️ TOTAL DATA HAS DUPLICATES BEFORE PAIRWISE!")
  dups <- dup_total[N > 1]
  message(sprintf("     %d (date,symbol) pairs have duplicates", nrow(dups)))
  print(head(dups, 10))

  # Show example
  example <- dups[1]
  message("\n  Example duplicate rows:")
  print(data_total[date == example$date & symbol == example$symbol])
} else {
  message("  ✓ Total data OK before pairwise")
}
message("")

message("=================================================================")
message("SUMMARY")
message("=================================================================")
message("")
message("Duplicate Check Results:")
message(sprintf("  Raw data:     %dx duplicates", max(dup_raw$N)))
message(sprintf("  Hedged data:  %dx duplicates", max(dup_filtered$N)))
message(sprintf("  Total data:   %dx duplicates", max(dup_total$N)))
message("")

if (max(dup_filtered$N) > 1 || max(dup_total$N) > 1) {
  message("→ DUPLICATES FOUND IN INPUT DATA (before pairwise creation)!")
  message("→ Problem is in data preparation, NOT in pairwise function")
} else {
  message("→ Input data is clean (no duplicates)")
  message("→ Problem must be in pairwise_data_chunked() function")
}
message("=================================================================")
