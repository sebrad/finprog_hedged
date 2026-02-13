#!/usr/bin/env Rscript
#
# Step 7a: Stock Selection for Portfolio Optimization
#
# Phase 1 of Portfolio Strategy:
# 1. Calculate P(hedged_return > 0) for all stocks
# 2. Calculate Information Ratio for all stocks
# 3. Two-stage filter: P(win) > threshold + Top-k by IR
# 4. Select low-correlation subset for diversification
#
# Output: selected_stocks.rds for Phase 2 (Portfolio Construction)

library(data.table)
library(ggplot2)

# Source functions
source("R/00_utils/constants.R")
source("R/00_utils/helpers.R")
source("R/06_portfolio/stock_selection.R")

message("=================================================================")
message("Step 7a: Stock Selection (Alpha Mining)")
message("=================================================================")
message("")

# ==============================================================================
# CONFIG
# ==============================================================================

# Selection parameters
MIN_P_WIN <- 0.55        # Minimum win probability (55%)
TOP_K <- 10              # Top-k stocks by Information Ratio
TARGET_SUBSET <- 5       # Final low-correlation subset size

# Quantile levels (from step6)
TAU <- DEFAULT_TAU

message(sprintf("Selection Criteria:"))
message(sprintf("  Min P(win):         %.2f", MIN_P_WIN))
message(sprintf("  Top-k by IR:        %d", TOP_K))
message(sprintf("  Final subset size:  %d", TARGET_SUBSET))
message("")

# ==============================================================================
# LOAD PREDICTIONS FROM STEP 6
# ==============================================================================

message("[1/5] Loading predictions from step6...")

# Hedged predictions (for stock selection)
hedged_returns <- readRDS("output/hedged_full/returns_predictions.rds")
hedged_corr <- readRDS("output/hedged_full/correlation_predictions.rds")

# Get unique stocks
stocks <- unique(hedged_returns$symbol)
n_stocks <- length(stocks)

message(sprintf("  Loaded: %d stocks, %d test observations",
                n_stocks, nrow(hedged_returns)))
message(sprintf("  Stocks: %s", paste(stocks, collapse = ", ")))
message("")

# ==============================================================================
# CALCULATE PERFORMANCE METRICS
# ==============================================================================

message("[2/5] Calculating performance metrics...")

# P(win): Probability of positive alpha
p_win_results <- calc_p_win(hedged_returns, tau = TAU, threshold = 0)

message(sprintf("  P(win) calculated for %d stocks", nrow(p_win_results)))
message(sprintf("  Range: %.3f to %.3f", min(p_win_results$p_win), max(p_win_results$p_win)))

# Information Ratio: E[alpha] / σ[alpha]
ir_results <- calc_information_ratio(hedged_returns, tau = TAU)

message(sprintf("  Information Ratio calculated for %d stocks", nrow(ir_results)))
message(sprintf("  Range: %.3f to %.3f", min(ir_results$information_ratio), max(ir_results$information_ratio)))
message("")

# ==============================================================================
# TWO-STAGE FILTER
# ==============================================================================

message("[3/5] Applying two-stage filter...")

selected_performance <- select_stocks_by_performance(
  predictions = hedged_returns,
  min_p_win = MIN_P_WIN,
  top_k = TOP_K,
  tau = TAU
)

if (nrow(selected_performance) == 0) {
  stop("No stocks selected. Aborting.")
}

message(sprintf("  Selected %d stocks:", nrow(selected_performance)))
print(selected_performance[, .(symbol, p_win, information_ratio, expected_return, volatility)])
message("")

# ==============================================================================
# CALCULATE CORRELATION MATRIX
# ==============================================================================

message("[4/5] Calculating average correlation matrix...")

# Calculate average correlation via trapezoidal integration
avg_corr_matrix <- calc_avg_correlation_matrix(hedged_corr, tau = TAU)

# Extract submatrix for selected stocks
selected_symbols <- selected_performance$symbol
corr_submatrix <- avg_corr_matrix[
  rownames(avg_corr_matrix) %in% selected_symbols,
  colnames(avg_corr_matrix) %in% selected_symbols
]

message(sprintf("  Correlation matrix: %d × %d", nrow(corr_submatrix), ncol(corr_submatrix)))
message(sprintf("  Avg pairwise correlation: %.3f",
                mean(corr_submatrix[upper.tri(corr_submatrix)])))
message("")

# ==============================================================================
# LOW-CORRELATION SUBSET
# ==============================================================================

message("[5/5] Selecting low-correlation subset...")

final_selection <- select_low_correlation_subset(
  selected_stocks = selected_performance,
  correlation_matrix = avg_corr_matrix,
  target_size = TARGET_SUBSET
)

message("")
message("Final Selection:")
print(final_selection[, .(symbol, p_win, information_ratio, avg_correlation,
                           rank_p_win, rank_ir, rank_diversification)])
message("")

# ==============================================================================
# VISUALIZATIONS
# ==============================================================================

message("Creating visualizations...")

output_dir <- "output/stock_selection"
ensure_dir(output_dir)

# Merge all results for plotting
all_metrics <- merge(p_win_results, ir_results, by = "symbol")
all_metrics[, selected_performance := symbol %in% selected_performance$symbol]
all_metrics[, selected_final := symbol %in% final_selection$symbol]

# --- Plot 1: P(win) vs Information Ratio ---

p1 <- ggplot(all_metrics, aes(x = p_win, y = information_ratio)) +
  geom_vline(xintercept = MIN_P_WIN, linetype = "dashed", color = "gray50") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(aes(color = selected_final, size = selected_final), alpha = 0.7) +
  geom_text(data = all_metrics[selected_final == TRUE],
            aes(label = symbol), hjust = -0.1, vjust = -0.5, size = 3) +
  scale_color_manual(values = c("gray60", "darkgreen"),
                     labels = c("Not Selected", "Final Selection")) +
  scale_size_manual(values = c(2, 4), guide = "none") +
  labs(
    title = "Stock Selection: P(Win) vs Information Ratio",
    subtitle = sprintf("Two-stage filter: P(win) > %.2f + Top-%d by IR → Final %d stocks",
                       MIN_P_WIN, TOP_K, TARGET_SUBSET),
    x = "P(Hedged Return > 0)",
    y = "Information Ratio",
    color = "Status"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave(file.path(output_dir, "p_win_vs_ir.png"), p1, width = 10, height = 7)

# --- Plot 2: Correlation Heatmap (Final Selection) ---

# Prepare correlation matrix for plotting
final_symbols <- final_selection$symbol
final_corr_matrix <- avg_corr_matrix[
  rownames(avg_corr_matrix) %in% final_symbols,
  colnames(avg_corr_matrix) %in% final_symbols
]

# Convert to long format
corr_long <- data.table::melt(
  data.table::as.data.table(final_corr_matrix, keep.rownames = "stock_a"),
  id.vars = "stock_a",
  variable.name = "stock_b",
  value.name = "correlation"
)

p2 <- ggplot(corr_long, aes(x = stock_a, y = stock_b, fill = correlation)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", correlation)), size = 3) +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(
    title = "Correlation Matrix: Final Selected Stocks (Hedged Returns)",
    subtitle = sprintf("%d stocks with avg correlation: %.3f",
                       nrow(final_selection),
                       mean(final_corr_matrix[upper.tri(final_corr_matrix)])),
    x = NULL,
    y = NULL,
    fill = "Correlation"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right")

ggsave(file.path(output_dir, "correlation_heatmap.png"), p2, width = 8, height = 7)

# --- Plot 3: Performance Metrics Table ---

# Create summary table
summary_table <- final_selection[, .(
  Symbol = symbol,
  `P(Win)` = sprintf("%.3f", p_win),
  `Info Ratio` = sprintf("%.3f", information_ratio),
  `E[Return]` = sprintf("%.4f", expected_return),
  `Volatility` = sprintf("%.4f", volatility),
  `Avg Corr` = sprintf("%.3f", avg_correlation)
)]

# Save as CSV
fwrite(summary_table, file.path(output_dir, "selected_stocks_summary.csv"))

message(sprintf("  Saved: %s/p_win_vs_ir.png", output_dir))
message(sprintf("  Saved: %s/correlation_heatmap.png", output_dir))
message(sprintf("  Saved: %s/selected_stocks_summary.csv", output_dir))
message("")

# ==============================================================================
# SAVE RESULTS
# ==============================================================================

message("Saving results...")

# Save final selection
saveRDS(final_selection, file.path(output_dir, "selected_stocks.rds"))

# Save correlation matrix for selected stocks
saveRDS(final_corr_matrix, file.path(output_dir, "correlation_matrix.rds"))

# Save metadata
metadata <- list(
  n_stocks_total = n_stocks,
  n_stocks_selected = nrow(final_selection),
  min_p_win = MIN_P_WIN,
  top_k = TOP_K,
  target_subset = TARGET_SUBSET,
  selected_symbols = final_selection$symbol,
  avg_p_win = mean(final_selection$p_win),
  avg_ir = mean(final_selection$information_ratio),
  avg_correlation = mean(final_corr_matrix[upper.tri(final_corr_matrix)]),
  created = Sys.time()
)

saveRDS(metadata, file.path(output_dir, "metadata.rds"))

message(sprintf("  Saved: %s/selected_stocks.rds", output_dir))
message(sprintf("  Saved: %s/correlation_matrix.rds", output_dir))
message(sprintf("  Saved: %s/metadata.rds", output_dir))
message("")

# ==============================================================================
# SUMMARY
# ==============================================================================

message("=================================================================")
message("STEP 7a COMPLETE: Stock Selection")
message("=================================================================")
message("")

message(sprintf("Total Stocks Analyzed:     %d", n_stocks))
message(sprintf("Passed P(win) > %.2f:       %d", MIN_P_WIN, nrow(selected_performance)))
message(sprintf("Final Selection:           %d stocks", nrow(final_selection)))
message("")

message("Selected Stocks:")
for (i in 1:nrow(final_selection)) {
  s <- final_selection[i]
  message(sprintf("  %d. %s - P(win): %.3f, IR: %.3f, Avg Corr: %.3f",
                  i, s$symbol, s$p_win, s$information_ratio, s$avg_correlation))
}
message("")

message("Performance Metrics:")
message(sprintf("  Avg P(Win):            %.3f", metadata$avg_p_win))
message(sprintf("  Avg Information Ratio: %.3f", metadata$avg_ir))
message(sprintf("  Avg Pairwise Corr:     %.3f", metadata$avg_correlation))
message("")

message("Next Steps:")
message("  → Step 7b: Portfolio Setup (Beta Hedging)")
message("  → Step 7c: MC Sampling (Return Simulation)")
message("  → Step 7d: Options Pricing")
message("=================================================================")
