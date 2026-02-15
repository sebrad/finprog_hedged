#' Stock Selection for Portfolio Optimization
#'
#' Functions to select stocks based on alpha potential and correlation structure.

#' Calculate P(hedged_return > 0)
#'
#' Estimates probability of positive alpha from quantile predictions.
#'
#' @param predictions data.table with quantile predictions (q_0.001, q_0.5, q_0.999, etc.)
#' @param tau Quantile levels used (default: DEFAULT_TAU)
#' @param threshold Threshold for positive return (default: 0)
#'
#' @return data.table with symbol and p_win
#' @export
calc_p_win <- function(predictions, tau = DEFAULT_TAU, threshold = 0) {

  # Get quantile columns
  q_cols <- paste0("q_", tau)

  # For each stock, calculate P(return > threshold)
  results <- predictions[, {

    # Extract quantile values for this stock
    quantile_values <- unlist(.SD[1, q_cols, with = FALSE])

    # Find the quantile where return crosses threshold
    # P(return > threshold) = 1 - F(threshold)
    # where F is the CDF

    if (all(quantile_values <= threshold)) {
      # All quantiles below threshold → p_win ≈ 0
      p_win <- 0.0
    } else if (all(quantile_values > threshold)) {
      # All quantiles above threshold → p_win ≈ 1
      p_win <- 1.0
    } else {
      # Interpolate to find CDF(threshold)
      # Use ties = mean to handle duplicate quantile values
      cdf_at_threshold <- approx(
        x = quantile_values,
        y = tau,
        xout = threshold,
        ties = mean,  # Average y-values for duplicate x-values
        rule = 2      # Extrapolate if needed
      )$y

      p_win <- 1 - cdf_at_threshold
    }

    data.table::data.table(p_win = p_win)

  }, by = symbol]

  data.table::setorder(results, -p_win)

  results
}


#' Calculate Information Ratio
#'
#' Calculates Information Ratio = E[hedged_return] / σ[hedged_return] from quantiles.
#'
#' @param predictions data.table with quantile predictions
#' @param tau Quantile levels used (default: DEFAULT_TAU)
#' @param rf_rate Risk-free rate (default: 0.02, currently unused for IR)
#'
#' @return data.table with symbol and information_ratio
#' @export
calc_information_ratio <- function(predictions, tau = DEFAULT_TAU, rf_rate = 0.02) {

  # Get quantile columns
  q_cols <- paste0("q_", tau)

  # For each stock, calculate E[return] and σ[return]
  results <- predictions[, {

    # Extract quantile values
    quantile_values <- unlist(.SD[1, q_cols, with = FALSE])

    # Estimate E[return] using trapezoidal integration
    expected_return <- 0
    for (i in 1:(length(tau) - 1)) {
      width <- tau[i+1] - tau[i]
      height <- (quantile_values[i] + quantile_values[i+1]) / 2
      expected_return <- expected_return + width * height
    }

    # Estimate Variance using E[X^2] - E[X]^2
    # E[X^2] via trapezoidal integration
    expected_return_sq <- 0
    for (i in 1:(length(tau) - 1)) {
      width <- tau[i+1] - tau[i]
      height <- (quantile_values[i]^2 + quantile_values[i+1]^2) / 2
      expected_return_sq <- expected_return_sq + width * height
    }

    variance <- expected_return_sq - expected_return^2
    std_dev <- sqrt(max(variance, 1e-10))  # Avoid division by zero

    # Information Ratio = E[return] / σ[return]
    # (For hedged returns, benchmark = 0, so IR = Sharpe without rf adjustment)
    information_ratio <- expected_return / std_dev

    data.table::data.table(
      expected_return = expected_return,
      volatility = std_dev,
      information_ratio = information_ratio
    )

  }, by = symbol]

  data.table::setorder(results, -information_ratio)

  results
}


#' Calculate Average Correlation Matrix
#'
#' Computes average correlation using trapezoidal integration over all quantiles.
#'
#' @param correlation_predictions data.table with pairwise correlation predictions
#' @param tau Quantile levels used (default: DEFAULT_TAU)
#'
#' @return Matrix with average correlations
#' @export
calc_avg_correlation_matrix <- function(correlation_predictions, tau = DEFAULT_TAU) {

  # Get quantile columns
  q_cols <- paste0("q_", tau)

  # Get unique symbols
  symbols <- sort(unique(c(correlation_predictions$stock_a, correlation_predictions$stock_b)))
  n_stocks <- length(symbols)

  # Initialize correlation matrix
  corr_matrix <- matrix(1.0, nrow = n_stocks, ncol = n_stocks)
  rownames(corr_matrix) <- symbols
  colnames(corr_matrix) <- symbols

  # For each pair, calculate average correlation via trapezoidal integration
  for (i in 1:(n_stocks - 1)) {
    for (j in (i + 1):n_stocks) {

      stock_a_val <- symbols[i]
      stock_b_val <- symbols[j]

      # Find this pair in predictions (order-independent)
      # Use ..var to reference external variables in data.table
      pair_data <- correlation_predictions[
        (stock_a == stock_a_val & stock_b == stock_b_val) |
        (stock_a == stock_b_val & stock_b == stock_a_val)
      ]

      if (nrow(pair_data) > 0) {
        # Extract quantile values
        quantile_values <- unlist(pair_data[1, q_cols, with = FALSE])

        # Trapezoidal integration
        avg_corr <- 0
        for (k in 1:(length(tau) - 1)) {
          width <- tau[k+1] - tau[k]
          height <- (quantile_values[k] + quantile_values[k+1]) / 2
          avg_corr <- avg_corr + width * height
        }

        # Ensure correlation is in valid range [-1, 1]
        avg_corr <- max(-1, min(1, avg_corr))

        # Fill both (i,j) and (j,i)
        corr_matrix[i, j] <- avg_corr
        corr_matrix[j, i] <- avg_corr

      } else {
        # Pair not found, assume 0 correlation
        corr_matrix[i, j] <- 0
        corr_matrix[j, i] <- 0
      }
    }
  }

  message(sprintf("Average correlation matrix computed: %d × %d", n_stocks, n_stocks))

  corr_matrix
}


#' Select Stocks by Performance
#'
#' Two-stage filter: (1) P(win) > threshold, (2) Top-k by Information Ratio.
#'
#' @param predictions data.table with quantile predictions
#' @param min_p_win Minimum P(hedged_return > 0) required (default: 0.55)
#' @param top_k Number of top stocks to select by IR (default: 10)
#' @param tau Quantile levels used (default: DEFAULT_TAU)
#'
#' @return data.table with selected stocks and their metrics
#' @export
select_stocks_by_performance <- function(predictions,
                                         min_p_win = 0.55,
                                         top_k = 10,
                                         tau = DEFAULT_TAU) {

  message(sprintf("Selecting stocks: min P(win) = %.2f, top-k = %d", min_p_win, top_k))

  # Calculate P(win)
  p_win_results <- calc_p_win(predictions, tau = tau)

  # Calculate Information Ratio
  ir_results <- calc_information_ratio(predictions, tau = tau)

  # Merge results
  combined <- merge(p_win_results, ir_results, by = "symbol")

  message(sprintf("  Total stocks: %d", nrow(combined)))

  # Stage 1: Filter by P(win)
  stage1 <- combined[p_win >= min_p_win]

  message(sprintf("  Stage 1 (P_win >= %.2f): %d stocks", min_p_win, nrow(stage1)))

  if (nrow(stage1) == 0) {
    stop("No stocks meet minimum P(win) criteria. Investment not viable.")
  }

  # Stage 2: Top-k by Information Ratio
  data.table::setorder(stage1, -information_ratio)
  stage2 <- stage1[1:min(top_k, nrow(stage1))]

  message(sprintf("  Stage 2 (Top-%d by IR): %d stocks selected", top_k, nrow(stage2)))

  # Add ranking columns
  stage2[, rank_p_win := frank(-p_win, ties.method = "min")]
  stage2[, rank_ir := frank(-information_ratio, ties.method = "min")]

  stage2
}


#' Select Low-Correlation Subset
#'
#' Greedy selection of stocks with lowest average pairwise correlation.
#'
#' @param selected_stocks data.table from select_stocks_by_performance()
#' @param correlation_matrix Average correlation matrix
#' @param target_size Target number of stocks (default: 5)
#'
#' @return data.table with low-correlation subset and avg_correlation column
#' @export
select_low_correlation_subset <- function(selected_stocks,
                                          correlation_matrix,
                                          target_size = 5) {

  message(sprintf("Selecting %d stocks with lowest average correlation...", target_size))

  symbols <- selected_stocks$symbol
  n_stocks <- length(symbols)

  if (n_stocks <= target_size) {
    message("  All stocks selected (fewer than target size)")
    selected_stocks[, avg_correlation := NA_real_]
    selected_stocks[, rank_diversification := 1:.N]
    return(selected_stocks)
  }

  # Greedy algorithm:
  # 1. Start with stock that has lowest average correlation to all others
  # 2. Iteratively add stock with lowest average correlation to already selected

  # Calculate average correlation for each stock (to all others)
  avg_corr <- sapply(symbols, function(s) {
    idx <- which(rownames(correlation_matrix) == s)
    other_idx <- which(rownames(correlation_matrix) %in% symbols & rownames(correlation_matrix) != s)

    if (length(other_idx) > 0) {
      mean(abs(correlation_matrix[idx, other_idx]))
    } else {
      0
    }
  })

  # Start with stock with lowest average correlation
  selected <- symbols[which.min(avg_corr)]

  # Greedy selection
  while (length(selected) < target_size) {

    # Calculate average correlation to already selected stocks
    remaining <- setdiff(symbols, selected)

    avg_corr_to_selected <- sapply(remaining, function(s) {
      idx_s <- which(rownames(correlation_matrix) == s)
      idx_selected <- which(rownames(correlation_matrix) %in% selected)

      mean(abs(correlation_matrix[idx_s, idx_selected]))
    })

    # Add stock with lowest average correlation to selected
    next_stock <- remaining[which.min(avg_corr_to_selected)]
    selected <- c(selected, next_stock)

    message(sprintf("  Added: %s (avg corr to selected: %.3f)",
                    next_stock, min(avg_corr_to_selected)))
  }

  # Filter to selected stocks
  result <- selected_stocks[symbol %in% selected]

  # Calculate final average pairwise correlation
  result[, avg_correlation := sapply(symbol, function(s) {
    idx <- which(rownames(correlation_matrix) == s)
    other_idx <- which(rownames(correlation_matrix) %in% selected & rownames(correlation_matrix) != s)

    if (length(other_idx) > 0) {
      mean(abs(correlation_matrix[idx, other_idx]))
    } else {
      0
    }
  })]

  # Add diversification rank
  data.table::setorder(result, avg_correlation)
  result[, rank_diversification := 1:.N]

  message(sprintf("  Selected %d stocks with avg correlation: %.3f",
                  nrow(result), mean(result$avg_correlation)))

  result
}
