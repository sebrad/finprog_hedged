#' Portfolio Setup and Beta Hedging
#'
#' Functions to calculate portfolio beta and prepare for Monte Carlo simulation.

#' Calculate Portfolio Beta
#'
#' Computes portfolio beta as weighted average of individual stock betas.
#'
#' @param selected_stocks data.table with selected stocks
#' @param stock_data data.table with stock features including beta
#' @param weights Numeric vector of portfolio weights (default: equal weight)
#'
#' @return List with portfolio_beta, weights, and individual betas
#' @export
calc_portfolio_beta <- function(selected_stocks, stock_data, weights = NULL) {

  symbols <- selected_stocks$symbol
  n_stocks <- length(symbols)

  message(sprintf("Calculating portfolio beta for %d stocks...", n_stocks))

  # Default: equal weights
  if (is.null(weights)) {
    weights <- rep(1/n_stocks, n_stocks)
    names(weights) <- symbols
    message("  Using equal weights (1/N)")
  } else {
    if (length(weights) != n_stocks) {
      stop(sprintf("weights length (%d) must match n_stocks (%d)", length(weights), n_stocks))
    }
    if (abs(sum(weights) - 1.0) > 1e-6) {
      stop(sprintf("weights must sum to 1.0 (current sum: %.6f)", sum(weights)))
    }
    names(weights) <- symbols
    message("  Using provided weights")
  }

  # Extract betas for selected stocks (use most recent beta)
  # Get latest date for each stock
  latest_betas <- stock_data[symbol %in% symbols, .SD[date == max(date)], by = symbol]

  if (nrow(latest_betas) != n_stocks) {
    missing <- setdiff(symbols, latest_betas$symbol)
    stop(sprintf("Beta not found for stocks: %s", paste(missing, collapse = ", ")))
  }

  if (!"beta" %in% names(latest_betas)) {
    stop("Column 'beta' not found in stock_data")
  }

  # Align betas with symbols order
  betas <- latest_betas[match(symbols, symbol)]$beta

  if (any(is.na(betas))) {
    na_stocks <- symbols[is.na(betas)]
    stop(sprintf("NA betas found for stocks: %s", paste(na_stocks, collapse = ", ")))
  }

  # Calculate portfolio beta
  portfolio_beta <- sum(weights * betas)

  message(sprintf("  Individual betas: %s",
                  paste(sprintf("%s=%.3f", symbols, betas), collapse = ", ")))
  message(sprintf("  Portfolio beta: %.4f", portfolio_beta))

  list(
    portfolio_beta = portfolio_beta,
    weights = weights,
    individual_betas = setNames(betas, symbols),
    n_stocks = n_stocks,
    symbols = symbols
  )
}


#' Calculate Hedge Ratio
#'
#' Determines hedge size based on portfolio value, beta, and desired hedge ratio.
#'
#' @param portfolio_value Total portfolio value (e.g., 100000 for $100k)
#' @param portfolio_beta Portfolio beta from calc_portfolio_beta()
#' @param hedge_ratio Target hedge ratio (default: 1.0 = full hedge, 0.0 = no hedge)
#' @param market_index_price Current market index price (e.g., S&P 500 level)
#'
#' @return List with hedge details
#' @export
calc_hedge_ratio <- function(portfolio_value,
                              portfolio_beta,
                              hedge_ratio = 1.0,
                              market_index_price = NULL) {

  if (hedge_ratio < 0 || hedge_ratio > 1) {
    stop("hedge_ratio must be between 0 and 1")
  }

  message(sprintf("Calculating hedge for portfolio value = $%.0f, beta = %.4f",
                  portfolio_value, portfolio_beta))

  # Effective beta after hedging
  effective_beta <- portfolio_beta * (1 - hedge_ratio)

  # Hedge notional = Portfolio Value × Beta × Hedge Ratio
  hedge_notional <- portfolio_value * portfolio_beta * hedge_ratio

  message(sprintf("  Hedge ratio: %.2f%%", hedge_ratio * 100))
  message(sprintf("  Hedge notional: $%.0f", hedge_notional))
  message(sprintf("  Effective beta after hedge: %.4f", effective_beta))

  result <- list(
    portfolio_value = portfolio_value,
    portfolio_beta = portfolio_beta,
    hedge_ratio = hedge_ratio,
    hedge_notional = hedge_notional,
    effective_beta = effective_beta
  )

  # If market index price provided, calculate number of contracts/shares
  if (!is.null(market_index_price)) {
    hedge_units <- hedge_notional / market_index_price
    message(sprintf("  Market index price: $%.2f", market_index_price))
    message(sprintf("  Hedge units required: %.2f", hedge_units))
    result$market_index_price <- market_index_price
    result$hedge_units <- hedge_units
  }

  result
}


#' Setup Portfolio for Monte Carlo Simulation
#'
#' Prepares all inputs needed for MC sampling in Step 7c.
#'
#' @param selected_stocks data.table from select_low_correlation_subset()
#' @param stock_data data.table with stock features (for beta lookup)
#' @param returns_predictions data.table with quantile predictions (NON-hedged!)
#' @param correlation_predictions data.table with pairwise correlation predictions
#' @param correlation_matrix Average correlation matrix from stock selection
#' @param portfolio_value Total portfolio value (default: 100000)
#' @param weights Portfolio weights (default: equal weight)
#' @param hedge_ratio Target hedge ratio (default: 1.0)
#' @param tau Quantile levels (default: DEFAULT_TAU)
#'
#' @return List with all MC simulation inputs
#' @export
setup_portfolio_for_mc <- function(selected_stocks,
                                    stock_data,
                                    returns_predictions,
                                    correlation_predictions,
                                    correlation_matrix,
                                    portfolio_value = 100000,
                                    weights = NULL,
                                    hedge_ratio = 1.0,
                                    tau = DEFAULT_TAU) {

  message("=================================================================")
  message("Setting up portfolio for Monte Carlo simulation...")
  message("=================================================================")
  message("")

  symbols <- selected_stocks$symbol
  n_stocks <- length(symbols)

  message(sprintf("Selected stocks: %s", paste(symbols, collapse = ", ")))
  message("")

  # Step 1: Calculate portfolio beta
  message("[1/4] Calculating portfolio beta...")
  beta_result <- calc_portfolio_beta(
    selected_stocks = selected_stocks,
    stock_data = stock_data,
    weights = weights
  )
  message("")

  # Step 2: Calculate hedge ratio
  message("[2/4] Calculating hedge parameters...")
  hedge_result <- calc_hedge_ratio(
    portfolio_value = portfolio_value,
    portfolio_beta = beta_result$portfolio_beta,
    hedge_ratio = hedge_ratio
  )
  message("")

  # Step 3: Extract quantile predictions for selected stocks
  message("[3/4] Extracting return predictions for selected stocks...")

  # Filter returns to selected stocks only
  selected_returns <- returns_predictions[symbol %in% symbols]

  if (nrow(selected_returns) == 0) {
    stop("No return predictions found for selected stocks")
  }

  # Check we have predictions for all stocks
  found_symbols <- unique(selected_returns$symbol)
  missing <- setdiff(symbols, found_symbols)

  if (length(missing) > 0) {
    stop(sprintf("Return predictions missing for stocks: %s",
                 paste(missing, collapse = ", ")))
  }

  message(sprintf("  Found predictions for %d stocks, %d observations",
                  length(found_symbols), nrow(selected_returns)))

  # Get quantile columns
  q_cols <- paste0("q_", tau)
  missing_q <- setdiff(q_cols, names(selected_returns))

  if (length(missing_q) > 0) {
    stop(sprintf("Missing quantile columns: %s", paste(missing_q, collapse = ", ")))
  }

  message("")

  # Step 4: Extract correlation matrix for selected stocks
  message("[4/4] Extracting correlation matrix...")

  if (!all(symbols %in% rownames(correlation_matrix))) {
    missing_corr <- setdiff(symbols, rownames(correlation_matrix))
    stop(sprintf("Correlation matrix missing stocks: %s",
                 paste(missing_corr, collapse = ", ")))
  }

  # Extract submatrix
  corr_matrix_selected <- correlation_matrix[
    rownames(correlation_matrix) %in% symbols,
    colnames(correlation_matrix) %in% symbols
  ]

  # Ensure order matches symbols
  corr_matrix_selected <- corr_matrix_selected[symbols, symbols]

  avg_corr <- mean(corr_matrix_selected[upper.tri(corr_matrix_selected)])
  message(sprintf("  Correlation matrix: %d × %d", nrow(corr_matrix_selected), ncol(corr_matrix_selected)))
  message(sprintf("  Average pairwise correlation: %.3f", avg_corr))
  message("")

  # Assemble final result
  message("Portfolio setup complete!")
  message("")

  result <- list(
    # Portfolio structure
    symbols = symbols,
    n_stocks = n_stocks,
    weights = beta_result$weights,

    # Beta and hedging
    individual_betas = beta_result$individual_betas,
    portfolio_beta = beta_result$portfolio_beta,
    portfolio_value = portfolio_value,
    hedge_ratio = hedge_ratio,
    hedge_notional = hedge_result$hedge_notional,
    effective_beta = hedge_result$effective_beta,

    # MC inputs
    returns_predictions = selected_returns,
    correlation_matrix = corr_matrix_selected,
    correlation_predictions = correlation_predictions,  # Keep full set for sampling
    tau = tau,

    # Metadata
    selected_stocks = selected_stocks,
    created = Sys.time()
  )

  class(result) <- c("portfolio_setup", "list")

  result
}


#' Print Portfolio Setup Summary
#'
#' @param x portfolio_setup object
#' @param ... Additional arguments (unused)
#'
#' @export
print.portfolio_setup <- function(x, ...) {
  cat("Portfolio Setup for Monte Carlo Simulation\n")
  cat("===========================================\n\n")

  cat(sprintf("Stocks: %d\n", x$n_stocks))
  cat(sprintf("  %s\n", paste(x$symbols, collapse = ", ")))
  cat("\n")

  cat("Weights:\n")
  for (i in seq_along(x$symbols)) {
    cat(sprintf("  %s: %.4f (beta = %.3f)\n",
                x$symbols[i], x$weights[i], x$individual_betas[i]))
  }
  cat("\n")

  cat("Portfolio Metrics:\n")
  cat(sprintf("  Portfolio Value:  $%.0f\n", x$portfolio_value))
  cat(sprintf("  Portfolio Beta:   %.4f\n", x$portfolio_beta))
  cat(sprintf("  Hedge Ratio:      %.2f%%\n", x$hedge_ratio * 100))
  cat(sprintf("  Hedge Notional:   $%.0f\n", x$hedge_notional))
  cat(sprintf("  Effective Beta:   %.4f\n", x$effective_beta))
  cat("\n")

  cat("Correlation Structure:\n")
  cat(sprintf("  Avg Correlation:  %.3f\n",
              mean(x$correlation_matrix[upper.tri(x$correlation_matrix)])))
  cat("\n")

  cat("Monte Carlo Inputs:\n")
  cat(sprintf("  Return predictions: %d obs × %d quantiles\n",
              nrow(x$returns_predictions), length(x$tau)))
  cat(sprintf("  Correlation matrix: %d × %d\n",
              nrow(x$correlation_matrix), ncol(x$correlation_matrix)))
  cat("\n")

  cat(sprintf("Created: %s\n", x$created))

  invisible(x)
}
