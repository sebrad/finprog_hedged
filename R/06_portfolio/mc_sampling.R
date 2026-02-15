#' Monte Carlo Sampling for Portfolio Returns
#'
#' Uses Gaussian Copula to generate correlated return scenarios.
#' Supports sampling with correlation uncertainty.

library(mvtnorm)  # For rmvnorm

#' Sample Scenarios via Gaussian Copula
#'
#' Generates correlated return scenarios using:
#' 1. Sample q_return and q_corr independently (preserve uncertainty)
#' 2. Transform to correlated normals via Gaussian Copula
#' 3. Transform to returns via inverse CDF (quantile predictions)
#'
#' @param returns_predictions data.table with quantile predictions for returns (1 row per stock)
#' @param correlation_matrix Average correlation matrix (n_stocks × n_stocks)
#' @param tau Quantile levels used
#' @param n_scenarios Number of scenarios to generate (default: 10000)
#' @param seed Random seed for reproducibility
#'
#' @return Matrix of return scenarios (n_scenarios × n_stocks)
#' @export
sample_scenarios_copula <- function(returns_predictions,
                                     correlation_matrix,
                                     tau,
                                     n_scenarios = 10000,
                                     seed = NULL) {

  if (!is.null(seed)) set.seed(seed)

  symbols <- returns_predictions$symbol
  n_stocks <- length(symbols)

  message(sprintf("Sampling %d scenarios for %d stocks via Gaussian Copula...",
                  n_scenarios, n_stocks))

  # Validate correlation matrix
  if (!all(rownames(correlation_matrix) == symbols)) {
    stop("Correlation matrix rownames must match symbols")
  }

  if (!all(colnames(correlation_matrix) == symbols)) {
    stop("Correlation matrix colnames must match symbols")
  }

  # Extract quantile predictions (1 row per stock)
  q_cols <- paste0("q_", tau)
  quantile_matrix <- as.matrix(returns_predictions[, q_cols, with = FALSE])
  rownames(quantile_matrix) <- symbols

  # Check for NAs
  if (any(is.na(quantile_matrix))) {
    stop("NA values found in quantile predictions")
  }

  message(sprintf("  Quantile predictions: %d stocks × %d quantiles",
                  nrow(quantile_matrix), ncol(quantile_matrix)))

  # Step 1: Sample correlated normals via MVN(0, Σ_corr)
  message("  Step 1: Sampling correlated normals...")
  Z <- rmvnorm(n = n_scenarios,
               mean = rep(0, n_stocks),
               sigma = correlation_matrix)

  # Step 2: Transform to uniforms via Φ(Z)
  message("  Step 2: Transform to uniforms...")
  U <- pnorm(Z)

  # Step 3: Transform to returns via inverse CDF (quantile interpolation)
  message("  Step 3: Transform to returns via inverse CDF...")
  scenarios <- matrix(NA, nrow = n_scenarios, ncol = n_stocks)
  colnames(scenarios) <- symbols

  for (i in 1:n_stocks) {
    stock_quantiles <- quantile_matrix[i, ]

    # Inverse CDF: For each u in U[,i], find corresponding return
    # Use approx() to interpolate between quantiles
    scenarios[, i] <- approx(
      x = tau,                    # Quantile levels (CDF values)
      y = stock_quantiles,        # Return values
      xout = U[, i],              # Sampled uniform values
      method = "linear",
      rule = 2,                   # Extrapolate beyond range
      ties = mean
    )$y
  }

  message(sprintf("  ✓ Generated %d scenarios for %d stocks", n_scenarios, n_stocks))

  # Add scenario IDs
  rownames(scenarios) <- paste0("scenario_", seq_len(n_scenarios))

  scenarios
}


#' Sample Scenarios with Correlation Uncertainty
#'
#' Generates scenarios by sampling BOTH correlations and returns independently.
#' Preserves uncertainty in correlation structure.
#'
#' For each scenario:
#' 1. Sample correlation matrix (q_corr ~ Uniform)
#' 2. Sample returns via Copula with this correlation
#' 3. Transform to returns via inverse CDF
#'
#' @param returns_predictions data.table with return quantile predictions
#' @param correlation_predictions data.table with pairwise correlation predictions
#' @param tau Quantile levels
#' @param n_scenarios Number of scenarios to generate
#' @param seed Random seed
#'
#' @return Matrix of return scenarios (n_scenarios × n_stocks)
#' @export
sample_scenarios_with_correlation_uncertainty <- function(returns_predictions,
                                                           correlation_predictions,
                                                           tau,
                                                           n_scenarios = 10000,
                                                           seed = NULL) {

  if (!is.null(seed)) set.seed(seed)

  symbols <- returns_predictions$symbol
  n_stocks <- length(symbols)

  message(sprintf("Sampling %d scenarios with correlation uncertainty...", n_scenarios))
  message(sprintf("  Stocks: %d", n_stocks))

  # Prepare return quantiles
  q_cols <- paste0("q_", tau)
  return_quantiles <- as.matrix(returns_predictions[, q_cols, with = FALSE])
  rownames(return_quantiles) <- symbols

  # Initialize output
  scenarios <- matrix(NA, nrow = n_scenarios, ncol = n_stocks)
  colnames(scenarios) <- symbols

  # Progress tracking
  progress_every <- max(1, floor(n_scenarios / 10))

  for (i in 1:n_scenarios) {

    if (i %% progress_every == 0) {
      message(sprintf("  Progress: %d / %d (%.0f%%)", i, n_scenarios, i/n_scenarios*100))
    }

    # Step 1: Sample correlation matrix
    corr_matrix <- sample_correlation_matrix(
      correlation_predictions = correlation_predictions,
      symbols = symbols,
      tau = tau
    )

    # Step 2: Sample via Gaussian Copula
    Z <- mvtnorm::rmvnorm(n = 1, mean = rep(0, n_stocks), sigma = corr_matrix)
    U <- pnorm(Z)  # Transform to uniforms

    # Step 3: Transform to returns via inverse CDF
    for (j in 1:n_stocks) {
      scenarios[i, j] <- approx(
        x = tau,
        y = return_quantiles[j, ],
        xout = U[j],
        method = "linear",
        rule = 2,
        ties = mean
      )$y
    }
  }

  message(sprintf("  ✓ Generated %d scenarios", n_scenarios))

  rownames(scenarios) <- paste0("scenario_", seq_len(n_scenarios))
  scenarios
}


#' Sample Single Correlation Matrix
#'
#' Samples one correlation matrix by:
#' 1. Sampling q_corr ~ Uniform for each pair
#' 2. Transforming via inverse CDF to get correlation values
#' 3. Building correlation matrix
#'
#' @param correlation_predictions data.table with pairwise correlations
#' @param symbols Stock symbols to include
#' @param tau Quantile levels
#'
#' @return Correlation matrix (n_stocks × n_stocks)
#' @export
sample_correlation_matrix <- function(correlation_predictions, symbols, tau) {

  n_stocks <- length(symbols)
  corr_matrix <- diag(n_stocks)
  rownames(corr_matrix) <- symbols
  colnames(corr_matrix) <- symbols

  q_cols <- paste0("q_", tau)

  # For each pair, sample correlation
  for (i in 1:(n_stocks - 1)) {
    for (j in (i + 1):n_stocks) {

      stock_a_val <- symbols[i]
      stock_b_val <- symbols[j]

      # Find this pair in predictions
      pair_data <- correlation_predictions[
        (stock_a == stock_a_val & stock_b == stock_b_val) |
        (stock_a == stock_b_val & stock_b == stock_a_val)
      ]

      if (nrow(pair_data) > 0) {
        # Sample q_corr ~ Uniform(0,1)
        q_corr <- runif(1)

        # Get quantile predictions
        corr_quantiles <- unlist(pair_data[1, q_cols, with = FALSE])

        # Transform via inverse CDF
        corr_value <- approx(
          x = tau,
          y = corr_quantiles,
          xout = q_corr,
          method = "linear",
          rule = 2,
          ties = mean
        )$y

        # Ensure valid correlation [-1, 1]
        corr_value <- max(-1, min(1, corr_value))

        # Fill symmetric matrix
        corr_matrix[i, j] <- corr_value
        corr_matrix[j, i] <- corr_value

      } else {
        # Pair not found - assume 0 correlation
        corr_matrix[i, j] <- 0
        corr_matrix[j, i] <- 0
      }
    }
  }

  # Ensure positive definite (may be violated due to sampling)
  # Use fast eigenvalue clamping (much faster than nearPD)
  corr_matrix <- ensure_positive_definite_fast(corr_matrix, symbols)

  corr_matrix
}


#' Check if Matrix is Positive Definite
#'
#' @param mat Matrix to check
#' @return TRUE if positive definite
#' @export
is_positive_definite <- function(mat) {
  eigenvalues <- eigen(mat, symmetric = TRUE, only.values = TRUE)$values
  all(eigenvalues > 1e-8)
}


#' Ensure Positive Definite via Eigenvalue Clamping (Fast!)
#'
#' Forces a correlation matrix to be positive definite by clamping eigenvalues.
#' Much faster than nearPD (~100x speedup).
#'
#' @param corr_matrix Correlation matrix (may be non-PD)
#' @param symbols Stock symbols (for rownames/colnames)
#' @param min_eigenvalue Minimum eigenvalue threshold (default: 1e-6)
#'
#' @return Positive definite correlation matrix
#' @export
ensure_positive_definite_fast <- function(corr_matrix,
                                          symbols,
                                          min_eigenvalue = 1e-6) {

  # Eigen decomposition
  eigen_decomp <- eigen(corr_matrix, symmetric = TRUE)

  # Check if already PD (no correction needed)
  if (all(eigen_decomp$values > min_eigenvalue)) {
    return(corr_matrix)  # Fast path: already PD
  }

  # Clamp eigenvalues to minimum threshold
  eigenvalues <- pmax(eigen_decomp$values, min_eigenvalue)

  # Reconstruct matrix: Σ = Q Λ Q'
  Q <- eigen_decomp$vectors
  corr_fixed <- Q %*% diag(eigenvalues) %*% t(Q)

  # Re-scale to correlation matrix (diagonal = 1)
  D <- diag(1 / sqrt(diag(corr_fixed)))
  corr_matrix <- D %*% corr_fixed %*% D

  # Restore dimnames
  rownames(corr_matrix) <- symbols
  colnames(corr_matrix) <- symbols

  return(corr_matrix)
}



#' Calculate Portfolio Returns from Scenarios
#'
#' Aggregates individual stock returns to portfolio returns using weights.
#' Uses correct log return aggregation: r_p = log(Σ w_i × exp(r_i))
#'
#' @param scenarios Matrix of return scenarios (n_scenarios × n_stocks)
#' @param weights Named vector of portfolio weights (must sum to 1)
#'
#' @return Vector of portfolio returns (length n_scenarios)
#' @export
calc_portfolio_returns <- function(scenarios, weights) {

  symbols <- colnames(scenarios)

  # Check weights match symbols
  if (!all(names(weights) %in% symbols)) {
    stop("Weight names must match scenario column names")
  }

  # Align weights with scenario columns
  w <- weights[symbols]

  # Portfolio returns: r_p = log(Σ w_i × exp(r_i))
  # = log(exp(scenarios) %*% w)
  portfolio_returns <- log(exp(scenarios) %*% w)

  as.numeric(portfolio_returns)
}


#' Summary Statistics for Scenarios
#'
#' @param scenarios Matrix of return scenarios
#' @param weights Portfolio weights (optional, for portfolio-level stats)
#'
#' @return List with summary statistics
#' @export
summarize_scenarios <- function(scenarios, weights = NULL) {

  n_scenarios <- nrow(scenarios)
  n_stocks <- ncol(scenarios)

  # Stock-level statistics
  stock_stats <- data.table::data.table(
    symbol = colnames(scenarios),
    mean = colMeans(scenarios),
    sd = apply(scenarios, 2, sd),
    q05 = apply(scenarios, 2, quantile, probs = 0.05),
    q50 = apply(scenarios, 2, quantile, probs = 0.50),
    q95 = apply(scenarios, 2, quantile, probs = 0.95)
  )

  result <- list(
    n_scenarios = n_scenarios,
    n_stocks = n_stocks,
    stock_stats = stock_stats
  )

  # Portfolio-level statistics (if weights provided)
  if (!is.null(weights)) {
    portfolio_returns <- calc_portfolio_returns(scenarios, weights)

    result$portfolio_stats <- list(
      mean = mean(portfolio_returns),
      sd = sd(portfolio_returns),
      q05 = quantile(portfolio_returns, 0.05),
      q50 = quantile(portfolio_returns, 0.50),
      q95 = quantile(portfolio_returns, 0.95),
      p_positive = mean(portfolio_returns > 0)
    )
  }

  result
}


#' Sample Scenarios with Correlation Tracking
#'
#' Enhanced version that tracks sampled correlations for validation.
#' Returns both scenarios and sampled correlation matrices.
#'
#' @param returns_predictions data.table with return quantile predictions
#' @param correlation_predictions data.table with pairwise correlation predictions
#' @param tau Quantile levels
#' @param n_scenarios Number of scenarios to generate
#' @param seed Random seed
#' @param track_correlations If TRUE, save all sampled correlations (uses more memory)
#'
#' @return List with scenarios, sampled_correlations, and clamping_stats
#' @export
sample_scenarios_with_tracking <- function(returns_predictions,
                                           correlation_predictions,
                                           tau,
                                           n_scenarios = 10000,
                                           seed = NULL,
                                           track_correlations = TRUE) {

  if (!is.null(seed)) set.seed(seed)

  symbols <- returns_predictions$symbol
  n_stocks <- length(symbols)
  n_pairs <- n_stocks * (n_stocks - 1) / 2

  message(sprintf("Sampling %d scenarios with correlation tracking...", n_scenarios))

  # Prepare return quantiles
  q_cols <- paste0("q_", tau)
  return_quantiles <- as.matrix(returns_predictions[, q_cols, with = FALSE])
  rownames(return_quantiles) <- symbols

  # Initialize output
  scenarios <- matrix(NA, nrow = n_scenarios, ncol = n_stocks)
  colnames(scenarios) <- symbols

  # Tracking structures
  if (track_correlations) {
    # Store all sampled correlations (n_scenarios × n_pairs)
    sampled_corrs <- matrix(NA, nrow = n_scenarios, ncol = n_pairs)

    # Pair names for reference
    pair_names <- character(n_pairs)
    pair_idx <- 1
    for (i in 1:(n_stocks-1)) {
      for (j in (i+1):n_stocks) {
        pair_names[pair_idx] <- paste(symbols[i], symbols[j], sep = "-")
        pair_idx <- pair_idx + 1
      }
    }
    colnames(sampled_corrs) <- pair_names
  }

  # Clamping statistics
  n_clamped <- 0
  min_eigenvalues <- numeric(n_scenarios)

  # Progress tracking
  progress_every <- max(1, floor(n_scenarios / 10))

  for (i in 1:n_scenarios) {

    if (i %% progress_every == 0) {
      message(sprintf("  Progress: %d / %d (%.0f%%), Clamped: %d (%.1f%%)",
                      i, n_scenarios, i/n_scenarios*100, n_clamped, n_clamped/i*100))
    }

    # Step 1: Sample correlation matrix
    corr_result <- sample_correlation_matrix_with_info(
      correlation_predictions = correlation_predictions,
      symbols = symbols,
      tau = tau
    )

    corr_matrix <- corr_result$corr_matrix
    min_eigenvalues[i] <- corr_result$min_eigenvalue

    if (corr_result$was_clamped) {
      n_clamped <- n_clamped + 1
    }

    # Track sampled correlations (before clamping)
    if (track_correlations) {
      pair_idx <- 1
      for (ii in 1:(n_stocks-1)) {
        for (jj in (ii+1):n_stocks) {
          sampled_corrs[i, pair_idx] <- corr_result$sampled_values[ii, jj]
          pair_idx <- pair_idx + 1
        }
      }
    }

    # Step 2: Sample via Gaussian Copula
    Z <- mvtnorm::rmvnorm(n = 1, mean = rep(0, n_stocks), sigma = corr_matrix)
    U <- pnorm(Z)  # Transform to uniforms

    # Step 3: Transform to returns via inverse CDF
    for (j in 1:n_stocks) {
      scenarios[i, j] <- approx(
        x = tau,
        y = return_quantiles[j, ],
        xout = U[j],
        method = "linear",
        rule = 2,
        ties = mean
      )$y
    }
  }

  message(sprintf("  ✓ Generated %d scenarios", n_scenarios))
  message(sprintf("  ✓ Clamping applied: %d / %d scenarios (%.1f%%)",
                  n_clamped, n_scenarios, n_clamped/n_scenarios*100))

  rownames(scenarios) <- paste0("scenario_", seq_len(n_scenarios))

  result <- list(
    scenarios = scenarios,
    clamping_stats = list(
      n_scenarios = n_scenarios,
      n_clamped = n_clamped,
      clamping_rate = n_clamped / n_scenarios,
      min_eigenvalues = min_eigenvalues,
      avg_min_eigenvalue = mean(min_eigenvalues)
    )
  )

  if (track_correlations) {
    result$sampled_correlations <- sampled_corrs
  }

  result
}


#' Sample Correlation Matrix with Info
#'
#' Internal function that returns both correlation matrix and diagnostic info.
#'
#' @return List with corr_matrix, sampled_values, min_eigenvalue, was_clamped
#' @keywords internal
sample_correlation_matrix_with_info <- function(correlation_predictions, symbols, tau) {

  n_stocks <- length(symbols)
  corr_matrix <- diag(n_stocks)
  rownames(corr_matrix) <- colnames(corr_matrix) <- symbols
  q_cols <- paste0("q_", tau)

  # For each pair, sample correlation
  for (i in 1:(n_stocks - 1)) {
    for (j in (i + 1):n_stocks) {

      stock_a_val <- symbols[i]
      stock_b_val <- symbols[j]

      # Find this pair in predictions
      pair_data <- correlation_predictions[
        (stock_a == stock_a_val & stock_b == stock_b_val) |
        (stock_a == stock_b_val & stock_b == stock_a_val)
      ]

      if (nrow(pair_data) > 0) {
        # Sample q_corr ~ Uniform(0,1)
        q_corr <- runif(1)

        # Get quantile predictions
        corr_quantiles <- unlist(pair_data[1, q_cols, with = FALSE])

        # Transform via inverse CDF
        corr_value <- approx(
          x = tau,
          y = corr_quantiles,
          xout = q_corr,
          method = "linear",
          rule = 2,
          ties = mean
        )$y

        # Ensure valid correlation [-1, 1]
        corr_value <- max(-1, min(1, corr_value))

        # Fill symmetric matrix
        corr_matrix[i, j] <- corr_value
        corr_matrix[j, i] <- corr_value

      } else {
        # Pair not found - assume 0 correlation
        corr_matrix[i, j] <- 0
        corr_matrix[j, i] <- 0
      }
    }
  }

  # Store sampled values (before clamping)
  sampled_values <- corr_matrix

  # Check eigenvalues
  eigenvalues <- eigen(corr_matrix, symmetric = TRUE, only.values = TRUE)$values
  min_eigenvalue <- min(eigenvalues)
  was_clamped <- (min_eigenvalue < 1e-6)

  # Apply clamping if needed
  corr_matrix <- ensure_positive_definite_fast(corr_matrix, symbols)

  list(
    corr_matrix = corr_matrix,
    sampled_values = sampled_values,
    min_eigenvalue = min_eigenvalue,
    was_clamped = was_clamped
  )
}


#' Validate Sampled Correlations vs Predictions
#'
#' Compares empirical distribution of sampled correlations to predicted quantiles.
#' Performs statistical tests and creates diagnostic plots.
#'
#' @param sampled_correlations Matrix (n_scenarios × n_pairs) of sampled correlations
#' @param correlation_predictions data.table with quantile predictions
#' @param tau Quantile levels
#' @param symbols Stock symbols
#' @param plot_dir Directory to save plots (optional)
#' @param max_plots Maximum number of Q-Q plots to generate (default: 10)
#'
#' @return data.table with validation results per pair
#' @export
validate_sampled_distributions <- function(sampled_correlations,
                                           correlation_predictions,
                                           tau,
                                           symbols,
                                           plot_dir = NULL,
                                           max_plots = 10) {

  message("Validating sampled correlations vs predictions...")

  n_pairs <- ncol(sampled_correlations)
  pair_names <- colnames(sampled_correlations)
  q_cols <- paste0("q_", tau)

  # Results storage
  validation_results <- data.table::data.table(
    pair = pair_names,
    mean_predicted = numeric(n_pairs),
    mean_empirical = numeric(n_pairs),
    sd_predicted = numeric(n_pairs),
    sd_empirical = numeric(n_pairs),
    mad_quantiles = numeric(n_pairs),  # Mean Absolute Deviation
    ks_statistic = numeric(n_pairs),
    ks_pvalue = numeric(n_pairs)
  )

  # Create plot directory if needed
  if (!is.null(plot_dir)) {
    dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)
  }

  for (i in 1:n_pairs) {

    pair_name <- pair_names[i]
    sampled <- sampled_correlations[, i]

    # Parse stock names
    stocks <- strsplit(pair_name, "-")[[1]]
    stock_a_val <- stocks[1]
    stock_b_val <- stocks[2]

    # Get predicted quantiles
    pair_data <- correlation_predictions[
      (stock_a == stock_a_val & stock_b == stock_b_val) |
      (stock_a == stock_b_val & stock_b == stock_a_val)
    ]

    if (nrow(pair_data) == 0) {
      message(sprintf("  ⚠ Pair %s not found in predictions, skipping", pair_name))
      next
    }

    predicted_quantiles <- as.numeric(pair_data[1, q_cols, with = FALSE])

    # Calculate empirical quantiles
    empirical_quantiles <- quantile(sampled, probs = tau, names = FALSE)

    # Mean and SD
    mean_pred <- mean(predicted_quantiles)
    mean_emp <- mean(sampled)
    sd_pred <- sd(predicted_quantiles)
    sd_emp <- sd(sampled)

    # Mean Absolute Deviation between quantiles
    mad <- mean(abs(empirical_quantiles - predicted_quantiles))

    # Kolmogorov-Smirnov Test
    # Create empirical CDF function from predictions
    predicted_cdf <- approxfun(
      x = predicted_quantiles,
      y = tau,
      method = "linear",
      rule = 2,
      ties = mean
    )

    ks_result <- suppressWarnings(
      ks.test(sampled, predicted_cdf)
    )

    # Store results
    validation_results[i, `:=`(
      mean_predicted = mean_pred,
      mean_empirical = mean_emp,
      sd_predicted = sd_pred,
      sd_empirical = sd_emp,
      mad_quantiles = mad,
      ks_statistic = ks_result$statistic,
      ks_pvalue = ks_result$p.value
    )]

    # Q-Q Plot (for first max_plots pairs or significant deviations)
    if (!is.null(plot_dir) && (i <= max_plots || ks_result$p.value < 0.01)) {

      png(file.path(plot_dir, sprintf("qq_plot_%s.png", pair_name)),
          width = 800, height = 800, res = 120)

      plot(predicted_quantiles, empirical_quantiles,
           main = sprintf("Q-Q Plot: %s\nKS p-value: %.4f, MAD: %.4f",
                          pair_name, ks_result$p.value, mad),
           xlab = "Predicted Quantiles",
           ylab = "Empirical Quantiles (Sampled)",
           pch = 19, col = "blue")

      abline(0, 1, col = "red", lwd = 2, lty = 2)
      grid()

      dev.off()
    }
  }

  message(sprintf("  ✓ Validated %d pairs", n_pairs))
  message(sprintf("  ✓ Mean MAD: %.4f", mean(validation_results$mad_quantiles, na.rm = TRUE)))
  message(sprintf("  ✓ Pairs with KS p-value < 0.05: %d / %d (%.1f%%)",
                  sum(validation_results$ks_pvalue < 0.05, na.rm = TRUE),
                  n_pairs,
                  sum(validation_results$ks_pvalue < 0.05, na.rm = TRUE) / n_pairs * 100))

  if (!is.null(plot_dir)) {
    message(sprintf("  ✓ Q-Q plots saved to: %s", plot_dir))
  }

  validation_results[]
}
