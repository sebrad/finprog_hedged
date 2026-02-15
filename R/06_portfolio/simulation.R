#' Portfolio Simulation with Options
#'
#' Simulates portfolio + option strategy across scenarios.

#' Calculate Option Payoff at Expiration
#'
#' Computes option payoff for each scenario.
#'
#' @param S0 Initial portfolio value
#' @param portfolio_returns Vector of portfolio returns (scenarios)
#' @param K Strike price
#' @param option_premium Premium paid for option
#' @param type Option type: "call" or "put"
#'
#' @return data.table with scenario-level results
#' @export
calc_option_payoff <- function(S0, portfolio_returns, K, option_premium, type = "call") {

  n_scenarios <- length(portfolio_returns)

  # Calculate final portfolio value for each scenario
  # S_final = S0 * exp(r_portfolio)
  S_final <- S0 * exp(portfolio_returns)

  # Calculate option payoff at expiration (before premium)
  if (type == "call") {
    intrinsic_value <- pmax(S_final - K, 0)
  } else if (type == "put") {
    intrinsic_value <- pmax(K - S_final, 0)
  } else {
    stop("type must be 'call' or 'put'")
  }

  # Net option payoff (payoff - premium paid upfront)
  option_payoff <- intrinsic_value - option_premium

  data.table::data.table(
    scenario_id = seq_len(n_scenarios),
    portfolio_return = portfolio_returns,
    S_final = S_final,
    intrinsic_value = intrinsic_value,
    option_payoff = option_payoff
  )
}


#' Run Single Simulation
#'
#' Simulates portfolio + option strategy and compares to portfolio-only.
#'
#' @param S0 Initial portfolio value
#' @param portfolio_returns Vector of portfolio returns
#' @param option Option specification (strike_pct, maturity_days, market_price)
#' @param option_type Option type: "call" or "put"
#'
#' @return List with simulation results
#' @export
run_single_simulation <- function(S0, portfolio_returns, option, option_type = "call") {

  n_scenarios <- length(portfolio_returns)

  message(sprintf("Running simulation: %d scenarios", n_scenarios))
  message(sprintf("  Portfolio value: $%.0f", S0))
  message(sprintf("  Option: %s %.0f%% strike, %d days, $%.2f premium",
                  option_type, option$strike_pct * 100, option$maturity_days, option$market_price))

  # Calculate option payoffs
  option_results <- calc_option_payoff(
    S0 = S0,
    portfolio_returns = portfolio_returns,
    K = option$K,
    option_premium = option$market_price,
    type = option_type
  )

  # Portfolio-only P&L
  portfolio_only_pnl <- option_results$S_final - S0

  # Portfolio + Option P&L
  combined_pnl <- portfolio_only_pnl + option_results$option_payoff

  # Combine results
  results <- data.table::copy(option_results)
  results[, portfolio_only_pnl := portfolio_only_pnl]
  results[, combined_pnl := combined_pnl]

  # Summary statistics
  stats_portfolio <- list(
    mean = mean(portfolio_only_pnl),
    sd = sd(portfolio_only_pnl),
    q05 = quantile(portfolio_only_pnl, 0.05),
    q50 = quantile(portfolio_only_pnl, 0.50),
    q95 = quantile(portfolio_only_pnl, 0.95),
    p_positive = mean(portfolio_only_pnl > 0),
    sharpe = mean(portfolio_only_pnl) / sd(portfolio_only_pnl)
  )

  stats_combined <- list(
    mean = mean(combined_pnl),
    sd = sd(combined_pnl),
    q05 = quantile(combined_pnl, 0.05),
    q50 = quantile(combined_pnl, 0.50),
    q95 = quantile(combined_pnl, 0.95),
    p_positive = mean(combined_pnl > 0),
    sharpe = mean(combined_pnl) / sd(combined_pnl)
  )

  stats_option <- list(
    mean_payoff = mean(option_results$option_payoff),
    sd_payoff = sd(option_results$option_payoff),
    p_itm = mean(option_results$intrinsic_value > 0),
    avg_itm_payoff = mean(option_results$intrinsic_value[option_results$intrinsic_value > 0])
  )

  message(sprintf("  Portfolio-only mean P&L: $%.2f (Sharpe: %.3f)",
                  stats_portfolio$mean, stats_portfolio$sharpe))
  message(sprintf("  Combined mean P&L:       $%.2f (Sharpe: %.3f)",
                  stats_combined$mean, stats_combined$sharpe))
  message(sprintf("  Option avg payoff:       $%.2f (P(ITM): %.1f%%)",
                  stats_option$mean_payoff, stats_option$p_itm * 100))

  list(
    results = results,
    stats_portfolio = stats_portfolio,
    stats_combined = stats_combined,
    stats_option = stats_option,
    option = option,
    S0 = S0,
    n_scenarios = n_scenarios
  )
}


#' Compare Strategies
#'
#' Compares portfolio-only vs. portfolio+option side-by-side.
#'
#' @param simulation Simulation results from run_single_simulation()
#'
#' @return data.table with comparison
#' @export
compare_strategies <- function(simulation) {

  comparison <- data.table::data.table(
    Metric = c(
      "Mean P&L ($)",
      "Std Dev ($)",
      "Sharpe Ratio",
      "5th Percentile ($)",
      "Median ($)",
      "95th Percentile ($)",
      "P(Profit) (%)"
    ),
    `Portfolio Only` = c(
      simulation$stats_portfolio$mean,
      simulation$stats_portfolio$sd,
      simulation$stats_portfolio$sharpe,
      simulation$stats_portfolio$q05,
      simulation$stats_portfolio$q50,
      simulation$stats_portfolio$q95,
      simulation$stats_portfolio$p_positive * 100
    ),
    `Portfolio + Option` = c(
      simulation$stats_combined$mean,
      simulation$stats_combined$sd,
      simulation$stats_combined$sharpe,
      simulation$stats_combined$q05,
      simulation$stats_combined$q50,
      simulation$stats_combined$q95,
      simulation$stats_combined$p_positive * 100
    )
  )

  comparison[, Difference := `Portfolio + Option` - `Portfolio Only`]

  comparison[]
}


#' Calculate Risk Metrics
#'
#' Computes VaR and CVaR at specified confidence levels.
#'
#' @param pnl Vector of P&L values
#' @param confidence Confidence level (default: 0.95)
#'
#' @return List with VaR and CVaR
#' @export
calc_risk_metrics <- function(pnl, confidence = 0.95) {

  alpha <- 1 - confidence

  # VaR: Value at Risk (quantile at alpha)
  var <- quantile(pnl, alpha)

  # CVaR: Conditional VaR (expected loss below VaR)
  cvar <- mean(pnl[pnl <= var])

  list(
    var = as.numeric(var),
    cvar = as.numeric(cvar),
    confidence = confidence
  )
}
