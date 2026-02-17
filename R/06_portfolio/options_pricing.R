#' Options Pricing (Black-Scholes)
#'
#' Black-Scholes option pricing with market markup.

#' Black-Scholes Option Pricing
#'
#' Calculates theoretical option prices using Black-Scholes formula.
#'
#' @param S0 Current underlying price (portfolio value)
#' @param K Strike price
#' @param r Risk-free rate (annualized)
#' @param sigma Volatility (annualized)
#' @param t Time to maturity (in years)
#' @param type Option type: "call" or "put"
#'
#' @return Option price
#' @export
black_scholes <- function(S0, K, r, sigma, t, type = "call") {

  if (t <= 0) {
    # At expiration: intrinsic value only
    if (type == "call") {
      return(max(S0 - K, 0))
    } else {
      return(max(K - S0, 0))
    }
  }

  # Calculate d1 and d2
  d1 <- (log(S0 / K) + (r + sigma^2 / 2) * t) / (sigma * sqrt(t))
  d2 <- d1 - sigma * sqrt(t)

  # Calculate option price
  if (type == "call") {
    price <- S0 * pnorm(d1) - K * exp(-r * t) * pnorm(d2)
  } else if (type == "put") {
    price <- K * exp(-r * t) * pnorm(-d2) - S0 * pnorm(-d1)
  } else {
    stop("type must be 'call' or 'put'")
  }

  price
}


#' Price Options with Market Markup
#'
#' Applies markup to theoretical Black-Scholes price to simulate market conditions.
#'
#' @param S0 Current underlying price
#' @param K Strike price
#' @param r Risk-free rate (annualized)
#' @param sigma Volatility (annualized)
#' @param t Time to maturity (in years)
#' @param type Option type: "call" or "put"
#' @param markup Markup factor (default: 1.07 = 7% above BS price)
#'
#' @return List with theoretical_price and market_price
#' @export
price_option_with_markup <- function(S0, K, r, sigma, t, type = "call", markup = 1.07) {

  theoretical_price <- black_scholes(S0, K, r, sigma, t, type)
  market_price <- theoretical_price * markup

  list(
    theoretical_price = theoretical_price,
    market_price = market_price,
    markup = markup
  )
}


#' Generate Option Price Grid
#'
#' Prices options across multiple strikes and maturities.
#'
#' @param S0 Current underlying price (portfolio value)
#' @param r Risk-free rate (annualized)
#' @param sigma Volatility (annualized)
#' @param strike_pcts Vector of strike prices as % of S0 (e.g., c(0.90, 0.95, 1.00, 1.05, 1.10))
#' @param maturities_days Vector of maturities in days (e.g., c(21, 30, 60))
#' @param type Option type: "call" or "put"
#' @param markup Markup factor (default: 1.07)
#'
#' @return data.table with option prices
#' @export
generate_option_price_grid <- function(S0,
                                        r,
                                        sigma,
                                        strike_pcts = c(0.90, 0.95, 1.00, 1.05, 1.10),
                                        maturities_days = c(21, 30, 60),
                                        type = "call",
                                        markup = 1.07) {

  # Convert maturities to years
  maturities_years <- maturities_days / 365

  # Create grid
  grid <- expand.grid(
    strike_pct = strike_pcts,
    maturity_days = maturities_days,
    stringsAsFactors = FALSE
  )

  grid$maturity_years <- grid$maturity_days / 365
  grid$K <- S0 * grid$strike_pct
  grid$moneyness <- ifelse(grid$strike_pct < 1, "ITM",
                           ifelse(grid$strike_pct > 1, "OTM", "ATM"))

  # Price each option
  results <- lapply(seq_len(nrow(grid)), function(i) {
    price_result <- price_option_with_markup(
      S0 = S0,
      K = grid$K[i],
      r = r,
      sigma = sigma,
      t = grid$maturity_years[i],
      type = type,
      markup = markup
    )

    data.table::data.table(
      strike_pct = grid$strike_pct[i],
      K = grid$K[i],
      maturity_days = grid$maturity_days[i],
      maturity_years = grid$maturity_years[i],
      moneyness = grid$moneyness[i],
      theoretical_price = price_result$theoretical_price,
      market_price = price_result$market_price,
      price_pct_S0 = price_result$market_price / S0 * 100
    )
  })

  data.table::rbindlist(results)
}


#' Calculate Implied Breakeven
#'
#' Calculates the return needed to break even after buying an option.
#'
#' @param S0 Current underlying price
#' @param K Strike price
#' @param option_price Option premium paid
#' @param type Option type: "call" or "put"
#'
#' @return Breakeven price and breakeven return (%)
#' @export
calc_breakeven <- function(S0, K, option_price, type = "call") {

  if (type == "call") {
    # Call breakeven: K + premium
    breakeven_price <- K + option_price
    breakeven_return <- (breakeven_price - S0) / S0
  } else if (type == "put") {
    # Put breakeven: K - premium
    breakeven_price <- K - option_price
    breakeven_return <- (breakeven_price - S0) / S0
  } else {
    stop("type must be 'call' or 'put'")
  }

  list(
    breakeven_price = breakeven_price,
    breakeven_return = breakeven_return
  )
}


#' Summarize Option Pricing Grid
#'
#' Adds breakeven analysis to option price grid.
#'
#' @param price_grid data.table from generate_option_price_grid()
#' @param S0 Current underlying price
#' @param type Option type
#'
#' @return Enhanced price grid with breakeven columns
#' @export
summarize_option_grid <- function(price_grid, S0, type = "call") {

  # Calculate breakeven for each option
  if (type == "call") {
    price_grid[, breakeven_price := K + market_price]
  } else {
    price_grid[, breakeven_price := K - market_price]
  }

  price_grid[, breakeven_return_pct := (breakeven_price - S0) / S0 * 100]

  # Add cost as % of portfolio
  price_grid[, cost_pct_S0 := market_price / S0 * 100]

  price_grid[]
}


#' Calculate Option Payoff at Expiration
#'
#' @param S_final Final underlying price (vector)
#' @param K Strike price
#' @param premium Option premium paid
#' @param type "call" or "put"
#' @param n_contracts Number of contracts (default: 1)
#'
#' @return Net payoff (profit/loss) per contract
#' @export
calc_option_payoff <- function(S_final, K, premium, type = "call", n_contracts = 1) {

  # Intrinsic value at expiration
  if (type == "call") {
    intrinsic <- pmax(S_final - K, 0)
  } else if (type == "put") {
    intrinsic <- pmax(K - S_final, 0)
  } else {
    stop("type must be 'call' or 'put'")
  }

  # Net payoff = intrinsic value - premium paid
  payoff <- (intrinsic - premium) * n_contracts

  return(payoff)
}


#' Calculate Multi-Option Portfolio Payoff
#'
#' @param scenario_prices Named vector or matrix of final prices per asset
#' @param options_list List of option specifications (each with: asset, K, premium, type, n_contracts)
#'
#' @return Total portfolio payoff
#' @export
calc_portfolio_payoff <- function(scenario_prices, options_list) {

  total_payoff <- 0
  total_cost <- 0

  for (opt in options_list) {
    # Get final price for this asset
    S_final <- scenario_prices[[opt$asset]]

    # Calculate payoff
    payoff <- calc_option_payoff(
      S_final = S_final,
      K = opt$K,
      premium = opt$premium,
      type = opt$type,
      n_contracts = opt$n_contracts
    )

    total_payoff <- total_payoff + payoff
    total_cost <- total_cost + opt$premium * opt$n_contracts
  }

  list(
    total_payoff = total_payoff,
    total_cost = total_cost,
    net_pnl = total_payoff,
    return_pct = (total_payoff / total_cost) * 100
  )
}
