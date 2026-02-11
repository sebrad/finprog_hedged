#' @title Global Constants
#' @description
#' Central location for all project constants
#' @name constants
NULL

# === DAX Configuration ===

#' DAX index ticker symbol
#' @export
DAX_TICKER <- "^GDAXI"

#' Number of DAX constituents
#' @export
DAX_N_STOCKS <- 40

# === Data Configuration ===

#' Data start date
#' @export
DATA_START_DATE <- as.Date("2005-01-01")

#' Trading days per year
#' @export
TRADING_DAYS_PER_YEAR <- 252

#' Months per year
#' @export
MONTHS_PER_YEAR <- 12

# === Model Configuration ===

#' Forecast horizon in months
#' @export
FORECAST_HORIZON_MONTHS <- 1

#' Forecast horizon in trading days
#' @export
FORECAST_HORIZON_DAYS <- 21

#' Default quantile levels (69 quantiles with tail focus)
#' @export
DEFAULT_TAU <- c(
  seq(0.001, 0.01, by = 0.001),   # 10 in left tail
  seq(0.02, 0.98, by = 0.02),     # 49 in middle
  seq(0.99, 0.999, by = 0.001)    # 10 in right tail
)

# === Feature Configuration ===

#' Default rolling windows for technical indicators
#' @export
TECHNICAL_WINDOWS <- c(5, 10, 21, 63, 126)

#' Default windows for liquidity features
#' @export
LIQUIDITY_WINDOWS <- c(5, 21, 63)

#' Default windows for acceleration features
#' @export
ACCELERATION_WINDOWS <- c(5, 10, 21)

#' Exponential decay factor for acceleration
#' @export
ACCELERATION_DECAY <- 0.94

# === Portfolio Configuration ===

#' Number of stocks in portfolio
#' @export
PORTFOLIO_N_STOCKS <- 10

#' Transaction cost per trade (EUR)
#' @export
TRANSACTION_COST <- 5

#' Capital gains tax rate
#' @export
TAX_RATE <- 0.275

# === Backtesting Configuration ===

#' Training window in years
#' @export
BACKTEST_TRAIN_YEARS <- 5

#' Test window in months
#' @export
BACKTEST_TEST_MONTHS <- 1

#' Rebalancing frequency
#' @export
BACKTEST_REBALANCE <- "monthly"

# === Evaluation Configuration ===

#' Calibration quantiles to check
#' @export
CALIBRATION_QUANTILES <- c(0.05, 0.25, 0.5, 0.75, 0.95)

#' Confidence levels for intervals
#' @export
CONFIDENCE_LEVELS <- c(0.50, 0.90, 0.95)

# === Database Configuration ===

#' Experiment database path
#' @export
DB_EXPERIMENTS <- "output/experiments.sqlite"

#' Backtest database path
#' @export
DB_BACKTEST <- "output/backtest.sqlite"
