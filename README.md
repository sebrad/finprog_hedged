# finprog_hedged

**Quantile-Based Portfolio Optimization with Hedged Returns**

---

## Overview

Multi-stock quantile regression framework for DAX stocks with:

- **Beta-hedging** against DAX index to isolate alpha
- **Quantile regression** (50+ quantiles) for full distribution forecasts
- **Multiple models**: Linear, Random Forest, XGBoost
- **Portfolio optimization** with options (Puts for hedging, Calls for stocks)
- **Walk-forward backtesting** with transaction costs (5€) and taxes (27.5%)

---

## Architecture

```
Data (DAX stocks since 2005)
  ↓
Beta-Hedging (isolate alpha)
  ↓
Feature Engineering (Technical, Liquidity, Acceleration, Splines)
  ↓
Quantile Regression (Returns, Volatility, Correlation)
  ↓
Distribution Statistics (Mean, Var, Sharpe from quantiles via Trapezoid)
  ↓
Stock Selection (Top 10 uncorrelated, high Sharpe)
  ↓
Portfolio Optimization (Options-based, Black-Scholes)
  ↓
Backtesting (5 years training, 1 month test, monthly rebalance)
  ↓
Trade Recommendations
```

---

## Installation

```r
# Development version
devtools::install_local("path/to/finprog_hedged")

# Or load in development
devtools::load_all()
```

---

## Quick Start

```r
library(finprog.hedged)

# 1. Download DAX data
stocks <- get_dax_constituents()
data <- download_dax_data(stocks, from = "2005-01-01")

# 2. Prepare panel & hedge
data_panel <- prepare_panel(data)
data_hedged <- compute_hedged_returns(data_panel)

# 3. Compute features
data_features <- compute_all_features(data_hedged)

# 4. Train quantile models
tau <- c(seq(0.001, 0.01, by = 0.001),
         seq(0.02, 0.98, by = 0.02),
         seq(0.99, 0.999, by = 0.001))

model <- train_quantile_model(
  data = data_features,
  target = "hedged_returns",
  tau = tau,
  model_type = "xgboost"
)

# 5. Evaluate
metrics <- evaluate_quantile_forecast(model, test_data, tau)

# 6. Extract distribution statistics
stats <- distribution_stats(tau, quantile_forecasts)
```

---

## Project Structure

```
finprog_hedged/
├── R/
│   ├── 00_utils/          # Helpers, constants
│   ├── 01_data/           # Download, prepare, hedge
│   ├── 02_features/       # Technical, liquidity, acceleration
│   ├── 03_targets/        # Returns, volatility, correlation
│   ├── 04_models/         # Quantile regression (lm, ranger, xgboost)
│   ├── 05_evaluation/     # CRPS, Pinball, Calibration, Trapezoid stats
│   ├── 06_portfolio/      # Selection, Black-Scholes, Optimization
│   ├── 07_backtest/       # Walk-forward, costs, performance
│   ├── 08_experiment/     # Database, config, search
│   └── 09_deployment/     # Pipeline, monitoring, reporting
│
├── inst/scripts/          # Executable scripts
├── output/                # Results (not in git)
├── tests/                 # Unit tests
└── docs/                  # Documentation
```

---

## Key Features

### Beta-Hedging

```r
# Isolate alpha by hedging out beta
hedged_return = stock_return - beta * index_return

# Where beta from: stock_return ~ index_return
```

### Quantile Statistics (Trapezoid Integration)

```r
# Full distribution from quantiles
mom <- moments_from_quantiles(tau, quantiles)
# → mean, variance, sd

sharpe <- sharpe_from_quantiles(tau, quantiles, rf = 0.02/12)
# → Sharpe ratio (annualized)
```

### Liquidity Features

- Amihud Illiquidity Ratio
- Turnover Ratio
- Roll Spread (Bid-Ask Proxy)
- Volume Volatility

### Acceleration Features

- Linear Weighted Returns
- Exponential Weighted Returns
- Momentum Change

---

## Evaluation Metrics

- **CRPS**: Continuous Ranked Probability Score (primary)
- **Pinball Loss**: Per-quantile accuracy
- **Calibration**: Correct coverage at each tau
- **Sharpness**: Interval width
- **Economic**: Implied Sharpe, Portfolio performance

---

## Development Status

**Current Phase:** Setup ✅

**Next Steps:**
1. Code migration from finprog (download, features, splines)
2. New features (liquidity, acceleration)
3. Hedging implementation
4. Quantile regression models
5. Portfolio optimization
6. Backtesting framework

---

## Dependencies

- data.table (>= 1.14.0)
- quantreg (>= 5.95)
- ranger (>= 0.15.0)
- xgboost (>= 1.7.0)
- DBI, RSQLite
- quantmod (Yahoo Finance)
- RQuantLib (Black-Scholes)

---

## License

MIT License - see LICENSE file

---

## Contact

For questions or contributions, please open an issue.
