# Historical Correlation Features

## Overview

Added lagged correlation features to improve correlation prediction accuracy. These features capture correlation persistence and dynamics, addressing the low R² (0.06) observed when using only stock-specific cross-features.

## Problem Statement

**Before:** Correlation model used only cross-features derived from stock-specific features:
- Differences: `hist_ret_21_diff`, `beta_diff`, etc.
- Ratios: `hist_ret_21_ratio`, etc.
- Special features: `beta_similarity`, `vol_ratio_minmax`, `ret_same_sign`

**Limitation:** No information about historical correlation behavior, despite correlations exhibiting strong persistence.

**Result:** Hedged correlation R² = 0.0553 (very low!)

## Solution: Historical Correlation Features

### New Features Added

#### 1. **Historical Correlation** (backward-looking)
- `hist_corr_21` - 21-day rolling correlation
- `hist_corr_63` - 63-day rolling correlation
- `hist_corr_126` - 126-day rolling correlation

**Intuition:** Captures correlation persistence. If correlation was 0.8 yesterday, it's likely ~0.8 today.

#### 2. **Correlation Change** (momentum)
- `corr_change_63` - Change in correlation over last 63 days
- `corr_change_126` - Change in correlation over last 126 days

**Intuition:** Captures correlation trends. Increasing correlation → likely to continue increasing.

#### 3. **Correlation Volatility**
- `corr_vol_63` - Volatility of correlation over last 63 days
- `corr_vol_126` - Volatility of correlation over last 126 days

**Intuition:** Captures correlation stability. High volatility → correlation is less predictable.

## Implementation

### New Function

**File:** `R/01_data/pairwise_data.R`

```r
calc_historical_correlation_features(
  dt,                           # Pairwise data.table
  windows = c(21, 63, 126),    # Lookback windows
  min_obs = 10,                # Minimum observations for correlation
  return_col = "hedged_ret",   # "hedged_ret" or "log_ret"
  add_momentum = TRUE,         # Add corr_change_* features
  add_volatility = TRUE        # Add corr_vol_* features
)
```

**Features created:**
- 3 historical correlation features (`hist_corr_21/63/126`)
- 2 momentum features (`corr_change_63/126`)
- 2 volatility features (`corr_vol_63/126`)
- **Total: 7 new features** per pair

### Integration in step6

**File:** `inst/scripts/step6_full_predictions.R`

**Config flag (line ~130):**
```r
USE_HISTORICAL_CORR <- TRUE  # Set to FALSE to disable
```

**Usage (lines ~380, ~632):**
```r
# After calc_forward_correlation():
if (USE_HISTORICAL_CORR) {
  pairwise_hedged <- calc_historical_correlation_features(
    dt = pairwise_hedged,
    windows = c(21, 63, 126),
    min_obs = 10,
    return_col = "hedged_ret",
    add_momentum = TRUE,
    add_volatility = TRUE
  )
}

# Before create_cross_features():
pairwise_hedged <- create_cross_features(pairwise_hedged)
```

## How to Use

### Option 1: Enable (Recommended)

```bash
# In step6_full_predictions.R, set:
USE_HISTORICAL_CORR <- TRUE

# Run step6:
Rscript inst/scripts/step6_full_predictions.R
```

**Expected outcome:**
- Correlation R² should improve from ~0.06 to potentially 0.3-0.5+
- Training time will increase (~2-3x slower due to rolling correlations)
- More accurate correlation predictions → better portfolio optimization

### Option 2: Disable (Baseline)

```bash
# In step6_full_predictions.R, set:
USE_HISTORICAL_CORR <- FALSE

# Reverts to original behavior (cross-features only)
```

### Option 3: Custom Windows

```r
# Modify the function call to use different windows:
pairwise_hedged <- calc_historical_correlation_features(
  dt = pairwise_hedged,
  windows = c(42, 126),        # Only 42 and 126 days
  add_momentum = FALSE,        # Disable momentum features
  add_volatility = TRUE        # Keep volatility features
)
```

## Expected Performance Impact

### Training Time
- **Before:** ~1 minute (correlation model)
- **After:** ~2-3 minutes (due to rolling correlation calculations)
- **Mitigation:** Calculated only once, predictions reused for all simulations

### Memory Usage
- **Additional RAM:** ~50-100 MB (7 new features × 930 pairs × 531 dates)
- **Total RAM:** Still well under 1 GB

### Prediction Accuracy

**Hypothetical improvement:**
```
BEFORE (cross-features only):
  Hedged Correlation R²:  0.0553
  Total Correlation R²:   0.2056

AFTER (with historical features):
  Hedged Correlation R²:  0.30 - 0.50 (expected)
  Total Correlation R²:   0.40 - 0.60 (expected)
```

**Why this matters:**
- Better correlation predictions → more accurate covariance matrix
- More accurate covariance → better risk estimates
- Better risk estimates → optimal options strategies

## Technical Details

### Feature Calculation

**Historical Correlation (21-day example):**
```r
For date t:
  hist_corr_21[t] = cor(returns[t-20:t])  # PAST 21 days

Uses BACKWARD-looking window (safe for prediction)
NOT using future data
```

**Correlation Change:**
```r
corr_change_63[t] = hist_corr_63[t] - hist_corr_63[t-63]

Captures 63-day momentum in correlation
```

**Correlation Volatility:**
```r
corr_vol_63[t] = sd(hist_corr_21[t-62:t])

Volatility of daily correlation over past 63 days
```

### Data Requirements

**Minimum observations:**
- `hist_corr_21`: 21 observations per pair
- `hist_corr_63`: 63 observations per pair
- `hist_corr_126`: 126 observations per pair

**Impact on training data:**
- First 126 days: NAs for `hist_corr_126`
- Model handles NAs via Ranger's built-in NA handling
- Effective training data: dates > (TRAIN_START + 126)

## Testing

### Verify Installation

```r
# Source the function:
source("R/01_data/pairwise_data.R")

# Create small test dataset:
library(data.table)
dt_test <- data.table(
  stock_a = rep("A", 100),
  stock_b = rep("B", 100),
  date = seq.Date(as.Date("2020-01-01"), by = "day", length.out = 100),
  hedged_ret_a = rnorm(100, 0, 0.01),
  hedged_ret_b = rnorm(100, 0, 0.01)
)

# Test function:
dt_result <- calc_historical_correlation_features(
  dt = dt_test,
  windows = c(21),
  return_col = "hedged_ret"
)

# Check output:
names(dt_result)  # Should include: hist_corr_21, corr_change_21
summary(dt_result$hist_corr_21)  # Should have values, NAs for first 20 days
```

### Compare Model Performance

```r
# Run step6 with USE_HISTORICAL_CORR = FALSE
# Note R² for correlation model

# Run step6 with USE_HISTORICAL_CORR = TRUE
# Compare R² improvement
```

## References

**Correlation persistence literature:**
- Engle, R. (2002). "Dynamic Conditional Correlation"
- Forbes & Rigobon (2002). "No Contagion, Only Interdependence"
- Correlation clustering in finance (common finding: correlations are persistent)

## Status

- ✅ Function implemented: `calc_historical_correlation_features()`
- ✅ Integrated into step6_full_predictions.R
- ✅ Config flag added: `USE_HISTORICAL_CORR`
- ✅ Documentation complete
- ⏸️ **NOT yet run** - user decides when to retrain models

## Next Steps

1. **Test the implementation:**
   ```bash
   Rscript inst/scripts/step6_full_predictions.R
   ```

2. **Compare results:**
   - Old R²: Check `output/hedged_full/metadata.rds` (current)
   - New R²: Check after rerun
   - Expected improvement: R² should increase significantly

3. **If successful:**
   - Set `USE_HISTORICAL_CORR = TRUE` as default
   - Update memory notes with new performance metrics
   - Document actual R² improvement achieved

4. **If issues:**
   - Set `USE_HISTORICAL_CORR = FALSE` to revert
   - Adjust windows or disable specific features
   - Report issues for debugging
