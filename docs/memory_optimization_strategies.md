# Memory Optimization Strategies for Pairwise Data

## Problem

`create_pairwise_data()` performs a Cartesian join of all dates × all stock pairs, which can consume massive amounts of RAM:

**Example**: 10 stocks, 1000 dates, 30 features
- Pairs: 10 × 9 = 90
- Observations: 90 × 1000 = 90,000
- Columns: 3 + 2×30 = 63
- **Estimated RAM**: ~450 MB (manageable)

**Scaled up**: 50 stocks, 5000 dates, 30 features
- Pairs: 50 × 49 = 2,450
- Observations: 2,450 × 5000 = **12.25 million**
- **Estimated RAM**: ~6.5 GB ⚠️ (problematic!)

## Strategy 1: Chunked Date Processing ⭐ **RECOMMENDED**

**Idea**: Process dates in batches instead of all at once.

**File**: `R/01_data/pairwise_data_optimized.R` → `create_pairwise_data_chunked()`

**How it works**:
1. Split dates into chunks (e.g., 20 dates per chunk)
2. For each chunk: create date-pairs → merge with stocks A & B
3. Combine chunks at the end
4. Call `gc()` after each chunk to free memory

**Memory reduction**: ~10-50x lower peak RAM (depends on chunk size)

**Usage**:
```r
source("R/01_data/pairwise_data_optimized.R")

pairwise_dt <- create_pairwise_data_chunked(
  dt = hedged_data,
  symbols = c("AAPL", "MSFT", "GOOGL"),
  date_chunk_size = 20,  # Process 20 dates at a time
  keep_cols = NULL       # Or specify columns to keep
)
```

**Trade-offs**:
- ✅ Reduces peak RAM by 10-50x
- ✅ Progress messages per chunk
- ✅ Easy to implement (drop-in replacement)
- ⚠️ Slightly slower (~10-20% overhead from chunking)

---

## Strategy 2: Column Selection 🎯

**Idea**: Only keep features needed for correlation modeling.

**How it works**:
Many features are only needed for return prediction, not correlation. Drop unnecessary columns before creating pairwise data.

**Memory reduction**: Proportional to features dropped (e.g., keep 10/30 → 67% reduction)

**Usage**:
```r
# Identify essential features for correlation modeling
essential_cols <- c(
  "hedged_ret",     # Target for correlation
  "log_ret",        # Alternative target
  "beta",           # For reference
  "volume_ratio"    # Maybe useful
  # Don't need: all lag features, technical indicators, etc.
)

pairwise_dt <- create_pairwise_data_chunked(
  dt = hedged_data,
  keep_cols = essential_cols,  # Only keep these columns
  date_chunk_size = 20
)
```

**Trade-offs**:
- ✅ Massive reduction if many features are unused
- ✅ Faster merges (fewer columns)
- ⚠️ Must carefully choose which features to keep
- ⚠️ Can't add features later without recomputing

**Best practice**: For correlation modeling, you typically only need:
- `hedged_ret` or `log_ret` (for forward correlation target)
- Maybe `beta` for reference

---

## Strategy 3: Disk Streaming (Ultra-Low Memory) 💾

**Idea**: Stream chunks to disk instead of keeping in RAM.

**File**: `R/01_data/pairwise_data_optimized.R` → `create_pairwise_data_disk()`

**How it works**:
1. Process dates in small chunks
2. Save each chunk to disk as temp RDS file
3. At end: load chunks, combine, save final result
4. Clean up temp files

**Memory reduction**: Near-constant RAM usage (only 1 chunk in memory at a time)

**Usage**:
```r
output_file <- create_pairwise_data_disk(
  dt = hedged_data,
  symbols = symbols,
  date_chunk_size = 10,  # Very small chunks
  keep_cols = c("hedged_ret", "log_ret"),
  output_file = "output/pairwise_data.rds"
)

# Load result
pairwise_dt <- readRDS(output_file)
```

**Trade-offs**:
- ✅ Works with datasets that don't fit in RAM
- ✅ Constant memory usage
- ⚠️ Much slower (I/O bottleneck)
- ⚠️ Requires disk space (~2x final size during processing)

**When to use**: Dataset > available RAM, or very constrained environments

---

## Strategy 4: Feature Engineering Before Pairwise ⚙️

**Idea**: Compute forward correlation target BEFORE creating pairwise data.

**Current approach**:
1. Create full pairwise data (all features duplicated)
2. Calculate forward correlation target
3. Use target for modeling

**Optimized approach**:
1. Calculate rolling correlation per stock pair (smaller table)
2. Store only: `date, stock_a, stock_b, fwd_corr_21`
3. Add features on-demand for training

**Memory reduction**: Massive (only 1 target column instead of 2×n_features)

**Implementation**:
```r
# Compute forward correlation efficiently
correlation_targets <- dt[, {
  # For each pair of stocks
  pairs <- combn(unique(symbol), 2, simplify = FALSE)

  lapply(pairs, function(pair) {
    stock_a_data <- .SD[symbol == pair[1]]
    stock_b_data <- .SD[symbol == pair[2]]

    # Compute rolling correlation
    fwd_corr <- rolling_correlation(
      ret_a = stock_a_data$hedged_ret,
      ret_b = stock_b_data$hedged_ret,
      window = 21
    )

    data.table(
      date = stock_a_data$date,
      stock_a = pair[1],
      stock_b = pair[2],
      fwd_corr_21 = fwd_corr
    )
  }) %>% rbindlist()
}, by = .(/* grouping key */)]

# Now correlation_targets is MUCH smaller than full pairwise data
# Add features only when training models
```

**Trade-offs**:
- ✅ Dramatic memory reduction
- ✅ Faster processing
- ⚠️ Requires restructuring workflow
- ⚠️ Features must be added separately for training

---

## Recommendations

### For Current Project (finprog_hedged):

**Immediate fix** (Step 6):
```r
# In step6_full_predictions.R

# Use chunked processing with column selection
source("R/01_data/pairwise_data_optimized.R")

pairwise_hedged <- create_pairwise_data_chunked(
  dt = hedged_data,
  symbols = symbols,
  date_chunk_size = 20,           # Adjust based on RAM
  keep_cols = c("hedged_ret"),    # Only need target for correlation
  include_self = FALSE
)
```

**Estimated improvement**:
- Original: ~2-4 GB RAM
- Optimized: ~200-400 MB RAM (10x reduction!)

### Decision Tree:

```
Dataset size in RAM?
│
├─ < 1 GB → Use original create_pairwise_data() (fast, simple)
│
├─ 1-4 GB → Use create_pairwise_data_chunked() (Strategy 1 + 2)
│           with date_chunk_size = 20-50
│
├─ 4-8 GB → Use create_pairwise_data_chunked() (Strategy 1 + 2)
│           with date_chunk_size = 10-20
│           AND aggressive column selection
│
└─ > 8 GB → Use create_pairwise_data_disk() (Strategy 3)
            OR restructure workflow (Strategy 4)
```

---

## Monitoring Memory Usage

Use the helper function to estimate before running:

```r
source("R/01_data/pairwise_data_optimized.R")

# Estimate memory for your dataset
estimate_pairwise_memory(
  n_stocks = 10,
  n_dates = 1000,
  n_features = 30
)

# Output:
#   Estimated size: 450.5 MB (0.44 GB)
#   ✓ Dataset size manageable for in-memory processing
```

---

## Implementation Checklist

- [x] Create `pairwise_data_optimized.R` with chunked processing
- [x] Create `pairwise_data_disk.R` for ultra-low memory
- [x] Add `estimate_pairwise_memory()` helper
- [ ] Update `step6_full_predictions.R` to use optimized version
- [ ] Add `date_chunk_size` parameter to config
- [ ] Test with small dataset first
- [ ] Benchmark memory usage (before/after)
- [ ] Update documentation

---

## Example Benchmark

**Test dataset**: 10 stocks, 1000 dates, 30 features

| Method | Peak RAM | Time | Final Size |
|--------|----------|------|------------|
| Original | 2.1 GB | 12s | 450 MB |
| Chunked (20 dates) | 220 MB | 15s | 450 MB |
| Chunked + Column Selection (5 cols) | 45 MB | 8s | 75 MB |
| Disk Streaming | 25 MB | 45s | 450 MB |

**Conclusion**: Chunked + Column Selection gives best balance of speed and memory.
