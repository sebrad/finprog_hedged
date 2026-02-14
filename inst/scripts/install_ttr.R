#!/usr/bin/env Rscript
#
# Install TTR package for fast correlation computation
#

message("Installing TTR package for fast correlation computation...")

# Install TTR
if (!requireNamespace("TTR", quietly = TRUE)) {
  install.packages("TTR", repos = "https://cloud.r-project.org")
  message("✓ TTR installed successfully!")
} else {
  message("✓ TTR already installed")
}

# Test it works
message("")
message("Testing TTR::runCor...")

# Generate test data
set.seed(42)
x <- rnorm(100)
y <- rnorm(100)

# Test runCor
result <- TTR::runCor(x, y, n = 21)

message(sprintf("✓ TTR::runCor works! Computed %d correlations", sum(!is.na(result))))
message(sprintf("  Package version: %s", packageVersion("TTR")))
message("")
message("Ready to use CORR_METHOD = 'rcpp' in step6! 🚀")
