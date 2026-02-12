#' Create cross-features for pairwise modeling
#'
#' Creates features that combine information from both stocks in a pair.
#' These features are useful for predicting correlations.
#'
#' @param dt data.table with pairwise data (columns ending in _a and _b)
#' @param feature_patterns Regex patterns for features to combine (default: hist_, beta, hedged_ret)
#'
#' @return data.table with added cross-features
#' @export
create_cross_features <- function(dt, feature_patterns = c("hist_", "beta", "amihud", "turnover", "vol_volatility", "accel")) {

  dt <- data.table::copy(dt)

  message("Creating cross-features...")

  # Find matching feature pairs
  cols_a <- grep("_a$", names(dt), value = TRUE)
  base_features <- gsub("_a$", "", cols_a)

  # Filter by patterns
  matched_features <- unique(unlist(lapply(feature_patterns, function(pattern) {
    grep(pattern, base_features, value = TRUE)
  })))

  message(sprintf("  Found %d base features matching patterns", length(matched_features)))

  # Create cross-features
  for (feat in matched_features) {
    col_a <- paste0(feat, "_a")
    col_b <- paste0(feat, "_b")

    if (!col_a %in% names(dt) || !col_b %in% names(dt)) {
      next
    }

    # 1. Difference: feat_a - feat_b
    diff_name <- paste0(feat, "_diff")
    dt[, (diff_name) := get(col_a) - get(col_b)]

    # 2. Ratio: feat_a / feat_b (for positive features only)
    if (all(dt[[col_a]] >= 0, na.rm = TRUE) && all(dt[[col_b]] >= 0, na.rm = TRUE)) {
      ratio_name <- paste0(feat, "_ratio")
      dt[, (ratio_name) := get(col_a) / (get(col_b) + 1e-10)]
    }

    # 3. Absolute difference: |feat_a - feat_b|
    abs_diff_name <- paste0(feat, "_abs_diff")
    dt[, (abs_diff_name) := abs(get(col_a) - get(col_b))]
  }

  # Special cross-features

  # 1. Beta similarity
  if ("beta_a" %in% names(dt) && "beta_b" %in% names(dt)) {
    dt[, beta_similarity := 1 - abs(beta_a - beta_b)]
  }

  # 2. Volatility correlation proxy: min(vol_a, vol_b) / max(vol_a, vol_b)
  if ("hist_sd_21_a" %in% names(dt) && "hist_sd_21_b" %in% names(dt)) {
    dt[, vol_ratio_minmax := pmin(hist_sd_21_a, hist_sd_21_b, na.rm = TRUE) /
         (pmax(hist_sd_21_a, hist_sd_21_b, na.rm = TRUE) + 1e-10)]
  }

  # 3. Return similarity (recent returns moving in same direction)
  if ("hist_ret_21_a" %in% names(dt) && "hist_ret_21_b" %in% names(dt)) {
    dt[, ret_same_sign := as.integer(sign(hist_ret_21_a) == sign(hist_ret_21_b))]
  }

  cross_features <- setdiff(names(dt), c(cols_a, gsub("_a$", "_b", cols_a), "date", "stock_a", "stock_b"))

  message(sprintf("  Created %d cross-features", length(cross_features)))

  dt
}


#' Get cross-feature names
#'
#' Returns names of cross-features (excludes stock-specific features).
#'
#' @param dt data.table with cross-features
#'
#' @return Character vector of cross-feature names
#' @export
get_cross_feature_names <- function(dt) {

  all_cols <- names(dt)

  # Exclude metadata
  exclude_patterns <- c("^date$", "^stock_a$", "^stock_b$", "^fwd_", "_a$", "_b$")

  features <- all_cols
  for (pattern in exclude_patterns) {
    features <- features[!grepl(pattern, features)]
  }

  sort(features)
}
