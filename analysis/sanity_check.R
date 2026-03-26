# Simple sanity check for data integrity
check_integrity <- function(data) {
  results <- list()

  # --- 1. NAs by ticker ---
  na_counts <- tapply(data$price, data$abbrev, function(x) sum(is.na(x)))
  results$na_counts <- na_counts
  if (any(na_counts > 0)) {
    warning("NAs detected in: ", paste(names(na_counts[na_counts > 0]), collapse = ", "))
  }

  # --- 2. Duplicate date-ticker pairs ---
  dupes <- duplicated(data[, c("date", "abbrev")])
  results$duplicate_count <- sum(dupes)
  if (any(dupes)) {
    warning("Duplicate date-ticker pairs found: ", sum(dupes))
  }

  # --- 3. Time series gaps (irregular spacing) ---
  results$gaps <- do.call(rbind, lapply(split(data, data$abbrev), function(df) {
    df <- df[order(df$date), ]
    diffs <- as.numeric(diff(df$date))
    gaps <- diffs[diffs > 5] # flag gaps larger than a long weekend
    if (length(gaps) > 0) {
      warning(unique(df$abbrev), ": ", length(gaps), " gap(s) detected, max = ", max(gaps), " days")
    }
    data.frame(
      abbrev = unique(df$abbrev), n_gaps = length(gaps),
      max_gap_days = ifelse(length(gaps) > 0, max(gaps), NA)
    )
  }))

  # --- 4a. Zero/negative prices (critical for log-returns) ---
  nonpositive <- tapply(data$price, data$abbrev, function(x) sum(x <= 0, na.rm = TRUE))
  results$nonpositive_prices <- nonpositive
  if (any(nonpositive > 0)) {
    warning(
      "Zero or negative prices in: ",
      paste(names(nonpositive[nonpositive > 0]), collapse = ", "),
      " — log-returns will produce NaN/Inf"
    )
  }

  # --- 4b. Return-based outlier detection (|r| > 5 sd) ---
  results$outliers <- do.call(rbind, lapply(split(data, data$abbrev), function(df) {
    df <- df[order(df$date), ]
    r <- diff(log(df$price))
    threshold <- 5 * sd(r, na.rm = TRUE)
    n_out <- sum(abs(r) > threshold, na.rm = TRUE)
    if (n_out > 0) warning(unique(df$abbrev), ": ", n_out, " return outlier(s) beyond 5 sd")
    data.frame(abbrev = unique(df$abbrev), n_outliers = n_out, threshold_used = round(threshold, 5))
  }))

  # --- 5. Summary statistics table (suitable for manuscript) ---
  results$summary <- do.call(rbind, lapply(split(data, data$abbrev), function(df) {
    df <- df[order(df$date), ]
    r <- diff(log(df$price))
    data.frame(
      abbrev = unique(df$abbrev),
      start_date = as.character(min(df$date)),
      end_date = as.character(max(df$date)),
      n_obs = nrow(df),
      min_price = round(min(df$price, na.rm = TRUE), 4),
      max_price = round(max(df$price, na.rm = TRUE), 4),
      mean_price = round(mean(df$price, na.rm = TRUE), 4),
      median_price = round(median(df$price, na.rm = TRUE), 4), variance = round(var(df$price, na.rm = TRUE), 4),
      sd_price = round(sd(df$price, na.rm = TRUE), 4),
      mean_return = round(mean(r, na.rm = TRUE), 6),
      sd_return = round(sd(r, na.rm = TRUE), 6)
    )
  }))

  rownames(results$summary) <- NULL
  return(results)
}

# diagnostics/rolling_tgarch_check.R
check_rolling_tgarch <- function(results_df) {
  out <- list()

  # --- 1. Duplicate windows ---
  dupes <- duplicated(results_df[, c("ticker", "period")])
  out$duplicates <- sum(dupes)
  if (any(dupes)) {
    warning("Duplicate ticker-window pairs: ", sum(dupes))
  }

  # --- 2. Missing / invalid rows ---
  na_rows <- sum(!complete.cases(results_df))
  out$incomplete_rows <- na_rows
  if (na_rows > 0) {
    warning("Incomplete rows detected: ", na_rows)
  }

  # --- 3. Parameter sanity ---
  alpha_bad <- sum(results_df$alpha < 1e-6, na.rm = TRUE)
  gamma_bad <- sum(abs(results_df$gamma) > 5, na.rm = TRUE)

  out$alpha_near_zero <- alpha_bad
  out$gamma_extreme <- gamma_bad

  if (alpha_bad > 0) {
    warning("Alpha near zero (degenerate GARCH): ", alpha_bad)
  }
  if (gamma_bad > 0) {
    warning("Gamma extreme values detected: ", gamma_bad)
  }

  # --- 4. Shock explosion ---
  shock_inf <- sum(
    is.infinite(results_df$NIR) |
      abs(results_df$NIR) > 1e4,
    na.rm = TRUE
  )
  out$shock_explosions <- shock_inf

  if (shock_inf > 0) {
    warning("Shock measure instability detected: ", shock_inf)
  }

  # --- 5. Diagnostic failures ---
  lb_fail <- sum(results_df$lb_resid_pval <= 0.05, na.rm = TRUE)
  lb_sq_fail <- sum(results_df$lb_sq_pval <= 0.05, na.rm = TRUE)

  out$lb_resid_fail <- lb_fail
  out$lb_sq_fail <- lb_sq_fail

  if (lb_fail > 0) warning("Residual autocorrelation present in ", lb_fail, " windows")
  if (lb_sq_fail > 0) warning("Remaining ARCH effects in ", lb_sq_fail, " windows")

  # --- 6. Validity ratio ---
  valid_ratio <- mean(results_df$valid, na.rm = TRUE)
  out$valid_ratio <- round(valid_ratio, 4)

  # --- 7. Summary table ---
  out$summary <- data.frame(
    total_windows = nrow(results_df),
    valid_windows = sum(results_df$valid, na.rm = TRUE),
    invalid_windows = sum(!results_df$valid, na.rm = TRUE),
    valid_ratio = round(valid_ratio, 4),
    duplicates = out$duplicates,
    alpha_near_zero = alpha_bad,
    gamma_extreme = gamma_bad,
    shock_explosions = shock_inf,
    lb_resid_fail = lb_fail,
    lb_sq_fail = lb_sq_fail
  )

  return(out)
}
