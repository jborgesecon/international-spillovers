# Ensure stationarity because it is important

stationarity_test <- function(ticker, df = data, model = 2) {
  # 0. We transform the dataframe to time series
  ts_returns <- transform_ts(ticker, df, log_returns = TRUE)
  ts_vec <- as.numeric(ts_returns)

  # 2. ADF
  choice <- c("none", "drift", "trend")
  adf <- urca::ur.df(ts_vec, type = choice[model], selectlags = "AIC")
  adf_stat <- adf@teststat[1]
  adf_crit <- adf@cval[1, "5pct"]

  # (Optional) Reverse Null Hypothesis with KPSS
  kpss <- tseries::kpss.test(ts_vec, null = "Level")
  kpss_stat <- as.numeric(kpss$statistic)
  kpss_pval <- kpss$p.value

  # 2. Summarise for clarity
  data.frame(
    abbrev = ticker,
    adf_stat = round(adf_stat, 4),
    adf_crit_rounded = round(adf_crit, 4),
    adf_reject_h0 = adf_stat < adf_crit,
    kpss_stat = round(kpss_stat, 4),
    kpss_pval = round(kpss_pval, 4),
    kpss_reject_h0 = kpss_stat > 0.5,
    stringsAsFactors = FALSE
  )
}

# Ljung-Box test for serial correlation
serial_corr <- function(df = data, lags = 15) {
  tickers <- unique(df$abbrev)

  results <- data.frame(lag = 1:lags)

  for (ticker in tickers) {
    ts_vec <- as.numeric(transform_ts(ticker, df, log_returns = TRUE))
    pvals <- sapply(1:lags, function(l) {
      round(Box.test(ts_vec, lag = l, type = "Ljung-Box")$p.value, 4)
    })
    results[[ticker]] <- pvals
  }

  return(results)
}

# Run it
# print(serial_corr(15))


# Bulk analysis for manuscript
stationarity_table <- function(df = data) {
  tickers <- unique(df$abbrev)
  results <- do.call(rbind, lapply(tickers, stationarity_test, df = df))
  rownames(results) <- NULL
  return(results)
}
