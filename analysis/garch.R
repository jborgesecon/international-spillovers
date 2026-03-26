# Helper for 24-month rolling window with lubridate
rolling_window <- function(start = "2020-01-01", end = "2026-01-01", len = 24) {
  start_date <- floor_date(as.Date(start), "month")
  end_date <- floor_date(as.Date(end), "month")
  month_starts <- seq(start_date, end_date, by = "month")
  month_ends <- ceiling_date(month_starts, "month") - days(1)
  data.frame(
    window_end   = month_ends,
    window_start = floor_date(month_ends %m-% months(len), "month")
  )
}

# 1. Single TGARCH on numeric vector
fit_tgarch <- function(returns) {
  spec <- rugarch::ugarchspec(
    variance.model = list(
      model = "gjrGARCH",
      garchOrder = c(1, 1)
    ),
    mean.model = list(
      armaOrder = c(1, 1),
      include.mean = TRUE
    ),
    distribution.model = "sstd"
  )

  fit <- tryCatch(
    rugarch::ugarchfit(
      spec = spec,
      data = returns * 100,
      solver = "hybrid"
    ),
    error = function(e) NULL
  )

  if (is.null(fit) || fit@fit$convergence != 0) {
    return(list(converged = FALSE))
  }

  coefs <- coef(fit)
  resid_st <- rugarch::residuals(fit, standardize = TRUE)

  # Evaluate model fit
  lb_resid <- Box.test(resid_st, lag = 15, type = "Ljung-Box")$p.value
  lb_sq <- Box.test(resid_st^2, lag = 15, type = "Ljung-Box")$p.value
  arch_lm <- FinTS::ArchTest(resid_st, lags = 15)$p.value

  list(
    converged = TRUE,
    alpha = unname(coefs["alpha1"]),
    gamma = unname(coefs["gamma1"]),
    NIR = with(as.list(coefs), (alpha1 + gamma1) / (alpha1)),
    lb_resid_pval = round(lb_resid, 4),
    lb_sq_pval = round(lb_sq, 4),
    arch_lm_pval = round(arch_lm, 4),
    valid = (
      lb_resid > .05 &
        lb_sq > .05 &
        arch_lm > .05
    )
  )
}

fit_window <- function(ticker,
                       window_start,
                       window_end,
                       df = data) {
  ts <- transform_ts(ticker, df)
  sub <- ts[paste0(window_start, "/", window_end)]

  if (length(sub) < 400) {
    return(NULL)
  }

  result <- fit_tgarch(as.numeric(sub))

  if (!result$converged) {
    return(NULL)
  }

  data.frame(
    period = as.Date(window_end),
    ticker = ticker,
    alpha = result$alpha,
    gamma = result$gamma,
    NIR = result$NIR,
    lb_resid_pval = result$lb_resid_pval,
    lb_sq_pval = result$lb_sq_pval,
    valid = result$valid,
    stringsAsFactors = FALSE
  )
}

rolling_tgarch <- function(df = data,
                           tickers = unique(df$abbrev),
                           start = "2020-01-31",
                           end = "2026-01-31",
                           window_months = 24) {
  windows <- rolling_window(start, end, window_months)
  results <- list()
  total <- nrow(windows) * length(tickers)
  counter <- 0

  for (ticker in tickers) {
    for (i in seq_len(nrow(windows))) {
      counter <- counter + 1
      cat(sprintf(
        "\r[%d/%d] %s | window ending %s",
        counter, total, ticker, windows$window_end[i]
      ))

      row <- fit_window(
        ticker,
        windows$window_start[i],
        windows$window_end[i],
        df
      )

      if (!is.null(row)) results[[length(results) + 1]] <- row
    }
  }

  out <- do.call(rbind, results)
  rownames(out) <- NULL
  return(out)
}
