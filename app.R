# Load all files into the main app
source("setup/packages.R") # libraries first
source("setup/imports.R") # metadata + load_data()
source("analysis/sanity_check.R")
source("analysis/stationarity.R")
source("analysis/garch.R")
source("analysis/asymmetry.R")


data <- load_data()

# Basic investigation
print(str(data))
print(head(data))
check_integrity(data)

print(stationarity_table())
print(serial_corr())


# write.csv(rolling_tgarch(), "outputs/rolling_results.csv", row.names = FALSE)

out <- read.csv("outputs/rolling_results.csv", fileEncoding = "ASCII")
print(str(out))
print(head(out))
print(tail(out))
check_rolling_tgarch(out)



out_clean <- out |>
  filter(alpha >= .001) |>
  filter(valid == TRUE) |>
  select(period, ticker, NIR)

print(str(out_clean))
print(ts_plot(out_clean))

wide <- out_clean |>
  mutate(
    year = year(period),
    month = month(period)
  ) |>
  pivot_wider(
    names_from = ticker,
    values_from = NIR
  ) |>
  select(-period) |>
  arrange(year, month)

print(head(wide))
print(str(wide))
# write.csv(wide, "outputs/wide_NIR.csv", row.names = FALSE)

ticker_counts <- wide |>
  select(-year, -month) |>
  pivot_longer(
    cols = everything(),
    names_to = "ticker",
    values_to = "value"
  ) |>
  summarise(
    non_null_count = sum(!is.na(value)),
    .by = ticker
  )


print(ticker_counts)

# format_tgarch_for_professor <- function(df,
#                                         date_col = "date",
#                                         asset_col = "asset",
#                                         alpha_col = "alpha",
#                                         gamma_col = "gamma") {
#   # Ensure it's a dataframe
#   df <- as.data.frame(df)
#
#   # Rename columns dynamically based on your inputs
#   df <- df %>%
#     rename(
#       Date = !!sym(date_col),
#       Asset = !!sym(asset_col),
#       Alpha = !!sym(alpha_col),
#       Gamma = !!sym(gamma_col)
#     ) %>%
#     mutate(
#       Date = as.Date(Date),
#       # Create a Year-Quarter flag (e.g., "2020-Q1")
#       YearQuarter = paste0(year(Date), "-Q", quarter(Date)),
#
#       # Calculate the STANDARD academic asymmetry ratio
#       Asymmetry_Ratio = (Alpha + Gamma) / Alpha,
#
#       # Flag if the day showed Inverse Leverage (Gamma < 0)
#       Inverse_Lev_Flag = ifelse(Gamma < 0, 1, 0)
#     )
#
#   # Aggregate by Asset and Quarter
#   quarterly_summary <- df %>%
#     group_by(Asset, YearQuarter) %>%
#     summarise(
#       Med_Alpha = median(Alpha, na.rm = TRUE),
#       Med_Gamma = median(Gamma, na.rm = TRUE),
#       Med_Ratio = median(Asymmetry_Ratio, na.rm = TRUE),
#       Pct_Inverse = mean(Inverse_Lev_Flag, na.rm = TRUE) * 100,
#       .groups = "drop"
#     )
#
#   # Reshape to wide format so it's easy to read across assets
#   wide_ratio <- quarterly_summary %>%
#     select(YearQuarter, Asset, Med_Ratio) %>%
#     mutate(Med_Ratio = round(Med_Ratio, 3)) %>%
#     pivot_wider(names_from = Asset, values_from = Med_Ratio, names_prefix = "Ratio_")
#
#   wide_gamma <- quarterly_summary %>%
#     select(YearQuarter, Asset, Med_Gamma) %>%
#     mutate(Med_Gamma = round(Med_Gamma, 3)) %>%
#     pivot_wider(names_from = Asset, values_from = Med_Gamma, names_prefix = "Gamma_")
#
#   wide_pct_inv <- quarterly_summary %>%
#     select(YearQuarter, Asset, Pct_Inverse) %>%
#     mutate(Pct_Inverse = round(Pct_Inverse, 1)) %>%
#     pivot_wider(names_from = Asset, values_from = Pct_Inverse, names_prefix = "PctInv_")
#
#   # Print the outputs to the console cleanly
#   cat("=========================================================\n")
#   cat("1. MEDIAN ASYMMETRY RATIO ((Alpha + Gamma) / Alpha)\n")
#   cat("   > 1 means Standard Leverage (Bad news = more volatility)\n")
#   cat("   < 1 means Inverse Leverage (Good news = more volatility)\n")
#   cat("=========================================================\n")
#   print(as.data.frame(wide_ratio), row.names = FALSE)
#
#   cat("\n=========================================================\n")
#   cat("2. MEDIAN GAMMA (Raw Parameter)\n")
#   cat("=========================================================\n")
#   print(as.data.frame(wide_gamma), row.names = FALSE)
#
#   cat("\n=========================================================\n")
#   cat("3. % OF DAYS IN QUARTER WITH INVERSE LEVERAGE (Gamma < 0)\n")
#   cat("=========================================================\n")
#   print(as.data.frame(wide_pct_inv), row.names = FALSE)
#
#   # Return the raw summary dataframe invisibly in case you want to save it
#   return(invisible(quarterly_summary))
# }
#
# format_tgarch_for_professor(df = out_clean, date_col = "period", asset_col = "ticker", alpha_col = "alpha", gamma_col = "gamma")
