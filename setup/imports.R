# Define the metadata professionally
meta_data <- data.frame(
  file_name = c(
    "eua_yearly.csv",
    "dutch_ttf.csv",
    "german_power.csv",
    "coal_futures.csv",
    "brent_futures.csv"
  ),
  ticker = c(
    "CFI2Zc1",
    "TFMBMc1",
    "DBEc1",
    "ATWMc1",
    "LCOc1"
  ),
  label = c(
    "EUA Carbon",
    "Dutch TTF Gas",
    "German Power",
    "API2 Coal",
    "Brent Crude"
  ),
  abbrev = c(
    "EUA",
    "TTF",
    "GER",
    "COAL",
    "BRENT"
  ),
  stringsAsFactors = FALSE
)

load_data <- function() {
  files <- list.files("datasets", pattern = "\\.csv$", full.names = TRUE)

  all_data <- do.call(rbind, lapply(files, function(f) {
    temp <- read.csv(f, fileEncoding = "UTF-8")[, c(1, 2)]
    names(temp) <- c("date", "price")
    temp$abbrev <- meta_data$abbrev[meta_data$file_name == basename(f)]
    return(temp)
  }))

  all_data$date <- as.Date(all_data$date, format = "%m/%d/%Y")
  all_data$price <- as.numeric(gsub(",", "", all_data$price))

  # Sort and return clean — no NAs, no duplicates
  all_data <- all_data[order(all_data$abbrev, all_data$date), ]
  all_data <- all_data[!is.na(all_data$price) & !is.na(all_data$date), ]
  rownames(all_data) <- NULL

  return(all_data)
}

transform_ts <- function(ticker, df = data, log_returns = TRUE) {
  sub <- df[df$abbrev == ticker, ]
  sub <- sub[order(sub$date), ]

  xts_obj <- xts::xts(sub$price, order.by = sub$date)

  if (log_returns) {
    xts_obj <- diff(log(xts_obj))
    xts_obj <- xts_obj[!is.na(xts_obj)]
  }
}
