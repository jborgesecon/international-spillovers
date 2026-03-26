# Receives rolling_tgarch() output
ts_plot <- function(asymmetry) {
  processed <- asymmetry |>
    mutate(
      period = as.Date(period)
    )

  ggplot(
    processed,
    aes(
      x = period,
      y = NIR,
      color = ticker
    )
  ) +
    geom_line(linewidth = 0.6, alpha = 0.7) +
    geom_hline(yintercept = 0, color = "grey60", linewidth = 0.4) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      legend.position = "right"
    ) +
    labs(
      x = NULL,
      y = "News Impact Ratio",
      color = "Ticker"
    )
}
