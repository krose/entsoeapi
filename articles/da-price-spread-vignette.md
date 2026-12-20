# Day-Ahead Price Spread Vignette

``` r

library(entsoeapi)
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(lubridate))
suppressPackageStartupMessages(library(kableExtra))
library(cli)
library(ggplot2)
```

### Look for the Polish market EIC and set the start and the end of scope dates

``` r

pl_eic <- all_approved_eic() |>
  filter(eic_long_name == "Poland") |>
  pull(eic_code)

from_ts <- ymd(x = "2026-01-01", tz = "Europe/Brussels")
till_ts <- from_ts + weeks(x = 1L)

cli_inform("Polish EIC: '{pl_eic}'")
cli_inform("from: {from_ts}")
cli_inform("till: {till_ts}")
```

### Query the Polish DA prices within the pre-set period

``` r

da_prices <- energy_prices(
  eic = pl_eic,
  period_start = from_ts,
  period_end = till_ts,
  contract_type = "A01",
  tidy_output = TRUE
)
glimpse(da_prices)
```

### Calculate the daily minimum and maximum prices and the spread

``` r

da_spreads <- da_prices |>
  mutate(
    ts_point_dt_start = with_tz(
      time = ts_point_dt_start, tzone = "Europe/Brussels"
    )
  ) |>
  mutate(
    ts_point_date = as.Date(x = ts_point_dt_start, tz = "Europe/Brussels")
  ) |>
  summarise(
    min_price = min(ts_point_price_amount, na.rm = TRUE),
    max_price = max(ts_point_price_amount, na.rm = TRUE),
    .by = ts_point_date
  ) |>
  mutate(price_spread = max_price - min_price)

da_spreads |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

### Plot the daily minimum and maximum prices and the spread

``` r

print(
  ggplot(data = da_spreads) +
    geom_segment(
      mapping = aes(
        x = ts_point_date,
        xend = ts_point_date,
        y = min_price,
        yend = max_price
      ),
      linewidth = 10,
      color = "tomato"
    ) +
    geom_text(
      mapping = aes(
        x = ts_point_date,
        y = max_price + 10,
        label = price_spread
      ),
      size = 4
    ) +
    scale_x_date(
      breaks = da_spreads$ts_point_date,
      date_labels = "%Y-%m-%d"
    ) +
    theme_minimal() +
    labs(
      title = "Polish Daily Spread of Day-Ahead Prices",
      subtitle = paste("PT15M,", from_ts, till_ts),
      x = "delivery date",
      y = "day-ahead price spread"
    ) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
)
```
