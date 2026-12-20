# Generation Mix Analysis

``` r

library(entsoeapi)
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(lubridate))
library(cli)
suppressPackageStartupMessages(library(kableExtra))
library(ggplot2)
```

## Introduction

This vignette demonstrates how to analyze electricity generation mix
data using the entsoeapi package. We’ll fetch generation by production
type for Germany and create visualizations to understand the composition
of the power supply.

This vignette covers:

- Fetching generation data by production type
- Understanding production type codes
- Visualizing the generation mix over time
- Calculating renewable penetration
- Comparing different time periods

## Generation Data Overview

The entsoeapi package provides several functions for generation data:

| Function | Description | Typical Use |
|----|----|----|
| [`gen_per_prod_type()`](https://krose.github.io/entsoeapi/reference/gen_per_prod_type.md) | Generation by production type | Main analysis function |
| [`gen_installed_capacity_per_pt()`](https://krose.github.io/entsoeapi/reference/gen_installed_capacity_per_pt.md) | Installed capacity by type | Capacity analysis |
| [`gen_installed_capacity_per_pu()`](https://krose.github.io/entsoeapi/reference/gen_installed_capacity_per_pu.md) | Capacity per production unit | Detailed analysis |
| [`gen_per_gen_unit()`](https://krose.github.io/entsoeapi/reference/gen_per_gen_unit.md) | Generation per unit | Unit-level data |
| [`gen_day_ahead_forecast()`](https://krose.github.io/entsoeapi/reference/gen_day_ahead_forecast.md) | Day-ahead forecasts | Forecasting |
| [`gen_wind_solar_forecasts()`](https://krose.github.io/entsoeapi/reference/gen_wind_solar_forecasts.md) | Wind/solar forecasts | Renewable forecasting |
| [`gen_storage_mean_filling_rate()`](https://krose.github.io/entsoeapi/reference/gen_storage_mean_filling_rate.md) | Storage filling rates | Storage analysis |

## Fetching Generation Data

### Finding Germany’s EIC Code

First, let’s get Germany’s bidding zone EIC code:

``` r

# Germany's bidding zone EIC
de_zone <- area_eic() |>
  filter(eic_long_name == "Germany") |>
  pull(eic_code)

cli_h1("Germany Bidding Zone")
cli_text("EIC: {de_zone}")
```

### Production Type Codes

ENTSO-E uses standard production type codes:

``` r

asset_types |>
  filter(startsWith(x = code, prefix = "B")) |>
  select(c(code, title)) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

### Fetching Generation by Production Type

Use
[`gen_per_prod_type()`](https://krose.github.io/entsoeapi/reference/gen_per_prod_type.md)
to get generation data:

``` r

cli_h1("Fetching Generation Data")

# Define time range
from_ts <- ymd(x = "2024-06-01", tz = "Europe/Brussels")
till_ts <- from_ts + days(7)

cli_inform("Period: {from_ts} to {till_ts}")

# Fetch generation by production type
de_generation <- gen_per_prod_type(
  eic = de_zone,
  period_start = from_ts,
  period_end = till_ts,
  tidy_output = TRUE
)

cli_alert_success("Retrieved {nrow(de_generation)} data points")
```

## Exploring the Data

### Understanding Output Columns

The output includes many columns with production type information:

``` r

glimpse(de_generation)
```

Key columns for generation mix analysis:

| Column                | Description                               |
|-----------------------|-------------------------------------------|
| `ts_point_dt_start`   | Timestamp                                 |
| `ts_point_quantity`   | Generation quantity                       |
| `ts_mkt_psr_type`     | Power system resource type code (B01-B20) |
| `ts_mkt_psr_type_def` | Human-readable power system resource type |

### Production Types in the Data

Check which production types are present:

``` r

cli_h1("Production Types in Dataset")

de_generation |>
  summarize(
    n_points = n(),
    total_mwh = sum(x = ts_point_quantity, na.rm = TRUE) |> round(),
    .by = c(ts_mkt_psr_type, ts_mkt_psr_type_def)
  ) |>
  arrange(desc(total_mwh)) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

## Visualization

### Stacked Area Chart of Generation Mix

Visualize the composition of the generation mix over time:

``` r

# Prepare data for visualization
gen_plot_data <- de_generation |>
  mutate(
    ts_point_dt_start = with_tz(ts_point_dt_start, tzone = "Europe/Brussels"),
    date = as_date(x = ts_point_dt_start, tz = "Europe/Brussels"),
    hour = with_tz(
      time = ts_point_dt_start, tzone = "Europe/Brussels"
    ) |>
      hour()
  ) |>
  summarize(
    total_mwh = sum(ts_point_quantity, na.rm = TRUE),
    .by = c(date, hour, ts_mkt_psr_type_def)
  ) |>
  mutate(datetime = ymd_h(paste(date, hour), tz = "Europe/Brussels"))

# Define colors for production types
production_colors <- c(
  "Biomass" = "#FF6347",
  "Fossil Brown coal/Lignite" = "#8B4513",
  "Fossil Coal-derived gas" = "#D93333",
  "Fossil Gas" = "#4682B4",
  "Fossil Hard coal" = "#2F4F4F",
  "Fossil Oil" = "#256232",
  "Geothermal" = "#00FFFF",
  "Hydro Run-of-river head installation" = "#4169E1",
  "Hydro-electric pure pumped storage head installation" = "#1E90FF",
  "Hydro-electric storage head installation" = "#87CEEB",
  "Other renewable" = "#90EE90",
  "Other unspecified" = "#808080",
  "Solar unspecified" = "#FFD700",
  "Waste" = "#A9A9A9",
  "Wind Offshore" = "#00CED1",
  "Wind Onshore" = "#32CD32"
)

# Create stacked area plot
ggplot(
  data = gen_plot_data,
  mapping = aes(
    x = datetime,
    y = total_mwh,
    fill = ts_mkt_psr_type_def
  )
) +
  geom_area(position = "stack") +
  scale_fill_manual(
    values = production_colors,
    name = NULL
  ) +
  labs(
    title = "Germany: Daily Generation Mix Over Time (Stacked Area)",
    subtitle = "June 2024 - first 7 days",
    x = "Date",
    y = "Generation (MWh)"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom") +
  scale_x_datetime(date_breaks = "1 day", date_labels = "%b %d") +
  scale_y_continuous(labels = scales::comma)
```

### Daily Average Generation by Type

Compare average daily generation by production type:

``` r

# Calculate daily averages
daily_avg <- de_generation |>
  mutate(date = as.Date(x = ts_point_dt_start, tz = "Europe/Brussels")) |>
  summarize(
    avg_mw = mean(ts_point_quantity, na.rm = TRUE),
    .by = c(date, ts_mkt_psr_type_def)
  ) |>
  summarize(
    avg_daily_mwh = mean(avg_mw) * 24,
    .by = ts_mkt_psr_type_def
  ) |>
  arrange(desc(avg_daily_mwh))

# Bar chart
ggplot(
  data = daily_avg,
  mapping = aes(
    x = reorder(ts_mkt_psr_type_def, avg_daily_mwh),
    y = avg_daily_mwh
  )
) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Germany: Average Daily Generation by Production Type",
    subtitle = "June 2024",
    x = "Production Type",
    y = "Average Daily Generation (MWh)"
  ) +
  scale_y_continuous(labels = scales::comma) +
  theme_minimal() +
  coord_flip()
```

## Renewable Penetration Analysis

Calculate the share of renewable generation:

``` r

# Define renewable types
renewable_types <- c(
  "Biomass",
  "Solar unspecified",
  "Wind Offshore",
  "Wind Onshore",
  "Hydro Run-of-river head installation",
  "Hydro-electric pure pumped storage head installation",
  "Hydro-electric storage head installation",
  "Geothermal",
  "Other renewable"
)

# Calculate penetration
gen_summary <- de_generation |>
  mutate(
    is_renewable = ts_mkt_psr_type_def %in% renewable_types,
    date = as.Date(x = ts_point_dt_start, tz = "Europe/Brussels")
  ) |>
  summarize(
    total_gen = sum(ts_point_quantity, na.rm = TRUE),
    renewable_gen = sum(ts_point_quantity[is_renewable], na.rm = TRUE),
    renewable_pct = renewable_gen / total_gen * 100,
    .by = date
  )

print(gen_summary)

# Daily renewable share
ggplot(
  data = gen_summary,
  mapping = aes(x = date, y = renewable_pct)
) +
  geom_col(fill = "forestgreen", alpha = 0.7) +
  labs(
    title = "Germany: Daily Renewable Penetration",
    subtitle = "June 2024 - first 7 days",
    x = "Date",
    y = "Renewable Share (%)"
  ) +
  ylim(0, 100) +
  scale_x_date(date_breaks = "1 day", date_labels = "%b %d") +
  theme_minimal()
```

## Capacity Factor Analysis

Calculate capacity factors for renewable generation:

``` r

# Get installed capacity (simplified - uses example values)
cli_inform(
  "Note: Full capacity analysis requires matching installed capacity data"
)

# Estimate capacity factors for solar and wind
capacity_estimates <- de_generation |>
  filter(
    ts_mkt_psr_type_def %in% c(
      "Solar unspecified", "Wind Onshore", "Wind Offshore"
    )
  ) |>
  mutate(date = as.Date(x = ts_point_dt_start, tz = "Europe/Brussels")) |>
  summarize(
    max_mw = max(ts_point_quantity, na.rm = TRUE),
    avg_mw = mean(ts_point_quantity, na.rm = TRUE),
    .by = c(date, ts_mkt_psr_type_def)
  ) |>
  mutate(capacity_factor = avg_mw / max_mw)

ggplot(
  data = capacity_estimates,
  mapping = aes(
    x = date,
    y = capacity_factor,
    color = ts_mkt_psr_type_def
  )
) +
  geom_line() +
  facet_wrap(~ts_mkt_psr_type_def, scales = "free_y") +
  labs(
    title = "Germany: Estimated Capacity Factors by Day",
    subtitle = "Ratio of average to peak generation",
    x = "Date",
    y = "Capacity Factor"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.title = element_blank()
  ) +
  ylim(0, 1)
```

## Comparing Time Periods

Compare generation mix between different time periods:

``` r

# Fetch data for two weeks
week1 <- gen_per_prod_type(
  eic = de_zone,
  period_start = lubridate::ymd(x = "2024-06-01", tz = "Europe/Brussels"),
  period_end = lubridate::ymd(x = "2024-06-08", tz = "Europe/Brussels"),
  tidy_output = TRUE
) |>
  mutate(period = "Week 1")

week2 <- gen_per_prod_type(
  eic = de_zone,
  period_start = lubridate::ymd(x = "2024-06-15", tz = "Europe/Brussels"),
  period_end = lubridate::ymd(x = "2024-06-22", tz = "Europe/Brussels"),
  tidy_output = TRUE
) |>
  mutate(period = "Week 3")

# Combine and compare
combined <- bind_rows(week1, week2) |>
  summarize(
    total_gen = sum(ts_point_quantity, na.rm = TRUE),
    .by = c(period, ts_mkt_psr_type_def)
  ) |>
  mutate(
    pct = total_gen / sum(total_gen) * 100,
    .by = period
  )

# Plot comparison
ggplot(
  data = combined,
  mapping = aes(x = ts_mkt_psr_type_def, y = pct, fill = period)
) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(
    title = "Germany: Generation Mix Comparison",
    subtitle = "Week 1st vs Week 3rd of June 2024",
    x = "Production Type",
    y = "Share of Generation (%)"
  ) +
  theme_minimal()
```

## Summary

This vignette demonstrated:

1.  **Fetching generation data** with
    [`gen_per_prod_type()`](https://krose.github.io/entsoeapi/reference/gen_per_prod_type.md)
2.  **Understanding production type codes** from B01 to B24
3.  **Visualizing the generation mix** with stacked area charts
4.  **Calculating renewable penetration** over time
5.  **Capacity factor estimation** for renewable sources
6.  **Comparing time periods** to identify trends

The entsoeapi package makes it straightforward to analyse European
electricity generation data for research, policy analysis, or business
intelligence.
