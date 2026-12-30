# Get RR and FRR Capacity Outlook (SO GL 188.3 & 189.2)

Forecasted capacity (MW) of Frequency Restoration Reserve (FRR) or
Replacement Reserve (RR) for each quarter of the year, upward and
downward.

## Usage

``` r
rr_and_frr_capacity_outlook(
  eic = NULL,
  process_type = NULL,
  period_start = ymd(floor_date(x = Sys.Date(), unit = "year"), tz = "Europe/Brussels"),
  period_end = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
)
```

## Arguments

- eic:

  Energy Identification Code of the area domain (load-frequency control
  block)

- process_type:

  type of reserve "A56" FRR "A46" RR

- period_start:

  POSIXct or YYYY-MM-DD HH:MM:SS format One year range limit applies

- period_end:

  POSIXct or YYYY-MM-DD HH:MM:SS format One year range limit applies
  Defaults to NULL, which means one year after `period_start`.

- tidy_output:

  Defaults to TRUE. If TRUE, then flatten nested tables.

- security_token:

  Security token for ENTSO-E transparency platform

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with the queried data.

## See also

[`rr_and_frr_actual_capacity()`](https://krose.github.io/entsoeapi/reference/rr_and_frr_actual_capacity.md)
for the actual capacity

Other balancing endpoints:
[`activated_balancing_prices()`](https://krose.github.io/entsoeapi/reference/activated_balancing_prices.md),
[`aggregated_balancing_energy_bids()`](https://krose.github.io/entsoeapi/reference/aggregated_balancing_energy_bids.md),
[`allocation_of_cross_zonal_balancing_cap()`](https://krose.github.io/entsoeapi/reference/allocation_of_cross_zonal_balancing_cap.md),
[`balancing_border_cap_limit()`](https://krose.github.io/entsoeapi/reference/balancing_border_cap_limit.md),
[`balancing_energy_bids()`](https://krose.github.io/entsoeapi/reference/balancing_energy_bids.md),
[`changes_to_bid_availability()`](https://krose.github.io/entsoeapi/reference/changes_to_bid_availability.md),
[`contracted_reserves()`](https://krose.github.io/entsoeapi/reference/contracted_reserves.md),
[`criteria_application_results()`](https://krose.github.io/entsoeapi/reference/criteria_application_results.md),
[`current_balancing_state()`](https://krose.github.io/entsoeapi/reference/current_balancing_state.md),
[`elastic_demands()`](https://krose.github.io/entsoeapi/reference/elastic_demands.md),
[`exchanged_volumes()`](https://krose.github.io/entsoeapi/reference/exchanged_volumes.md),
[`exchanged_volumes_per_border()`](https://krose.github.io/entsoeapi/reference/exchanged_volumes_per_border.md),
[`fcr_total_capacity()`](https://krose.github.io/entsoeapi/reference/fcr_total_capacity.md),
[`financial_expenses_and_income()`](https://krose.github.io/entsoeapi/reference/financial_expenses_and_income.md),
[`hvdc_link_constrains()`](https://krose.github.io/entsoeapi/reference/hvdc_link_constrains.md),
[`imbalance_prices()`](https://krose.github.io/entsoeapi/reference/imbalance_prices.md),
[`imbalance_volumes()`](https://krose.github.io/entsoeapi/reference/imbalance_volumes.md),
[`netted_volumes()`](https://krose.github.io/entsoeapi/reference/netted_volumes.md),
[`netted_volumes_per_border()`](https://krose.github.io/entsoeapi/reference/netted_volumes_per_border.md),
[`procured_balancing_capacity()`](https://krose.github.io/entsoeapi/reference/procured_balancing_capacity.md),
[`rr_and_frr_actual_capacity()`](https://krose.github.io/entsoeapi/reference/rr_and_frr_actual_capacity.md),
[`shares_of_fcr_capacity()`](https://krose.github.io/entsoeapi/reference/shares_of_fcr_capacity.md),
[`sharing_of_rr_and_frr_capacity()`](https://krose.github.io/entsoeapi/reference/sharing_of_rr_and_frr_capacity.md)

## Examples

``` r
df <- entsoeapi::rr_and_frr_capacity_outlook(
  eic = "10YAT-APG------L",
  process_type = "A56",
  period_start = lubridate::ymd(x = "2026-01-01", tz = "Europe/Brussels"),
  period_end = lubridate::ymd(x = "2027-01-01", tz = "Europe/Brussels"),
  tidy_output = TRUE
)
#> 
#> ── API call ────────────────────────────────────────────────────────────────────────────────────────────────────────────
#> → https://web-api.tp.entsoe.eu/api?documentType=A26&processType=A56&businessType=C76&Area_Domain=10YAT-APG------L&periodStart=202512312300&periodEnd=202612312300&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Wed, 30 Dec 2026 22:22:36 GMT
#> <- Content-Type: text/xml
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: inline; filename="FRR and RR Capacity Outlook_202512312300-202612312300.xml"
#> <- Content-Encoding: gzip
#> <- Strict-Transport-Security: max-age=31536000
#> <- Vary: accept-encoding
#> <- X-Content-Type-Options: nosniff
#> <- 
#> ✔ response has arrived
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!

dplyr::glimpse(df)
#> Rows: 8
#> Columns: 19
#> $ area_domain_mrid              <chr> "10YAT-APG------L", "10YAT-APG------L", "10YAT-APG------L", "10YAT-APG------L", …
#> $ area_domain_name              <chr> "Austria", "Austria", "Austria", "Austria", "Austria", "Austria", "Austria", "Au…
#> $ type                          <chr> "A26", "A26", "A26", "A26", "A26", "A26", "A26", "A26"
#> $ type_def                      <chr> "Capacity document", "Capacity document", "Capacity document", "Capacity documen…
#> $ process_type                  <chr> "A56", "A56", "A56", "A56", "A56", "A56", "A56", "A56"
#> $ process_type_def              <chr> "Frequency restoration reserve", "Frequency restoration reserve", "Frequency res…
#> $ ts_flow_direction             <chr> "A01", "A01", "A01", "A01", "A02", "A02", "A02", "A02"
#> $ ts_flow_direction_def         <chr> "UP", "UP", "UP", "UP", "DOWN", "DOWN", "DOWN", "DOWN"
#> $ ts_business_type              <chr> "C76", "C76", "C76", "C76", "C76", "C76", "C76", "C76"
#> $ ts_business_type_def          <chr> "Forecasted capacity", "Forecasted capacity", "Forecasted capacity", "Forecasted…
#> $ created_date_time             <dttm> 2026-12-30 22:22:36, 2026-12-30 22:22:36, 2026-12-30 22:22:36, 2026-12-30 22:22:…
#> $ revision_number               <dbl> 1, 1, 1, 1, 1, 1, 1, 1
#> $ ts_resolution                 <chr> "P3M", "P3M", "P3M", "P3M", "P3M", "P3M", "P3M", "P3M"
#> $ ts_time_interval_start        <dttm> 2025-12-31 23:00:00, 2025-12-31 23:00:00, 2025-12-31 23:00:00, 2025-12-31 23:00:…
#> $ ts_time_interval_end          <dttm> 2026-12-31 23:00:00, 2026-12-31 23:00:00, 2026-12-31 23:00:00, 2026-12-31 23:00:…
#> $ ts_mrid                       <dbl> 1, 1, 1, 1, 2, 2, 2, 2
#> $ ts_point_dt_start             <dttm> 2025-12-31 23:00:00, 2026-03-31 22:00:00, 2026-06-30 22:00:00, 2026-09-30 22:00:…
#> $ ts_point_quantity             <dbl> 480, 480, 480, 480, 420, 420, 420, 420
#> $ ts_quantity_measure_unit_name <chr> "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW"
```
