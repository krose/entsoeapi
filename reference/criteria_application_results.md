# Get Results of the Criteria Application Process (SO GL 185.4)

Results of the Criteria Application Process - Measurements. Quality
measures of the frequency of a synchronous area, or of the frequency
restoration control error (FRCE) of a load-frequency control block: mean
value, standard deviation, percentiles and the number or the duration of
the larger deviations, for each month or quarter.

## Usage

``` r
criteria_application_results(
  eic = NULL,
  process_type = "A65",
  period_start = ymd(Sys.Date() - days(x = 365L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
)
```

## Arguments

- eic:

  Energy Identification Code of the synchronous area (`process_type`
  "A64") or of the load-frequency control block (`process_type` "A65")

- process_type:

  "A64" Criteria application for instantaneous frequency "A65" Criteria
  application for frequency restoration Defaults to "A65"

- period_start:

  POSIXct or YYYY-MM-DD HH:MM:SS format One year range limit applies

- period_end:

  POSIXct or YYYY-MM-DD HH:MM:SS format One year range limit applies

- tidy_output:

  Defaults to TRUE. If TRUE, then flatten nested tables.

- security_token:

  Security token for ENTSO-E transparency platform

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with the queried data.

## Details

`ts_business_type_def` names the measure and `ts_flow_direction_def` its
direction. In the "Percentile" rows `ts_point_secondary_quantity` tells
which percentile `ts_point_quantity` is, e.g. 5 or 95. The unit differs
by measure, see `ts_quantity_measure_unit_name`; it is missing for
counts. The descriptor rows, e.g. "Frequency and accuracy descriptor",
have no quantity but a text, in `ts_point_reason_text`.

## See also

Other balancing endpoints:
[`activated_balancing_prices()`](https://krose.github.io/entsoeapi/reference/activated_balancing_prices.md),
[`aggregated_balancing_energy_bids()`](https://krose.github.io/entsoeapi/reference/aggregated_balancing_energy_bids.md),
[`allocation_of_cross_zonal_balancing_cap()`](https://krose.github.io/entsoeapi/reference/allocation_of_cross_zonal_balancing_cap.md),
[`balancing_border_cap_limit()`](https://krose.github.io/entsoeapi/reference/balancing_border_cap_limit.md),
[`balancing_energy_bids()`](https://krose.github.io/entsoeapi/reference/balancing_energy_bids.md),
[`changes_to_bid_availability()`](https://krose.github.io/entsoeapi/reference/changes_to_bid_availability.md),
[`contracted_reserves()`](https://krose.github.io/entsoeapi/reference/contracted_reserves.md),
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
[`rr_and_frr_capacity_outlook()`](https://krose.github.io/entsoeapi/reference/rr_and_frr_capacity_outlook.md),
[`shares_of_fcr_capacity()`](https://krose.github.io/entsoeapi/reference/shares_of_fcr_capacity.md),
[`sharing_of_rr_and_frr_capacity()`](https://krose.github.io/entsoeapi/reference/sharing_of_rr_and_frr_capacity.md)

## Examples

``` r
df1 <- entsoeapi::criteria_application_results(
  eic = "10YCZ-CEPS-----N",
  process_type = "A65",
  period_start = lubridate::ymd(x = "2026-04-01", tz = "Europe/Brussels"),
  period_end = lubridate::ymd(x = "2026-07-01", tz = "Europe/Brussels"),
  tidy_output = TRUE
)
#> 
#> ── API call ────────────────────────────────────────────────────────────────────────────────────────────────────────────
#> → https://web-api.tp.entsoe.eu/api?documentType=A45&processType=A65&Area_Domain=10YCZ-CEPS-----N&periodStart=202603312200&periodEnd=202606302200&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Wed, 30 Dec 2026 22:08:28 GMT
#> <- Content-Type: text/xml
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: inline; filename="Results of the Criteria Application Process_202603312200-202606302200.xml"
#> <- Content-Encoding: gzip
#> <- Strict-Transport-Security: max-age=31536000
#> <- Vary: accept-encoding
#> <- X-Content-Type-Options: nosniff
#> <- 
#> ✔ response has arrived
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!

dplyr::glimpse(df1)
#> Rows: 42
#> Columns: 20
#> $ area_domain_mrid              <chr> "10YCZ-CEPS-----N", "10YCZ-CEPS-----N", "10YCZ-CEPS-----N", "10YCZ-CEPS-----N", …
#> $ area_domain_name              <chr> "Czech Republic", "Czech Republic", "Czech Republic", "Czech Republic", "Czech R…
#> $ type                          <chr> "A45", "A45", "A45", "A45", "A45", "A45", "A45", "A45", "A45", "A45", "A45", "A4…
#> $ type_def                      <chr> "Measurement Value Document", "Measurement Value Document", "Measurement Value D…
#> $ process_type                  <chr> "A65", "A65", "A65", "A65", "A65", "A65", "A65", "A65", "A65", "A65", "A65", "A6…
#> $ process_type_def              <chr> "Criteria application for frequency restoration", "Criteria application for freq…
#> $ ts_flow_direction             <chr> NA, NA, NA, NA, NA, NA, "A01", "A01", "A01", "A03", "A03", "A03", "A02", "A02", …
#> $ ts_flow_direction_def         <chr> NA, NA, NA, NA, NA, NA, "UP", "UP", "UP", "UP and DOWN", "UP and DOWN", "UP and …
#> $ ts_business_type              <chr> "C68", "C68", "C68", "C68", "C68", "C68", "C72", "C72", "C72", "C67", "C67", "C6…
#> $ ts_business_type_def          <chr> "Percentile", "Percentile", "Percentile", "Percentile", "Percentile", "Percentil…
#> $ created_date_time             <dttm> 2026-12-30 22:08:28, 2026-12-30 22:08:28, 2026-12-30 22:08:28, 2026-12-30 22:08…
#> $ revision_number               <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,…
#> $ ts_resolution                 <chr> "P1M", "P1M", "P1M", "P1M", "P1M", "P1M", "P1M", "P1M", "P1M", "P1M", "P1M", "P1…
#> $ ts_time_interval_start        <dttm> 2026-03-31 22:00:00, 2026-03-31 22:00:00, 2026-03-31 22:00:00, 2026-03-31 22:00…
#> $ ts_time_interval_end          <dttm> 2026-06-30 22:00:00, 2026-06-30 22:00:00, 2026-06-30 22:00:00, 2026-06-30 22:00…
#> $ ts_mrid                       <dbl> 1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4, 5, 5, 5, 6, 6, 6, 7, 7, 7, 8, 8, 8, 9, 9, 9,…
#> $ ts_point_dt_start             <dttm> 2026-03-31 22:00:00, 2026-04-30 22:00:00, 2026-05-31 22:00:00, 2026-03-31 22:00…
#> $ ts_point_quantity             <dbl> -98, -80, -71, -52, -46, -41, 0, 0, 0, 35, 30, 27, 0, 0, 0, 92, 75, 68, 0, 0, 0,…
#> $ ts_point_secondary_quantity   <dbl> 1, 1, 1, 5, 5, 5, NA, NA, NA, NA, NA, NA, NA, NA, NA, 99, 99, 99, NA, NA, NA, 95…
#> $ ts_quantity_measure_unit_name <chr> "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", NA, NA, NA, "MAW", "MAW", "MAW", NA, N…

df2 <- entsoeapi::criteria_application_results(
  eic = "10YEU-CONT-SYNC0",
  process_type = "A64",
  period_start = lubridate::ymd(x = "2026-04-01", tz = "Europe/Brussels"),
  period_end = lubridate::ymd(x = "2026-07-01", tz = "Europe/Brussels"),
  tidy_output = TRUE
)
#> 
#> ── API call ────────────────────────────────────────────────────────────────────────────────────────────────────────────
#> → https://web-api.tp.entsoe.eu/api?documentType=A45&processType=A64&Area_Domain=10YEU-CONT-SYNC0&periodStart=202603312200&periodEnd=202606302200&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Wed, 30 Dec 2026 22:08:47 GMT
#> <- Content-Type: text/xml
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: inline; filename="Results of the Criteria Application Process_202603312200-202606302200.xml"
#> <- Content-Encoding: gzip
#> <- Strict-Transport-Security: max-age=31536000
#> <- Vary: accept-encoding
#> <- X-Content-Type-Options: nosniff
#> <- 
#> ✔ response has arrived
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!

dplyr::glimpse(df2)
#> Rows: 40
#> Columns: 22
#> $ area_domain_mrid              <chr> "10YEU-CONT-SYNC0", "10YEU-CONT-SYNC0", "10YEU-CONT-SYNC0", "10YEU-CONT-SYNC0", …
#> $ area_domain_name              <chr> "Synchronous Zone of Continental Europe", "Synchronous Zone of Continental Europ…
#> $ type                          <chr> "A45", "A45", "A45", "A45", "A45", "A45", "A45", "A45", "A45", "A45", "A45", "A4…
#> $ type_def                      <chr> "Measurement Value Document", "Measurement Value Document", "Measurement Value D…
#> $ process_type                  <chr> "A64", "A64", "A64", "A64", "A64", "A64", "A64", "A64", "A64", "A64", "A64", "A6…
#> $ process_type_def              <chr> "Criteria application for instantaneous frequency", "Criteria application for in…
#> $ ts_flow_direction             <chr> "A03", "A03", "A03", NA, "A02", "A02", "A02", NA, NA, NA, "A01", "A01", "A01", "…
#> $ ts_flow_direction_def         <chr> "UP and DOWN", "UP and DOWN", "UP and DOWN", NA, "DOWN", "DOWN", "DOWN", NA, NA,…
#> $ ts_business_type              <chr> "C67", "C67", "C67", "C80", "C61", "C61", "C61", "C68", "C68", "C68", "C61", "C6…
#> $ ts_business_type_def          <chr> "Standard deviation", "Standard deviation", "Standard deviation", "Frequency and…
#> $ created_date_time             <dttm> 2026-12-30 22:08:47, 2026-12-30 22:08:47, 2026-12-30 22:08:47, 2026-12-30 22:08…
#> $ revision_number               <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,…
#> $ ts_resolution                 <chr> "P1M", "P1M", "P1M", "P3M", "P1M", "P1M", "P1M", "P1M", "P1M", "P1M", "P1M", "P1…
#> $ ts_time_interval_start        <dttm> 2026-03-31 22:00:00, 2026-03-31 22:00:00, 2026-03-31 22:00:00, 2026-03-31 22:00…
#> $ ts_time_interval_end          <dttm> 2026-06-30 22:00:00, 2026-06-30 22:00:00, 2026-06-30 22:00:00, 2026-06-30 22:00…
#> $ ts_mrid                       <dbl> 1, 1, 1, 2, 3, 3, 3, 4, 4, 4, 5, 5, 5, 6, 7, 8, 9, 9, 9, 10, 10, 10, 11, 11, 11,…
#> $ ts_point_dt_start             <dttm> 2026-03-31 22:00:00, 2026-04-30 22:00:00, 2026-05-31 22:00:00, 2026-03-31 22:00…
#> $ ts_point_quantity             <dbl> 26.0000, 23.0000, 22.0000, NA, 0.0000, 0.0000, 0.0000, 50043.0000, 50037.0000, 5…
#> $ ts_point_secondary_quantity   <dbl> NA, NA, NA, NA, NA, NA, NA, 95, 95, 95, NA, NA, NA, NA, NA, NA, NA, NA, NA, 99, …
#> $ ts_point_reason_code          <chr> NA, NA, NA, "A95", NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, N…
#> $ ts_point_reason_text          <chr> NA, NA, NA, "LFC Amprion (Load Frequency Control) - Complementary information", …
#> $ ts_quantity_measure_unit_name <chr> "MTZ", "MTZ", "MTZ", NA, "MIN", "MIN", "MIN", "MTZ", "MTZ", "MTZ", "MIN", "MIN",…
```
