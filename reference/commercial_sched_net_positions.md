# Get Net Positions of the Commercial Schedules (12.1.F)

Commercial Schedules - Net Positions. The net position (MW) of an area
according to its day-ahead or total commercial schedules.

## Usage

``` r
commercial_sched_net_positions(
  eic = NULL,
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  contract_type = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
)
```

## Arguments

- eic:

  Energy Identification Code of the control area, bidding zone or
  country

- period_start:

  POSIXct or YYYY-MM-DD HH:MM:SS format One year range limit applies

- period_end:

  POSIXct or YYYY-MM-DD HH:MM:SS format One year range limit applies

- contract_type:

  Defaults to NULL (both types), otherwise "A01" = Day-ahead commercial
  schedules "A05" = Total commercial schedules

- tidy_output:

  Defaults to TRUE. If TRUE, then flatten nested tables.

- security_token:

  Security token for ENTSO-E transparency platform

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with the queried data.

## Details

The quantities are never negative, the direction is given by the
domains: the area is in `ts_in_domain_mrid` when it is a net importer
and in `ts_out_domain_mrid` when it is a net exporter. The other domain
is the region the net position refers to.

Without a `contract_type` the day-ahead and the total schedules are
returned together. The total contains the day-ahead one, so do not add
them; `market_agreement_type` tells them apart.

## See also

[`net_positions()`](https://krose.github.io/entsoeapi/reference/net_positions.md)
for the net positions of the implicit auctions

Other transmission endpoints:
[`costs_of_congestion_management()`](https://krose.github.io/entsoeapi/reference/costs_of_congestion_management.md),
[`countertrading()`](https://krose.github.io/entsoeapi/reference/countertrading.md),
[`cross_border_physical_flows()`](https://krose.github.io/entsoeapi/reference/cross_border_physical_flows.md),
[`day_ahead_commercial_sched()`](https://krose.github.io/entsoeapi/reference/day_ahead_commercial_sched.md),
[`expansion_and_dismantling_project()`](https://krose.github.io/entsoeapi/reference/expansion_and_dismantling_project.md),
[`forecasted_transfer_capacities()`](https://krose.github.io/entsoeapi/reference/forecasted_transfer_capacities.md),
[`intraday_cross_border_transfer_limits()`](https://krose.github.io/entsoeapi/reference/intraday_cross_border_transfer_limits.md),
[`net_transfer_capacities()`](https://krose.github.io/entsoeapi/reference/net_transfer_capacities.md),
[`redispatching_cross_border()`](https://krose.github.io/entsoeapi/reference/redispatching_cross_border.md),
[`redispatching_internal()`](https://krose.github.io/entsoeapi/reference/redispatching_internal.md),
[`total_commercial_sched()`](https://krose.github.io/entsoeapi/reference/total_commercial_sched.md)

## Examples

``` r
df <- entsoeapi::commercial_sched_net_positions(
  eic = "10YAT-APG------L",
  contract_type = "A01",
  period_start = lubridate::ymd(x = "2026-12-10", tz = "Europe/Brussels"),
  period_end = lubridate::ymd(x = "2026-12-11", tz = "Europe/Brussels"),
  tidy_output = TRUE
)
#> 
#> ── API call ────────────────────────────────────────────────────────────────────────────────────────────────────────────
#> → https://web-api.tp.entsoe.eu/api?documentType=A09&businessType=B09&contract_MarketAgreement.Type=A01&in_Domain=10YAT-APG------L&out_Domain=10YAT-APG------L&periodStart=202612092300&periodEnd=202612102300&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Wed, 30 Dec 2026 22:06:03 GMT
#> <- Content-Type: text/xml
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: inline; filename="Commercial schedules net positions_202612092300-202612102300.xml"
#> <- Content-Encoding: gzip
#> <- Strict-Transport-Security: max-age=31536000
#> <- Vary: accept-encoding
#> <- X-Content-Type-Options: nosniff
#> <- 
#> ✔ response has arrived
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!

dplyr::glimpse(df)
#> Rows: 96
#> Columns: 19
#> $ ts_in_domain_mrid             <chr> "10YAT-APG------L", "10YAT-APG------L", "10YAT-APG------L", "10YAT-APG------L", …
#> $ ts_in_domain_name             <chr> "Austria", "Austria", "Austria", "Austria", "Austria", "Austria", "Austria", "Au…
#> $ ts_out_domain_mrid            <chr> "10Y1001C--00059P", "10Y1001C--00059P", "10Y1001C--00059P", "10Y1001C--00059P", …
#> $ ts_out_domain_name            <chr> "Core CCR", "Core CCR", "Core CCR", "Core CCR", "Core CCR", "Core CCR", "Core CC…
#> $ type                          <chr> "A09", "A09", "A09", "A09", "A09", "A09", "A09", "A09", "A09", "A09", "A09", "A0…
#> $ type_def                      <chr> "Finalised schedule", "Finalised schedule", "Finalised schedule", "Finalised sch…
#> $ market_agreement_type         <chr> "A01", "A01", "A01", "A01", "A01", "A01", "A01", "A01", "A01", "A01", "A01", "A0…
#> $ market_agreement_type_def     <chr> "Daily contract", "Daily contract", "Daily contract", "Daily contract", "Daily c…
#> $ ts_business_type              <chr> "B09", "B09", "B09", "B09", "B09", "B09", "B09", "B09", "B09", "B09", "B09", "B0…
#> $ ts_business_type_def          <chr> "Net position", "Net position", "Net position", "Net position", "Net position", …
#> $ created_date_time             <dttm> 2026-12-30 22:06:03, 2026-12-30 22:06:03, 2026-12-30 22:06:03, 2026-12-30 22:06…
#> $ revision_number               <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,…
#> $ ts_resolution                 <chr> "PT15M", "PT15M", "PT15M", "PT15M", "PT15M", "PT15M", "PT15M", "PT15M", "PT15M",…
#> $ ts_time_interval_start        <dttm> 2026-12-09 23:00:00, 2026-12-09 23:00:00, 2026-12-09 23:00:00, 2026-12-09 23:00…
#> $ ts_time_interval_end          <dttm> 2026-12-10 18:30:00, 2026-12-10 18:30:00, 2026-12-10 18:30:00, 2026-12-10 18:30…
#> $ ts_mrid                       <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,…
#> $ ts_point_dt_start             <dttm> 2026-12-09 23:00:00, 2026-12-09 23:15:00, 2026-12-09 23:30:00, 2026-12-09 23:45…
#> $ ts_point_quantity             <dbl> 1657.9, 1532.9, 1384.6, 1266.9, 1000.3, 917.3, 782.3, 693.7, 815.7, 734.6, 665.5…
#> $ ts_quantity_measure_unit_name <chr> "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MA…
```
