# Get Unavailability of Production Units. (15.1.C&D)

The planned and forced unavailability of production units expected to
last at least one market time unit up to 3 years ahead. The "available
capacity during the event" means the minimum available generation
capacity during the period specified.

## Usage

``` r
outages_prod_units(
  eic = NULL,
  period_start = ymd(Sys.Date() + days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date() + days(x = 2L), tz = "Europe/Brussels"),
  doc_status = NULL,
  event_nature = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
)
```

## Arguments

- eic:

  Energy Identification Code of the bidding zone/ control area (To
  extract outages of bidding zone DE-AT-LU area, it is recommended to
  send queries per control area i.e. CTA\|DE(50Hertz), CTA\|DE(Amprion),
  CTA\|DE(TeneTGer), CTA\|DE(TransnetBW),CTA\|AT,CTA\|LU but not per
  bidding zone.)

- period_start:

  the starting date of the in-scope period in POSIXct or YYYY-MM-DD
  HH:MM:SS format One year range limit applies

- period_end:

  the ending date of the outage in-scope period in POSIXct or YYYY-MM-DD
  HH:MM:SS format One year range limit applies

- doc_status:

  Notification document status. "A05" for active, "A09" for cancelled
  and "A13" for withdrawn. Defaults to NULL which means "A05" and "A09"
  together.

- event_nature:

  "A53" for planned maintenance. "A54" for unplanned outage. Defaults to
  NULL which means both of them.

- tidy_output:

  Defaults to TRUE. flatten nested tables

- security_token:

  Security token for ENTSO-E transparency platform

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with the queried data.

## See also

Other outage endpoints:
[`outages_both()`](https://krose.github.io/entsoeapi/reference/outages_both.md),
[`outages_cons_units()`](https://krose.github.io/entsoeapi/reference/outages_cons_units.md),
[`outages_fallbacks()`](https://krose.github.io/entsoeapi/reference/outages_fallbacks.md),
[`outages_gen_units()`](https://krose.github.io/entsoeapi/reference/outages_gen_units.md),
[`outages_offshore_grid()`](https://krose.github.io/entsoeapi/reference/outages_offshore_grid.md),
[`outages_transmission_grid()`](https://krose.github.io/entsoeapi/reference/outages_transmission_grid.md)

## Examples

``` r
df <- entsoeapi::outages_prod_units(
  eic = "10YFR-RTE------C",
  period_start = lubridate::ymd(
    x = Sys.Date() +
      lubridate::days(x = 1L),
    tz = "Europe/Brussels"
  ),
  period_end = lubridate::ymd(
    x = Sys.Date() +
      lubridate::days(x = 2L),
    tz = "Europe/Brussels"
  )
)
#> 
#> ── API call ────────────────────────────────────────────────────────────────────────────────────────────────────────────
#> → https://web-api.tp.entsoe.eu/api?documentType=A77&biddingZone_Domain=10YFR-RTE------C&periodStart=202612302300&periodEnd=202612312300&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Wed, 30 Dec 2026 22:20:47 GMT
#> <- Content-Type: application/zip
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: attachment; filename="Unavailability_of_production_and_generation_units_202612230900-202701111600.zip"
#> <- Strict-Transport-Security: max-age=31536000
#> <- Vary: accept-encoding
#> <- X-Content-Type-Options: nosniff
#> <- 
#> ✔ response has arrived
#> ✔ /tmp/Rtmpg9xFTf/unzipped_1959420e3858/001-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612230900-202701111600.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_1959420e3858/002-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612310600-202612311600.xml has been read in
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!

dplyr::glimpse(df)
#> Rows: 2
#> Columns: 29
#> $ ts_bidding_zone_domain_mrid             <chr> "10YFR-RTE------C", "10YFR-RTE------C"
#> $ ts_bidding_zone_domain_name             <chr> "France", "France"
#> $ ts_production_mrid                      <chr> "17W100P100P0315K", "17W100P100P0309F"
#> $ ts_production_name                      <chr> "ASTON", "SAUSSAZ"
#> $ ts_production_location_name             <chr> "FRANCE", "FRANCE"
#> $ type                                    <chr> "A77", "A77"
#> $ type_def                                <chr> "Production unavailability", "Production unavailability"
#> $ process_type                            <chr> "A26", "A26"
#> $ process_type_def                        <chr> "Outage information", "Outage information"
#> $ ts_business_type                        <chr> "A53", "A53"
#> $ ts_business_type_def                    <chr> "Planned maintenance", "Planned maintenance"
#> $ ts_production_psr_type                  <chr> "B11", "B11"
#> $ ts_production_psr_type_def              <chr> "Hydro Run-of-river head installation", "Hydro Run-of-river head insta…
#> $ created_date_time                       <dttm> 2026-12-30 17:03:00, 2025-11-25 10:10:25
#> $ reason_code                             <chr> "B19", "B19"
#> $ reason_text                             <chr> "Foreseen maintenance", "L'indisponibilité prévue n'aura pas lieu du 3…
#> $ revision_number                         <dbl> 2, 2
#> $ unavailability_time_interval_start      <dttm> 2026-12-23 09:00:00, 2026-12-31 06:00:00
#> $ unavailability_time_interval_end        <dttm> 2027-01-11 16:00:00, 2026-12-31 16:00:00
#> $ ts_available_period_resolution          <chr> "PT1M", "PT1M"
#> $ ts_available_period_time_interval_start <dttm> 2026-12-23 09:00:00, 2026-12-31 06:00:00
#> $ ts_available_period_time_interval_end   <dttm> 2027-01-11 16:00:00, 2026-12-31 16:00:00
#> $ ts_available_period_point_dt_start      <dttm> 2026-12-23 09:00:00, 2026-12-31 06:00:00
#> $ ts_mrid                                 <dbl> 1, 1
#> $ ts_production_psr_nominal_p             <dbl> 104, 150
#> $ ts_available_period_point_quantity      <dbl> 0, 0
#> $ ts_quantity_measure_unit_name           <chr> "MAW", "MAW"
#> $ doc_status_value                        <chr> NA, "A09"
#> $ doc_status                              <chr> NA, "Cancelled"
```
