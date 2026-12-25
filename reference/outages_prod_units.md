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
#> → https://web-api.tp.entsoe.eu/api?documentType=A77&biddingZone_Domain=10YFR-RTE------C&periodStart=202612252300&periodEnd=202612262300&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Fri, 25 Dec 2026 20:38:51 GMT
#> <- Content-Type: application/zip
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: attachment; filename="Unavailability_of_production_and_generation_units_202612230900-202701051600.zip"
#> <- Strict-Transport-Security: max-age=31536000
#> <- Vary: accept-encoding
#> <- X-Content-Type-Options: nosniff
#> <- 
#> ✔ response has arrived
#> ✔ /tmp/RtmpqB3fI7/unzipped_19152a183a1d/001-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612230900-202701051600.xml has been read in
#> ✔ /tmp/RtmpqB3fI7/unzipped_19152a183a1d/002-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612242300-202612272259.xml has been read in
#> ✔ /tmp/RtmpqB3fI7/unzipped_19152a183a1d/003-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612241700-202612281600.xml has been read in
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!

dplyr::glimpse(df)
#> Rows: 3
#> Columns: 24
#> $ ts_bidding_zone_domain_mrid        <chr> "10YFR-RTE------C", "10YFR-RTE------C", "10YFR-RTE------C"
#> $ ts_bidding_zone_domain_name        <chr> "France", "France", "France"
#> $ ts_production_mrid                 <chr> "17W100P100P0315K", "17W000001023704Q", "17W000000989065O"
#> $ ts_production_name                 <chr> "ASTON", "COMPAGNIE ELECTRIQUE DE BRETAGNE", "FR_CPCUSO_GP"
#> $ ts_production_location_name        <chr> "FRANCE", "FRANCE", "France"
#> $ type                               <chr> "A77", "A77", "A77"
#> $ type_def                           <chr> "Production unavailability", "Production unavailability", "Production unava…
#> $ process_type                       <chr> "A26", "A26", "A26"
#> $ process_type_def                   <chr> "Outage information", "Outage information", "Outage information"
#> $ ts_business_type                   <chr> "A53", "A53", "A54"
#> $ ts_business_type_def               <chr> "Planned maintenance", "Planned maintenance", "Unplanned outage"
#> $ ts_production_psr_type             <chr> "B11", "B04", "B04"
#> $ ts_production_psr_type_def         <chr> "Hydro Run-of-river head installation", "Fossil Gas", "Fossil Gas"
#> $ created_date_time                  <dttm> 2026-12-21 15:16:01, 2026-12-23 15:04:21, 2026-12-24 16:55:01
#> $ reason_code                        <chr> "B19", "B19", "B19"
#> $ reason_text                        <chr> "Foreseen maintenance", "Foreseen maintenance", "Foreseen maintenance"
#> $ revision_number                    <dbl> 1, 2, 1
#> $ unavailability_time_interval_start <dttm> 2026-12-23 09:00:00, 2026-12-24 23:00:00, 2026-12-24 17:00:00
#> $ unavailability_time_interval_end   <dttm> 2027-01-05 16:00:00, 2026-12-27 22:59:00, 2026-12-28 16:00:00
#> $ ts_available_period_resolution     <chr> "PT1M", "PT1M", "PT1M"
#> $ ts_mrid                            <dbl> 1, 1, 1
#> $ ts_production_psr_nominal_p        <dbl> 104, 446, 126
#> $ ts_available_period_point_quantity <dbl> 0, 0, 0
#> $ ts_quantity_measure_unit_name      <chr> "MAW", "MAW", "MAW"
```
