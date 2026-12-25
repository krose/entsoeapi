# Get Unavailability of Offshore Grid Infrastructure. (10.1.C)

Unavailability of the off-shore grid that reduce wind power feed-in
during at least one market time unit. Wind power fed in at the time of
the change in the availability is provided.

## Usage

``` r
outages_offshore_grid(
  eic = NULL,
  period_start = ymd(Sys.Date() + days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date() + days(x = 2L), tz = "Europe/Brussels"),
  doc_status = NULL,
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

  Notification document status. NULL or "A05" for active and "A13" for
  withdrawn. Defaults to NULL.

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
[`outages_prod_units()`](https://krose.github.io/entsoeapi/reference/outages_prod_units.md),
[`outages_transmission_grid()`](https://krose.github.io/entsoeapi/reference/outages_transmission_grid.md)

## Examples

``` r
df <- entsoeapi::outages_offshore_grid(
  eic = "10Y1001A1001A82H",
  period_start = lubridate::ymd(
    x = Sys.Date() - lubridate::days(x = 30L),
    tz = "Europe/Brussels"
  ),
  period_end = lubridate::ymd(x = Sys.Date(), tz = "Europe/Brussels")
)
#> 
#> ── API call ────────────────────────────────────────────────────────────────────────────────────────────────────────────
#> → https://web-api.tp.entsoe.eu/api?documentType=A79&biddingZone_Domain=10Y1001A1001A82H&periodStart=202611242300&periodEnd=202612242300&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Fri, 25 Dec 2026 20:13:12 GMT
#> <- Content-Type: application/zip
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: attachment; filename="Unavailability_of_offshore_grid_202611240654-202612151522.zip"
#> <- Strict-Transport-Security: max-age=31536000
#> <- Vary: accept-encoding
#> <- X-Content-Type-Options: nosniff
#> <- 
#> ✔ response has arrived
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/001-UNAVAILABILITY_OF_OFFSHORE_GRID_202611240654-202611242341.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/002-UNAVAILABILITY_OF_OFFSHORE_GRID_202611280511-202611280623.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/003-UNAVAILABILITY_OF_OFFSHORE_GRID_202611280511-202611280623.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/004-UNAVAILABILITY_OF_OFFSHORE_GRID_202611280511-202611280623.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/005-UNAVAILABILITY_OF_OFFSHORE_GRID_202611280511-202611280623.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/006-UNAVAILABILITY_OF_OFFSHORE_GRID_202612041057-202612051728.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/007-UNAVAILABILITY_OF_OFFSHORE_GRID_202612041057-202612051728.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/008-UNAVAILABILITY_OF_OFFSHORE_GRID_202612041058-202612051729.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/009-UNAVAILABILITY_OF_OFFSHORE_GRID_202612041140-202612051737.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/010-UNAVAILABILITY_OF_OFFSHORE_GRID_202612041144-202612051737.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/011-UNAVAILABILITY_OF_OFFSHORE_GRID_202612041224-202612051737.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/012-UNAVAILABILITY_OF_OFFSHORE_GRID_202612041225-202612051737.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/013-UNAVAILABILITY_OF_OFFSHORE_GRID_202612150024-202612150137.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/014-UNAVAILABILITY_OF_OFFSHORE_GRID_202612150024-202612150137.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/015-UNAVAILABILITY_OF_OFFSHORE_GRID_202612150024-202612151419.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/016-UNAVAILABILITY_OF_OFFSHORE_GRID_202612150024-202612151419.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/017-UNAVAILABILITY_OF_OFFSHORE_GRID_202612151512-202612151522.xml has been read in
#> ✔ /tmp/RtmpoGiygf/unzipped_18457ed0bc32/018-UNAVAILABILITY_OF_OFFSHORE_GRID_202612151513-202612151522.xml has been read in
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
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
#> Rows: 15,718
#> Columns: 27
#> $ ts_bidding_zone_domain_mrid        <chr> "10Y1001A1001A82H", "10Y1001A1001A82H", "10Y1001A1001A82H", "10Y1001A1001A8…
#> $ ts_bidding_zone_domain_name        <chr> "Germany_Luxemburg", "Germany_Luxemburg", "Germany_Luxemburg", "Germany_Lux…
#> $ ts_asset_location_name             <chr> "BORWIN EPSILON-GARREL KONVERTER 1", "BORWIN EPSILON-GARREL KONVERTER 1", "…
#> $ ts_asset_mrid                      <chr> "11T0-0000-1566-T", "11T0-0000-1566-T", "11T0-0000-1566-T", "11T0-0000-1566…
#> $ ts_asset_name                      <chr> "TTG/600/BORWIN EPSILON-GARREL KONVERTER 1/DC612", "TTG/600/BORWIN EPSILON-…
#> $ type                               <chr> "A79", "A79", "A79", "A79", "A79", "A79", "A79", "A79", "A79", "A79", "A79"…
#> $ type_def                           <chr> "Offshore grid infrastructure unavailability", "Offshore grid infrastructur…
#> $ process_type                       <chr> "A26", "A26", "A26", "A26", "A26", "A26", "A26", "A26", "A26", "A26", "A26"…
#> $ process_type_def                   <chr> "Outage information", "Outage information", "Outage information", "Outage i…
#> $ ts_business_type                   <chr> "A54", "A54", "A54", "A54", "A54", "A54", "A54", "A54", "A54", "A54", "A54"…
#> $ ts_business_type_def               <chr> "Unplanned outage", "Unplanned outage", "Unplanned outage", "Unplanned outa…
#> $ ts_asset_psr_type                  <chr> "B22", "B22", "B22", "B22", "B22", "B22", "B22", "B22", "B22", "B22", "B22"…
#> $ ts_asset_psr_type_def              <chr> "DC Link", "DC Link", "DC Link", "DC Link", "DC Link", "DC Link", "DC Link"…
#> $ created_date_time                  <dttm> 2026-11-25 05:06:20, 2026-11-25 05:06:20, 2026-11-25 05:06:20, 2026-11-25 …
#> $ reason_code                        <chr> "B18", "B18", "B18", "B18", "B18", "B18", "B18", "B18", "B18", "B18", "B18"…
#> $ reason_text                        <chr> " - Failure", " - Failure", " - Failure", " - Failure", " - Failure", " - F…
#> $ revision_number                    <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, …
#> $ unavailability_time_interval_start <dttm> 2026-11-24 06:54:00, 2026-11-24 06:54:00, 2026-11-24 06:54:00, 2026-11-24 …
#> $ unavailability_time_interval_end   <dttm> 2026-11-24 23:41:00, 2026-11-24 23:41:00, 2026-11-24 23:41:00, 2026-11-24 …
#> $ ts_resolution                      <chr> "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT…
#> $ ts_time_interval_start             <dttm> 2026-11-24 06:54:00, 2026-11-24 06:54:00, 2026-11-24 06:54:00, 2026-11-24 …
#> $ ts_time_interval_end               <dttm> 2026-11-24 23:41:00, 2026-11-24 23:41:00, 2026-11-24 23:41:00, 2026-11-24 …
#> $ ts_mrid                            <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, …
#> $ ts_point_dt_start                  <dttm> 2026-11-24 06:54:00, 2026-11-24 06:55:00, 2026-11-24 06:56:00, 2026-11-24 …
#> $ ts_production_psr_nominal_p        <dbl> 900, 900, 900, 900, 900, 900, 900, 900, 900, 900, 900, 900, 900, 900, 900, …
#> $ ts_point_quantity                  <dbl> 54, 54, 54, 54, 54, 54, 54, 54, 54, 54, 54, 54, 54, 54, 54, 54, 54, 54, 54,…
#> $ ts_quantity_measure_unit_name      <chr> "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW"…
```
