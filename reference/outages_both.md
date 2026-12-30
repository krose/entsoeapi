# Get Unavailability of Production & Generation Units (15.1.A&B + 15.1.C&D)

The planned and forced unavailability of production and generation units
expected to last at least one market time unit up to 3 years ahead. The
"available capacity during the event" means the minimum available
generation capacity during the period specified.

## Usage

``` r
outages_both(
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

  Energy Identification Code of the bidding zone/control area (To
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
[`outages_cons_units()`](https://krose.github.io/entsoeapi/reference/outages_cons_units.md),
[`outages_fallbacks()`](https://krose.github.io/entsoeapi/reference/outages_fallbacks.md),
[`outages_gen_units()`](https://krose.github.io/entsoeapi/reference/outages_gen_units.md),
[`outages_offshore_grid()`](https://krose.github.io/entsoeapi/reference/outages_offshore_grid.md),
[`outages_prod_units()`](https://krose.github.io/entsoeapi/reference/outages_prod_units.md),
[`outages_transmission_grid()`](https://krose.github.io/entsoeapi/reference/outages_transmission_grid.md)

## Examples

``` r
df <- entsoeapi::outages_both(
  eic = "10YFR-RTE------C",
  period_start = lubridate::ymd(
    x = Sys.Date() + lubridate::days(x = 1L),
    tz = "Europe/Brussels"
  ),
  period_end = lubridate::ymd(
    x = Sys.Date() + lubridate::days(x = 2L),
    tz = "Europe/Brussels"
  )
)
#> 
#> ── API call ────────────────────────────────────────────────────────────────────────────────────────────────────────────
#> → https://web-api.tp.entsoe.eu/api?documentType=A80&biddingZone_Domain=10YFR-RTE------C&periodStart=202612302300&periodEnd=202612312300&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Wed, 30 Dec 2026 22:19:23 GMT
#> <- Content-Type: application/zip
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: attachment; filename="Unavailability_of_production_and_generation_units_201803250000-209912310100.zip"
#> <- Strict-Transport-Security: max-age=31536000
#> <- Vary: accept-encoding
#> <- X-Content-Type-Options: nosniff
#> <- 
#> ✔ response has arrived
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/001-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_201803250000-203408312200.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/002-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202002220100-209912310100.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/003-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202006292130-209912310100.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/004-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202103312200-202712312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/005-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202603300500-202712171600.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/006-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202604010545-202707021500.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/007-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202604060545-202707021500.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/008-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202604060545-202710011500.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/009-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202604060545-202710011500.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/010-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202604070545-202710311600.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/011-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202604241500-202709021500.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/012-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202605290500-202705111500.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/013-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202606152200-202702122300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/014-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202606192100-202703012200.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/015-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202606290500-202804251500.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/016-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202607152200-202701081900.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/017-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202608282200-202701062200.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/018-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202608312200-209912302300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/019-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609112200-202702282300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/020-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609140530-202712311600.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/021-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609171500-202701092200.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/022-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609182100-202701032200.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/023-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609182200-202701062300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/024-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609210500-202704161500.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/025-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609252100-202702102200.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/026-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609252200-202709102200.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/027-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611020600-202612311600.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/028-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611160600-202903221600.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/029-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611202130-202706162100.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/030-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611202300-202703022300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/031-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611252300-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/032-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611252300-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/033-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611260930-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/034-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611260930-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/035-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611260930-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/036-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611260930-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/037-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612070600-202701081600.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/038-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612101600-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/039-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612101600-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/040-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612140700-202612311600.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/041-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612202200-202701251600.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/042-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612221915-202701021900.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/043-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612222300-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/044-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612232300-202701032259.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/045-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612241600-202612311600.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/046-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612251700-202701011900.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/047-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612270000-202701011900.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/048-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612302300-202701022300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/049-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612310030-202612311900.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/050-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612310130-202612310200.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/051-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612311900-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/052-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202512312300-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/053-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202606241300-202812311400.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/054-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611031730-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/055-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612280830-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/056-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612280830-202612312300.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19596f8703ba/057-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612291539-202612310600.xml has been read in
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
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> 
#> ── API call ────────────────────────────────────────────────────────────────────────────────────────────────────────────
#> → https://web-api.tp.entsoe.eu/api?documentType=A77&biddingZone_Domain=10YFR-RTE------C&periodStart=202612302300&periodEnd=202612312300&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Wed, 30 Dec 2026 22:19:36 GMT
#> <- Content-Type: application/zip
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: attachment; filename="Unavailability_of_production_and_generation_units_202612230900-202701111600.zip"
#> <- Strict-Transport-Security: max-age=31536000
#> <- Vary: accept-encoding
#> <- X-Content-Type-Options: nosniff
#> <- 
#> ✔ response has arrived
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19591bf8d186/001-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612230900-202701111600.xml has been read in
#> ✔ /tmp/Rtmpg9xFTf/unzipped_19591bf8d186/002-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612310600-202612311600.xml has been read in
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!

dplyr::glimpse(df)
#> Rows: 59
#> Columns: 31
#> $ ts_bidding_zone_domain_mrid             <chr> "10YFR-RTE------C", "10YFR-RTE------C", "10YFR-RTE------C", "10YFR-RTE…
#> $ ts_bidding_zone_domain_name             <chr> "France", "France", "France", "France", "France", "France", "France", …
#> $ ts_production_mrid                      <chr> "17W100P100P0352E", "17W100P100P0207N", "17W100P100P0208L", "17W100P10…
#> $ ts_production_name                      <chr> "CYCOFOS TV2", "FESSENHEIM 1", "FESSENHEIM 2", "HAVRE 4", "GENISSIAT",…
#> $ ts_production_psr_mrid                  <chr> "17W100P100P03396", "17W100P100P0124R", "17W100P100P0125P", "17W100P10…
#> $ ts_production_psr_name                  <chr> "CYCOFOS PL2", "FESSENHEIM 1", "FESSENHEIM 2", "HAVRE 4", "GENISSIAT G…
#> $ doc_status_value                        <chr> "A09", "A09", "A09", "A09", NA, "A09", "A09", NA, "A09", "A09", NA, NA…
#> $ doc_status                              <chr> "Cancelled", "Cancelled", "Cancelled", "Cancelled", NA, "Cancelled", "…
#> $ ts_production_location_name             <chr> "France", "FRANCE", "FRANCE", "FRANCE", "France", "France", "France", …
#> $ type                                    <chr> "A80", "A80", "A80", "A80", "A80", "A80", "A80", "A80", "A80", "A80", …
#> $ type_def                                <chr> "Generation unavailability", "Generation unavailability", "Generation …
#> $ process_type                            <chr> "A26", "A26", "A26", "A26", "A26", "A26", "A26", "A26", "A26", "A26", …
#> $ process_type_def                        <chr> "Outage information", "Outage information", "Outage information", "Out…
#> $ ts_business_type                        <chr> "A53", "A53", "A53", "A53", "A53", "A53", "A53", "A53", "A53", "A53", …
#> $ ts_business_type_def                    <chr> "Planned maintenance", "Planned maintenance", "Planned maintenance", "…
#> $ ts_production_psr_type                  <chr> "B20", "B14", "B14", "B05", "B11", "B11", "B11", "B11", "B11", "B11", …
#> $ ts_production_psr_type_def              <chr> "Other unspecified", "Nuclear unspecified", "Nuclear unspecified", "Fo…
#> $ created_date_time                       <dttm> 2025-04-10 07:45:20, 2023-11-21 15:05:05, 2023-11-21 15:10:12, 2023-1…
#> $ reason_code                             <chr> "A95", "A95", "A95", "B20", "B19", "B19", "B19", "B19", "B19", "B19", …
#> $ reason_text                             <chr> "Awaiting information - Complementary information", "For more informat…
#> $ revision_number                         <dbl> 256, 26, 10, 2, 2, 2, 3, 2, 1, 3, 11, 5, 2, 12, 2, 8, 13, 1, 8, 5, 41,…
#> $ unavailability_time_interval_start      <dttm> 2018-03-25 00:00:00, 2020-02-22 01:00:00, 2020-06-29 21:30:00, 2021-0…
#> $ unavailability_time_interval_end        <dttm> 2034-08-31 22:00:00, 2099-12-31 01:00:00, 2099-12-31 01:00:00, 2027-1…
#> $ ts_available_period_resolution          <chr> "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT1M"…
#> $ ts_available_period_time_interval_start <dttm> 2018-03-25 00:00:00, 2020-02-22 01:00:00, 2020-06-29 21:30:00, 2021-0…
#> $ ts_available_period_time_interval_end   <dttm> 2034-08-31 22:00:00, 2099-12-31 01:00:00, 2099-12-31 01:00:00, 2027-1…
#> $ ts_available_period_point_dt_start      <dttm> 2018-03-25 00:00:00, 2020-02-22 01:00:00, 2020-06-29 21:30:00, 2021-0…
#> $ ts_mrid                                 <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1…
#> $ ts_production_psr_nominal_p             <dbl> 62.0, 880.0, 880.0, 580.0, 69.8, 37.5, 37.5, 37.5, 37.5, 37.5, 182.0, …
#> $ ts_available_period_point_quantity      <dbl> 0.0000, 0.0000, 0.0000, 0.0000, 0.0000, 0.0000, 0.0000, 0.0000, 0.0000…
#> $ ts_quantity_measure_unit_name           <chr> "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", …
```
