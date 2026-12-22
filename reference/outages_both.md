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
#> → https://web-api.tp.entsoe.eu/api?documentType=A80&biddingZone_Domain=10YFR-RTE------C&periodStart=202612222300&periodEnd=202612232300&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Tue, 22 Dec 2026 12:26:28 GMT
#> <- Content-Type: application/zip
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: attachment; filename="Unavailability_of_production_and_generation_units_201803250000-209912310100.zip"
#> <- Strict-Transport-Security: max-age=31536000
#> <- Vary: accept-encoding
#> <- X-Content-Type-Options: nosniff
#> <- 
#> ✔ response has arrived
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/001-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_201803250000-203408312200.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/002-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202002220100-209912310100.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/003-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202006292130-209912310100.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/004-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202103312200-202712312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/005-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202603300500-202712171600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/006-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202604010545-202707021500.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/007-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202604060545-202707021500.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/008-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202604060545-202710011500.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/009-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202604060545-202710011500.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/010-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202604070545-202710311600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/011-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202604241500-202709021500.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/012-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202605290500-202705111500.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/013-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202606152200-202702122300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/014-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202606192100-202701252200.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/015-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202606290500-202804251500.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/016-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202607152200-202701042300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/017-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202608282200-202612302200.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/018-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202608312200-209912302300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/019-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609112200-202702282300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/020-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609140530-202712311600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/021-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609171500-202612312200.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/022-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609182100-202701032200.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/023-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609182200-202701062300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/024-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609210500-202704161500.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/025-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609252100-202701312200.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/026-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202609252200-202709102200.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/027-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611020600-202612311600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/028-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611160600-202903221600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/029-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611202130-202706162100.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/030-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611202300-202703022300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/031-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611252300-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/032-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611252300-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/033-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611260930-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/034-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611260930-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/035-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611260930-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/036-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611260930-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/037-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612070600-202612241600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/038-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612091400-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/039-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612091400-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/040-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612101600-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/041-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612101600-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/042-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612140700-202612311600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/043-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612202200-202701251600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/044-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612210645-202612241600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/045-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612210700-202612231630.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/046-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612220700-202612231600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/047-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612222200-202612230700.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/048-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612222300-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/049-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612230130-202612230200.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/050-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612230330-202612230400.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/051-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612230600-202612230800.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/052-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612230730-202612231100.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/053-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612230800-202612231600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/054-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612232200-202612240800.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/055-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202512312300-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/056-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202606241300-202812311400.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/057-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202611031730-202612312300.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c1d625099/058-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612202342-202612232200.xml has been read in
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
#> ✔ Additional type names have been added!
#> ✔ Additional eic names have been added!
#> ✔ Additional definitions have been added!
#> 
#> ── API call ────────────────────────────────────────────────────────────────────────────────────────────────────────────
#> → https://web-api.tp.entsoe.eu/api?documentType=A77&biddingZone_Domain=10YFR-RTE------C&periodStart=202612222300&periodEnd=202612232300&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Tue, 22 Dec 2026 12:26:49 GMT
#> <- Content-Type: application/zip
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: attachment; filename="Unavailability_of_production_and_generation_units_202612152300-202701051600.zip"
#> <- Strict-Transport-Security: max-age=31536000
#> <- Vary: accept-encoding
#> <- X-Content-Type-Options: nosniff
#> <- 
#> ✔ response has arrived
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c2883d5d9/001-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612230600-202612231600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c2883d5d9/002-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612230700-202612231600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c2883d5d9/003-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612230900-202701051600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c2883d5d9/004-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612231400-202612231600.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c2883d5d9/005-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612152300-202612281100.xml has been read in
#> ✔ /tmp/Rtmpcv7wX2/unzipped_184c2883d5d9/006-UNAVAILABILITY_OF_PRODUCTION_AND_GENERATION_UNITS_202612211400-202612232300.xml has been read in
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
#> Rows: 64
#> Columns: 28
#> $ ts_bidding_zone_domain_mrid        <chr> "10YFR-RTE------C", "10YFR-RTE------C", "10YFR-RTE------C", "10YFR-RTE-----…
#> $ ts_bidding_zone_domain_name        <chr> "France", "France", "France", "France", "France", "France", "France", "Fran…
#> $ ts_production_mrid                 <chr> "17W100P100P0352E", "17W100P100P0207N", "17W100P100P0208L", "17W100P100P023…
#> $ ts_production_name                 <chr> "CYCOFOS TV2", "FESSENHEIM 1", "FESSENHEIM 2", "HAVRE 4", "GENISSIAT", "FR_…
#> $ ts_production_psr_mrid             <chr> "17W100P100P03396", "17W100P100P0124R", "17W100P100P0125P", "17W100P100P002…
#> $ ts_production_psr_name             <chr> "CYCOFOS PL2", "FESSENHEIM 1", "FESSENHEIM 2", "HAVRE 4", "GENISSIAT G6", "…
#> $ doc_status_value                   <chr> "A09", "A09", "A09", "A09", NA, "A09", "A09", NA, "A09", "A09", NA, NA, "A0…
#> $ doc_status                         <chr> "Finalised schedule", "Finalised schedule", "Finalised schedule", "Finalise…
#> $ ts_production_location_name        <chr> "France", "FRANCE", "FRANCE", "FRANCE", "France", "France", "France", "Fran…
#> $ type                               <chr> "A80", "A80", "A80", "A80", "A80", "A80", "A80", "A80", "A80", "A80", "A80"…
#> $ type_def                           <chr> "Generation unavailability", "Generation unavailability", "Generation unava…
#> $ process_type                       <chr> "A26", "A26", "A26", "A26", "A26", "A26", "A26", "A26", "A26", "A26", "A26"…
#> $ process_type_def                   <chr> "Outage information", "Outage information", "Outage information", "Outage i…
#> $ ts_business_type                   <chr> "A53", "A53", "A53", "A53", "A53", "A53", "A53", "A53", "A53", "A53", "A53"…
#> $ ts_business_type_def               <chr> "Planned maintenance", "Planned maintenance", "Planned maintenance", "Plann…
#> $ ts_production_psr_type             <chr> "B20", "B14", "B14", "B05", "B11", "B11", "B11", "B11", "B11", "B11", "B12"…
#> $ ts_production_psr_type_def         <chr> "Other unspecified", "Nuclear unspecified", "Nuclear unspecified", "Fossil …
#> $ created_date_time                  <dttm> 2025-04-10 07:45:20, 2023-11-21 15:05:05, 2023-11-21 15:10:12, 2023-11-21 …
#> $ reason_code                        <chr> "A95", "A95", "A95", "B20", "B19", "B19", "B19", "B19", "B19", "B19", "B19"…
#> $ reason_text                        <chr> "Awaiting information - Complementary information", "For more information p…
#> $ revision_number                    <dbl> 256, 26, 10, 2, 2, 2, 3, 2, 1, 3, 11, 5, 2, 11, 2, 7, 12, 1, 8, 5, 39, 4, 1…
#> $ unavailability_time_interval_start <dttm> 2018-03-25 00:00:00, 2020-02-22 01:00:00, 2020-06-29 21:30:00, 2021-03-31 …
#> $ unavailability_time_interval_end   <dttm> 2034-08-31 22:00:00, 2099-12-31 01:00:00, 2099-12-31 01:00:00, 2027-12-31 …
#> $ ts_available_period_resolution     <chr> "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT1M", "PT…
#> $ ts_mrid                            <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, …
#> $ ts_production_psr_nominal_p        <dbl> 62.0, 880.0, 880.0, 580.0, 69.8, 37.5, 37.5, 37.5, 37.5, 37.5, 182.0, 58.4,…
#> $ ts_available_period_point_quantity <dbl> 0.0000, 0.0000, 0.0000, 0.0000, 0.0000, 0.0000, 0.0000, 0.0000, 0.0000, 0.0…
#> $ ts_quantity_measure_unit_name      <chr> "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW"…
```
