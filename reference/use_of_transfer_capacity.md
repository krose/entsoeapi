# Get the Use of the Transfer Capacity (12.1.A)

Explicit Allocations - Use of the Transfer Capacity. The capacity (MW)
requested by the market participants, or the capacity allocated to them
together with its price, in the explicit auctions of a border and
direction.

## Usage

``` r
use_of_transfer_capacity(
  eic_in = NULL,
  eic_out = NULL,
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  contract_type = "A01",
  business_type = "B05",
  auction_category = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
)
```

## Arguments

- eic_in:

  Energy Identification Code of the bidding zone or control area (TSO)

- eic_out:

  Energy Identification Code of the bidding zone or control area (TSO)

- period_start:

  POSIXct or YYYY-MM-DD HH:MM:SS format One year range limit applies

- period_end:

  POSIXct or YYYY-MM-DD HH:MM:SS format One year range limit applies

- contract_type:

  Contract market agreement type, valid values can be checked from
  contract_types table; "A01" = Daily "A02" = Weekly "A03" = Monthly
  "A04" = Yearly "A06" = Long Term "A07" = Intraday "A08" = Quarterly
  Defaults to "A01" (Daily)

- business_type:

  "B05" = Capacity allocated (including price) "A43" = Capacity
  requested (without price) Defaults to "B05"

- auction_category:

  Defaults to NULL (every category), otherwise "A01" = Base "A02" = Peak
  "A03" = Off peak "A04" = Hourly

- tidy_output:

  Defaults to TRUE. If TRUE, then flatten nested tables.

- security_token:

  Security token for ENTSO-E transparency platform

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with the queried data.

## See also

Other market endpoints:
[`aggregated_bids()`](https://krose.github.io/entsoeapi/reference/aggregated_bids.md),
[`allocated_transfer_capacities_3rd_countries()`](https://krose.github.io/entsoeapi/reference/allocated_transfer_capacities_3rd_countries.md),
[`already_allocated_total_capacity()`](https://krose.github.io/entsoeapi/reference/already_allocated_total_capacity.md),
[`auction_revenue()`](https://krose.github.io/entsoeapi/reference/auction_revenue.md),
[`congestion_income()`](https://krose.github.io/entsoeapi/reference/congestion_income.md),
[`continuous_offered_transfer_capacities()`](https://krose.github.io/entsoeapi/reference/continuous_offered_transfer_capacities.md),
[`continuous_offered_transfer_capacity()`](https://krose.github.io/entsoeapi/reference/continuous_offered_transfer_capacity.md),
[`energy_prices()`](https://krose.github.io/entsoeapi/reference/energy_prices.md),
[`explicit_offered_transfer_capacities()`](https://krose.github.io/entsoeapi/reference/explicit_offered_transfer_capacities.md),
[`explicit_offered_transfer_capacity()`](https://krose.github.io/entsoeapi/reference/explicit_offered_transfer_capacity.md),
[`flow_based_allocations()`](https://krose.github.io/entsoeapi/reference/flow_based_allocations.md),
[`implicit_offered_transfer_capacities()`](https://krose.github.io/entsoeapi/reference/implicit_offered_transfer_capacities.md),
[`implicit_offered_transfer_capacity()`](https://krose.github.io/entsoeapi/reference/implicit_offered_transfer_capacity.md),
[`intraday_prices()`](https://krose.github.io/entsoeapi/reference/intraday_prices.md),
[`net_positions()`](https://krose.github.io/entsoeapi/reference/net_positions.md),
[`total_nominated_capacity()`](https://krose.github.io/entsoeapi/reference/total_nominated_capacity.md)

## Examples

``` r
df <- entsoeapi::use_of_transfer_capacity(
  eic_in = "10YBA-JPCC-----D",
  eic_out = "10YHR-HEP------M",
  contract_type = "A01",
  business_type = "B05",
  period_start = lubridate::ymd(x = "2026-12-10", tz = "Europe/Brussels"),
  period_end = lubridate::ymd(x = "2026-12-11", tz = "Europe/Brussels"),
  tidy_output = TRUE
)
#> 
#> ── API call ────────────────────────────────────────────────────────────────────────────────────────────────────────────
#> → https://web-api.tp.entsoe.eu/api?documentType=A25&businessType=B05&contract_MarketAgreement.Type=A01&in_Domain=10YBA-JPCC-----D&out_Domain=10YHR-HEP------M&periodStart=202612092300&periodEnd=202612102300&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Wed, 30 Dec 2026 22:54:50 GMT
#> <- Content-Type: text/xml
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: inline; filename="Use_of_transfer_capacity_202612092300-202612102300.xml"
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
#> Rows: 24
#> Columns: 28
#> $ ts_in_domain_mrid                   <chr> "10YBA-JPCC-----D", "10YBA-JPCC-----D", "10YBA-JPCC-----D", "10YBA-JPCC---…
#> $ ts_in_domain_name                   <chr> "Bosnia and Herzegovina", "Bosnia and Herzegovina", "Bosnia and Herzegovin…
#> $ ts_out_domain_mrid                  <chr> "10YHR-HEP------M", "10YHR-HEP------M", "10YHR-HEP------M", "10YHR-HEP----…
#> $ ts_out_domain_name                  <chr> "Croatia", "Croatia", "Croatia", "Croatia", "Croatia", "Croatia", "Croatia…
#> $ type                                <chr> "A25", "A25", "A25", "A25", "A25", "A25", "A25", "A25", "A25", "A25", "A25…
#> $ type_def                            <chr> "Allocation result document", "Allocation result document", "Allocation re…
#> $ market_agreement_type               <chr> "A01", "A01", "A01", "A01", "A01", "A01", "A01", "A01", "A01", "A01", "A01…
#> $ market_agreement_type_def           <chr> "Daily contract", "Daily contract", "Daily contract", "Daily contract", "D…
#> $ ts_auction_mrid                     <chr> "HRBA-DH-20261210-69706", "HRBA-DH-20261210-69706", "HRBA-DH-20261210-6970…
#> $ ts_auction_type                     <chr> "A02", "A02", "A02", "A02", "A02", "A02", "A02", "A02", "A02", "A02", "A02…
#> $ ts_auction_type_def                 <chr> "Explicit", "Explicit", "Explicit", "Explicit", "Explicit", "Explicit", "E…
#> $ ts_auction_category                 <chr> "A04", "A04", "A04", "A04", "A04", "A04", "A04", "A04", "A04", "A04", "A04…
#> $ ts_auction_category_def             <chr> "Hourly", "Hourly", "Hourly", "Hourly", "Hourly", "Hourly", "Hourly", "Hou…
#> $ ts_business_type                    <chr> "B05", "B05", "B05", "B05", "B05", "B05", "B05", "B05", "B05", "B05", "B05…
#> $ ts_business_type_def                <chr> "Capacity allocated (including price)", "Capacity allocated (including pri…
#> $ created_date_time                   <dttm> 2026-12-30 22:54:50, 2026-12-30 22:54:50, 2026-12-30 22:54:50, 2026-12-30…
#> $ revision_number                     <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
#> $ ts_resolution                       <chr> "PT60M", "PT60M", "PT60M", "PT60M", "PT60M", "PT60M", "PT60M", "PT60M", "P…
#> $ ts_time_interval_start              <dttm> 2026-12-09 23:00:00, 2026-12-09 23:00:00, 2026-12-09 23:00:00, 2026-12-09 …
#> $ ts_time_interval_end                <dttm> 2026-12-10 23:00:00, 2026-12-10 23:00:00, 2026-12-10 23:00:00, 2026-12-10…
#> $ ts_mrid                             <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
#> $ ts_point_dt_start                   <dttm> 2026-12-09 23:00:00, 2026-12-10 00:00:00, 2026-12-10 01:00:00, 2026-12-10…
#> $ ts_point_quantity                   <dbl> 518, 518, 518, 518, 518, 518, 517, 517, 517, 517, 517, 517, 517, 517, 517,…
#> $ ts_point_price_amount               <dbl> 0.09, 0.09, 0.31, 0.09, 0.34, 0.04, 0.02, 0.09, 0.09, 0.04, 0.02, 0.02, 0…
#> $ ts_currency_unit_name               <chr> "EUR", "EUR", "EUR", "EUR", "EUR", "EUR", "EUR", "EUR", "EUR", "EUR", "EUR…
#> $ ts_price_measure_unit_name          <chr> "MWH", "MWH", "MWH", "MWH", "MWH", "MWH", "MWH", "MWH", "MWH", "MWH", "MWH…
#> $ ts_quantity_measure_unit_name       <chr> "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW", "MAW…
#> $ ts_classification_sequence_position <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
```
