# Get Production and Generation Units (Master Data)

The production units (power plants) of an area and the generation units
they consist of, with their type, location and installed capacity.

## Usage

``` r
production_and_generation_units(
  eic = NULL,
  implementation_date = Sys.Date(),
  psr_type = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
)
```

## Arguments

- eic:

  Energy Identification Code of the bidding zone or control area

- implementation_date:

  Date or YYYY-MM-DD format, the day from which the records are needed.
  Defaults to today.

- psr_type:

  Defaults to NULL (every type), otherwise a generation type code from
  asset_types table, e.g. "B14" = Nuclear

- tidy_output:

  Defaults to TRUE. If TRUE, then flatten nested tables.

- security_token:

  Security token for ENTSO-E transparency platform

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with the queried data.

## Details

The table has one row for each generation unit. A production unit
reported without generation units has one row, too, with missing values
in the columns beginning with `ts_generating_unit_`. The columns
beginning with `ts_registered_resource_` describe the production unit,
so they repeat for each of its generation units: do not add up
`ts_registered_resource_nominal_p` over the rows. The capacities are in
MW, `high_voltage_limit` is in kV.

A change of the master data is a new record of the production unit,
valid from its `ts_implementation_date` until the next record of the
same unit. The records valid on `implementation_date` and all the later
ones are returned, so a production unit can have several records, some
of them starting in the future.

## See also

[`gen_installed_capacity_per_pu()`](https://krose.github.io/entsoeapi/reference/gen_installed_capacity_per_pu.md)
for the yearly installed capacities

Other generation endpoints:
[`gen_day_ahead_forecast()`](https://krose.github.io/entsoeapi/reference/gen_day_ahead_forecast.md),
[`gen_installed_capacity_per_pt()`](https://krose.github.io/entsoeapi/reference/gen_installed_capacity_per_pt.md),
[`gen_installed_capacity_per_pu()`](https://krose.github.io/entsoeapi/reference/gen_installed_capacity_per_pu.md),
[`gen_per_gen_unit()`](https://krose.github.io/entsoeapi/reference/gen_per_gen_unit.md),
[`gen_per_prod_type()`](https://krose.github.io/entsoeapi/reference/gen_per_prod_type.md),
[`gen_storage_mean_filling_rate()`](https://krose.github.io/entsoeapi/reference/gen_storage_mean_filling_rate.md),
[`gen_wind_solar_forecasts()`](https://krose.github.io/entsoeapi/reference/gen_wind_solar_forecasts.md)

## Examples

``` r
df <- entsoeapi::production_and_generation_units(
  eic = "10YBE----------2",
  implementation_date = "2026-01-01",
  psr_type = "B14"
)
#> 
#> ── API call ────────────────────────────────────────────────────────────────────────────────────────────────────────────
#> → https://web-api.tp.entsoe.eu/api?documentType=A95&businessType=B11&BiddingZone_Domain=10YBE----------2&Implementation_DateAndOrTime=2026-01-01&psrType=B14&securityToken=<...>
#> <- HTTP/1.1 200 OK
#> <- Date: Wed, 30 Dec 2026 22:52:26 GMT
#> <- Content-Type: text/xml
#> <- Transfer-Encoding: chunked
#> <- Connection: keep-alive
#> <- Content-Disposition: inline; filename="EXPORT_PRODUCTION_AND_GENERATION_UNITS_202611100 - 2100111300.xml"
#> <- Content-Encoding: gzip
#> <- Strict-Transport-Security: max-age=31536000
#> <- Vary: accept-encoding
#> <- X-Content-Type-Options: nosniff
#> <- 
#> ✔ response has arrived
#> ✔ Additional type names have been added!
#> 
#> ── public download ─────────────────────────────────────────────────────────────────────────────────────────────────────
#> ℹ pulling resource_object_eic table from cache
#> ✔ Additional eic names have been added!

dplyr::glimpse(df)
#> Rows: 2
#> Columns: 24
#> $ ts_bidding_zone_domain_mrid          <chr> "10YBE----------2", "10YBE----------2"
#> $ ts_bidding_zone_domain_name          <chr> "Belgium", "Belgium"
#> $ ts_registered_resource_mrid          <chr> "22WDOELX40000793", "22WTIHANG000242R"
#> $ ts_registered_resource_name          <chr> "DOEL 4", "TIHANGE 3"
#> $ ts_registered_resource_location_name <chr> "Belgium", "Belgium"
#> $ ts_generating_unit_mrid              <chr> "22WDOELX41500793", "22WTIHANG150242R"
#> $ ts_generating_unit_name              <chr> "DOEL 4", "TIHANGE 3"
#> $ ts_generating_unit_location_name     <chr> "Belgium", "Belgium"
#> $ type                                 <chr> "A95", "A95"
#> $ type_def                             <chr> "Configuration document", "Configuration document"
#> $ process_type                         <chr> "A39", "A39"
#> $ process_type_def                     <chr> "Synchronisation process", "Synchronisation process"
#> $ ts_business_type                     <chr> "B11", "B11"
#> $ ts_business_type_def                 <chr> "Production unit", "Production unit"
#> $ ts_mkt_psr_type                      <chr> "B14", "B14"
#> $ ts_mkt_psr_type_def                  <chr> "Nuclear unspecified", "Nuclear unspecified"
#> $ ts_generating_unit_psr_type          <chr> "B14", "B14"
#> $ ts_generating_unit_psr_type_def      <chr> "Nuclear unspecified", "Nuclear unspecified"
#> $ created_date_time                    <dttm> 2026-12-30 22:52:26, 2026-12-30 22:52:26
#> $ ts_implementation_date               <date> 2024-12-01, 2024-12-01
#> $ ts_mrid                              <chr> "27b4a964c17c4b6e", "5f5c710b13434b63"
#> $ ts_registered_resource_nominal_p     <dbl> 1026, 1030
#> $ ts_generating_unit_nominal_p         <dbl> 1026, 1030
#> $ high_voltage_limit                   <chr> "380", "380"
```
