# Working with EIC Codes

``` r

library(entsoeapi)
suppressPackageStartupMessages(library(dplyr))
library(cli)
suppressPackageStartupMessages(library(lubridate))
suppressPackageStartupMessages(library(kableExtra))
```

## Introduction

Energy Identification Codes (EICs) are 16-character alphanumeric codes
that uniquely identify market participants, bidding zones, transmission
lines, and other entities on the ENTSO-E platform. Understanding EICs is
essential for querying data through the entsoeapi package.

This vignette covers:

- EIC code structure and validation
- The eight EIC lookup functions
- Choosing between
  [`all_approved_eic()`](https://krose.github.io/entsoeapi/reference/all_approved_eic.md)
  and
  [`all_allocated_eic()`](https://krose.github.io/entsoeapi/reference/all_allocated_eic.md)
- Practical examples for finding and using EIC codes

## EIC Code Structure

### The 16-Character Format

EIC codes follow a specific format:

    10YDE-VE-------2
    ^^^^ ^^ ^^^^^^^
     ||  ||     ||
     ||  ||     ++-- Checksum (weighted-modulo-37)
     ||  ++-------- Country/area code
     ++------------- Type code

Example: `10YDE-VE-------2`

- `10Y` - Type code for bidding zone (Y = area)
- `DE` - Country code (Germany)
- `VE` - Area code
- `-------` - Filler characters
- `2` - Checksum character

### EIC Type Codes

The first three characters indicate the EIC type:

| Type Code | Description                   | Example                 |
|-----------|-------------------------------|-------------------------|
| `10Y`     | Bidding zones / control areas | `10YDE-VE-------2`      |
| `10X`     | Market participants           | `10X1001A1001A42F`      |
| `10Z`     | Interconnectors / tie lines   | `10Z-DE-AT---------W`   |
| `10W`     | Power system resources        | `10WGRAR-10ZDE-ENBW--Q` |
| `10V`     | Locations                     | `10V1001A1001A48H`      |
| `10T`     | Substations                   | `10T-DE-VE-------Q`     |
| `11Y`     | Accounting points             | `11YDE-1001A0001K`      |

### Checksum Validation

The package automatically validates EIC codes using the ENTSO-E
weighted-modulo-37 algorithm. Invalid codes will produce an error:

``` r

# EIC with not valid checksum - will fail
try(
  expr = energy_prices(
    eic = "ABCDEF1234567890",
    period_start = ymd("2026-01-01", tz = "Europe/Brussels"),
    period_end = ymd("2026-01-02", tz = "Europe/Brussels"),
    contract_type = "A07",
    tidy_output = TRUE
  )
)
```

## The Eight EIC Lookup Functions

The entsoeapi package provides eight functions to look up EIC codes,
organized by entity type:

### area_eic() - Bidding Zones

Returns all bidding zones and control areas:

``` r

# Get all bidding zones
zones <- area_eic()

cli_h1("Bidding Zones")
cli_text("Total zones: {nrow(zones)}")

# Find specific countries
zones |>
  filter(
    grepl(
      pattern = "Switzerland|Schweiz|Swiss",
      x = eic_long_name,
      ignore.case = TRUE
    )
  ) |>
  select(eic_code, eic_long_name, type) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

### party_eic() - Market Participants

Returns market participants (generators, traders, etc.):

``` r

# Get market participants
parties <- party_eic()

cli_h1("Market Participants")
cli_text("Total parties: {nrow(parties)}")

# Find German TSOs
parties |>
  filter(
    grepl(
      pattern = "Switzerland|Schweiz|Swiss",
      x = eic_long_name,
      ignore.case = TRUE
    )
  ) |>
  select(eic_code, eic_long_name, type) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

### accounting_point_eic() - Accounting Points

Returns accounting point EICs:

``` r

acc_points <- accounting_point_eic()

cli_h1("Accounting Points")
cli_text("Total accounting points: {nrow(acc_points)}")

# Sample entries
acc_points |>
  filter(
    grepl(
      pattern = "Switzerland|Schweiz|Swiss",
      x = eic_long_name,
      ignore.case = TRUE
    )
  ) |>
  select(eic_code, eic_long_name, type) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

### tie_line_eic() - Interconnectors

Returns transmission lines between bidding zones:

``` r

tie_lines <- tie_line_eic()

cli_h1("Tie Lines (Interconnectors)")
cli_text("Total interconnectors: {nrow(tie_lines)}")

# Find German interconnectors
tie_lines |>
  filter(
    grepl(
      pattern = "Switzerland|Schweiz|Swiss",
      x = eic_long_name,
      ignore.case = TRUE
    )
  ) |>
  select(eic_code, eic_long_name, type) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

### location_eic() - Locations

Returns location EICs (V codes):

``` r

locations <- location_eic()

cli_h1("Locations")
cli_text("Total locations: {nrow(locations)}")

locations |>
  filter(
    grepl(
      pattern = "Switzerland|Schweiz|Swiss",
      x = eic_long_name,
      ignore.case = TRUE
    )
  ) |>
  select(eic_code, eic_long_name, type) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

### resource_object_eic() - Power Resources

Returns power system resources (generating units, loads):

``` r

resources <- resource_object_eic()

cli_h1("Power Resources")
cli_text("Total resources: {nrow(resources)}")

# Find German power plants
resources |>
  filter(
    grepl(
      pattern = "KW-DE|DE-TU",
      x = eic_long_name,
      ignore.case = TRUE
    )
  ) |>
  select(eic_code, eic_long_name, type) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

### substation_eic() - Substations

Returns substation EICs (A codes):

``` r

substations <- substation_eic()

cli_h1("Substations")
cli_text("Total substations: {nrow(substations)}")

# Sample entries
substations |>
  head(12L) |>
  select(eic_code, eic_long_name, type) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

### all_approved_eic() - All Approved EICs

Combines all approved EICs into a single tibble:

``` r

all_eic <- all_approved_eic()

cli_h1("All Approved EICs")
cli_text("Total EICs: {nrow(all_eic)}")

# Count by type
all_eic |>
  count(type, sort = TRUE) |>
  mutate(pct = round(x = n / sum(n) * 100, digits = 2L)) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

## all_approved_eic() vs all_allocated_eic()

The package provides two comprehensive EIC functions with different
characteristics:

### Comparison Table

| Feature          | all_approved_eic() | all_allocated_eic() |
|------------------|--------------------|---------------------|
| Data source      | CSV downloads      | XML download        |
| Speed            | Fast (seconds)     | Slow (minutes)      |
| Update frequency | Less frequent      | More current        |
| Columns          | Standardized       | Extended details    |
| Columns returned | 11 columns         | 18 columns          |

### all_approved_eic()

Fast and efficient for most use cases:

``` r

cli_h1("all_approved_eic() - Column Details")
approved_eic <- all_approved_eic()
glimpse(approved_eic)
```

Use this function when you need:

- Quick lookups
- Basic EIC information
- Standard column structure

### all_allocated_eic()

Provides more detailed information but is slower:

``` r

cli_h1("all_allocated_eic() - Column Details")
cli_inform("Note: This function is slow (downloads ~70MB XML)")

allocated_eic <- all_allocated_eic()
glimpse(allocated_eic)
```

Column comparison between
[`all_allocated_eic()`](https://krose.github.io/entsoeapi/reference/all_allocated_eic.md)
and `all_approced_eic`:

``` r

cli_h1("all_allocated_eic()")
allocated_eic |>
  filter(eic_code == "50WG00000001997X") |>
  t() |>
  kbl(format = "pipe") |>
  cat(sep = "\n")

cli_h1("all_approved_eic()")

approved_eic |>
  filter(eic_code == "50WG00000001997X") |>
  t() |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

Use
[`all_allocated_eic()`](https://krose.github.io/entsoeapi/reference/all_allocated_eic.md)
function when you need:

- More detailed participant information
- Current allocation status
- Extended metadata

## Practical Examples

### Finding Germany’s EIC Codes

``` r

cli_h1("German bidding zones")
all_eic |>
  filter(
    grepl(
      pattern = "Germany.*bidding|area.*germany",
      x = eic_long_name,
      ignore.case = TRUE
    )
  ) |>
  select(eic_code, eic_long_name, type) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")

cli_h1("German TSOs")
party_eic() |>
  filter(
    grepl(
      pattern = "50Hertz|Amprion|TenneT|TransnetBW",
      x = eic_long_name,
      ignore.case = TRUE
    )
  ) |>
  filter(
    grepl(
      pattern = "System Operator",
      x = eic_type_function_list,
      ignore.case = TRUE
    )
  ) |>
  filter(
    grepl(
      pattern = "GmbH",
      x = eic_long_name,
      ignore.case = TRUE
    )
  ) |>
  select(eic_code, eic_long_name, type) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

### Finding Nordic Bidding Zones

``` r

cli_h1("Nordic Bidding Zones")

nordic_countries <- c("Sweden", "Norway", "Denmark", "Finland")
zones |>
  filter(eic_long_name %in% nordic_countries) |>
  select(eic_code, eic_long_name, type) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

### Finding Transmission Lines Between Countries

``` r

cli_h1("Cross-Border Transmission Lines")

# Find Germany-France interconnector
tie_line_eic() |>
  filter(
    grepl(
      pattern = "DE.*FR|FR.*DE|Germany.*France",
      x = eic_long_name,
      ignore.case = TRUE
    )
  ) |>
  select(eic_code, eic_long_name, type) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

### Combining EIC Data with API Queries

Use EIC lookups to construct queries:

``` r

cli_h1("Using EICs in Queries")
# Query intraday prices for Spain
from_ts <- ymd("2026-01-01", tz = "Europe/Brussels")
till_ts <- from_ts + days(3L)

es_prices <- energy_prices(
  eic = "10YES-REE------0",
  period_start = from_ts,
  period_end = till_ts,
  contract_type = "A07",
  tidy_output = TRUE
)

cli_alert_success("Retrieved {nrow(es_prices)} intraday price points for Spain")

# Show sample data
es_prices |>
  filter(ts_classification_sequence_position == 1L) |>
  select(
    market_agreement_type_def,
    ts_point_dt_start,
    ts_point_price_amount,
    ts_currency_unit_name
  ) |>
  head(12) |>
  kbl(format = "pipe") |>
  cat(sep = "\n")
```

## Summary

The entsoeapi package provides eight EIC lookup functions to help you
find the codes needed for your queries:

| Function | Returns | EIC Type |
|----|----|----|
| [`area_eic()`](https://krose.github.io/entsoeapi/reference/area_eic.md) | Bidding zones | Y codes |
| [`party_eic()`](https://krose.github.io/entsoeapi/reference/party_eic.md) | Market participants | X codes |
| [`accounting_point_eic()`](https://krose.github.io/entsoeapi/reference/accounting_point_eic.md) | Accounting points | Y codes |
| [`tie_line_eic()`](https://krose.github.io/entsoeapi/reference/tie_line_eic.md) | Interconnectors | Z codes |
| [`location_eic()`](https://krose.github.io/entsoeapi/reference/location_eic.md) | Locations | V codes |
| [`resource_object_eic()`](https://krose.github.io/entsoeapi/reference/resource_object_eic.md) | Power resources | W codes |
| [`substation_eic()`](https://krose.github.io/entsoeapi/reference/substation_eic.md) | Substations | A codes |
| [`all_approved_eic()`](https://krose.github.io/entsoeapi/reference/all_approved_eic.md) | All approved EICs | All types |

For comprehensive lookups, use
[`all_approved_eic()`](https://krose.github.io/entsoeapi/reference/all_approved_eic.md)
for speed or
[`all_allocated_eic()`](https://krose.github.io/entsoeapi/reference/all_allocated_eic.md)
for extended details.
