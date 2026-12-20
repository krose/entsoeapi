# Get all Allocated Energy Identification Codes

Beware, this is a REAL SLOW function, it runs for minutes, be patient!
This function downloads all allocated energy identification codes from
this link: https://eepublicdownloads.blob.core.windows.net/
cio-lio/xml/allocated-eic-codes.xml Further details are under:
https://www.entsoe.eu/data/energy-identification-codes-eic/ It is an
alternative of
[`all_approved_eic()`](https://krose.github.io/entsoeapi/reference/all_approved_eic.md)
function call providing more details.

## Usage

``` r
all_allocated_eic()
```

## Value

A tibble of all allocated EIC codes, which contains such columns as
`revision_number`, `created_date_time`, `eic_code`, `doc_status_value`,
`doc_status`, `instance_component_attribute`, `long_name`,
`display_name`, `last_request_date`,
`deactivation_requested_date_and_or_time_date`,
`eic_code_market_participant_street_address`,
`market_participant_vat_code_name`, `market_participant_acer_code_name`,
`description`, `responsible_market_participant_mrid`, `function_names`
and `parent_market_document_mrid`

## Examples

``` r
eic_all <- entsoeapi::all_allocated_eic()
#> 
#> ── public download ─────────────────────────────────────────────────────────────────────────────────────────────────────
#> ℹ downloading all_allocated_eic table ...
#> <- HTTP/1.1 200 OK
#> <- Content-Length: 50444743
#> <- Content-Type: application/octet-stream
#> <- Content-MD5: xhz/pQ0xWlbS7Zw0CNgCeA==
#> <- Last-Modified: Sun, 20 Dec 2026 01:15:23 GMT
#> <- ETag: 0x8DF5E36B945DB6D
#> <- Vary: Origin
#> <- Server: Windows-Azure-Blob/1.0 Microsoft-HTTPAPI/2.0
#> <- x-ms-request-id: 8fbb32d2-101e-0085-2bcc-904637000000
#> <- x-ms-version: 2009-09-19
#> <- x-ms-lease-status: unlocked
#> <- x-ms-blob-type: BlockBlob
#> <- Date: Sun, 20 Dec 2026 21:55:23 GMT
#> <- 
#> ✔ response has arrived
#> converting ■■■■■                             13% | ETA:  7s
#> converting ■■■■■■                            15% | ETA:  7s
#> converting ■■■■■■■■■■■■■■■■                  49% | ETA:  4s
#> converting ■■■■■■■■■■■■■■■■■■■■■■■■■■■■      90% | ETA:  1s
#> converting ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s

dplyr::glimpse(eic_all)
#> Rows: 79,541
#> Columns: 16
#> $ revision_number                              <chr> "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", …
#> $ created_date_time                            <chr> "2026-12-20T01:15:14Z", "2026-12-20T01:15:14Z", "2026-12-20T01:15…
#> $ eic_code                                     <chr> "10T-1001-10010AS", "10T1001A1001A012", "10T1001A1001A020", "10T1…
#> $ doc_status_value                             <chr> "A05", "A05", "A05", "A05", "A05", "A05", "A05", "A05", "A05", "A…
#> $ doc_status                                   <chr> "Control block area schedule", "Control block area schedule", "Co…
#> $ instance_component_attribute                 <chr> "International", "International", "International", "International…
#> $ long_name                                    <chr> "Tie Line Koman-KosovoB", "Urosevac_Skopje", "Prizren_Fierza", "P…
#> $ display_name                                 <chr> "L_KOM-KOSB", "L_UROSEV_SKOPJE", "L_PRIZRE_FIERZA", "L_PEC_RIBARE…
#> $ last_request_date                            <chr> "2018-10-31", "2014-12-29", "2014-12-29", "2014-12-29", "2014-12-…
#> $ responsible_market_participant_mrid          <chr> "10XAL-KESH-----J", NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, N…
#> $ description                                  <chr> "Tieline", "Tieline", "Tieline", "Tieline", "Tieline", "Tieline",…
#> $ function_names                               <chr> "Tieline", "Tieline", "Tieline", "Tieline", "Tieline", "Tieline",…
#> $ deactivation_requested_date_and_or_time_date <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, N…
#> $ market_participant_vat_code_name             <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, N…
#> $ market_participant_acer_code_name            <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, N…
#> $ parent_market_document_mrid                  <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, N…
```
