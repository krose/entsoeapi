# entsoeapi (development version)

## New functionality

- `use_of_transfer_capacity()`: capacity requested, or allocated with its price, in the explicit auctions of a border (12.1.A).
- `commercial_sched_net_positions()`: net positions of the day-ahead and the total commercial schedules (12.1.F).
- `rr_and_frr_capacity_outlook()`: forecasted FRR and RR capacity for each quarter (SO GL 188.3 & 189.2).
- `criteria_application_results()`: quality measures of the frequency and of the frequency restoration control error (SO GL 185.4).
- `production_and_generation_units()`: master data of the production units and their generation units, with type, location, installed capacity and start of validity.

## Changes

- A `period_end` before the `period_start` is refused at once with a clear message. Previously the request was sent and the API refused it.
- `ts_registered_resource_name` keeps the name returned by the API where the EIC file has no name for the code, or could not be downloaded. Previously the name was `NA`.

## Miscellaneous

- None.

# entsoeapi v1.3.6 (2026-12-28)

## New functionality

- None.

## Changes

- An expired entry of the persistent EIC cache (`options(entsoeapi.cache_dir = )`) is downloaded again at once. Previously the first calls after the expiry (one day by default) failed with errors such as "argument is of length zero" or "incorrect number of dimensions", and only a retry worked.
- Outages: `outages_gen_units()`, `outages_prod_units()` and the other outage functions return when each capacity level starts, in the new column `ts_available_period_point_dt_start` (UTC), together with the start and the end of its period (`ts_available_period_time_interval_start`, `ts_available_period_time_interval_end`). Previously an outage with several capacity levels returned them without any time.
- `doc_status` (also in `all_allocated_eic()`) is translated with the status codes (`status_types`): "A09" is "Cancelled" and "A05" is "Active". Previously the message type of the same code was shown, e.g. "Finalised schedule" for a cancelled outage.
- A `period_start` on 29 February no longer fails with "missing value where TRUE/FALSE needed" in the functions with a one-year range limit.
- `period_start` and `period_end` given as text work in the functions with a range limit, too. Previously they failed with "Incompatible classes".
- `gen_installed_capacity_per_pt()` and `gen_installed_capacity_per_pu()` work without a `year`: the default is the current year, as documented. Previously the default always failed.
- `netted_volumes()`, `exchanged_volumes()`, `netted_volumes_per_border()` and `exchanged_volumes_per_border()` query the previous day by default. The former default of seven days exceeded their one-day range limit.
- A curly brace in an error message of the server is printed as it is. Previously the text between braces was evaluated as R code.
- A time series with several reasons, e.g. in `redispatching_internal()`, returns each of its points once. Previously every point was repeated for each reason, so sums came out too high. `ts_reason_code` and `ts_reason_text` (and `reason_code`, `reason_text` of a document) list all the reasons, separated by " | ".
- `ts_mrid` counts on over the pages of a long answer, e.g. in `procured_balancing_capacity()`. Previously it started from 1 on every page, so one id stood for several series.
- `imbalance_prices(tidy_output = FALSE)` nests the prices with their positions into `ts_point`, one table per series and price component. Previously the rows were split by price and `ts_point` held the positions only.
- The help of `aggregated_bids()` describes the process types "A67" and "A68" correctly: central and local selection aFRR.

## Miscellaneous

- None.

# entsoeapi v1.3.5 (2026-12-27)

## New functionality

- None.

## Changes

- Omitted points of a time series with curve type A03 now repeat the whole preceding point. When a point had several rows, only its last row was repeated: `imbalance_prices()` lost the scarcity component of every omitted quarter-hour while keeping the incentive one.
- Whether a curve type A03 series has omitted points is decided by its distinct positions, not by its number of rows, so a series with several rows per point can no longer pass as complete.
- A value that is missing from a submitted point of such a series stays `NA`. Previously it was overwritten with the value of the preceding point when the series also had omitted points.

## Miscellaneous

- None.

# entsoeapi v1.3.4 (2026-12-25)

## New functionality

- None.

## Changes

- `get_news()` retries like the data requests: up to 3 tries on an HTTP 503, 527 or 599 answer or a request that times out or loses its connection (was: 503 only). While the platform was overloaded, the `get_news()` example failed `R CMD check` with a 30-second timeout or HTTP 599 although the API answered again moments later.

## Miscellaneous

- None.

# entsoeapi v1.3.3 (2026-12-21)

## New functionality

- None.

## Changes

- A failed download of a public EIC code file is no longer cached. Previously the failure was stored as the table, so every following query in the session (and, with `entsoeapi.cache_dir` set, for up to `entsoeapi.cache_max_age` seconds across sessions) failed with "argument "subset" is missing, with no default". The next call now downloads the file again.
- When the EIC names cannot be downloaded, tidy queries still return their data: the `*_name` columns are `NA` and a warning says which file failed. Previously the whole query failed.
- `there_is_provider()` is as patient as the data requests: it waits up to 60 seconds (was 30) and retries a 503 or 599 answer up to 3 times (was no retry). The API can take 35-45 seconds to reject the probe's dummy token, and its gateway answers 599 while busy, so the probe often reported a working API as unreachable, which skipped every live test and `@examplesIf` example of the session.
- API requests also retry an HTTP 527 ("Unexpected interruption of server connection") and a request that times out or loses its connection, up to 3 tries in all (a request that fails inside a parallel batch gets one more), as they already did for 503 and 599. Requests sent in parallel are retried one by one when they fail this way, because `httr2::req_perform_parallel()` does not retry failures. `there_is_provider()` follows the same rules.

## Miscellaneous

- None.

# entsoeapi v1.3.2 (2026-12-20)

## New functionality

- None.

## Changes

- `activated_balancing_prices()` keeps the price (`ts_point_activation_price_amount`) in the tidy output. Previously only the metadata columns were returned.
- The tidy output keeps the market product type (`ts_standard_market_product_type`, `ts_original_market_product_type`, `bid_ts_standard_market_product_type`). Without it, e.g. the standard and the specific (original) product series of `activated_balancing_prices()` could not be told apart.
- `aggregated_balancing_energy_bids()` keeps the secondary quantity (`ts_point_secondary_quantity`) in the tidy output.
- `changes_to_bid_availability()` sends the `Domain` parameter the API expects. Previously every request failed with "Mandatory parameter Domain is missing".
- API errors with a JSON body report their message whatever its key is, and errors with no readable reason report the HTTP status (e.g. "HTTP 599"). Previously such errors could end in an empty message ("Either `message` or `class` must be supplied"). HTTP 599 responses are now retried like 503.
- `sharing_of_rr_and_frr_capacity()` queries by area domain (`Area_Domain`), as the API requires. Previously every request failed with "Mandatory parameter Area_Domain is missing". The function has a new, mandatory `eic` argument for the area; `eic_acquiring` and `eic_connecting` are now optional. `process_type` accepts `"A46"` (RR), `"A47"` (mFRR) and `"A51"` (aFRR); `"A56"` was dropped, because the API rejects it for this data item.
- The time zone `"CET"` has been replaced by `"Europe/Brussels"` in the default `period_start` and `period_end` values, the examples, the vignettes and the tests. `"CET"` is a legacy zone name that recent Linux distributions (e.g. Ubuntu 26.04) no longer install by default; R then silently uses UTC, which shifted the default periods by one or two hours. `"Europe/Brussels"` keeps the same offsets and daylight saving rules.

## Miscellaneous

- `expansion_and_dismantling_project()`: the API currently rejects every request for documentType A90, even the example of its own guide. The documentation says so, and the live test is skipped while the API reports this.
- The "Getting started" vignette builds even when the ENTSO-E news feed (`get_news()`) cannot be reached; the chunk then shows the error instead of failing the build.
- `there_is_provider()` waits up to 30 s (was 10 s) for the API to answer, and caches its result for the rest of the R session, so a run of examples or tests costs one probe instead of one per test. The API sometimes takes 11-17 s to answer the probe, and then every example and live test was skipped as if the API could not be reached. The new `use_cache` argument (default `TRUE`) can be set to `FALSE` to probe again.

# entsoeapi v1.3.1 (2026-10-20)

## New functionality

- None.

## Changes

- `costs_of_congestion_management()` keeps the cost amount (`ts_point_congestion_cost_price_amount`) in the tidy output. (#79)
- Point timestamps of the daily, weekly, monthly, quarterly and yearly resolutions (P1D, P7D, P1M, P3M, P1Y) are stepped in the local time zone of the market area, so each point starts at local midnight. Previously monthly steps drifted (31 Jan + 1 month gave 3 March) and DST was ignored. The local zone is inferred from the period boundaries (CET, EET, GMT or TRT). (#79)
- The A03 curve type expansion counts calendar steps exactly, so a sparse monthly series no longer loses its last month, and a sparse daily one (e.g. `forecasted_transfer_capacities()`) no longer loses half of its days. (#79)

## Miscellaneous

- None.

# entsoeapi v1.3.0 (2026-10-16)

## New functionality

- Queries that the API splits into several requests (offset pagination of large responses, and the day-by-day requests of `gen_per_gen_unit()`) are now sent in parallel. The `entsoeapi.max_parallel` option sets the concurrency (default `4`; `1` restores sequential requests). All API requests are throttled to 300 per minute, which keeps them under the platform's rate limit. For example, a 10-day `gen_per_gen_unit()` query for France went from 340 s to 79 s.
- The downloaded EIC code tables can now be cached on disk across R sessions with `options(entsoeapi.cache_dir = tools::R_user_dir("entsoeapi", "cache"))`. Entries expire after `getOption("entsoeapi.cache_max_age", 86400)` seconds. Without the option, the tables are cached in memory as before. See `?entsoeapi` for all options.

## Changes

- Converting API responses to tables is much faster. The XML parser now builds column blocks instead of one vector per output row, reads flat records such as the time series points with a single XPath query, and parses each distinct timestamp only once. A 57,600-point response converts about 10x faster (10.5 s -\> 1.0 s), and a replay of 154 real responses is about 1.8x faster overall. The output is unchanged.
- Code lookups (`*_def`, `*_name` columns) use `match()` instead of joins, and column-name conversion is cached per session.
- HTML error pages from the API now report their text, e.g. "403: Access Denied". Previously the message could be empty and end in "subscript out of bounds".

## Miscellaneous

- Lighter dependency tree: `xmlconvert` and `tidyr` have been removed from Imports, which takes the recursive hard dependencies from 47 to 31 packages (no more readr, vroom, httr, hms, purrr, ...). `tidyr` is now only suggested, for a vignette. `vctrs`, already a dependency of `dplyr`, is now imported directly, and `httr2 (>= 1.1.0)` is required.

# entsoeapi v1.2.1 (2026-10-05)

## New functionality

- None.

## Changes

- The `flow_based_allocations` function call response displays 3 further column entries `constraint_ts_mrid`, `constraint_ts_business_type`, `constraint_ts_business_type_def`
- Fixed the A03 curve type expansion: the omitted positions are now filled with the preceding position's value within the same period, instead of the last value of the curve or a value of an adjacent period. (#76, thanks @lb5676)
- Typos have fixed in the documentations.

## Miscellaneous

- The ByteCompile has set to true, so the packages is going to be byte-compiled during installation.
- The extracted files of the zip compressed API responses are cleaned up right after reading, so they are not left behind in the temporary directory anymore.

# entsoeapi v1.1.1 (2026-04-08)

## New functionality

- None.

## Changes

- Some queries are allowed to capture 1 year of the data as a maximum time span. But the leap year handling had not been elaborated yet. From this version the leap year cases are going to be handled nicely.
- Typos have fixed in the documentations.
- The `ENTSOE_PAT` is going to be checked to be in UUID v4 format from now on.
- The vignettes have been slightly adjusted.

## Miscellaneous

- The code base and the unit tests have been adjusted in such a way which makes the whole project more maintainable.

# entsoeapi v1.1.0 (2026-03-31)

## New functionality

- 4 new vignettes (Generation Mix Analysis, Getting Started with entsoeapi, Time Series Restructuring Explained, Working with EIC Codes) have been introduced.
- The `all_allocated_eic()` function has been exported.
- The `get_news()` function has been introduced.
- The ENTSO-E API is known for returning 503 (Service Unavailable) response when it's under heavy load or when a client sends too many requests. Hence we have built-in an automated backoff-and-retry mechanism.

## Changes

- Typos fixed in the documentations.
- The package `DESCRIPTION` document slightly adjusted.

## Miscellaneous

- An orphaned, not exported function and its related unit tests have been removed.

# entsoeapi v1.0.0 (2026-03-25)

## New functionality

- The `implicit_offered_transfer_capacities()` function has been introduced (we incorrectly stated earlier that this function had been introduced)
- The `explicit_offered_transfer_capacities()` function has been introduced (we incorrectly stated earlier that this function had been introduced)
- The `continuous_offered_transfer_capacities()` function has been introduced (we incorrectly stated earlier that this function had been introduced)
- The `netted_volumes_per_border()` function has been introduced (we incorrectly stated earlier that this function had been introduced)
- The `eic_functions()` and `all_allocated_eic()` functions have been introduced.
- The processing capability of `P3M` data resolution has been added to the engine.

## Changes

- The `aggregated_balancing_energy_bids()` function's `process_type` argument additionally can be set as `A67` or `A68` from now on.
- The "See Also" blocks have been added to each help.
- The result table of `imbalance_prices()` call got more columns to display.
- The `deactivation_requested_date_and_or_time_date` and the `eic_code_market_participant_street_address` columns have been added to `all_allocated_eic()` function's resulting table.
- The `gen_installed_capacity_per_pt` and the `gen_installed_capacity_per_pu` functions got a new `tidy_output` argument.
- The XML extracting engine further improved by which the `flow_based_allocations` function's resulting table composed properly from now on.
- The `tibble`, `purrr`, `tidyselect` package dependencies (Imports) removed from the code.

## Possibly breaking changes

- The `day_ahead_prices()` function has been renamed to `energy_prices()` and it allows to query day-ahead and intraday prices too.
- The resulting table's column names converted to snake case in the `party_eic()`, `area_eic()`, `accounting_point_eic()`, `tie_line_eic()`, `location_eic()`, `resource_object_eic()`, `substation_eic()` and `all_approved_eic()` function.
- The `financial_expenses_and_income_for_balancing()` renamed to `financial_expenses_and_income()`.
- The `sharing_of_frr_capacity()` renamed to `sharing_of_rr_and_frr_capacity()`.
- The `rr_actual_capacity()` removed since `rr_and_frr_actual_capacity()` covers its functionality.
- The `business_type` argument has been removed from `shares_of_fcr_capacity()` since it did not changed the result table at all.
- The `business_type` argument has been removed from `rr_and_frr_actual_capacity()` since it did not changed the result table at all.
- The `gen_wind_solar_forecasts()` does not give back list of table by `process_type` from now on; instead `process_type` has been moved into the arguments of the function call.

## Miscellaneous

- The code base simplified.
- The "architecture" vignette has been updated according to the changes.
- The package `DESCRIPTION` document slightly adjusted.

# entsoeapi v0.9.7 (2026-03-17)

## New functionality

- None.

## Miscellaneous

- The code base simplified.
- The package level constants have been placed into a standalone file.
- These dependency (Imports) packages removed from the code: `curl`, `data.table`, `fs`, `tidyselect`, `utf8`
- The `sapply()` calls have been removed from some unit tests.
- The global assignment operators have been removed from the code.
- The .github/CONTRIBUTING.md file has been created and added.
- The `DESCRIPTION` document has been updated.
- A contributor guide has been added.

# entsoeapi v0.9.6 (2026-03-12),

## New functionality

- Additional EIC assertion check has been added to each user facing functions.
- The there_is_provider() has been turned to user-facing function.
- The `architecture` vignette has been composed and added.

## Miscellaneous

- Across all R files @examples blocks replaced by @examplesIf blocks — since they require an ENTSOE_PAT env var that isn't available in CI.
- @return section has been added to each exported function.
- The cran-comments.md has been created and has been added to .Rbuildignore.
- The .urlchecker config file has been created and has been added to .Rbuildignore.
- The DESCRIPTION and the LICENSE documents have been updated.

# entsoeapi v0.9.5.1 (2026-03-09)

## New functionality

- None.

## Miscellaneous

- There seemed to be a bug in the tidy output of some functions (unrelated dates occurred twice in the tidy output). This issue has been resolved.
- The "master" git branch renamed to "main".

# entsoeapi v0.9.5.0 (2026-03-05)

## New functionality

- new area_types were introduced — 2 codes: A01, A02
- new sub_area_types were introduced — 7 codes: A01–A07
- new connection_category_types were introduced — 10 codes: E03–E12
- new customer_types were introduced — 4 codes: A01–A04

## Miscellaneous

- business_types got new value — C96
- reason_code_types got new values — B83, B84, B85

# entsoeapi v0.9.4.0 (2026-03-04)

## New functionality

- The beta version of `sharing_of_frr_capacity()` query has been introduced.

## Miscellaneous

- The progress bar and the console message formats standardized.
- New hex sticker has been created and added.
- A new da-price-spread-vignette.Rmd has been composed and added.
- CODE_OF_CONDUCT.md has been composed and added.
- The README.md has been updated.
- A top-level documentation has been added to the package.
- Minor under the hood improvements and fixes.

# entsoeapi v0.9.3.0 (2026-03-01)

## New functionality

- The beta versions of `exchanged_volumes_per_border()`, `hvdc_link_constrains()`, `changes_to_bid_availability()`, `current_balancing_state()`, `balancing_energy_bids()`, `aggregated_balancing_energy_bids()`, `procured_balancing_capacity()`, `allocation_of_cross_zonal_balancing_cap()`, `contracted_reserves()`, `activated_balancing_prices()`, `imbalance_prices()`, `imbalance_volumes()`, `financial_expenses_and_income_for_balancing()`, `fcr_total_capacity()`, `shares_of_fcr_capacity()`, `rr_and_frr_actual_capacity()` and `rr_actual_capacity()` queries have been introduced.

## Miscellaneous

- The warnings about not attached type names, eic names and definitions have been changed to simple console messages.
- Minor under the hood improvements and fixes.

# entsoeapi v0.9.2.0 (2026-02-23)

## New functionality

- The beta versions of `net_positions()`, `congestion_income()` and `allocated_transfer_capacities_3rd_countries()` queries have been introduced.

## Miscellaneous

- Minor under the hood improvements and fixes.

# entsoeapi v0.9.1.1 (2026-02-21)

## New functionality

- The beta versions of `implicit_offered_transfer_capacities()`, `explicit_offered_transfer_capacities()`, `continuous_offered_transfer_capacities()`, `flow_based_allocations()`, `auction_revenue()`, `expansion_and_dismantling_project()` and `intraday_cross_border_transfer_limits()` queries have been introduced.

## Miscellaneous

- Minor under the hood improvements and fixes.

# entsoeapi v0.9.1.0 (2026-02-20)

## New functionality

- The beta versions of `implicit_offered_transfer_capacities()`, `explicit_offered_transfer_capacities()`, `continuous_offered_transfer_capacities()`, `flow_based_allocations()`, `auction_revenue()`, `expansion_and_dismantling_project()` and `intraday_cross_border_transfer_limits()` queries have been introduced.

## Miscellaneous

- The built-in type list tables have been updated according to the ENTSO-E code list version 93.
- The 'ts_in_bidding_zone_domain_mrid' and 'ts_out_bidding_zone_domain_mrid' column related issue have been resolved in `gen_per_gen_unit()` query's tidy results.

# entsoeapi v0.9.0.1 (2026-02-14)

## New functionality

- None.

## Miscellaneous

- A minor table compositor engine issue has been resolved.

# entsoeapi v0.9.0.0 (2026-02-14)

## New functionality

- Pagination functionality has been added to outage queries.
- Day-ahead market notation has been added for `day_ahead_prices()` query result where more than one day-ahead auction are available; the column named as `ts_classification_sequence_position`.
- The missing PSR information related issue resolved in `gen_per_gen_unit()` query results.

## Miscellaneous

- some functions renamed according to the names of the transparency platform:
  - `redispatching_x_border()` \>\> `redispatching_cross_border()`
  - `transm_already_allocated_cap()` \>\> `already_allocated_total_capacity()`
  - `transm_day_ahead_comm_sched()` \>\> `day_ahead_commercial_sched()`
  - `transm_day_ahead_prices()` \>\> `day_ahead_prices()`
  - `transm_day_ahead_transf_cap()` \>\> `forecasted_transfer_capacities()`
  - `transm_total_comm_sched()` \>\> `total_commercial_sched()`
  - `transm_total_nominated_cap()` \>\> `total_nominated_capacity()`
  - `transm_x_border_phys_flow()` \>\> `cross_border_physical_flows()`
  - `gen_day_ahead()` \>\> `gen_day_ahead_forecast()`
- some functions phased out according to the transparency platform:
  - `balancing_accepted_aggr_offers()`
  - `balancing_activated_reserves()`
- attribute(s) have been modified at some function(s):
  - `elastic_demands()`
  - `already_allocated_total_capacity()`

# entsoeapi v0.8.2.0 (2025-11-16)

## New functionality

- None.

## Miscellaneous

- The xml extractor engine made more resistant to oddities in XML response of the ENTSO-E API.
- Under the hood the superseded 'httr' package functions replaced by 'httr2' package functions.
- The `period_start_update` and `period_end_update` parameters removed from `outages_gen_units()`, `outages_prod_units`, `outages_both()` and `outages_offshore_grid` functions, since those blocked the responses.

# entsoeapi v0.8.1.0 (2025-06-08)

## New functionality

- New code list documents introduced from ENTSO-E code lists version 92:
  - `analog_types`
  - `coordinate_system_types`
  - `fuel_types`
  - `market_product_types`
  - `price_component_types`
  - `timeframe_types`
  - `unit_multiplier`

## Miscellaneous

- The `document_types` code list table renamed to `message_types` to better reflect its content.
- The ENTSO-E code lists updated from version 36 to version 92. Since it contains codes created recently, the result tables of queries may show new data.
- If someone would like to use a not yet implemented endpoint/function, then notify us using the <https://github.com/krose/entsoeapi/issues> site.

# entsoeapi v0.8.0.0 (2025-01-12)

## New functionality

- None.

## Miscellaneous

- The timeseries data have not converted to table correctly in every case. The 'A03' type curves were processed in 'A01' way. (See further details [here](https://eepublicdownloads.entsoe.eu/clean-documents/EDI/Library/cim_based/Introduction_of_different_Timeseries_possibilities__curvetypes__with_ENTSO-E_electronic_document_v1.4.pdf).) This issue has been fixed.
- If someone would like to use a not yet implemented endpoint/function, then notify us using the <https://github.com/krose/entsoeapi/issues> site.

# entsoeapi v0.7.3.2 (2025-01-06)

## New functionality

- None.

## Miscellaneous

- On some endpoints the `price` field name has changed to `price`.`amount` in the response XML. So we integrated the new field name into our `xml_to_table` engine.
- If someone would like to use a not yet implemented endpoint/function, then notify us using the <https://github.com/krose/entsoeapi/issues> site.

# entsoeapi v0.7.3.1 (2025-01-02)

## New functionality

- None.

## Miscellaneous

- The ...\_eic() functions fixed. (There had been a data source URL related issue.)
- If someone would like to use a not yet implemented endpoint/function, then notify us using the <https://github.com/krose/entsoeapi/issues> site.

# entsoeapi v0.7.3.0 (2024-12-16)

## New functionality

- The `balancing_border_cap_limit()` query introduced.
- The `exchanged_volumes()` query introduced.
- The `netted_volumes()` query introduced.
- The `elastic_demands()` query introduced.

## Miscellaneous

- Further under the hood optimizations implemented.
- If someone would like to use a not yet implemented one, then notify us using the <https://github.com/krose/entsoeapi/issues> site.

# entsoeapi v0.7.2.0 (2024-10-22)

## New functionality

- The user's `security_token` value is not displayed on console and in logs any more.
- The `redispatching_internal()` query introduced.
- The `redispatching_x_border()` query introduced.
- The `countertrading()` query introduced.
- The `costs_of_congestion_management()` query introduced.

## Miscellaneous

- Under the hood optimizations (e.g. caching) implemented.
- If someone would like to use a not yet implemented one, then notify us using the <https://github.com/krose/entsoeapi/issues> site.

# entsoeapi v0.7.1.2

## Miscellaneous

- Some under-the-hood improvements related to code syntax.

# entsoeapi v0.7.1.1

## Miscellaneous

- The README has adjusted to correspond to new function names.
- Some under-the-hood improvements related to error handling.

# entsoeapi v0.7.1.0

## New functionality

- New endpoints/functions:
  - GENERATION
    - the gen_installed_capacity_per_pu (14.1.B) introduced
    - the gen_storage_mean_filling_rate (16.1.D) introduced

## Miscellaneous

- Renamed endpoint/function:
  - GENERATION
    - the gen_installed_capacity (14.1.A) renamed to gen_installed_capacity_per_pt (14.1.A)

# entsoeapi v0.7.0.0

Earlier versions contain experimental versions of API query functions, with very few standardisation.

## New functionality

- First standardised submission.
- Already available ENTSO-E API endpoints:
  - BALANCING
    - balancing_accepted_aggr_offers (17.1.D)
    - balancing_activated_reserves (17.1.E)
  - GENERATION
    - gen_day_ahead (14.1.C)
    - gen_installed_capacity (14.1.A)
    - gen_per_gen_unit (16.1.A)
    - gen_per_prod_type (16.1.B&C)
    - gen_wind_solar_forecasts (14.1.D)
  - LOAD
    - load_actual_total (6.1.A)
    - load_day_ahead_total_forecast (6.1.B)
    - load_week_ahead_total_forecast (6.1.C)
    - load_month_ahead_total_forecast (6.1.D)
    - load_year_ahead_total_forecast (6.1.E)
    - load_year_ahead_forecast_margin (8.1)
  - UNAVAILABILITY
    - outages_gen_units (15.1.A&B)
    - outages_prod_units (15.1.C&D)
    - outages_both (15.1.A&B + 15.1.C&D)
    - outages_cons_units (7.1.A&B)
    - outages_fallbacks (IFs IN 7.2, mFRR 3.11, aFRR 3.10)
    - outages_offshore_grid (10.1.A&B)
    - outages_transmission_grid (10.1.A&B)
  - TRANSMISSION
    - transm_already_allocated_cap (12.1.C)
    - transm_day_ahead_comm_sched (12.1.F)
    - transm_day_ahead_prices (12.1.D)
    - transm_day_ahead_transf_cap (11.1)
    - transm_total_comm_sched (12.1.F)
    - transm_total_nominated_cap (12.1.B)
    - transm_x_border_phys_flow (12.1.G)
