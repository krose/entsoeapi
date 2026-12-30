
#' @title
#' Get Expansion and Dismantling Projects (9.1)
#'
#' @description
#' Query the interconnector network evolution or dismantling
#'
#' Note: since December 2026 the API rejects every request for this data
#' item (documentType A90) as "not valid", including the example of its own
#' guide, so the function returns an error until the platform serves it
#' again.
#'
#' @param eic_in Energy Identification Code of in domain
#' @param eic_out Energy Identification Code of out domain
#' @param period_start the starting date of the in-scope period
#'                     in POSIXct or YYYY-MM-DD HH:MM:SS format
#' @param period_end the ending date of the outage in-scope period
#'                   in POSIXct or YYYY-MM-DD HH:MM:SS format
#' @param business_type "B01" = for interconnector network evolution
#'                      "B02" = interconnector network dismantling
#' @param doc_status Notification document status.
#'                   "A01" for intermediate
#'                   "A02" for final
#'                   "A05" for active,
#'                   "A09" for cancelled
#'                   "A13" for withdrawn
#'                   "X01" for estimated
#' @param tidy_output Defaults to TRUE. If TRUE, then flatten nested tables.
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family transmission endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#' @importFrom checkmate assert_choice
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' \dontrun{
#' df <- entsoeapi::expansion_and_dismantling_project(
#'   eic_in = "10YSK-SEPS-----K",
#'   eic_out = "10YHU-MAVIR----U",
#'   period_start = lubridate::ymd(x = "2023-01-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2023-01-02", tz = "Europe/Brussels"),
#'   business_type = "B01",
#'   doc_status = "A05",
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df)
#' }
#'
expansion_and_dismantling_project <- function( # nolint: object_length_linter
  eic_in = NULL,
  eic_out = NULL,
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  business_type = NULL,
  doc_status = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic_in, var_name = "eic_in")
  assert_eic(eic = eic_out, var_name = "eic_out")
  check_sec_token(security_token = security_token)
  assert_choice(
    business_type,
    choices = c("B01", "B02"), null.ok = TRUE
  )
  assert_choice(
    doc_status,
    choices = c("A01", "A02", "A05", "A09", "A13", "X01"),
    null.ok = TRUE
  )
  period <- check_period(
    period_start = period_start,
    period_end = period_end
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A90",
      "&in_Domain=", eic_in,
      "&out_Domain=", eic_out,
      "&periodStart=", period$start,
      "&periodEnd=", period$end,
      "&businessType=", business_type,
      "&DocStatus=", doc_status
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Intraday Cross-Border Transfer Limits (11.3)
#'
#' @description
#' intraday cross-border transfer limits of DC links
#'
#' @param eic_in Energy Identification Code of in domain
#' @param eic_out Energy Identification Code of out domain
#' @param period_start the starting date of the in-scope period
#'                     in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end the ending date of the outage in-scope period
#'                   in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param tidy_output Defaults to TRUE. If TRUE, then flatten nested tables.
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family transmission endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df <- entsoeapi::intraday_cross_border_transfer_limits(
#'   eic_in = "10YFR-RTE------C",
#'   eic_out = "11Y0-0000-0265-K",
#'   period_start = lubridate::ymd(x = "2023-08-16", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2023-08-17", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df)
#'
intraday_cross_border_transfer_limits <- function( # nolint: object_length_linter
  eic_in = NULL,
  eic_out = NULL,
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic_in, var_name = "eic_in")
  assert_eic(eic = eic_out, var_name = "eic_out")
  check_sec_token(security_token = security_token)
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A93",
      "&in_Domain=", eic_in,
      "&out_Domain=", eic_out,
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Forecasted Transfer Capacities (11.1.A)
#'
#' @description
#' forecasted transfer capacities (MW) per direction between areas
#'
#' @param eic_in Energy Identification Code of in domain
#' @param eic_out Energy Identification Code of out domain
#' @param period_start POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param market_agreement_type Market agreement type code (mandatory)
#'                              "A01" Daily
#'                              "A02" Weekly
#'                              "A03" Monthly
#'                              "A04" Yearly
#' @param tidy_output Defaults to TRUE. If TRUE, then flatten nested tables.
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family transmission endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#' @importFrom checkmate assert_choice
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df1 <- entsoeapi::forecasted_transfer_capacities(
#'   eic_in = "10YCZ-CEPS-----N",
#'   eic_out = "10YSK-SEPS-----K",
#'   period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
#'   market_agreement_type = "A01",
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df1)
#'
#' df2 <- entsoeapi::forecasted_transfer_capacities(
#'   eic_in = "10YDK-1--------W",
#'   eic_out = "10Y1001A1001A82H",
#'   period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
#'   market_agreement_type = "A02",
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df2)
#'
forecasted_transfer_capacities <- function(
  eic_in = NULL,
  eic_out = NULL,
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  market_agreement_type = "A01",
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic_in, var_name = "eic_in")
  assert_eic(eic = eic_out, var_name = "eic_out")
  assert_choice(
    x = market_agreement_type,
    choices = c("A01", "A02", "A03", "A04")
  )
  check_sec_token(security_token = security_token)
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A61",
      "&contract_MarketAgreement.Type=", market_agreement_type,
      "&in_Domain=", eic_in,
      "&out_Domain=", eic_out,
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Day-Ahead Commercial Schedules (12.1.F)
#'
#' @description
#' Day-ahead commercial exchanges in aggregated form between
#' bidding zones per direction and market time unit.
#'
#' @param eic_in Energy Identification Code of in domain
#' @param eic_out Energy Identification Code of out domain
#' @param period_start POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param tidy_output Defaults to TRUE. If TRUE, then flatten nested tables.
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family transmission endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df1 <- entsoeapi::day_ahead_commercial_sched(
#'   eic_in = "10YCZ-CEPS-----N",
#'   eic_out = "10YSK-SEPS-----K",
#'   period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#' dplyr::glimpse(df1)
#'
#' df2 <- entsoeapi::day_ahead_commercial_sched(
#'   eic_in = "10YDK-1--------W",
#'   eic_out = "10Y1001A1001A82H",
#'   period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#' dplyr::glimpse(df2)
#'
day_ahead_commercial_sched <- function(
  eic_in = NULL,
  eic_out = NULL,
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic_in, var_name = "eic_in")
  assert_eic(eic = eic_out, var_name = "eic_out")
  check_sec_token(security_token = security_token)
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A09",
      "&contract_MarketAgreement.Type=A01",
      "&in_Domain=", eic_in,
      "&out_Domain=", eic_out,
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Total Commercial Schedules (12.1.F)
#'
#' @description
#' Aggregated capacity nominated for all time horizons
#' (including Intra-Day) corresponding to implicit and
#' explicit allocations after each nomination process.
#'
#' @param eic_in Energy Identification Code of in domain
#' @param eic_out Energy Identification Code of out domain
#' @param period_start POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param tidy_output Defaults to TRUE. If TRUE, then flatten nested tables.
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family transmission endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df1 <- entsoeapi::total_commercial_sched(
#'   eic_in = "10YCZ-CEPS-----N",
#'   eic_out = "10YSK-SEPS-----K",
#'   period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df1)
#'
#' df2 <- entsoeapi::total_commercial_sched(
#'   eic_in = "10YDK-1--------W",
#'   eic_out = "10Y1001A1001A82H",
#'   period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df2)
#'
total_commercial_sched <- function(
  eic_in = NULL,
  eic_out = NULL,
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic_in, var_name = "eic_in")
  assert_eic(eic = eic_out, var_name = "eic_out")
  check_sec_token(security_token = security_token)
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A09",
      "&contract_MarketAgreement.Type=A05",
      "&in_Domain=", eic_in,
      "&out_Domain=", eic_out,
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Cross-Border Physical Flows (12.1.G)
#'
#' @description
#' It is the measured real flow of energy between
#' the neighbouring areas on the cross borders.
#'
#' @param eic_in Energy Identification Code of in domain
#' @param eic_out Energy Identification Code of out domain
#' @param period_start POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   Minimum time interval in query response is an MTU period,
#'                   but 1 year range limit applies.
#' @param tidy_output Defaults to TRUE. If TRUE, then flatten nested tables.
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family transmission endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df1 <- entsoeapi::cross_border_physical_flows(
#'   eic_in = "10Y1001A1001A83F",
#'   eic_out = "10YCZ-CEPS-----N",
#'   period_start = lubridate::ymd(x = "2020-01-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2020-01-02", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df1)
#'
#' df2 <- entsoeapi::cross_border_physical_flows(
#'   eic_in = "10YCZ-CEPS-----N",
#'   eic_out = "10Y1001A1001A83F",
#'   period_start = lubridate::ymd(x = "2020-01-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2020-01-02", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df2)
#'
cross_border_physical_flows <- function(
  eic_in = NULL,
  eic_out = NULL,
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic_in, var_name = "eic_in")
  assert_eic(eic = eic_out, var_name = "eic_out")
  check_sec_token(security_token = security_token)
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A11",
      "&in_Domain=", eic_in,
      "&out_Domain=", eic_out,
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title title
#' Get Redispatching Cross Border (13.1.A)
#'
#' @description
#' Changes in production and load (increase or decrease) to
#' relieve congested internal lines that exceeds its capacity.
#' 100 documents limit applies!!
#'
#' @param eic_in Energy Identification Code of the control area
#' @param eic_out Energy Identification Code of the control area
#' @param period_start POSIXct or YYYY-MM-DD HH:MM:SS format
#' @param period_end POSIXct or YYYY-MM-DD HH:MM:SS format
#' @param tidy_output Defaults to TRUE. If TRUE, then flatten nested tables.
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family transmission endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' # Germany's cross-border redispatching between TenneT and 50Hertz TSO.
#' df <- entsoeapi::redispatching_cross_border(
#'   eic_in = "10YDE-EON------1",
#'   eic_out = "10YDE-VE-------2",
#'   period_start = lubridate::ymd(x = "2024-09-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2024-10-01", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df)
#'
redispatching_cross_border <- function(
  eic_in = NULL,
  eic_out = NULL,
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic_in, var_name = "eic_in")
  assert_eic(eic = eic_out, var_name = "eic_out")
  check_sec_token(security_token = security_token)
  period <- check_period(
    period_start = period_start,
    period_end = period_end
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A63",
      "&businessType=A46",
      "&in_Domain=", eic_in,
      "&out_Domain=", eic_out,
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Redispatching Internal (13.1.A)
#'
#' @description
#' Changes in production and load (increase or decrease) to
#' relieve internal congestion lines that exceeds its capacity.
#' 100 documents limit applies!!
#'
#' @param eic Energy Identification Code of the control area
#' @param period_start POSIXct or YYYY-MM-DD HH:MM:SS format
#' @param period_end POSIXct or YYYY-MM-DD HH:MM:SS format
#' @param tidy_output Defaults to TRUE. If TRUE, then flatten nested tables.
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family transmission endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' # Netherlands' internal redispatching.
#' df <- entsoeapi::redispatching_internal(
#'   eic = "10YNL----------L",
#'   period_start = lubridate::ymd(x = "2023-11-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2023-12-01", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df)
#'
redispatching_internal <- function(
  eic = NULL,
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic)
  check_sec_token(security_token = security_token)
  period <- check_period(
    period_start = period_start,
    period_end = period_end
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A63",
      "&businessType=A85",
      "&in_Domain=", eic,
      "&out_Domain=", eic,
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title title
#' Get Countertrading (13.1.B)
#'
#' @description
#' Buying or cancelling generation on different side of the border
#' to relieve congested cross-border lines that exceeds its capacity.
#' The time interval in the query response depends on duration of
#' matching counter trades
#' 100 documents limit applies!!
#'
#' @param eic_in Energy Identification Code of the control area/bidding zone
#' @param eic_out Energy Identification Code of the control area/bidding zone
#' @param period_start POSIXct or YYYY-MM-DD HH:MM:SS format
#' @param period_end POSIXct or YYYY-MM-DD HH:MM:SS format
#' @param tidy_output Defaults to TRUE. If TRUE, then flatten nested tables.
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family transmission endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' # Counter trading between Germany and Denmark.
#' df <- entsoeapi::countertrading(
#'   eic_in = "10Y1001A1001A82H",
#'   eic_out = "10YDK-1--------W",
#'   period_start = lubridate::ymd(x = "2024-09-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2024-10-01", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df)
#'
countertrading <- function(
  eic_in = NULL,
  eic_out = NULL,
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic_in, var_name = "eic_in")
  assert_eic(eic = eic_out, var_name = "eic_out")
  check_sec_token(security_token = security_token)
  period <- check_period(
    period_start = period_start,
    period_end = period_end
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A91",
      "&in_Domain=", eic_in,
      "&out_Domain=", eic_out,
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Costs of Congestion Management (13.1.C)
#'
#' @description
#' Costs of TSO for redispatching and counter trading together
#' with costs for any other remedial actions taken to relieve
#' congested lines in transmission grid.
#'
#' @param eic Energy Identification Code of the control area
#' @param period_start POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param event_nature "A46" for system Operator redispatching
#'                     "B03" for counter trade
#'                     "B04" for congestion costs
#'                     Defaults to NULL which means both of them.
#' @param tidy_output Defaults to TRUE. If TRUE, then flatten nested tables.
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family transmission endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#' @importFrom checkmate assert_choice
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' # Belgium's Costs of Congestion Management
#' df <- entsoeapi::costs_of_congestion_management(
#'   eic = "10YBE----------2",
#'   period_start = lubridate::ymd(x = "2016-01-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2016-12-31", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df)
#'
costs_of_congestion_management <- function(
  eic = NULL,
  period_start = ymd(Sys.Date() - days(x = 31L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  event_nature = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic)
  check_sec_token(security_token = security_token)
  assert_choice(
    event_nature,
    choices = c("A46", "B03", "B04"), null.ok = TRUE
  )
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A92",
      "&in_Domain=", eic,
      "&out_Domain=", eic,
      if (!is.null(event_nature)) paste0("&businessType=", event_nature),
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Net Transfer Capacities — Week/Month/Year Ahead (11.1)
#'
#' @description
#' Estimated net transfer capacities for the week-ahead,
#' month-ahead, or year-ahead time frames. For day-ahead
#' NTC, use [forecasted_transfer_capacities()] instead.
#'
#' @param eic_in Energy Identification Code of in domain
#' @param eic_out Energy Identification Code of out domain
#' @param contract_type Contract market agreement type:
#'                      "A02" = Week ahead
#'                      "A03" = Month ahead
#'                      "A04" = Year ahead
#'                      Defaults to "A02" (Week ahead)
#' @param period_start POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param tidy_output Defaults to TRUE. If TRUE, then flatten nested tables.
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family transmission endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#' @importFrom checkmate assert_choice
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df <- entsoeapi::net_transfer_capacities(
#'   eic_in = "10YCZ-CEPS-----N",
#'   eic_out = "10YSK-SEPS-----K",
#'   contract_type = "A02",
#'   period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2024-02-01", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df)
#'
net_transfer_capacities <- function(
  eic_in = NULL,
  eic_out = NULL,
  contract_type = "A02",
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic_in, var_name = "eic_in")
  assert_eic(eic = eic_out, var_name = "eic_out")
  assert_choice(x = contract_type, choices = c("A02", "A03", "A04"))
  check_sec_token(security_token = security_token)
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A61",
      "&contract_MarketAgreement.Type=", contract_type,
      "&in_Domain=", eic_in,
      "&out_Domain=", eic_out,
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Net Positions of the Commercial Schedules (12.1.F)
#'
#' @description
#' Commercial Schedules - Net Positions.
#' The net position (MW) of an area according to its day-ahead or total
#' commercial schedules.
#'
#' @details
#' The quantities are never negative, the direction is given by the domains:
#' the area is in `ts_in_domain_mrid` when it is a net importer and in
#' `ts_out_domain_mrid` when it is a net exporter. The other domain is the
#' region the net position refers to.
#'
#' Without a `contract_type` the day-ahead and the total schedules are
#' returned together. The total contains the day-ahead one, so do not add
#' them; `market_agreement_type` tells them apart.
#'
#' @param eic Energy Identification Code of the control area,
#'            bidding zone or country
#' @param period_start POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param contract_type Defaults to NULL (both types), otherwise
#'                      "A01" = Day-ahead commercial schedules
#'                      "A05" = Total commercial schedules
#' @param tidy_output Defaults to TRUE. If TRUE, then flatten nested tables.
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family transmission endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @seealso [net_positions()] for the net positions of the implicit auctions
#'
#' @importFrom lubridate ymd days
#' @importFrom checkmate assert_choice
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df <- entsoeapi::commercial_sched_net_positions(
#'   eic = "10YAT-APG------L",
#'   contract_type = "A01",
#'   period_start = lubridate::ymd(x = "2026-12-10", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2026-12-11", tz = "Europe/Brussels"),
#'   tidy_output = TRUE
#' )
#'
#' dplyr::glimpse(df)
#'
commercial_sched_net_positions <- function( # nolint: object_length_linter
  eic = NULL,
  period_start = ymd(Sys.Date() - days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  contract_type = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic)
  assert_choice(
    x = contract_type,
    choices = c("A01", "A05"),
    null.ok = TRUE
  )
  check_sec_token(security_token = security_token)
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A09",
      "&businessType=B09",
      if (!is.null(contract_type)) {
        paste0("&contract_MarketAgreement.Type=", contract_type)
      },
      "&in_Domain=", eic,
      "&out_Domain=", eic,
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}
