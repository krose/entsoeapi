
#' @title
#' Get Unavailability of Production & Generation Units (15.1.A&B + 15.1.C&D)
#'
#' @description
#' The planned and forced unavailability of production and
#' generation units expected to last at least one market time unit
#' up to 3 years ahead. The "available capacity during the event"
#' means the minimum available generation capacity during the period specified.
#'
#' @param eic Energy Identification Code of the bidding zone/control area
#'        (To extract outages of bidding zone DE-AT-LU area,
#'        it is recommended to send queries per control area
#'        i.e. CTA|DE(50Hertz), CTA|DE(Amprion), CTA|DE(TeneTGer),
#'        CTA|DE(TransnetBW),CTA|AT,CTA|LU but not per bidding zone.)
#' @param period_start the starting date of the in-scope period
#'                     in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end the ending date of the outage in-scope period
#'                   in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param doc_status Notification document status. "A05" for active,
#'                   "A09" for cancelled and "A13" for withdrawn.
#'                   Defaults to NULL which means "A05" and "A09" together.
#' @param event_nature "A53" for planned maintenance.
#'                      "A54" for unplanned outage.
#'                      Defaults to NULL which means both of them.
#' @param tidy_output Defaults to TRUE. flatten nested tables
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family outage endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#' @importFrom dplyr bind_rows
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df <- entsoeapi::outages_both(
#'   eic = "10YFR-RTE------C",
#'   period_start = lubridate::ymd(
#'     x = Sys.Date() + lubridate::days(x = 1L),
#'     tz = "Europe/Brussels"
#'   ),
#'   period_end = lubridate::ymd(
#'     x = Sys.Date() + lubridate::days(x = 2L),
#'     tz = "Europe/Brussels"
#'   )
#' )
#'
#' dplyr::glimpse(df)
#'
outages_both <- function(
  eic = NULL,
  period_start = ymd(Sys.Date() + days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date() + days(x = 2L), tz = "Europe/Brussels"),
  doc_status = NULL,
  event_nature = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  # a failing part is reported as a message and skipped, so the other
  # part is still returned (tryCatch() keeps the error itself quiet,
  # unlike try(), which prints it to stderr as well)
  fetch_part <- function(fetch_fn, part_name) {
    tryCatch(
      expr = fetch_fn(
        eic = eic,
        period_start = period_start,
        period_end = period_end,
        doc_status = doc_status,
        event_nature = event_nature,
        tidy_output = tidy_output,
        security_token = security_token
      ),
      error = \(e) {
        message(
          "Get unavailability of ", part_name, " error: ",
          conditionMessage(e)
        )
        NULL
      }
    )
  }
  tbl_gu <- fetch_part(
    fetch_fn = outages_gen_units,
    part_name = "generation units"
  )
  tbl_pu <- fetch_part(
    fetch_fn = outages_prod_units,
    part_name = "production units"
  )

  # append the results and return
  list(tbl_gu, tbl_pu) |>
    Filter(f = length) |>
    bind_rows()
}


#' @title
#' Get Unavailability of Generation Units. (15.1.A&B)
#'
#' @description
#' The planned and forced unavailability of generation units
#' expected to last at least one market time unit up to 3 years
#' ahead.
#' The "available capacity during the event" means the minimum
#' available generation capacity during the period specified.
#'
#' @param eic Energy Identification Code of the bidding zone/
#'            control area
#'            (To extract outages of bidding zone DE-AT-LU area,
#'            it is recommended to send queries per control area
#'            i.e. CTA|DE(50Hertz), CTA|DE(Amprion),
#'            CTA|DE(TeneTGer),CTA|DE(TransnetBW), CTA|AT,CTA|LU
#'            but not per bidding zone.)
#' @param period_start the starting date of the in-scope period
#'                     in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end the ending date of the outage in-scope period
#'                   in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param doc_status Notification document status.
#'                   "A05" for active,
#'                   "A09" for cancelled
#'                   "A13" for withdrawn.
#'                   Defaults to NULL which means "A05" and "A09" together.
#' @param event_nature "A53" for planned maintenance.
#'                      "A54" for unplanned outage.
#'                      Defaults to NULL which means both of them.
#' @param tidy_output Defaults to TRUE. flatten nested tables
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family outage endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#' @importFrom checkmate assert_choice
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df <- entsoeapi::outages_gen_units(
#'   eic = "10YFR-RTE------C",
#'   period_start = lubridate::ymd(
#'     x = Sys.Date() + lubridate::days(x = 1L),
#'     tz = "Europe/Brussels"
#'   ),
#'   period_end = lubridate::ymd(
#'     x = Sys.Date() + lubridate::days(x = 2L),
#'     tz = "Europe/Brussels"
#'   )
#' )
#'
#' dplyr::glimpse(df)
#'
outages_gen_units <- function(
  eic = NULL,
  period_start = ymd(Sys.Date() + days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date() + days(x = 2L), tz = "Europe/Brussels"),
  doc_status = NULL,
  event_nature = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic)
  check_sec_token(security_token = security_token)
  assert_choice(
    x = doc_status,
    choices = c("A05", "A09", "A13"), null.ok = TRUE
  )
  assert_choice(
    x = event_nature,
    choices = c("A53", "A54"), null.ok = TRUE
  )
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A80",
      "&biddingZone_Domain=", eic,
      if (!is.null(doc_status)) paste0("&docStatus=", doc_status),
      if (!is.null(event_nature)) paste0("&businessType=", event_nature),
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Unavailability of Production Units. (15.1.C&D)
#'
#' @description
#' The planned and forced unavailability of production units
#' expected to last at least one market time unit up to
#' 3 years ahead.
#' The "available capacity during the event" means the minimum
#' available generation capacity during the period specified.
#'
#' @param eic Energy Identification Code of the bidding zone/
#'            control area (To extract outages of bidding zone
#'            DE-AT-LU area, it is recommended to send queries
#'            per control area i.e. CTA|DE(50Hertz), CTA|DE(Amprion),
#'            CTA|DE(TeneTGer), CTA|DE(TransnetBW),CTA|AT,CTA|LU
#'            but not per bidding zone.)
#' @param period_start the starting date of the in-scope period
#'                     in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end the ending date of the outage in-scope period
#'                   in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param doc_status Notification document status. "A05" for active,
#'                   "A09" for cancelled and "A13" for withdrawn.
#'                   Defaults to NULL which means "A05" and "A09" together.
#' @param event_nature "A53" for planned maintenance.
#'                      "A54" for unplanned outage.
#'                      Defaults to NULL which means both of them.
#' @param tidy_output Defaults to TRUE. flatten nested tables
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family outage endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#' @importFrom checkmate assert_choice
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df <- entsoeapi::outages_prod_units(
#'   eic = "10YFR-RTE------C",
#'   period_start = lubridate::ymd(
#'     x = Sys.Date() +
#'       lubridate::days(x = 1L),
#'     tz = "Europe/Brussels"
#'   ),
#'   period_end = lubridate::ymd(
#'     x = Sys.Date() +
#'       lubridate::days(x = 2L),
#'     tz = "Europe/Brussels"
#'   )
#' )
#'
#' dplyr::glimpse(df)
#'
outages_prod_units <- function(
  eic = NULL,
  period_start = ymd(Sys.Date() + days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date() + days(x = 2L), tz = "Europe/Brussels"),
  doc_status = NULL,
  event_nature = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic)
  check_sec_token(security_token = security_token)
  assert_choice(
    doc_status,
    choices = c("A05", "A09", "A13"), null.ok = TRUE
  )
  assert_choice(
    event_nature,
    choices = c("A53", "A54"), null.ok = TRUE
  )
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A77",
      "&biddingZone_Domain=", eic,
      if (!is.null(doc_status)) paste0("&docStatus=", doc_status),
      if (!is.null(event_nature)) paste0("&businessType=", event_nature),
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Unavailability of Offshore Grid Infrastructure. (10.1.C)
#'
#' @description
#' Unavailability of the off-shore grid that reduce wind power
#' feed-in during at least one market time unit.
#' Wind power fed in at the time of the change in the availability
#' is provided.
#'
#' @param eic Energy Identification Code of the bidding zone/
#'            control area (To extract outages of bidding zone
#'            DE-AT-LU area, it is recommended to send queries
#'            per control area i.e. CTA|DE(50Hertz), CTA|DE(Amprion),
#'            CTA|DE(TeneTGer), CTA|DE(TransnetBW),CTA|AT,CTA|LU
#'            but not per bidding zone.)
#' @param period_start the starting date of the in-scope period
#'                     in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end the ending date of the outage in-scope period
#'                   in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param doc_status Notification document status. NULL or "A05"
#'                   for active and "A13" for withdrawn.
#'                   Defaults to NULL.
#' @param tidy_output Defaults to TRUE. flatten nested tables
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family outage endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#' @importFrom checkmate assert_choice
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df <- entsoeapi::outages_offshore_grid(
#'   eic = "10Y1001A1001A82H",
#'   period_start = lubridate::ymd(
#'     x = Sys.Date() - lubridate::days(x = 30L),
#'     tz = "Europe/Brussels"
#'   ),
#'   period_end = lubridate::ymd(x = Sys.Date(), tz = "Europe/Brussels")
#' )
#'
#' dplyr::glimpse(df)
#'
outages_offshore_grid <- function(
  eic = NULL,
  period_start = ymd(Sys.Date() + days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date() + days(x = 2L), tz = "Europe/Brussels"),
  doc_status = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic)
  check_sec_token(security_token = security_token)
  assert_choice(
    doc_status,
    choices = c("A05", "A09", "A13"), null.ok = TRUE
  )
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A79",
      "&biddingZone_Domain=", eic,
      if (!is.null(doc_status)) paste0("&docStatus=", doc_status),
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Unavailability of Consumption Units. (7.1.A&B)
#'
#' @description
#' Unavailability of consumption units in aggregated form.
#' All planned and forced outages in selected area are
#' aggregated according to the market time unit. The list of
#' specific consumption units are not provided.
#'
#' @param eic Energy Identification Code of the bidding zone/
#'            control area
#'            (To extract outages of bidding zone DE-AT-LU area,
#'            it is recommended to send queries per control area
#'            i.e. CTA|DE(50Hertz), CTA|DE(Amprion), CTA|DE(TeneTGer),
#'            CTA|DE(TransnetBW),CTA|AT,CTA|LU but not per bidding zone.)
#' @param period_start the starting date of the in-scope period
#'                     in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end the ending date of the outage in-scope period
#'                   in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param period_start_update notification submission/update starting date
#'                            in POSIXct or YYYY-MM-DD HH:MM:SS format
#' @param period_end_update notification submission/update ending date
#'                          in POSIXct or YYYY-MM-DD HH:MM:SS format
#' @param doc_status Notification document status. "A05" for active,
#'                   "A09" for cancelled and "A13" for withdrawn.
#'                   Defaults to NULL which means "A05" and "A09" together.
#' @param event_nature "A53" for planned maintenance.
#'                      "A54" for unplanned outage.
#'                      Defaults to NULL which means both of them.
#' @param tidy_output Defaults to TRUE. flatten nested tables
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family outage endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#' @importFrom checkmate assert_choice
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df <- entsoeapi::outages_cons_units(
#'   eic = "10YFI-1--------U",
#'   period_start = lubridate::ymd(x = "2024-04-10", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2024-04-11", tz = "Europe/Brussels")
#' )
#'
#' dplyr::glimpse(df)
#'
outages_cons_units <- function(
  eic = NULL,
  period_start = ymd(Sys.Date() + days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date() + days(x = 2L), tz = "Europe/Brussels"),
  period_start_update = NULL,
  period_end_update = NULL,
  doc_status = NULL,
  event_nature = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic)
  check_sec_token(security_token = security_token)
  assert_choice(
    doc_status,
    choices = c("A05", "A09", "A13"), null.ok = TRUE
  )
  assert_choice(
    event_nature,
    choices = c("A53", "A54"), null.ok = TRUE
  )
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A76",
      "&biddingZone_Domain=", eic,
      if (!is.null(doc_status)) paste0("&docStatus=", doc_status),
      if (!is.null(event_nature)) paste0("&businessType=", event_nature),
      if (!is.null(period_start_update) && !is.null(period_end_update)) {
        period_update <- check_period(
          period_start = period_start_update,
          period_end = period_end_update
        )
        paste0(
          "&periodStartUpdate=", period_update$start,
          "&periodEndUpdate=", period_update$end
        )
      },
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Unavailability of Transmission Infrastructure. (10.1.A&B)
#'
#' @description
#' The planned and forced unavailability, including changes in
#' unavailability of interconnections in the transmission grid
#' that reduce transfer capacities between areas during at least
#' one market time unit including information about new
#' net transfer capacity.
#'
#' @param eic_in Energy Identification Code of the IN bidding zone area
#' @param eic_out Energy Identification Code of the OUT bidding zone area
#' @param period_start the starting date of the in-scope period
#'                     in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end the ending date of the outage in-scope period
#'                   in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param period_start_update notification submission/update starting date
#'                            in POSIXct or YYYY-MM-DD HH:MM:SS format
#' @param period_end_update notification submission/update ending date
#'                          in POSIXct or YYYY-MM-DD HH:MM:SS format
#' @param doc_status Notification document status. "A05" for active,
#'                   "A09" for cancelled and "A13" for withdrawn.
#'                   Defaults to NULL which means "A05" and "A09" together.
#' @param event_nature "A53" for planned maintenance.
#'                     "A54" for unplanned outage.
#'                     Defaults to NULL which means both of them.
#' @param tidy_output Defaults to TRUE. flatten nested tables
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family outage endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#' @importFrom checkmate assert_choice
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df <- entsoeapi::outages_transmission_grid(
#'   eic_in = "10YFR-RTE------C",
#'   eic_out = "10Y1001A1001A82H",
#'   period_start = lubridate::ymd(
#'     x = Sys.Date() + lubridate::days(x = 1),
#'     tz = "Europe/Brussels"
#'   ),
#'   period_end = lubridate::ymd(
#'     x = Sys.Date() + lubridate::days(x = 2),
#'     tz = "Europe/Brussels"
#'   ),
#'   period_start_update = lubridate::ymd(
#'     x = Sys.Date() - lubridate::days(x = 7),
#'     tz = "Europe/Brussels"
#'   ),
#'   period_end_update = lubridate::ymd(x = Sys.Date(), tz = "Europe/Brussels")
#' )
#'
#' dplyr::glimpse(df)
#'
outages_transmission_grid <- function(
  eic_in = NULL,
  eic_out = NULL,
  period_start = ymd(Sys.Date() + days(x = 1L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date() + days(x = 3L), tz = "Europe/Brussels"),
  period_start_update = NULL,
  period_end_update = NULL,
  doc_status = NULL,
  event_nature = NULL,
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic_in, var_name = "eic_in")
  assert_eic(eic = eic_out, var_name = "eic_out")
  check_sec_token(security_token = security_token)
  assert_choice(
    doc_status,
    choices = c("A05", "A09", "A13"), null.ok = TRUE
  )
  assert_choice(
    event_nature,
    choices = c("A53", "A54"), null.ok = TRUE
  )
  period <- check_period(
    period_start = period_start,
    period_end = period_end,
    period_length = "1 year"
  )

  # send GET request and return with the extracted response
  run_api_query(
    query_string = paste0(
      "documentType=A78",
      "&in_Domain=", eic_in,
      "&out_domain=", eic_out,
      if (!is.null(doc_status)) paste0("&docStatus=", doc_status),
      if (!is.null(event_nature)) paste0("&businessType=", event_nature),
      if (!is.null(period_start_update) && !is.null(period_end_update)) {
        period_update <- check_period(
          period_start = period_start_update,
          period_end = period_end_update
        )
        paste0(
          "&periodStartUpdate=", period_update$start,
          "&periodEndUpdate=", period_update$end
        )
      },
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}


#' @title
#' Get Fall-Back Procedures. (IFs IN 7.2, mFRR 3.11, aFRR 3.10)
#'
#' @description
#' It publishes of application of fall back procedures by participants
#' in European platforms as a result of disconnection of DSO from
#' the European platform, unavailability of European platform itself
#' (planned or unplanned outage) or the situation where the algorithm
#' used on the platform fails or does not find solution.
#'
#' @param eic Energy Identification Code of the bidding zone/
#'            control area
#' @param period_start the starting date of the in-scope period
#'                     in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                     One year range limit applies
#' @param period_end the ending date of the outage in-scope period
#'                   in POSIXct or YYYY-MM-DD HH:MM:SS format
#'                   One year range limit applies
#' @param process_type "A47" = mFRR
#'                     "A51" = aFRR
#'                     "A63" = imbalance netting
#'                     defaults to "A63"
#' @param event_nature "C47" = Disconnection,
#'                   "A53" = Planned maintenance,
#'                   "A54": Unplanned outage,
#'                   "A83" = Auction cancellation (used in case
#'                   no solution found or algorithm failure);
#'                   Defaults to "A53".
#' @param tidy_output Defaults to TRUE. flatten nested tables
#' @param security_token Security token for ENTSO-E transparency platform
#'
#' @family outage endpoints
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @importFrom lubridate ymd days
#' @importFrom checkmate assert_choice
#'
#' @export
#'
#' @examplesIf there_is_provider() && nchar(Sys.getenv("ENTSOE_PAT")) > 0L
#' df <- entsoeapi::outages_fallbacks(
#'   eic = "10YBE----------2",
#'   period_start = lubridate::ymd(x = "2023-01-01", tz = "Europe/Brussels"),
#'   period_end = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
#'   process_type = "A51",
#'   event_nature = "C47")
#'
#' dplyr::glimpse(df)
#'
outages_fallbacks <- function(
  eic = NULL,
  period_start = ymd(Sys.Date() - days(x = 7L), tz = "Europe/Brussels"),
  period_end = ymd(Sys.Date(), tz = "Europe/Brussels"),
  process_type = "A63",
  event_nature = "A53",
  tidy_output = TRUE,
  security_token = Sys.getenv("ENTSOE_PAT")
) {
  assert_eic(eic = eic)
  assert_choice(process_type, choices = c("A47", "A51", "A63"))
  assert_choice(
    event_nature,
    choices = c("C47", "A53", "A54", "A83")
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
      "documentType=A53",
      "&biddingZone_Domain=", eic,
      "&processType=", process_type,
      "&businessType=", event_nature,
      "&periodStart=", period$start,
      "&periodEnd=", period$end
    ),
    security_token = security_token,
    tidy_output = tidy_output
  )
}
