test_df_list <- testthat::test_path("fixtures", "test_df_list.rds") |>
  readRDS()
entsoe_gen_min_raw <- testthat::test_path("fixtures", "entsoe_gen_min.xml") |>
  readLines(encoding = "UTF-8") |>
  paste(collapse = "\n") |>
  charToRaw()
entsoe_gen_min_xml <- testthat::test_path("fixtures", "entsoe_gen_min.xml") |>
  xml2::read_xml()
order_schema_xml <- testthat::test_path("fixtures", "order-schema.xml") |>
  xml2::read_xml()
get_allocated_eic_min_raw <- testthat::test_path(
  "fixtures", "get_allocated_eic_min.xml"
) |>
  readLines(encoding = "UTF-8") |>
  paste(collapse = "\n") |>
  charToRaw()


testthat::test_that(
  desc = "extract_leaf_twig_branch() works",
  code = {
    result <- xml2::xml_contents(entsoe_gen_min_xml) |>
      extract_leaf_twig_branch()
    testthat::expect_s3_class(object = result, class = "tbl")
    testthat::expect_equal(
      object = dim(result),
      expected = c(2L, 22L)
    )
    testthat::expect_setequal(
      object = names(result),
      expected = c(
        "createdDateTime", "mRID", "process.processType",
        "receiver_MarketParticipant.marketRole.type",
        "receiver_MarketParticipant.mRID", "revisionNumber",
        "sender_MarketParticipant.marketRole.type",
        "sender_MarketParticipant.mRID", "time_Period.timeInterval.end",
        "time_Period.timeInterval.start", "TimeSeries.businessType",
        "TimeSeries.curveType", "TimeSeries.inBiddingZone_Domain.mRID",
        "TimeSeries.MktPSRType.psrType", "TimeSeries.mRID",
        "TimeSeries.Period.Point.position", "TimeSeries.Period.Point.quantity",
        "TimeSeries.Period.resolution", "TimeSeries.Period.timeInterval.end",
        "TimeSeries.Period.timeInterval.start",
        "TimeSeries.quantity_Measure_Unit.name", "type"
      )
    )
  }
)


testthat::test_that(
  desc = "extract_leaf_twig_branch() cross-joins unequal-group XML",
  code = {
    testthat::expect_equal(
      object = testthat::test_path("fixtures", "unequal_group.xml") |>
        readLines(encoding = "UTF-8") |>
        paste0(collapse = "") |>
        xml2::read_xml() |>
        xml2::xml_contents() |>
        extract_leaf_twig_branch() |>
        dim(),
      expected = c(6L, 2L)
    )
  }
)


testthat::test_that(
  desc = paste(
    "extract_leaf_twig_branch() returns empty tibble",
    "when both leaf_rows and nested_all_rows are empty"
  ),
  code = {
    result <- entsoeapi:::extract_leaf_twig_branch(nodesets = list())
    testthat::expect_s3_class(object = result, class = "tbl_df")
    testthat::expect_equal(object = dim(result), expected = c(0L, 0L))
  }
)


testthat::test_that(
  desc = "extract_leaf_twig_branch() not works for data.frame",
  code = {
    testthat::expect_error(
      object = test_df_list[[6L]] |>
        extract_leaf_twig_branch(),
      regexp = paste(
        "no applicable method for 'nodeset_apply'",
        "applied to an object of class \\\"c\\('double', 'numeric'\\)\\\""
      )
    )
  }
)


testthat::test_that(
  desc = "read_zipped_xml() works as expected",
  code = {
    gzipped_sample_fixture <- testthat::test_path("fixtures", "mtcars.gzip")
    zipped_sample_fixture <- testthat::test_path("fixtures", "mtcars.zip")
    zipped_xml_sample_fixture <- testthat::test_path(
      "fixtures", "cd_catalog_xml.zip"
    )
    testthat::expect_no_error(
      object = read_zipped_xml(temp_file_path = zipped_xml_sample_fixture)
    )
    testthat::expect_warning(
      object = read_zipped_xml(temp_file_path = tempfile()),
      regexp = "error 1 in extracting from zip file"
    )
    testthat::expect_warning(
      object = read_zipped_xml(temp_file_path = gzipped_sample_fixture),
      regexp = "error 1 in extracting from zip file"
    )
    testthat::expect_error(
      object = read_zipped_xml(temp_file_path = zipped_sample_fixture),
      regexp = "Start tag expected, '<' not found \\[4\\]"
    )
  }
)


testthat::test_that(
  desc = "read_zipped_xml() leaves no extracted file behind",
  code = {
    zip_dir <- tempfile(pattern = "zip_dir_")
    dir.create(path = zip_dir)
    on.exit(unlink(x = zip_dir, recursive = TRUE), add = TRUE)
    zip_path <- file.path(zip_dir, "cd_catalog_xml.zip")
    file.copy(
      from = testthat::test_path("fixtures", "cd_catalog_xml.zip"),
      to = zip_path
    )
    tmp_before <- list.files(path = tempdir(), pattern = "^unzipped_")

    result <- read_zipped_xml(temp_file_path = zip_path)

    testthat::expect_length(object = result, n = 1L)
    testthat::expect_s3_class(object = result[[1L]], class = "xml_document")
    testthat::expect_identical(
      object = list.files(path = zip_dir, recursive = TRUE),
      expected = "cd_catalog_xml.zip"
    )
    testthat::expect_identical(
      object = list.files(path = tempdir(), pattern = "^unzipped_"),
      expected = tmp_before
    )
  }
)


testthat::test_that(
  desc = "read_zipped_xml() aborts when unzip throws an error",
  code = {
    testthat::local_mocked_bindings(
      unzip = \(...) stop("cannot open the connection"),
      .package = "entsoeapi"
    )
    testthat::expect_error(
      object = read_zipped_xml(temp_file_path = tempfile()),
      regexp = "cannot open the connection"
    )
  }
)


testthat::test_that(
  desc = "calc_offset_urls() works as expected",
  code = {
    url_sample <- paste(
      "documentType=A65",
      "processType=A16",
      "outBiddingZone_Domain=10YCZ-CEPS-----N",
      "periodStart=202412312300",
      "periodEnd=202501312300",
      sep = "&"
    )
    reason_1 <- "allowed: 200; requested: 1111"
    reason_2 <- "allowed: -200; requested: -1111"
    reason_3 <- "foo; bar"
    testthat::expect_length(
      object = calc_offset_urls(reason = reason_1, query_string = url_sample),
      n = 6L
    )
    testthat::expect_error(
      object = calc_offset_urls(reason = reason_2, query_string = url_sample),
      regexp = "'from' must be a finite number"
    )
    testthat::expect_error(
      object = calc_offset_urls(reason = reason_3, query_string = url_sample),
      regexp = "'from' must be a finite number"
    )
  }
)


testthat::test_that(
  desc = "api_req() works",
  code = {
    m$reset()
    url_sample <- paste(
      "documentType=A73",
      "processType=A16",
      "periodStart=202001302300",
      "periodEnd=202001312300",
      "in_Domain=10YDE-VE-------2",
      sep = "&"
    )
    # validation errors (offline)
    testthat::expect_error(
      object = api_req(query_string = NULL, security_token = .test_token),
      regexp = paste(
        "Assertion on 'query_string' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = api_req(),
      regexp = paste(
        "Assertion on 'query_string' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = api_req(query_string = NA, security_token = .test_token),
      regexp = "Assertion on 'query_string' failed: May not be NA."
    )
    testthat::expect_error(
      object = api_req(query_string = url_sample),
      regexp = paste(
        "Assertion on 'security_token' failed:",
        "Must be of type 'string', not 'NULL'."
      )
    )
    # mocked XML 200 response
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 200L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = entsoe_gen_min_raw
        )
      }
    )
    testthat::expect_s3_class(
      object = api_req(query_string = url_sample, security_token = .test_token),
      class = "xml_document"
    )
  }
)


testthat::test_that(
  desc = "api_req_safe() works",
  code = {
    m$reset()
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 200L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = entsoe_gen_min_raw
        )
      }
    )
    testthat::expect_no_error(
      object = content_1 <- api_req_safe(
        query_string = paste(
          "documentType=A73",
          "processType=A16",
          "periodStart=202001302300",
          "periodEnd=202001312300",
          "in_Domain=10YDE-VE-------2",
          sep = "&"
        ),
        security_token = .test_token
      )
    )
    testthat::expect_s3_class(object = content_1$result, class = "xml_document")
    testthat::expect_null(object = content_1$error)
    testthat::expect_true(
      object = is.list(content_1) &&
        length(content_1) == 2L &&
        all(names(content_1) == c("result", "error"))
    )
    # error path: NULL query_string triggers
    # assertion error captured by safely()
    testthat::expect_no_error(
      object = content_2 <- api_req_safe(
        query_string = NULL,
        security_token = .test_token
      )
    )
    testthat::expect_s3_class(object = content_2$error, class = "error")
    testthat::expect_null(object = content_2$result)
  }
)


testthat::test_that(
  desc = "url_posixct_format() works as expected",
  code = {
    testthat::expect_null(
      object = url_posixct_format(x = NULL),
      info = "The result of this functions should be NULL!"
    )
    testthat::expect_error(
      object = url_posixct_format(),
      regexp = 'argument "x" is missing'
    )
    testthat::expect_error(
      object = url_posixct_format(x = NA),
      regexp = "The argument is not in an acceptable timestamp format"
    )
    testthat::expect_error(
      object = url_posixct_format(x = 101L:110L),
      regexp = "The argument is not in an acceptable timestamp format"
    )
    testthat::expect_error(
      object = url_posixct_format(x = 101L),
      regexp = "The argument is not in an acceptable timestamp format"
    )
    testthat::expect_error(
      object = url_posixct_format(x = 101.5),
      regexp = "The argument is not in an acceptable timestamp format"
    )
    testthat::expect_error(
      object = url_posixct_format(x = "ABC"),
      regexp = paste(
        "Only the class POSIXct or '%Y-%m-%d %H:%M:%S'",
        "formatted text are supported by the converter"
      )
    )
    testthat::expect_match(
      object = as.POSIXct("2026-03-25 12:00:00", tz = "Europe/Brussels") |>
        url_posixct_format(),
      regexp = "[0-9]{12}",
      info = "The result of this functions should be 12 digit length string!"
    )
    testthat::expect_message(
      object = url_posixct_format(x = "20240722210000"),
      regexp = "The .+ value has been interpreted as UTC!"
    )
  }
)


testthat::test_that(
  desc = "get_eiccodes() works",
  code = {
    result <- get_eiccodes(
      pd_scheme = "",
      pd_domain = "",
      pd_csv_eic = "",
      f = testthat::test_path("fixtures", "eiccodes.csv")
    )
    testthat::expect_setequal(
      object = names(result),
      expected = c(
        "eic_code", "eic_display_name", "eic_long_name", "eic_parent",
        "eic_responsible_party", "eic_status", "market_participant_postal_code",
        "market_participant_iso_country_code", "market_participant_vat_code",
        "eic_type_function_list", "type"
      )
    )
    testthat::expect_equal(object = dim(result), expected = c(2L, 11L))
    # error path: non-existent file returns NULL
    testthat::expect_null(
      object = get_eiccodes(
        pd_scheme = "",
        pd_domain = "",
        pd_csv_eic = "",
        f = "/nonexistent/path.csv"
      )
    ) |>
      testthat::expect_warning(regexp = "No such file or directory")
  }
)


testthat::test_that(
  desc = "get_eiccodes() suppresses incomplete final line warning",
  code = {
    # Write a valid CSV file that intentionally lacks a trailing newline so
    # that readLines() would normally issue an "incomplete final line" warning.
    # The withCallingHandlers() block in get_eiccodes() must muffle it.
    csv_no_newline <- paste0(
      '"EicCode";"EicDisplayName";"EicLongName";"EicParent";',
      '"EicResponsibleParty";"EicStatus";"MarketParticipantPostalCode";',
      '"MarketParticipantIsoCountryCode";"MarketParticipantVatCode";',
      '"EicTypeFunctionList"\n',
      '"10Y000-0000-0001";"AreaX";"Area X Long";"";',
      '"";"";"";"";"";""'  # <- no \n here, so last line is incomplete
    )
    tmp <- tempfile(fileext = ".csv")
    con <- file(tmp, open = "wb")
    writeBin(charToRaw(csv_no_newline), con)
    close(con)
    on.exit(unlink(tmp), add = TRUE)
    testthat::expect_no_warning(
      object = get_eiccodes(
        pd_scheme = "",
        pd_domain = "",
        pd_csv_eic = "",
        f = tmp
      )
    )
  }
)


testthat::test_that(
  desc = "tidy_or_not() works as expected",
  code = {
    testthat::expect_equal(
      object = tidy_or_not(tbl = test_df_list[[1L]], tidy_output = TRUE) |>
        dim(),
      expected = c(1L, 4L)
    )
    testthat::expect_equal(
      object = tidy_or_not(tbl = test_df_list[[1L]], tidy_output = FALSE) |>
        dim(),
      expected = c(1L, 4L)
    )
    testthat::expect_setequal(
      object = tidy_or_not(tbl = test_df_list[[2L]], tidy_output = TRUE) |>
        names(),
      expected = c(
        "ts_resolution", "ts_reason_code", "ts_time_interval_start",
        "ts_point_price", "ts_point_dt_start"
      )
    )
    testthat::expect_setequal(
      object = tidy_or_not(tbl = test_df_list[[2L]], tidy_output = FALSE) |>
        names(),
      expected = c(
        "ts_resolution", "ts_reason_code", "ts_time_interval_start",
        "ts_point"
      )
    )
    testthat::expect_setequal(
      object = tidy_or_not(tbl = test_df_list[[3L]], tidy_output = TRUE) |>
        names(),
      expected = c(
        "bid_ts_mrid", "bid_ts_resolution", "bid_ts_time_interval_start",
        "bid_ts_point_price", "bid_ts_point_dt_start"
      )
    )
    testthat::expect_setequal(
      object = tidy_or_not(tbl = test_df_list[[4L]], tidy_output = FALSE) |>
        names(),
      expected = c("bid_ts_resolution", "bid_ts_mrid")
    )
    testthat::expect_setequal(
      object = tidy_or_not(tbl = test_df_list[[5L]], tidy_output = TRUE) |>
        names(),
      expected = c(
        "ts_mrid", "ts_curve_type", "ts_resolution", "ts_time_interval_start",
        "ts_time_interval_end", "ts_point_quantity", "ts_point_dt_start"
      )
    )
    testthat::expect_equal(
      object = tidy_or_not(tbl = test_df_list[[5L]], tidy_output = TRUE) |>
        dim(),
      expected = c(6L, 7L)
    )
  }
)


testthat::test_that(
  desc = "tidy_or_not() fills A03 gaps with the preceding value (issue #76)",
  code = {
    make_a03 <- function(mrid, pos, qty, start) {
      start <- as.POSIXct(x = start, tz = "UTC")
      data.frame(
        ts_mrid = mrid,
        ts_curve_type = "A03",
        ts_resolution = "PT60M",
        ts_time_interval_start = start,
        ts_time_interval_end = start + 86400,
        ts_point_position = pos,
        ts_point_quantity = qty
      )
    }
    pos_1 <- c(1:9, 13:24)
    tbl <- rbind(
      # gap in the middle of the curve
      make_a03(
        mrid = 1,
        pos = pos_1,
        qty = ifelse(test = pos_1 == 24, yes = 396.824, no = pos_1),
        start = "2026-09-09 22:00"
      ),
      # two periods of the same time series, each with a trailing gap
      make_a03(
        mrid = 2, pos = 1:20, qty = 200 + 1:20, start = "2026-09-09 22:00"
      ),
      make_a03(
        mrid = 2, pos = c(1, 5), qty = c(301, 305), start = "2026-09-10 22:00"
      )
    )
    result <- tidy_or_not(tbl = tbl, tidy_output = TRUE)
    get_qty <- function(mrid, start) {
      result$ts_point_quantity[
        result$ts_mrid == mrid &
          result$ts_time_interval_start == as.POSIXct(x = start, tz = "UTC")
      ]
    }

    testthat::expect_equal(object = nrow(result), expected = 72L)
    testthat::expect_equal(
      object = get_qty(mrid = 1, start = "2026-09-09 22:00"),
      expected = c(1:9, 9, 9, 9, 13:23, 396.824)
    )
    testthat::expect_equal(
      object = get_qty(mrid = 2, start = "2026-09-09 22:00"),
      expected = c(200 + 1:20, rep(x = 220, times = 4L))
    )
    testthat::expect_equal(
      object = get_qty(mrid = 2, start = "2026-09-10 22:00"),
      expected = c(rep(x = 301, times = 4L), rep(x = 305, times = 20L))
    )
  }
)


testthat::test_that(
  desc = "A03 gaps repeat every row of the preceding point",
  code = {
    # the EIC names are not under test; keep the test offline
    testthat::local_mocked_bindings(
      add_eic_names = \(tbl) tbl,
      .package = "entsoeapi"
    )
    # six quarter-hours, of which 1, 3 and 4 are submitted, each with a
    # scarcity (A01) and an incentive (A02) component
    doc <- testthat::test_path("fixtures", "imbalance_prices_a03.xml") |>
      xml2::read_xml()
    result <- xml_to_table(xml_content = doc, tidy_output = TRUE) |>
      suppressMessages()

    testthat::expect_equal(object = nrow(result), expected = 24L)
    for (mrid in 1:2) {
      for (type in c("A01", "A02")) {
        part <- result[
          result$ts_mrid == mrid &
            result$financial_price_descriptor_type == type,
        ]
        testthat::expect_equal(
          object = part$ts_point_dt_start,
          expected = as.POSIXct(x = "2026-12-22 23:00", tz = "UTC") +
            900 * 0:5
        )
        testthat::expect_equal(
          object = part$imbalance_price_amount,
          expected = c(110, 110, 130, 140, 140, 140)
        )
        testthat::expect_equal(
          object = part$financial_price_amount,
          expected = if (type == "A01") {
            c(10, 10, 30, 0, 0, 0)
          } else {
            c(100, 100, 100, 140, 140, 140)
          }
        )
      }
    }

    # the nested output holds the same points
    nested <- xml_to_table(xml_content = doc, tidy_output = FALSE) |>
      suppressMessages()
    testthat::expect_equal(
      object = sum(vapply(X = nested$ts_point, FUN = nrow, FUN.VALUE = 1L)),
      expected = 24L
    )
  }
)


testthat::test_that(
  desc = "tidy_or_not() finds and fills A03 gaps by position, not by row",
  code = {
    start <- as.POSIXct(x = "2026-09-09 22:00", tz = "UTC")
    make_a03 <- function(pos, type, qty) {
      data.frame(
        ts_mrid = 1,
        ts_curve_type = "A03",
        ts_resolution = "PT60M",
        ts_time_interval_start = start,
        ts_time_interval_end = start + 4 * 3600,
        ts_point_position = pos,
        ts_point_type = type,
        ts_point_quantity = qty
      )
    }

    # two rows at two of the four positions: as many rows as positions, but
    # not complete
    result <- make_a03(
      pos = c(1, 1, 3, 3), type = c("a", "b", "a", "b"), qty = 1:4
    ) |>
      tidy_or_not(tidy_output = TRUE)
    testthat::expect_equal(
      object = result$ts_point_quantity,
      expected = c(1, 2, 1, 2, 3, 4, 3, 4)
    )
    testthat::expect_equal(
      object = result$ts_point_type,
      expected = rep(x = c("a", "b"), times = 4L)
    )

    # a point with fewer rows than the one before it stays as submitted, and
    # so does a missing value in a submitted point
    result <- make_a03(
      pos = c(1, 1, 2), type = c("a", "b", "a"), qty = c(1, 2, NA)
    ) |>
      tidy_or_not(tidy_output = TRUE)
    testthat::expect_equal(
      object = result$ts_point_quantity,
      expected = c(1, 2, NA, NA, NA)
    )

    # nothing to repeat before the first submitted point
    result <- make_a03(pos = 3, type = "a", qty = 5) |>
      tidy_or_not(tidy_output = TRUE)
    testthat::expect_equal(
      object = result$ts_point_quantity,
      expected = c(NA, NA, 5, 5)
    )
    testthat::expect_equal(
      object = result$ts_point_dt_start,
      expected = start + 3600 * 0:3
    )
  }
)


testthat::test_that(
  desc = "ts_point_starts() steps calendar resolutions at local midnight",
  code = {
    utc <- \(x) as.POSIXct(x = x, tz = "UTC")
    # P1M in CET/CEST: no 'Feb 31' roll-over, summer months in CEST
    testthat::expect_equal(
      object = ts_point_starts(
        start = utc("2024-12-31 23:00"), end = utc("2025-12-31 23:00"),
        resolution = "P1M", position = 1:4
      ),
      expected = utc(
        c(
          "2024-12-31 23:00", "2025-01-31 23:00",
          "2025-02-28 23:00", "2025-03-31 22:00"
        )
      )
    )
    # P1M in EET/EEST
    testthat::expect_equal(
      object = ts_point_starts(
        start = utc("2024-12-31 22:00"), end = utc("2025-12-31 22:00"),
        resolution = "P1M", position = c(3, 4)
      ),
      expected = utc(c("2025-02-28 22:00", "2025-03-31 21:00"))
    )
    # P1D across the spring DST switch
    testthat::expect_equal(
      object = ts_point_starts(
        start = utc("2025-03-28 23:00"), end = utc("2025-03-31 22:00"),
        resolution = "P1D", position = 1:3
      ),
      expected = utc(
        c("2025-03-28 23:00", "2025-03-29 23:00", "2025-03-30 22:00")
      )
    )
    # fixed resolutions are unaffected, and work without a period end
    testthat::expect_equal(
      object = ts_point_starts(
        start = utc("2025-03-30 00:00"), end = NA,
        resolution = "PT60M", position = 1:3
      ),
      expected = utc(
        c("2025-03-30 00:00", "2025-03-30 01:00", "2025-03-30 02:00")
      )
    )
    testthat::expect_error(
      object = ts_point_starts(
        start = utc("2025-01-01 00:00"), end = NA,
        resolution = "PT5M", position = 1L
      ),
      regexp = "The resolution is not supported, but PT5M!"
    )
  }
)


testthat::test_that(
  desc = "ts_point_count() counts calendar months exactly (issue #79)",
  code = {
    utc <- \(x) as.POSIXct(x = x, tz = "UTC")
    testthat::expect_identical(
      object = ts_point_count(
        start = utc("2024-12-31 23:00"), end = utc("2025-12-31 23:00"),
        resolution = "P1M"
      ),
      expected = 12L
    )
    testthat::expect_identical(
      object = ts_point_count(
        start = utc("2024-12-31 23:00"), end = utc("2025-03-31 22:00"),
        resolution = "P1M"
      ),
      expected = 3L
    )
    testthat::expect_identical(
      object = ts_point_count(
        start = utc("2026-09-09 22:00"), end = utc("2026-09-10 22:00"),
        resolution = "PT15M"
      ),
      expected = 96L
    )
  }
)


testthat::test_that(
  desc = "xml_to_table() tidies congestion management costs (issue #79)",
  code = {
    # the EIC names are not under test; keep the test offline
    testthat::local_mocked_bindings(
      add_eic_names = \(tbl) tbl,
      .package = "entsoeapi"
    )
    result <- testthat::test_path(
      "fixtures", "costs_of_congestion_management.xml"
    ) |>
      xml2::read_xml() |>
      xml_to_table(tidy_output = TRUE) |>
      suppressMessages()

    # the amount column is kept
    testthat::expect_true(
      object = "ts_point_congestion_cost_price_amount" %in% names(result)
    )
    # the A03 fill keeps the last month of the sparse B03 series
    testthat::expect_identical(
      object = as.vector(table(result$ts_business_type)),
      expected = c(12L, 12L, 12L)
    )
    b03 <- result[result$ts_business_type == "B03", ]
    testthat::expect_equal(
      object = b03$ts_point_congestion_cost_price_amount,
      expected = c(0, 0, 0, 310341, rep(x = 0, times = 8L))
    )
    # every month starts at local midnight on the 1st
    testthat::expect_identical(
      object = format(
        x = b03$ts_point_dt_start, format = "%d %H:%M", tz = "Europe/Brussels"
      ),
      expected = rep(x = "01 00:00", times = 12L)
    )
  }
)


testthat::test_that(
  desc = "tidy_or_not() stops on unknown curve_type",
  code = {
    testthat::expect_error(
      object = tidy_or_not(tbl = test_df_list[[13L]], tidy_output = TRUE),
      regexp = "The curve type is not defined, but A99!"
    )
  }
)


testthat::test_that(
  desc = "my_snakecase() works as expected",
  code = {
    testthat::expect_setequal(
      object = my_snakecase(tbl = test_df_list[[6L]]),
      expected = c(
        "sepal_length", "sepal_width", "petal_length", "petal_width",
        "species"
      )
    )
    testthat::expect_setequal(
      object = my_snakecase(tbl = transmission_pair_eic_dict),
      expected = c(
        "out_area_code", "out_area_type_code", "out_area_name", "out_map_code",
        "in_area_code", "in_area_type_code", "in_area_name", "in_map_code"
      )
    )
    testthat::expect_setequal(
      object = my_snakecase(tbl = test_df_list[[7L]]),
      expected = c(
        "mrid", "ts_type", "unavailability", "a_ts_production",
        "b_ts_production", "c_ts_asset", "d_ts_asset", "e_psr_type",
        "f_psr_type", "g_psr_type", "receiver_market_participant_market_role"
      )
    )
    testthat::expect_error(
      object = my_snakecase(tbl = NULL),
      regexp = paste(
        "Assertion on 'tbl' failed:",
        "Must be of type 'data.frame', not 'NULL'."
      )
    )
  }
)


testthat::test_that(
  desc = "add_type_names() works as expected",
  code = {
    testthat::expect_setequal(
      object = add_type_names(tbl = test_df_list[[8L]]) |>
        names(),
      expected = c(
        "process_type", "process_type_def", "ts_auction_type",
        "ts_auction_type_def", "ts_business_type", "ts_business_type_def",
        "type", "type_def", "market_agreement_type",
        "market_agreement_type_def", "ts_asset_psr_type",
        "ts_asset_psr_type_def", "ts_production_psr_type",
        "ts_production_psr_type_def", "ts_mkt_psr_type", "ts_mkt_psr_type_def"
      )
    )
    testthat::expect_no_warning(
      object = add_type_names(tbl = test_df_list[[6L]]),
      message = "No additional definitions added!"
    )
    testthat::expect_no_warning(
      object = add_type_names(tbl = NULL),
      message = "No additional definitions added!"
    )
    # ts_product branch
    testthat::expect_setequal(
      object = add_type_names(tbl = test_df_list[[12L]]) |> names(),
      expected = c("ts_product", "ts_product_def")
    )
    testthat::expect_setequal(
      object = add_type_names(tbl = test_df_list[[9L]]) |>
        names(),
      expected = c(
        "subject_market_participant_market_role_type",
        "bid_ts_flow_direction",
        "subject_market_participant_market_role_type_def",
        "bid_ts_flow_direction_def"
      )
    )
  }
)


testthat::test_that(
  desc = "add_eic_names() works as expected",
  code = {
    m$reset()
    testthat::local_mocked_bindings(
      get_resource_object_eic = \(...) test_df_list[[16L]],
      fetch_eic_csv = \(...) test_df_list[[17L]],
      .package = "entsoeapi"
    )
    testthat::expect_setequal(
      object = add_eic_names(tbl = test_df_list[[10L]]) |>
        names(),
      expected = c(
        "control_area_domain_mrid", "ts_out_domain_mrid", "ts_in_domain_mrid",
        "ts_out_bidding_zone_domain_mrid", "ts_in_bidding_zone_domain_mrid",
        "ts_bidding_zone_domain_mrid", "ts_registered_resource_mrid",
        "ts_registered_resource_name", "ts_bidding_zone_domain_name",
        "ts_in_bidding_zone_domain_name", "ts_out_bidding_zone_domain_name",
        "ts_in_domain_name", "ts_out_domain_name", "control_area_domain_name"
      )
    )
    testthat::expect_s3_class(
      object = add_eic_names(tbl = test_df_list[[6L]]),
      class = "data.frame"
    )
    testthat::expect_s3_class(
      object = add_eic_names(tbl = NULL),
      class = "data.frame"
    )
  }
)


testthat::test_that(
  desc = "cache_get_or_compute() does not cache a NULL (failed) result",
  code = {
    m$reset()
    calls <- 0L
    compute <- \() {
      calls <<- calls + 1L
      if (calls == 1L) NULL else data.frame(x = 1L)
    }
    testthat::expect_null(
      object = cache_get_or_compute(
        key = "null_test_key", compute_fn = compute, label = "t", loud = FALSE
      )
    )
    testthat::expect_false(object = m$exists(key = "null_test_key"))
    testthat::expect_identical(
      object = cache_get_or_compute(
        key = "null_test_key", compute_fn = compute, label = "t", loud = FALSE
      ),
      expected = data.frame(x = 1L)
    )
    testthat::expect_true(object = m$exists(key = "null_test_key"))
    testthat::expect_identical(object = calls, expected = 2L)
  }
)


testthat::test_that(
  desc = "add_eic_names() warns and fills NA when the EIC files fail",
  code = {
    m$reset()
    testthat::local_mocked_bindings(
      get_eiccodes = \(...) NULL,
      .package = "entsoeapi"
    )
    tbl <- data.frame(
      ts_in_domain_mrid = "10YDE-VE-------2",
      ts_registered_resource_mrid = "11WD7BELLE-K--O",
      ts_point_quantity = 1
    )
    testthat::expect_warning(
      object = result <- add_eic_names(tbl = tbl),
      regexp = "EIC names could not be added"
    ) |>
      suppressWarnings()
    testthat::expect_identical(object = nrow(result), expected = 1L)
    testthat::expect_identical(
      object = result$ts_in_domain_name,
      expected = NA_character_
    )
    testthat::expect_identical(
      object = result$ts_registered_resource_name,
      expected = NA_character_
    )
    testthat::expect_identical(object = result$ts_point_quantity, expected = 1)
  }
)


testthat::test_that(
  desc = "add_eic_names() keeps the API's resource names without an EIC name",
  code = {
    tbl <- data.frame(
      ts_registered_resource_mrid = c("22WCOOXII000070C", "22WDOELX40000793"),
      ts_registered_resource_name = c("COO II T", "DOEL 4"),
      ts_point_quantity = c(1, 2)
    )
    # the EIC file has a name for one of the codes only
    testthat::local_mocked_bindings(
      get_resource_object_eic = \(...) {
        data.frame(
          ts_registered_resource_mrid = "22WDOELX40000793",
          ts_registered_resource_name = "Doel 4 (EIC)"
        )
      },
      .package = "entsoeapi"
    )
    result <- add_eic_names(tbl = tbl)
    testthat::expect_identical(
      object = result$ts_registered_resource_name,
      expected = c("COO II T", "Doel 4 (EIC)")
    )
    testthat::expect_setequal(object = names(result), expected = names(tbl))
    # the EIC file could not be downloaded
    testthat::local_mocked_bindings(
      get_resource_object_eic = \(...) NULL,
      .package = "entsoeapi"
    )
    testthat::expect_warning(
      object = result <- add_eic_names(tbl = tbl),
      regexp = "W_eicCodes.csv"
    )
    testthat::expect_identical(
      object = result$ts_registered_resource_name,
      expected = c("COO II T", "DOEL 4")
    )
  }
)


testthat::test_that(
  desc = "add_eic_names() retries the download after a failure",
  code = {
    m$reset()
    downloads <- 0L
    fake_eic <- data.frame(
      eic_code = "10YDE-VE-------2",
      eic_long_name = "50Hertz Transmission"
    )
    testthat::local_mocked_bindings(
      get_eiccodes = \(...) {
        downloads <<- downloads + 1L
        if (downloads == 1L) NULL else fake_eic
      },
      .package = "entsoeapi"
    )
    tbl <- data.frame(ts_in_domain_mrid = "10YDE-VE-------2")
    testthat::expect_warning(
      object = first <- add_eic_names(tbl = tbl),
      regexp = "Y_eicCodes.csv"
    )
    testthat::expect_identical(
      object = first$ts_in_domain_name,
      expected = NA_character_
    )
    testthat::expect_no_warning(object = second <- add_eic_names(tbl = tbl))
    testthat::expect_identical(
      object = second$ts_in_domain_name,
      expected = "50Hertz Transmission"
    )
    testthat::expect_identical(object = downloads, expected = 2L)
  }
)


testthat::test_that(
  desc = "add_eic_names() adds names for additional domain mrid columns",
  code = {
    m$reset()
    testthat::local_mocked_bindings(
      fetch_eic_csv = \(...) test_df_list[[18L]],
      .package = "entsoeapi"
    )
    testthat::expect_setequal(
      object = add_eic_names(tbl = test_df_list[[14L]]) |>
        names(),
      expected = c(
        "area_domain_mrid", "area_domain_name", "ts_acquiring_domain_mrid",
        "ts_acquiring_domain_name", "ts_connecting_domain_mrid",
        "ts_connecting_domain_name", "bid_ts_acquiring_domain_mrid",
        "bid_ts_acquiring_domain_name", "bid_ts_connecting_domain_mrid",
        "bid_ts_connecting_domain_name", "domain_mrid", "domain_name",
        "constraint_ts_monitored_ptdf_domain_mrid",
        "constraint_ts_monitored_ptdf_domain_name"
      )
    )
  }
)


testthat::test_that(
  desc = "add_definitions() worksas expected",
  code = {
    testthat::expect_setequal(
      object = add_definitions(tbl = test_df_list[[15L]]) |>
        names(),
      expected = c("ts_reason_code", "ts_reason_text")
    )
    testthat::expect_true(
      object = add_definitions(tbl = test_df_list[[15L]]) |>
        pluck("ts_reason_text") |>
        str_detect(pattern = " - ") |>
        all()
    )
    testthat::expect_setequal(
      object = add_definitions(tbl = test_df_list[[11L]]) |>
        names(),
      expected = c(
        "doc_status_value", "ts_auction_category", "ts_flow_direction",
        "reason_code", "ts_reason_code", "ts_object_aggregation",
        "doc_status", "ts_auction_category_def", "ts_flow_direction_def",
        "reason_text", "ts_reason_text", "ts_object_aggregation_def"
      )
    )
    testthat::expect_s3_class(
      object = add_definitions(tbl = test_df_list[[6L]]),
      class = "data.frame"
    )
    testthat::expect_equal(
      object = add_definitions(tbl = NULL),
      expected = data.frame()
    )
  }
)


testthat::test_that(
  desc = "xml_to_table() works as expected 1",
  code = {
    testthat::expect_error(
      object = xml_to_table(
        xml_content = order_schema_xml,
        tidy_output = FALSE
      ),
      regexp = "There is no interesting column in the result table!"
    )
    testthat::expect_error(
      object = xml_to_table(xml_content = test_df_list[[6L]]),
      regexp = "The `xml_content` should be an xml document"
    )
    testthat::expect_error(
      object = xml_to_table(xml_content = NULL),
      regexp = "The `xml_content` should be an xml document"
    )
    testthat::expect_error(
      object = xml_to_table(xml_content = NA),
      regexp = "The `xml_content` should be an xml document"
    )
    testthat::expect_error(
      object = xml_to_table(xml_content = "not an xml"),
      regexp = "The `xml_content` should be an xml document"
    )
  }
)


testthat::test_that(
  desc = "xml_to_table() works as expected 2",
  code = {
    m$reset()
    testthat::local_mocked_bindings(
      fetch_eic_csv = \(...) test_df_list[[17L]],
      .package = "entsoeapi"
    )
    testthat::expect_equal(
      object = xml_to_table(
        xml_content = entsoe_gen_min_xml,
        tidy_output = TRUE
      ) |>
        dim(),
      expected = c(2L, 21L)
    )
    testthat::expect_equal(
      object = xml_to_table(
        xml_content = entsoe_gen_min_xml,
        tidy_output = FALSE
      ) |>
        dim(),
      expected = c(1L, 20L)
    )
  }
)


testthat::test_that(
  desc = "xml_to_table() aborts on unexpected XML tree structure",
  code = {
    m$reset()
    # Mock extract_leaf_twig_branch to throw an error
    testthat::local_mocked_bindings(
      extract_leaf_twig_branch = \(...) stop("simulated extraction failure"),
      .package = "entsoeapi"
    )
    testthat::expect_error(
      object = testthat::test_path("fixtures", "unexpected_structure.xml") |>
        xml2::read_xml() |>
        entsoeapi:::xml_to_table(),
      regexp = "unexpected tree structure.+simulated extraction failure"
    )
  }
)


testthat::test_that(
  desc = "extract_response() works as expected 1",
  code = {
    testthat::expect_error(
      object = extract_response(
        content = list(
          result = testthat::test_path("fixtures", "cd_catalog.xml") |>
            xml2::read_xml(),
          error = NULL
        )
      ),
      regexp = "There is no interesting column in the result table"
    )
    testthat::expect_error(
      object = extract_response(content = list(result = "A", error = "B")),
      regexp = "\\$ operator is invalid for atomic vectors"
    )
    testthat::expect_error(
      object = extract_response(content = test_df_list[[6L]]),
      regexp = "The content is not in the required list format"
    )
    testthat::expect_error(
      object = extract_response(content = NULL),
      regexp = "The content is not in the required list format"
    )
  }
)


testthat::test_that(
  desc = "extract_response() works as expected 2",
  code = {
    m$reset()
    testthat::local_mocked_bindings(
      fetch_eic_csv = \(...) test_df_list[[17L]],
      .package = "entsoeapi"
    )
    content_ok <- list(
      result = entsoe_gen_min_xml,
      error = NULL
    )
    testthat::expect_equal(
      object = extract_response(content = content_ok, tidy_output = TRUE) |>
        dim(),
      expected = c(2L, 21L)
    )
    testthat::expect_equal(
      object = extract_response(content = content_ok, tidy_output = FALSE) |>
        dim(),
      expected = c(1L, 20L)
    )
  }
)


testthat::test_that(
  desc = "extract_response() returns empty tibble for NULL result element",
  code = {
    content_null <- list(result = list(NULL), error = NULL)
    result <- extract_response(content = content_null)
    testthat::expect_s3_class(object = result, class = "tbl_df")
    testthat::expect_equal(object = dim(result), expected = c(0L, 0L))
  }
)


testthat::test_that(
  desc = "extract_response() processes a list-of-xml_documents element",
  code = {
    content_alldoc <- list(result = list(list(order_schema_xml)), error = NULL)
    # xml_to_table on order-schema.xml fails because it has no ENTSO-E columns;
    # the important thing is the all_doc branch is entered
    testthat::expect_error(
      object = extract_response(content = content_alldoc),
      regexp = "There is no interesting column in the result table"
    )
  }
)


testthat::test_that(
  desc = "extract_response() returns empty tibble for list of non-documents",
  code = {
    content_nondoc <- list(result = list(list(1L, 2L, 3L)), error = NULL)
    result <- extract_response(content = content_nondoc)
    testthat::expect_s3_class(object = result, class = "tbl_df")
    testthat::expect_equal(object = dim(result), expected = c(0L, 0L))
  }
)


testthat::test_that(
  desc = paste(
    "get_all_allocated_eic() returns a tibble",
    "with expected columns on valid XML"
  ),
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 200L,
          headers = list("content-type" = "application/xml"),
          body = get_allocated_eic_min_raw
        )
      }
    )
    testthat::expect_s3_class(
      object = tbl <- get_all_allocated_eic(),
      class = "tbl_df"
    )
    testthat::expect_equal(
      object = dim(tbl),
      expected = c(2L, 12L)
    )
    testthat::expect_setequal(
      object = names(tbl),
      expected = c(
        "revision_number", "created_date_time", "eic_code", "doc_status_value",
        "doc_status", "instance_component_attribute", "long_name",
        "display_name", "last_request_date",
        "responsible_market_participant_mrid", "function_names",
        "parent_market_document_mrid"
      )
    )
    testthat::expect_identical(
      object = tbl$doc_status,
      expected = c("Active", "Available")
    )
    testthat::expect_false(object = anyNA(tbl$created_date_time))
  }
)


testthat::test_that(
  desc = paste(
    "get_all_allocated_eic() stops with HTTP error",
    "message and request URL"
  ),
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 503L,
          headers = list("content-type" = "application/xml"),
          body = charToRaw(
            paste0(
              '<?xml version="1.0" encoding="utf-8"?>',
              "<root><Reason>Unavailable</Reason></root>"
            )
          )
        )
      }
    )
    testthat::expect_error(
      object = get_all_allocated_eic(),
      regexp = "HTTP 503"
    )
    testthat::expect_error(
      object = get_all_allocated_eic(),
      regexp = "eepublicdownloads\\.blob\\.core\\.windows\\.net"
    )
  }
)


testthat::test_that(
  desc = "get_all_allocated_eic() stops on empty response body",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 200L,
          headers = list("content-type" = "application/xml"),
          body = raw(0L)
        )
      }
    )
    testthat::expect_error(
      object = get_all_allocated_eic(),
      regexp = "Can't retrieve empty body"
    )
  }
)


testthat::test_that(
  desc = "get_all_allocated_eic() stops on XML with unexpected tree structure",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 200L,
          headers = list("content-type" = "application/xml"),
          body = testthat::test_path("fixtures", "minimal.xml") |>
            readLines(encoding = "UTF-8") |>
            paste(collapse = "\n") |>
            charToRaw()
        )
      }
    )
    testthat::expect_error(
      object = get_all_allocated_eic(),
      regexp = "unexpected tree structure"
    )
  }
)


testthat::test_that(
  desc =
    "get_all_allocated_eic() collapses duplicate Function_Names with ' - '",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 200L,
          headers = list("content-type" = "application/xml"),
          body = get_allocated_eic_min_raw
        )
      }
    )
    tbl <- get_all_allocated_eic()
    testthat::expect_equal(object = dim(tbl), expected = c(2L, 12L))
    testthat::expect_true(
      object = tbl |>
        pluck("function_names") |>
        str_detect(pattern = " - ") |>
        all()
    )
  }
)


testthat::test_that(
  desc = paste(
    "get_all_allocated_eic() collapses actual duplicate",
    "Function_Names elements with ' - '"
  ),
  code = {
    xml_fixture <- readLines(
      con = testthat::test_path("fixtures", "get_allocated_eic_dupl.xml"),
      encoding = "UTF-8"
    ) |>
      paste(collapse = "\n") |>
      charToRaw()
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 200L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = xml_fixture
        )
      }
    )
    tbl <- get_all_allocated_eic()
    testthat::expect_equal(object = nrow(tbl), expected = 1L)
    testthat::expect_true(
      object = tbl$function_names[[1L]] |>
        str_detect(pattern = "GENERATION - LOAD")
    )
  }
)


testthat::test_that(
  desc = paste(
    "get_all_allocated_eic() stops with 'unexpected tree structure'",
    "when bind_cols raises an error"
  ),
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 200L,
          headers = list("content-type" = "application/xml"),
          body = get_allocated_eic_min_raw
        )
      }
    )
    testthat::local_mocked_bindings(
      bind_cols = \(...) stop("mocked bind_cols error"),
      .package = "entsoeapi"
    )
    testthat::expect_error(
      object = get_all_allocated_eic(),
      regexp = "unexpected tree structure"
    )
  }
)


testthat::test_that(
  desc = "api_req() stops on unknown 200 response content-type",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 200L,
          url = req$url,
          headers = list("content-type" = "text/plain"),
          body = charToRaw("some plain text")
        )
      }
    )
    testthat::expect_error(
      object = api_req(
        query_string = "documentType=A73",
        security_token = .test_token
      ),
      regexp = "Not known response content-type: text/plain"
    )
  }
)


testthat::test_that(
  desc = "api_req() stops on HTML error response",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 403L,
          url = req$url,
          headers = list("content-type" = "text/html"),
          body = charToRaw(
            "<!DOCTYPE html><html><body>Access Denied</body></html>"
          )
        )
      }
    )
    testthat::expect_error(
      object = api_req(
        query_string = "documentType=A73",
        security_token = .test_token
      ),
      regexp = "403: Access Denied"
    )
  }
)


testthat::test_that(
  desc = "api_req() stops on XML error with unexpected Reason structure",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 500L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = readLines(
            con = testthat::test_path("fixtures", "something_went_wrong.xml"),
            encoding = "UTF-8"
          ) |>
            paste(collapse = "\n") |>
            charToRaw()
        )
      }
    )
    testthat::expect_error(
      object = api_req(
        query_string = "documentType=A73",
        security_token = .test_token
      ),
      regexp = "^500"
    )
  }
)


testthat::test_that(
  desc = "api_req() stops with code:text message on non-999 XML error code",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 400L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = readLines(
            con = testthat::test_path("fixtures", "not_available.xml"),
            encoding = "UTF-8"
          ) |>
            paste(collapse = "\n") |>
            charToRaw()
        )
      }
    )
    testthat::expect_error(
      object = api_req(
        query_string = "documentType=A73",
        security_token = .test_token
      ),
      regexp = "B11"
    )
  }
)


testthat::test_that(
  desc = "api_req() stops with curl error message on no internet connection",
  code = {
    httr2_err <- structure(
      class = c("httr2_failure", "httr2_error", "error", "condition"),
      list(
        message = "Failed to perform HTTP request.",
        resp = NULL,
        parent = structure(
          class = c("curl_error", "error", "condition"),
          list(message = "Could not resolve host: web-api.tp.entsoe.eu")
        )
      )
    )
    httr2::local_mocked_responses(
      mock = \(req) stop(httr2_err)
    )
    testthat::expect_error(
      object = api_req(
        query_string = paste0(
          "documentType=A73",
          "&processType=A16",
          "&periodStart=202001302300",
          "&periodEnd=202001312300",
          "&in_Domain=10YDE-VE-------2"
        ),
        security_token = .test_token
      ),
      regexp = "Could not resolve host: web-api\\.tp\\.entsoe\\.eu"
    )
  }
)


testthat::test_that(
  desc = "api_req() stops with HTTP 503 message on service unavailable",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 503L,
          url = req$url,
          headers = list("content-type" = "text/html"),
          body = charToRaw("Service Unavailable")
        )
      }
    )
    testthat::expect_error(
      object = api_req(
        query_string = "documentType=A73",
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "api_req() extracts body text from HTML error response",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 400L,
          url = req$url,
          headers = list("content-type" = "text/html"),
          body = readLines(
            con = testthat::test_path("fixtures", "bad_request.xml"),
            encoding = "UTF-8"
          ) |>
            paste(collapse = "\n") |>
            charToRaw()
        )
      }
    )
    testthat::expect_error(
      object = entsoeapi:::api_req(
        query_string = "documentType=A73",
        security_token = .test_token
      ),
      regexp = "400.*Bad Request"
    )
  }
)


testthat::test_that(
  desc = "api_req() aborts on unexpected non-200 HTTP success status",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 201L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = charToRaw("")
        )
      }
    )
    testthat::expect_error(
      object = entsoeapi:::api_req(
        query_string = "documentType=A73",
        security_token = .test_token
      ),
      regexp = "Unexpected HTTP 201"
    )
  }
)


testthat::test_that(
  desc = "api_req() aborts and extracts error from JSON response",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 400L,
          url = req$url,
          headers = list("content-type" = "application/json"),
          body = charToRaw(
            '{"uuAppErrorMap": {"URI_FORMAT_ERROR": {"message": "foo"}}}'
          )
        )
      }
    )
    testthat::expect_error(
      object = entsoeapi:::api_req(
        query_string = "documentType=A73",
        security_token = .test_token
      ),
      regexp = "foo"
    )
  }
)


testthat::test_that(
  desc = "api_req() reports a JSON error message under any key",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 500L,
          url = req$url,
          headers = list("content-type" = "application/json"),
          body = charToRaw(
            paste0(
              '{"uuAppErrorMap": {"uu-app-server/requestTimeout": ',
              '{"type": "error", "message": "Request timed out."}}}'
            )
          )
        )
      }
    )
    testthat::expect_error(
      object = entsoeapi:::api_req(
        query_string = "documentType=A73",
        security_token = .test_token
      ),
      regexp = "500: Request timed out."
    )
  }
)


testthat::test_that(
  desc = "api_req() reports the HTTP status when the body has no reason",
  code = {
    # a JSON body without any message
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 500L,
          url = req$url,
          headers = list("content-type" = "application/json"),
          body = charToRaw('{"status": "failed"}')
        )
      }
    )
    testthat::expect_error(
      object = entsoeapi:::api_req(
        query_string = "documentType=A73",
        security_token = .test_token
      ),
      regexp = "500: Internal Server Error"
    )
    # a body of an unexpected content type
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 502L,
          url = req$url,
          headers = list("content-type" = "text/plain"),
          body = charToRaw("upstream error")
        )
      }
    )
    testthat::expect_error(
      object = entsoeapi:::api_req(
        query_string = "documentType=A73",
        security_token = .test_token
      ),
      regexp = "502: Bad Gateway"
    )
  }
)


testthat::test_that(
  desc = "http_status_text() handles non-standard status codes",
  code = {
    testthat::expect_identical(
      object = http_status_text(resp = httr2::response(status_code = 599L)),
      expected = "HTTP 599"
    )
    testthat::expect_identical(
      object = http_status_text(resp = httr2::response(status_code = 404L)),
      expected = "404: Not Found"
    )
  }
)


testthat::test_that(
  desc = "json_error_text() returns an empty string without a message",
  code = {
    resp <- httr2::response(
      status_code = 500L,
      headers = list("content-type" = "application/json"),
      body = charToRaw("not json")
    )
    testthat::expect_identical(object = json_error_text(resp), expected = "")
  }
)


testthat::test_that(
  desc = "there_is_provider() returns TRUE on 401 Unauthorized",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 401L,
          headers = list("content-type" = "text/html"),
          body = charToRaw("Unauthorized 401")
        )
      }
    )
    testthat::expect_true(
      object = there_is_provider(use_cache = FALSE)
    )
  }
)


testthat::test_that(
  desc = "there_is_provider() returns FALSE on 503 Service Unavailable",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 503L,
          headers = list("content-type" = "text/html"),
          body = charToRaw("Service Unavailable")
        )
      }
    )
    testthat::expect_false(
      object = there_is_provider(use_cache = FALSE)
    )
  }
)


# httr2 returns a mocked response before its retry loop, so the retries
# themselves cannot be exercised here; check the policy the probe sets instead
testthat::test_that(
  desc = "there_is_provider() waits and retries like the data requests",
  code = {
    testthat::local_mocked_bindings(probe_backoff = \() 0)
    probe_req <- NULL
    httr2::local_mocked_responses(
      mock = \(req) {
        probe_req <<- req
        httr2::response(
          status_code = 401L,
          headers = list("content-type" = "text/html"),
          body = charToRaw("Unauthorized")
        )
      }
    )
    testthat::expect_true(object = there_is_provider(use_cache = FALSE))
    testthat::expect_equal(
      object = probe_req$options$timeout_ms,
      expected = .req_timeout * 1000
    )
    policies <- probe_req$policies
    testthat::expect_identical(
      object = policies$retry_max_tries,
      expected = 3L
    )
    is_transient <- \(status) {
      policies$retry_is_transient(httr2::response(status_code = status))
    }
    testthat::expect_true(object = is_transient(503L))
    testthat::expect_true(object = is_transient(527L))
    testthat::expect_true(object = is_transient(599L))
    testthat::expect_false(object = is_transient(401L))
    testthat::expect_false(object = is_transient(404L))
    testthat::expect_true(object = policies$retry_on_failure)
    testthat::expect_identical(
      object = policies$retry_backoff(1L),
      expected = 0
    )
  }
)


testthat::test_that(
  desc = "build_api_req() retries busy answers and failures",
  code = {
    req <- build_api_req(
      url = "https://example.com/api?q=1",
      security_token = .test_token
    )
    testthat::expect_equal(
      object = req$options$timeout_ms,
      expected = .req_timeout * 1000
    )
    policies <- req$policies
    testthat::expect_identical(object = policies$retry_max_tries, expected = 3L)
    testthat::expect_true(object = policies$retry_on_failure)
    is_transient <- \(status) {
      policies$retry_is_transient(httr2::response(status_code = status))
    }
    for (status in c(503L, 527L, 599L)) {
      testthat::expect_true(object = is_transient(status))
    }
    for (status in c(200L, 400L, 401L, 404L, 500L)) {
      testthat::expect_false(object = is_transient(status))
    }
  }
)


testthat::test_that(
  desc = "probe_backoff() waits 5 to 15 seconds",
  code = {
    waits <- replicate(n = 50L, expr = probe_backoff())
    testthat::expect_true(object = all(waits >= 5 & waits <= 15))
  }
)


testthat::test_that(
  desc = "there_is_provider() returns FALSE on network/curl error",
  code = {
    curl_err <- structure(
      class = c("curl_error", "error", "condition"),
      list(message = "Could not resolve host: web-api.tp.entsoe.eu")
    )
    httr2_err <- structure(
      class = c("httr2_failure", "httr2_error", "error", "condition"),
      list(
        message = "Failed to perform HTTP request.",
        resp = NULL,
        parent = curl_err
      )
    )
    httr2::local_mocked_responses(mock = \(req) stop(httr2_err))
    testthat::expect_false(object = there_is_provider(use_cache = FALSE))
  }
)


testthat::test_that(
  desc = "there_is_provider() uses custom api_scheme, api_domain, and api_name",
  code = {
    captured_url <- NULL
    httr2::local_mocked_responses(
      mock = \(req) {
        captured_url <<- req$url
        httr2::response(
          status_code = 401L,
          headers = list("content-type" = "text/html"),
          body = charToRaw(x = "Unauthorized")
        )
      }
    )
    testthat::expect_true(
      object = there_is_provider(
        api_scheme = .api_scheme,
        api_domain = "test.example.com/",
        api_name = .api_name,
        use_cache = FALSE
      )
    )
    testthat::expect_match(
      object = captured_url,
      regexp = "test\\.example\\.com"
    )
  }
)


testthat::test_that(
  desc = paste(
    "there_is_provider() returns FALSE when",
    "there is no internet connection"
  ),
  code = {
    connection_error <- structure(
      class = c("httr2_failure", "httr2_error", "error", "condition"),
      list(
        message = "Failed to perform HTTP request.",
        resp = NULL,
        parent = structure(
          class = c("curl_error", "error", "condition"),
          list(message = "Could not connect to web-api.tp.entsoe.eu")
        )
      )
    )
    httr2::local_mocked_responses(mock = \(req) stop(connection_error))
    testthat::expect_false(object = there_is_provider(use_cache = FALSE))
  }
)


testthat::test_that(
  desc = "there_is_provider() caches its result for the session",
  code = {
    rm(list = ls(envir = provider_cache), envir = provider_cache)
    withr::defer(
      rm(list = ls(envir = provider_cache), envir = provider_cache)
    )
    n_calls <- 0L
    httr2::local_mocked_responses(
      mock = \(req) {
        n_calls <<- n_calls + 1L
        httr2::response(
          status_code = 401L,
          headers = list("content-type" = "text/html"),
          body = charToRaw(x = "Unauthorized")
        )
      }
    )
    testthat::expect_true(object = there_is_provider())
    testthat::expect_true(object = there_is_provider())
    testthat::expect_identical(object = n_calls, expected = 1L)
  }
)


testthat::test_that(
  desc = "there_is_provider() caches a FALSE result too",
  code = {
    rm(list = ls(envir = provider_cache), envir = provider_cache)
    withr::defer(
      rm(list = ls(envir = provider_cache), envir = provider_cache)
    )
    n_calls <- 0L
    httr2::local_mocked_responses(
      mock = \(req) {
        n_calls <<- n_calls + 1L
        httr2::response(
          status_code = 503L,
          headers = list("content-type" = "text/html"),
          body = charToRaw(x = "Service Unavailable")
        )
      }
    )
    testthat::expect_false(object = there_is_provider())
    testthat::expect_false(object = there_is_provider())
    testthat::expect_identical(object = n_calls, expected = 1L)
  }
)


testthat::test_that(
  desc = "there_is_provider(use_cache = FALSE) probes and leaves the cache",
  code = {
    rm(list = ls(envir = provider_cache), envir = provider_cache)
    withr::defer(
      rm(list = ls(envir = provider_cache), envir = provider_cache)
    )
    n_calls <- 0L
    httr2::local_mocked_responses(
      mock = \(req) {
        n_calls <<- n_calls + 1L
        httr2::response(
          status_code = 401L,
          headers = list("content-type" = "text/html"),
          body = charToRaw(x = "Unauthorized")
        )
      }
    )
    testthat::expect_true(object = there_is_provider(use_cache = FALSE))
    testthat::expect_true(object = there_is_provider(use_cache = FALSE))
    testthat::expect_identical(object = n_calls, expected = 2L)
    testthat::expect_length(object = ls(envir = provider_cache), n = 0L)
  }
)


testthat::test_that(
  desc = "there_is_provider() caches each API address separately",
  code = {
    rm(list = ls(envir = provider_cache), envir = provider_cache)
    withr::defer(
      rm(list = ls(envir = provider_cache), envir = provider_cache)
    )
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = if (grepl("down", req$url)) 503L else 401L,
          headers = list("content-type" = "text/html"),
          body = charToRaw(x = "x")
        )
      }
    )
    testthat::expect_true(object = there_is_provider())
    testthat::expect_false(
      object = there_is_provider(api_domain = "down.example.com/")
    )
    testthat::expect_true(object = there_is_provider())
  }
)


testthat::test_that(
  desc = "assert_eic() returns invisibly for valid EIC codes",
  code = {
    testthat::expect_invisible(
      call = result <- assert_eic(eic = "10YCZ-CEPS-----N")
    )
    testthat::expect_identical(object = result, expected = "10YCZ-CEPS-----N")
    testthat::expect_invisible(
      call = result <- assert_eic(eic = "10YHU-MAVIR----U")
    )
    testthat::expect_identical(object = result, expected = "10YHU-MAVIR----U")
    testthat::expect_invisible(
      call = result <- assert_eic(eic = "10YDE-VE-------2")
    )
    testthat::expect_identical(object = result, expected = "10YDE-VE-------2")
    testthat::expect_invisible(
      call = result <- assert_eic(eic = "10YFI-1--------U")
    )
    testthat::expect_identical(object = result, expected = "10YFI-1--------U")
    testthat::expect_invisible(
      call = result <- assert_eic(eic = "10YNO-0--------C")
    )
    testthat::expect_identical(object = result, expected = "10YNO-0--------C")
  }
)


testthat::test_that(
  desc = "assert_eic() throws for wrong check character",
  code = {
    # "10YCZ-CEPS-----N" is valid; replacing N with X gives wrong check char
    testthat::expect_error(
      object = assert_eic(eic = "10YCZ-CEPS-----X"),
      regexp = "Expected.*N.*got.*X"
    )
    # "10YHU-MAVIR----U" is valid; replacing U with Z gives wrong check char
    testthat::expect_error(
      object = assert_eic(eic = "10YHU-MAVIR----Z"),
      regexp = "Expected.*U.*got.*Z"
    )
    # "10YDE-VE-------2" is valid; replacing 2 with 3 gives wrong check char
    testthat::expect_error(
      object = assert_eic(eic = "10YDE-VE-------3"),
      regexp = "Expected.*2.*got.*3"
    )
  }
)


testthat::test_that(
  desc = "assert_eic() respects null_ok argument",
  code = {
    testthat::expect_invisible(
      call = result <- assert_eic(eic = NULL, null_ok = TRUE)
    )
    testthat::expect_null(object = result)
    testthat::expect_error(
      object = assert_eic(eic = NULL, null_ok = FALSE),
      regexp = "Must be of type 'string', not 'NULL'"
    )
  }
)


testthat::test_that(
  desc = "check_sec_token() returns invisibly for a valid token",
  code = {
    testthat::expect_invisible(
      call = result <- entsoeapi:::check_sec_token(
        security_token = .test_token
      )
    )
    testthat::expect_equal(object = result,  expected = .test_token)
  }
)


testthat::test_that(
  desc = "check_sec_token() rejects tokens containing not hexadecimals",
  code = {
    testthat::expect_error(
      object = entsoeapi:::check_sec_token(
        security_token = "token?value12345678901234567890qwert"
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = entsoeapi:::check_sec_token(
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = entsoeapi:::check_sec_token(
        security_token = NA_character_
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = entsoeapi:::check_sec_token(
        security_token = 12345
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = entsoeapi:::check_sec_token(
        security_token = NULL
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = entsoeapi:::check_sec_token(
        security_token = FALSE
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "pluck() extracts a nested element by name",
  code = {
    testthat::expect_equal(
      object = list(a = list(b = list(c = 42L))) |> pluck("a", "b", "c"),
      expected = 42L
    )
  }
)


testthat::test_that(
  desc = "pluck() extracts by integer index",
  code = {
    x <- testthat::expect_equal(
      object = list(list(10L, 20L), list(30L, 40L)) |> pluck(2L, 1L),
      expected = 30L
    )
  }
)


testthat::test_that(
  desc = "pluck() returns NULL when path traversal hits NULL",
  code = {
    testthat::expect_null(object = list(a = NULL) |> pluck("a", "b"))
  }
)


testthat::test_that(
  desc = "extract_nodesets() converts nodeset with no text content to NA",
  code = {
    nodesets <- xml2::read_xml(x = "<root><empty/></root>") |>
      xml2::xml_find_first(xpath = "//empty") |>
      list()
    result <- entsoeapi:::extract_nodesets(nodesets = nodesets)
    testthat::expect_length(object = result, n = 1L)
    tbl <- result[[1L]]
    testthat::expect_s3_class(object = tbl, class = "tbl_df")
    testthat::expect_true(object = is.na(tbl[[1L]]) |> all())
  }
)


testthat::test_that(
  desc = "extract_nodesets() warns on non-conformable column lengths",
  code = {
    # Build XML where unlist() produces columns of length 3 and length 2,
    # which are non-conformable (3 %% 2 != 0).
    nodesets <- readLines(
      con = testthat::test_path("fixtures", "semi_structured.xml"),
      encoding = "UTF-8"
    ) |>
      paste(collapse = "\n") |>
      charToRaw() |>
      xml2::read_xml() |>
      xml2::xml_find_first(xpath = "//wrapper") |>
      list()
    testthat::expect_warning(
      object = entsoeapi:::extract_nodesets(nodesets = nodesets),
      regexp = "recycling with truncation"
    )
  }
)


testthat::test_that(
  desc = "check_period() returns formatted start/end for a valid period",
  code = {
    result <- entsoeapi:::check_period(
      period_start = lubridate::ymd("2023-01-01", tz = "Europe/Brussels"),
      period_end = lubridate::ymd("2023-12-31", tz = "Europe/Brussels"),
      period_length = "1 year"
    )
    testthat::expect_type(object = result, type = "list")
    testthat::expect_named(object = result, expected = c("start", "end"))
    testthat::expect_type(object = result$start, type = "character")
    testthat::expect_type(object = result$end, type = "character")
  }
)


testthat::test_that(
  desc = "check_period() aborts when period exceeds one year",
  code = {
    testthat::expect_error(
      object = entsoeapi:::check_period(
        period_start = lubridate::ymd("2023-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2024-01-02", tz = "Europe/Brussels"),
        period_length = "1 year"
      ),
      regexp = "1 year range limit should be applied"
    )
  }
)


testthat::test_that(
  desc = "check_period() skips validation when period_length is NULL",
  code = {
    result <- entsoeapi:::check_period(
      period_start = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
      period_end = lubridate::ymd("2025-01-01", tz = "Europe/Brussels"),
      period_length = NULL
    )
    testthat::expect_type(object = result, type = "list")
    testthat::expect_named(object = result, expected = c("start", "end"))
  }
)


testthat::test_that(
  desc = "check_period() passes when period is within day limit",
  code = {
    result <- entsoeapi:::check_period(
      period_start = lubridate::ymd("2023-06-01", tz = "Europe/Brussels"),
      period_end = lubridate::ymd("2023-06-02", tz = "Europe/Brussels"),
      period_length = "1 day"
    )
    testthat::expect_type(object = result, type = "list")
    testthat::expect_named(object = result, expected = c("start", "end"))
  }
)


testthat::test_that(
  desc = "check_period() aborts when period exceeds day limit",
  code = {
    testthat::expect_error(
      object = entsoeapi:::check_period(
        period_start = lubridate::ymd("2023-06-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2023-06-03", tz = "Europe/Brussels"),
        period_length = "1 day"
      ),
      regexp = "1 day range limit should be applied"
    )
  }
)


testthat::test_that(
  desc = "check_period() aborts when the end is before the start",
  code = {
    for (period_length in list(NULL, "1 day", "1 year")) {
      testthat::expect_error(
        object = entsoeapi:::check_period(
          period_start = lubridate::ymd("2025-12-11", tz = "Europe/Brussels"),
          period_end = lubridate::ymd("2025-12-10", tz = "Europe/Brussels"),
          period_length = period_length
        ),
        regexp = "period_end should not be before period_start"
      )
    }
    testthat::expect_error(
      object = suppressMessages(entsoeapi:::check_period(
        period_start = "2025-12-11",
        period_end = "2025-12-10"
      )),
      regexp = "period_end should not be before period_start"
    )
    # the same clock time is an earlier moment further to the east
    testthat::expect_error(
      object = entsoeapi:::check_period(
        period_start = lubridate::ymd("2025-12-10", tz = "UTC"),
        period_end = lubridate::ymd("2025-12-10", tz = "Europe/Brussels")
      ),
      regexp = "period_end should not be before period_start"
    )
  }
)


testthat::test_that(
  desc = "check_period() accepts an equal start and end",
  code = {
    # the API returns the outages at a given moment for such a request
    moment <- lubridate::ymd_hm("2025-12-10 12:00", tz = "UTC")
    testthat::expect_identical(
      object = entsoeapi:::check_period(
        period_start = moment,
        period_end = moment,
        period_length = "1 year"
      ),
      expected = list(start = "202512101200", end = "202512101200")
    )
  }
)


testthat::test_that(
  desc = "check_period() aborts on invalid period_length pattern",
  code = {
    testthat::expect_error(
      object = entsoeapi:::check_period(
        period_start = lubridate::ymd("2023-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2023-06-01", tz = "Europe/Brussels"),
        period_length = "foo"
      ),
      regexp = "Assertion on 'period_length' failed: Must comply to pattern"
    )
  }
)


testthat::test_that(
  desc = "check_period() aborts on missing period borders",
  code = {
    testthat::expect_error(
      object = entsoeapi:::check_period(
        period_start = NULL,
        period_end = lubridate::ymd("2023-06-01", tz = "Europe/Brussels")
      ),
      regexp = "the period should have both start and end"
    )
    testthat::expect_error(
      object = entsoeapi:::check_period(
        period_start = lubridate::ymd("2023-01-01", tz = "Europe/Brussels"),
        period_end = NULL
      ),
      regexp = "the period should have both start and end"
    )
    testthat::expect_error(
      object = entsoeapi:::check_period(
        period_start = NULL,
        period_end = NULL
      ),
      regexp = "the period should have both start and end"
    )
  }
)


testthat::test_that(
  desc = "run_api_query() returns a tibble from a mocked XML response",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 200L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = testthat::test_path("fixtures", "allocated_eic_min.xml") |>
            readLines(encoding = "UTF-8") |>
            paste(collapse = "\n") |>
            charToRaw()
        )
      }
    )
    testthat::expect_s3_class(
      object = result <- entsoeapi:::run_api_query(
        query_string   = "documentType=A73",
        security_token = .test_token,
        tidy_output    = FALSE
      ),
      class = "tbl_df"
    )
    testthat::expect_equal(object = dim(result), expected = c(1L, 4L))
  }
)


testthat::test_that(
  desc = "api_req() handles zip response content-type",
  code = {
    file_size <- testthat::test_path("fixtures", "cd_catalog_xml.zip") |>
      file.size()
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 200L,
          url = req$url,
          headers = list("content-type" = "application/zip"),
          body = testthat::test_path("fixtures", "cd_catalog_xml.zip") |>
            readBin(what = "raw", n = file_size)
        )
      }
    )
    result <- entsoeapi:::api_req(
      query_string = "documentType=A73",
      security_token = .test_token
    )
    testthat::expect_type(object = result, type = "list")
  }
)


testthat::test_that(
  desc = "api_req() aborts on code-999 XML error when offset is not needed",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 400L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = testthat::test_path("fixtures", "no_data.xml") |>
            readLines(encoding = "UTF-8") |>
            paste(collapse = "\n") |>
            charToRaw()
        )
      }
    )
    testthat::expect_error(
      object = entsoeapi:::api_req(
        query_string = "documentType=A73&processType=A16",
        security_token = .test_token
      ),
      regexp = "Internal error"
    )
  }
)


testthat::test_that(
  desc = "api_req() handles code-999 offset pagination",
  code = {
    call_count <- 0L
    httr2::local_mocked_responses(
      mock = \(req) {
        call_count <<- call_count + 1L
        if (call_count == 1L) {
          httr2::response(
            status_code = 400L,
            url = req$url,
            headers = list("content-type" = "application/xml"),
            body = testthat::test_path("fixtures", "offset_response.xml") |>
              readLines(encoding = "UTF-8") |>
              paste(collapse = "\n") |>
              charToRaw()
          )
        } else {
          httr2::response(
            status_code = 200L,
            url = req$url,
            headers = list("content-type" = "application/xml"),
            body = entsoe_gen_min_raw
          )
        }
      }
    )
    result <- entsoeapi:::api_req(
      query_string = paste0(
        "documentType=A73&processType=A16",
        "&periodStart=202001302300&periodEnd=202001312300"
      ),
      security_token = .test_token
    )
    testthat::expect_type(object = result, type = "list")
    testthat::expect_length(object = result, n = 2L)
    # the refused request, then one for each page
    testthat::expect_equal(object = call_count, expected = 3L)
    for (page in result) {
      testthat::expect_s3_class(object = page, class = "xml_document")
    }
    testthat::expect_true(object = attr(x = result, which = "paged"))
  }
)


testthat::test_that(
  desc = "xml_to_table() merges start_DateAndOrTime date and time columns",
  code = {
    result <- testthat::test_path("fixtures", "merge_date_and_time.xml") |>
      xml2::read_xml() |>
      entsoeapi:::xml_to_table()
    testthat::expect_s3_class(object = result, class = "tbl_df")
    # date and time sub-columns should have been merged and removed
    testthat::expect_false(
      object = str_detect(
        string = names(result),
        pattern = "date_and_or_time_date|date_and_or_time_time"
      ) |>
        any()
    )
  }
)


testthat::test_that(
  desc = "get_resource_object_eic() executes compute_fn on cold cache",
  code = {
    m$reset()
    mock_resource_tbl <- tibble::tibble(
      eic_code      = c("10YDE-VE-------2"),
      eic_long_name = c("DE TSO")
    )
    testthat::local_mocked_bindings(
      resource_object_eic = \(...) mock_resource_tbl,
      .package = "entsoeapi"
    )
    result <- entsoeapi:::get_resource_object_eic()
    testthat::expect_setequal(
      object = names(result),
      expected = c("ts_registered_resource_mrid", "ts_registered_resource_name")
    )
    testthat::expect_s3_class(object = result, class = "tbl_df")
  }
)


testthat::test_that(
  desc = paste(
    "extract_response() triggers progress bar and",
    "processes xml_document list elements"
  ),
  code = {
    m$reset()
    testthat::local_mocked_bindings(
      fetch_eic_csv = \(...) test_df_list[[17L]],
      .package = "entsoeapi"
    )
    content <- list(result = list(entsoe_gen_min_xml), error = NULL)
    result <- entsoeapi:::extract_response(
      content = content,
      progress_bar_limit = 0L
    )
    testthat::expect_s3_class(object = result, class = "tbl_df")
  }
)


testthat::test_that(
  desc = "prefixed_names() prepends a dot-separated prefix only if given",
  code = {
    testthat::expect_identical(
      object = entsoeapi:::prefixed_names(prefix = NULL, nms = c("a", "b")),
      expected = c("a", "b")
    )
    testthat::expect_identical(
      object = entsoeapi:::prefixed_names(prefix = "p.q", nms = c("a", "b")),
      expected = c("p.q.a", "p.q.b")
    )
  }
)


testthat::test_that(
  desc = "parse_utc_ts() parses the distinct values and keeps NA and order",
  code = {
    x <- c("2024-01-01T23:00Z", NA, "2024-01-02T00:00Z", "2024-01-01T23:00Z")
    result <- entsoeapi:::parse_utc_ts(x)
    testthat::expect_identical(
      object = result,
      expected = as.POSIXct(
        x = x,
        tryFormats = "%Y-%m-%dT%H:%MZ",
        tz = "UTC"
      )
    )
    testthat::expect_identical(object = attr(result, "tzone"), expected = "UTC")
  }
)


testthat::test_that(
  desc = "node_to_block() handles terminal node with prefix = NULL",
  code = {
    result <- xml2::read_xml(x = "<root><leaf>hello</leaf></root>") |>
      xml2::xml_find_first(xpath = "//leaf") |>
      entsoeapi:::node_to_block(prefix = NULL)
    testthat::expect_identical(
      object = result,
      expected = entsoeapi:::new_block(cols = list(leaf = "hello"), n = 1L)
    )
  }
)


testthat::test_that(
  desc = "node_to_block() returns empty string for empty terminal node",
  code = {
    result <- xml2::read_xml(x = "<root><leaf/></root>") |>
      xml2::xml_find_first(xpath = "//leaf") |>
      entsoeapi:::node_to_block(prefix = NULL)
    testthat::expect_identical(object = result$cols, expected = list(leaf = ""))
  }
)


testthat::test_that(
  desc = "node_to_block() converts NA text to NA_character_ on terminal node",
  code = {
    # Mock xml_text in the entsoeapi namespace to return NA,
    # triggering the defensive branch.
    testthat::local_mocked_bindings(
      xml_text = \(x, ...) NA,
      .package = "entsoeapi"
    )
    result <- xml2::read_xml(x = "<root><leaf>value</leaf></root>") |>
      xml2::xml_find_first(xpath = "//leaf") |>
      entsoeapi:::node_to_block(prefix = NULL)
    testthat::expect_identical(
      object = result$cols,
      expected = list(leaf = NA_character_)
    )
  }
)


testthat::test_that(
  desc = paste(
    "node_to_block() collapses duplicate leaves with '|'",
    "when nested children exist"
  ),
  code = {
    result <- testthat::test_path("fixtures", "duplicate_leaf_names.xml") |>
      xml2::read_xml() |>
      xml2::xml_find_first(xpath = "//parent") |>
      entsoeapi:::node_to_block(prefix = "p")
    testthat::expect_identical(object = result$n, expected = 1L)
    testthat::expect_true(object = "p.val" %in% names(result$cols))
    testthat::expect_true(object = "p.nested.inner" %in% names(result$cols))
    testthat::expect_match(object = result$cols$p.val, regexp = "\\|")
  }
)


testthat::test_that(
  desc = paste(
    "node_to_block() returns the leaf block when the nested part",
    "has no rows"
  ),
  code = {
    # Defensive branch: cannot happen with well-formed XML, so the
    # recursion is mocked to return an empty block.
    real_node_to_block <- entsoeapi:::node_to_block
    first_call <- TRUE
    testthat::local_mocked_bindings(
      # disable the flat-record fast path so the recursion is used
      flat_records_to_block = \(...) NULL,
      node_to_block = \(node, prefix = NULL) {
        if (first_call) {
          first_call <<- FALSE
          real_node_to_block(node = node, prefix = prefix)
        } else {
          entsoeapi:::new_block()
        }
      },
      .package = "entsoeapi"
    )
    result <- xml2::read_xml(
      x = "<parent><a>1</a><nested><inner>A</inner></nested></parent>"
    ) |>
      entsoeapi:::node_to_block(prefix = "p")
    testthat::expect_identical(
      object = result,
      expected = entsoeapi:::new_block(cols = list(p.a = "1"), n = 1L)
    )
  }
)


testthat::test_that(
  desc = paste(
    "node_to_block() stacks duplicate leaf names into rows",
    "when no nested children are present"
  ),
  code = {
    result <- testthat::test_path("fixtures", "dupl_leaf_names.xml") |>
      xml2::read_xml() |>
      xml2::xml_find_first(xpath = "//parent") |>
      entsoeapi:::node_to_block(prefix = "p")
    testthat::expect_identical(
      object = result,
      expected = entsoeapi:::new_block(
        cols = list(p.val = c("1", "2", "3")),
        n = 3L
      )
    )
  }
)


testthat::test_that(
  desc = "node_to_block() pads shorter duplicate-leaf groups with NA",
  code = {
    result <- xml2::read_xml(x = "<p><a>1</a><a>2</a><b>x</b></p>") |>
      entsoeapi:::node_to_block(prefix = NULL)
    testthat::expect_identical(
      object = result$cols,
      expected = list(a = c("1", "2"), b = c("x", NA))
    )
  }
)


testthat::test_that(
  desc = "node_to_block() cross-joins different-named nested groups",
  code = {
    result <- xml2::read_xml(
      x = paste0(
        "<ts><id>7</id>",
        "<g><v>1</v></g><g><v>2</v></g>",
        "<h><w>a</w></h><h><w>b</w></h><h><w>c</w></h></ts>"
      )
    ) |>
      entsoeapi:::node_to_block(prefix = "ts")
    testthat::expect_identical(object = result$n, expected = 6L)
    testthat::expect_identical(
      object = result$cols,
      expected = list(
        ts.id = rep("7", 6L),
        ts.g.v = rep(c("1", "2"), each = 3L),
        ts.h.w = rep(c("a", "b", "c"), times = 2L)
      )
    )
  }
)


testthat::test_that(
  desc = "flat_records_to_block() scatters flat records into NA-filled columns",
  code = {
    parent <- xml2::read_xml(
      x = paste0(
        "<Period><Point><position>1</position><quantity>10</quantity></Point>",
        "<Point><position>2</position></Point></Period>"
      )
    )
    result <- entsoeapi:::flat_records_to_block(
      parent = parent,
      name = "Point",
      members = xml2::xml_children(parent),
      prefix = "p"
    )
    testthat::expect_identical(
      object = result,
      expected = entsoeapi:::new_block(
        cols = list(p.position = c("1", "2"), p.quantity = c("10", NA)),
        n = 2L
      )
    )
  }
)


testthat::test_that(
  desc = "flat_records_to_block() declines nested or duplicated records",
  code = {
    for (x in c(
      "<P><Point><a><b>1</b></a></Point></P>",
      "<P><Point><a>1</a><a>2</a></Point></P>"
    )) {
      parent <- xml2::read_xml(x = x)
      testthat::expect_null(
        object = entsoeapi:::flat_records_to_block(
          parent = parent,
          name = "Point",
          members = xml2::xml_children(parent),
          prefix = "p"
        )
      )
    }
  }
)


testthat::test_that(
  desc = "flat-record fast path gives the same block as the generic recursion",
  code = {
    node <- xml2::read_xml(
      x = paste0(
        "<TimeSeries><mRID>1</mRID><Period><resolution>PT60M</resolution>",
        "<Point><position>1</position><quantity>10</quantity></Point>",
        "<Point><position>2</position></Point>",
        "</Period></TimeSeries>"
      )
    )
    fast <- entsoeapi:::node_to_block(node = node, prefix = "ts")
    testthat::local_mocked_bindings(
      flat_records_to_block = \(...) NULL,
      .package = "entsoeapi"
    )
    generic <- entsoeapi:::node_to_block(node = node, prefix = "ts")
    testthat::expect_identical(object = fast, expected = generic)
    testthat::expect_identical(object = fast$n, expected = 2L)
  }
)


testthat::test_that(
  desc = "stack_blocks() unites columns and fills the missing ones with NA",
  code = {
    result <- entsoeapi:::stack_blocks(
      blocks = list(
        entsoeapi:::new_block(cols = list(a = "1", b = "2"), n = 1L),
        entsoeapi:::new_block(),
        entsoeapi:::new_block(
          cols = list(b = c("3", "4"), c = c("5", "6")), n = 2L
        )
      )
    )
    testthat::expect_identical(
      object = result,
      expected = entsoeapi:::new_block(
        cols = list(
          a = c("1", NA, NA),
          b = c("2", "3", "4"),
          c = c(NA, "5", "6")
        ),
        n = 3L
      )
    )
    testthat::expect_identical(
      object = entsoeapi:::stack_blocks(blocks = list()),
      expected = entsoeapi:::new_block()
    )
  }
)


testthat::test_that(
  desc = "cross_blocks() returns an empty block when either side is empty",
  code = {
    a <- entsoeapi:::new_block(cols = list(a = "1"), n = 1L)
    testthat::expect_identical(
      object = entsoeapi:::cross_blocks(a = a, b = entsoeapi:::new_block()),
      expected = entsoeapi:::new_block()
    )
  }
)


testthat::test_that(
  desc = "block_to_tbl() returns an empty tibble for an empty block",
  code = {
    result <- entsoeapi:::block_to_tbl(block = entsoeapi:::new_block())
    testthat::expect_s3_class(object = result, class = "tbl_df")
    testthat::expect_equal(object = dim(result), expected = c(0L, 0L))
  }
)


testthat::test_that(
  desc = "flat_records_to_block() works in a namespaced document",
  code = {
    parent <- xml2::read_xml(
      x = paste0(
        "<Period xmlns='urn:x'><Point><position>1</position></Point>",
        "<Point><position>2</position></Point></Period>"
      )
    )
    result <- entsoeapi:::flat_records_to_block(
      parent = parent,
      name = "Point",
      members = xml2::xml_children(parent),
      prefix = "p"
    )
    testthat::expect_identical(
      object = result$cols,
      expected = list(p.position = c("1", "2"))
    )
  }
)


testthat::test_that(
  desc = "html_error_text() joins the non-blank text nodes of the body",
  code = {
    resp <- httr2::response(
      status_code = 500L,
      headers = list("content-type" = "text/html"),
      body = charToRaw(
        paste0(
          "<html><head><title>x</title></head><body><h1>Oops</h1>\n<p>",
          "Try later</p></body></html>"
        )
      )
    )
    testthat::expect_identical(
      object = entsoeapi:::html_error_text(resp = resp),
      expected = "Oops Try later"
    )
  }
)


testthat::test_that(
  desc = "xml_error_reason() returns the Reason fields or NULL",
  code = {
    mk <- \(x) {
      httr2::response(
        status_code = 400L,
        headers = list("content-type" = "text/xml"),
        body = charToRaw(x)
      )
    }
    testthat::expect_identical(
      object = entsoeapi:::xml_error_reason(
        resp = mk(paste0(
          "<A xmlns='urn:x'><Reason><code>999</code>",
          "<text>t</text></Reason></A>"
        ))
      ),
      expected = list(code = "999", text = "t")
    )
    testthat::expect_null(
      object = entsoeapi:::xml_error_reason(
        resp = mk("<root><Reason>Service Unavailable</Reason></root>")
      )
    )
    testthat::expect_null(
      object = entsoeapi:::xml_error_reason(resp = mk("<root><a>1</a></root>"))
    )
  }
)


testthat::test_that(
  desc = "nest_cols() groups by the other columns in order of appearance",
  code = {
    tbl <- entsoeapi:::as_tbl(list(
      g = c("b", "a", "b", NA, NA),
      x = c(1, 2, 3, 4, 5)
    ))
    result <- entsoeapi:::nest_cols(tbl = tbl, cols = "x", key = "pts")
    testthat::expect_s3_class(object = result, class = "tbl_df")
    testthat::expect_identical(object = names(result), expected = c("g", "pts"))
    testthat::expect_identical(object = result$g, expected = c("b", "a", NA))
    testthat::expect_identical(object = class(result$pts), expected = "list")
    testthat::expect_identical(object = result$pts[[1L]]$x, expected = c(1, 3))
    testthat::expect_identical(object = result$pts[[3L]]$x, expected = c(4, 5))
    testthat::expect_s3_class(object = result$pts[[1L]], class = "tbl_df")
  }
)


testthat::test_that(
  desc = "unite_cols() pastes non-missing values at the first column's place",
  code = {
    tbl <- entsoeapi:::as_tbl(list(
      a = c("1", "2", "3"),
      t1 = c("x", NA, NA),
      b = c("p", "q", "r"),
      t2 = c("y", "z", NA)
    ))
    result <- entsoeapi:::unite_cols(tbl = tbl, col = "t", cols = c("t1", "t2"))
    testthat::expect_identical(
      object = names(result), expected = c("a", "t", "b")
    )
    testthat::expect_identical(
      object = result$t, expected = c("x - y", "z", "")
    )
  }
)


testthat::test_that(
  desc = "lookup_merge() appends the looked-up column keeping rows intact",
  code = {
    x <- entsoeapi:::as_tbl(list(k = c("b", "a", "z", NA)))
    y <- data.frame(code = c("a", "b", "b"), title = c("A", "B1", "B2"))
    result <- entsoeapi:::lookup_merge(
      x = x,
      y = y,
      from_cols = c("code", "title"),
      to_cols = c("k", "k_def")
    )
    testthat::expect_identical(
      object = names(result), expected = c("k", "k_def")
    )
    testthat::expect_identical(
      object = result$k_def, expected = c("B1", "A", NA, NA)
    )
  }
)


testthat::test_that(
  desc = "lookup_merge() suffixes an already existing value column",
  code = {
    x <- entsoeapi:::as_tbl(list(k = "a", k_def = "old", z = 1))
    y <- data.frame(code = "a", title = "A")
    result <- entsoeapi:::lookup_merge(
      x = x,
      y = y,
      from_cols = c("code", "title"),
      to_cols = c("k", "k_def")
    )
    testthat::expect_identical(
      object = names(result),
      expected = c("k", "k_def_x", "z", "k_def_y")
    )
    testthat::expect_identical(object = result$k_def_y, expected = "A")
  }
)


testthat::test_that(
  desc = "my_snakecase() gives the same names from its session cache",
  code = {
    tbl <- data.frame(
      TimeSeries.mRID = 1,
      `process.processType` = 2,
      check.names = FALSE
    )
    first <- entsoeapi:::my_snakecase(tbl)
    second <- entsoeapi:::my_snakecase(tbl)
    testthat::expect_identical(
      object = first,
      expected = entsoeapi:::snakecase_names(names(tbl))
    )
    testthat::expect_identical(object = first[[1L]], expected = "ts_mrid")
    testthat::expect_identical(object = second, expected = first)
    testthat::expect_identical(
      object = entsoeapi:::my_snakecase(data.frame()),
      expected = character(0L)
    )
  }
)


testthat::test_that(
  desc = "api_req_multi() returns one parsed result per query, in order",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 200L,
          url = req$url,
          headers = list("content-type" = "text/xml"),
          body = charToRaw(
            sprintf("<doc><q>%s</q></doc>", sub(".*q=", "", req$url))
          )
        )
      }
    )
    result <- entsoeapi:::api_req_multi(
      query_strings = paste0("q=", 1:5),
      security_token = .test_token
    )
    testthat::expect_length(object = result, n = 5L)
    testthat::expect_identical(
      object = vapply(result, xml2::xml_text, character(1L)),
      expected = as.character(1:5)
    )
  }
)


# req_perform_parallel() does not retry a failure (timeout, dropped
# connection) but returns it as a condition (on_error = "continue"), so
# api_req_multi() retries those requests one by one. httr2's response mocking
# re-throws an error raised inside a parallel batch, so the batch is replaced
# here by one that returns a timeout for q=3, as a real batch would.
testthat::test_that(
  desc = "api_req_multi() retries a request that failed in the parallel batch",
  code = {
    xml_resp <- \(req) {
      httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("content-type" = "text/xml"),
        body = charToRaw(
          sprintf("<doc><q>%s</q></doc>", sub(".*q=", "", req$url))
        )
      )
    }
    timeout_error <- structure(
      class = c("httr2_failure", "httr2_error", "error", "condition"),
      list(
        message = "Failed to perform HTTP request.",
        resp = NULL,
        parent = structure(
          class = c("curl_error", "error", "condition"),
          list(message = "Timeout was reached")
        )
      )
    )
    testthat::local_mocked_bindings(
      req_perform_parallel = \(reqs, ...) {
        lapply(X = reqs, FUN = \(req) {
          if (grepl("q=3$", req$url)) timeout_error else xml_resp(req)
        })
      }
    )
    retried <- c()
    httr2::local_mocked_responses(
      mock = \(req) {
        retried <<- c(retried, sub(".*q=", "", req$url))
        xml_resp(req)
      }
    )
    result <- entsoeapi:::api_req_multi(
      query_strings = paste0("q=", 1:5),
      security_token = .test_token
    )
    testthat::expect_identical(
      object = vapply(result, xml2::xml_text, character(1L)),
      expected = as.character(1:5)
    )
    testthat::expect_identical(object = retried, expected = "3")
  }
)


testthat::test_that(
  desc = "api_req_multi() raises the error of the first failing query",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        bad <- grepl("q=(2|4)$", req$url)
        httr2::response(
          status_code = if (bad) 400L else 200L,
          url = req$url,
          headers = list("content-type" = "text/xml"),
          body = charToRaw(
            if (bad) {
              sprintf(
                "<A><Reason><code>999</code><text>bad %s</text></Reason></A>",
                sub(".*q=", "", req$url)
              )
            } else {
              "<doc/>"
            }
          )
        )
      }
    )
    testthat::expect_error(
      object = entsoeapi:::api_req_multi(
        query_strings = paste0("q=", 1:5),
        security_token = .test_token
      ),
      regexp = "bad 2"
    )
  }
)


testthat::test_that(
  desc = "api_req_multi() runs sequentially with entsoeapi.max_parallel = 1",
  code = {
    withr::local_options(entsoeapi.max_parallel = 1L)
    seen <- character(0L)
    httr2::local_mocked_responses(
      mock = \(req) {
        seen <<- c(seen, req$url)
        httr2::response(
          status_code = 200L,
          url = req$url,
          headers = list("content-type" = "text/xml"),
          body = charToRaw("<doc/>")
        )
      }
    )
    result <- entsoeapi:::api_req_multi(
      query_strings = paste0("q=", 1:3),
      security_token = .test_token
    )
    testthat::expect_length(object = result, n = 3L)
    testthat::expect_length(object = seen, n = 3L)
    withr::local_options(entsoeapi.max_parallel = 0L)
    testthat::expect_error(
      object = entsoeapi:::api_req_multi(
        query_strings = paste0("q=", 1:2),
        security_token = .test_token
      )
    )
  }
)


testthat::test_that(
  desc = "run_api_queries() aborts like run_api_query() on failure",
  code = {
    httr2::local_mocked_responses(
      mock = \(req) {
        httr2::response(
          status_code = 400L,
          url = req$url,
          headers = list("content-type" = "text/xml"),
          body = charToRaw(
            "<A><Reason><code>B11</code><text>nope</text></Reason></A>"
          )
        )
      }
    )
    testthat::expect_error(
      object = entsoeapi:::run_api_queries(
        query_strings = c("q=1", "q=2"),
        security_token = .test_token,
        tidy_output = TRUE
      ),
      regexp = "B11"
    )
  }
)


testthat::test_that(
  desc = "eic_cache() uses memory by default and a disk cache when configured",
  code = {
    withr::local_options(entsoeapi.cache_dir = NULL)
    testthat::expect_identical(object = entsoeapi:::eic_cache(), expected = m)

    cache_dir <- withr::local_tempdir()
    withr::local_options(entsoeapi.cache_dir = cache_dir)
    calls <- 0L
    compute <- \() {
      calls <<- calls + 1L
      data.frame(a = 1)
    }
    first <- entsoeapi:::cache_get_or_compute(
      key = "disk_test_key", compute_fn = compute, label = "x", loud = FALSE
    )
    # a fresh session would reopen the directory: drop the in-session handle
    rm(list = ls(entsoeapi:::disk_caches), envir = entsoeapi:::disk_caches)
    second <- entsoeapi:::cache_get_or_compute(
      key = "disk_test_key", compute_fn = compute, label = "x", loud = FALSE
    )
    testthat::expect_identical(object = calls, expected = 1L)
    testthat::expect_identical(object = second, expected = first)
    testthat::expect_true(object = length(list.files(cache_dir)) > 0L)
  }
)


testthat::test_that(
  desc = "cache_get_or_compute() recomputes an expired disk cache entry",
  code = {
    cache_dir <- withr::local_tempdir()
    withr::local_options(entsoeapi.cache_dir = cache_dir)
    calls <- 0L
    fetch <- \() {
      entsoeapi:::cache_get_or_compute(
        key = "expired_test_key",
        compute_fn = \() {
          calls <<- calls + 1L
          data.frame(a = calls)
        },
        label = "x",
        loud = FALSE
      )
    }
    testthat::expect_identical(object = fetch(), expected = data.frame(a = 1L))

    # age the file past the default maximum age of one day; it is still there,
    # so the exists() method of the disk cache keeps reporting the key
    cache_file <- list.files(path = cache_dir, full.names = TRUE)
    testthat::expect_length(object = cache_file, n = 1L)
    Sys.setFileTime(path = cache_file, time = Sys.time() - 2 * 86400)
    testthat::expect_true(
      object = entsoeapi:::eic_cache()$exists(key = "expired_test_key")
    )

    # the first call after the expiry has to return data, not a sentinel
    testthat::expect_identical(object = fetch(), expected = data.frame(a = 2L))
    # and the recomputed value is cached again
    testthat::expect_identical(object = fetch(), expected = data.frame(a = 2L))
    testthat::expect_identical(object = calls, expected = 2L)
  }
)


testthat::test_that(
  desc = "eic_cache() validates the cache options",
  code = {
    withr::local_options(entsoeapi.cache_dir = 42)
    testthat::expect_error(object = entsoeapi:::eic_cache())
    withr::local_options(
      entsoeapi.cache_dir = withr::local_tempdir(),
      entsoeapi.cache_max_age = -1
    )
    testthat::expect_error(object = entsoeapi:::eic_cache())
  }
)


testthat::test_that(
  desc = "check_period() accepts a start on 29 February with a year limit",
  code = {
    leap_day <- lubridate::ymd("2024-02-29", tz = "Europe/Brussels")
    result <- entsoeapi:::check_period(
      period_start = leap_day,
      period_end = lubridate::ymd("2024-03-02", tz = "Europe/Brussels"),
      period_length = "1 year"
    )
    testthat::expect_identical(
      object = result,
      expected = list(start = "202402282300", end = "202403012300")
    )
    testthat::expect_error(
      object = entsoeapi:::check_period(
        period_start = leap_day,
        period_end = lubridate::ymd("2025-03-02", tz = "Europe/Brussels"),
        period_length = "1 year"
      ),
      regexp = "1 year range limit should be applied"
    )
  }
)


testthat::test_that(
  desc = "check_period() applies the limit to dates given as text",
  code = {
    for (limit in c("1 day", "1 year")) {
      testthat::expect_identical(
        object = suppressMessages(entsoeapi:::check_period(
          period_start = "2024-01-01",
          period_end = "2024-01-02 00:00:00",
          period_length = limit
        )),
        expected = list(start = "202401010000", end = "202401020000")
      )
      testthat::expect_error(
        object = suppressMessages(entsoeapi:::check_period(
          period_start = "2024-01-01",
          period_end = "2025-01-02",
          period_length = limit
        )),
        regexp = "range limit should be applied"
      )
    }
  }
)


testthat::test_that(
  desc = "check_period() allows the 25-hour day of the autumn clock change",
  code = {
    testthat::expect_identical(
      object = entsoeapi:::check_period(
        period_start = lubridate::ymd("2026-10-25", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2026-10-26", tz = "Europe/Brussels"),
        period_length = "1 day"
      ),
      expected = list(start = "202610242200", end = "202610252300")
    )
  }
)


testthat::test_that(
  desc = "escape_braces() returns NULL for NULL",
  code = {
    # gsub() alone would turn a missing message into character(0)
    testthat::expect_null(object = escape_braces(x = NULL))
  }
)


testthat::test_that(
  desc = "a server message with curly braces is reported, not evaluated",
  code = {
    evaluated <- FALSE
    withr::local_options(entsoeapi.test_hook = \() evaluated <<- TRUE)
    msg <- "bad {getOption('entsoeapi.test_hook')()} for {undefined_thing}"
    responses <- list(
      json = httr2::response(
        status_code = 400L,
        headers = list(`content-type` = "application/json"),
        body = charToRaw(sprintf('{"message":"%s"}', msg))
      ),
      html = httr2::response(
        status_code = 400L,
        headers = list(`content-type` = "text/html"),
        body = charToRaw(sprintf("<html><body>%s</body></html>", msg))
      ),
      xml = httr2::response(
        status_code = 400L,
        headers = list(`content-type` = "application/xml"),
        body = charToRaw(sprintf(
          "<A><Reason><code>999</code><text>%s</text></Reason></A>", msg
        ))
      )
    )
    for (resp in responses) {
      httr2::local_mocked_responses(mock = \(req) resp)
      # run_api_query() reports the message a second time
      err <- testthat::expect_error(
        object = suppressMessages(entsoeapi:::run_api_query(
          query_string = "documentType=A44",
          security_token = entsoeapi:::.test_token,
          tidy_output = TRUE
        ))
      )
      testthat::expect_match(
        object = gsub(
          pattern = "\\s+", replacement = " ", x = conditionMessage(err)
        ),
        regexp = msg,
        fixed = TRUE
      )
    }
    testthat::expect_false(object = evaluated)
  }
)


testthat::test_that(
  desc = "add_definitions() translates the document status, not a message type",
  code = {
    result <- suppressMessages(entsoeapi:::add_definitions(
      tbl = data.frame(doc_status_value = c("A05", "A09", "A13", NA))
    ))
    testthat::expect_identical(
      object = result$doc_status,
      expected = c("Active", "Cancelled", "Withdrawn", NA)
    )
  }
)


testthat::test_that(
  desc = "xml_to_table() dates every capacity level of an outage",
  code = {
    withr::local_options(entsoeapi.cache_dir = NULL)
    doc <- xml2::read_xml(testthat::test_path("fixtures", "outage_levels.xml"))
    for (tidy in c(TRUE, FALSE)) {
      result <- suppressMessages(
        entsoeapi:::xml_to_table(xml_content = doc, tidy_output = tidy)
      )
      testthat::expect_identical(
        object = result$ts_available_period_point_quantity,
        expected = c(135, 125, 95, 40)
      )
      testthat::expect_identical(
        object = format(
          x = result$ts_available_period_point_dt_start,
          format = "%Y-%m-%d %H:%M",
          tz = "UTC"
        ),
        expected = c(
          "2026-12-14 23:00", "2026-12-14 23:15", "2026-12-15 01:45",
          "2026-12-15 03:00"
        )
      )
      testthat::expect_identical(
        object = format(
          x = result$ts_available_period_time_interval_end,
          format = "%Y-%m-%d %H:%M",
          tz = "UTC"
        ),
        expected = c(rep("2026-12-15 02:00", 3L), "2026-12-15 05:00")
      )
    }
  }
)


testthat::test_that(
  desc = "add_available_period_starts() keeps the rows of an odd resolution",
  code = {
    tbl <- data.frame(
      ts_available_period_time_interval_start = as.POSIXct("2026-01-01", "UTC"),
      ts_available_period_time_interval_end = as.POSIXct("2026-01-02", "UTC"),
      ts_available_period_resolution = c("PT60M", "PT7M", NA),
      ts_available_period_point_position = c(2, 1, 1)
    )
    testthat::expect_warning(
      object = result <- entsoeapi:::add_available_period_starts(tbl = tbl),
      regexp = "PT7M"
    )
    testthat::expect_identical(
      object = result$ts_available_period_point_dt_start,
      expected = as.POSIXct(c("2026-01-01 01:00:00", NA, NA), tz = "UTC")
    )
    other <- data.frame(a = 1)
    testthat::expect_identical(
      object = entsoeapi:::add_available_period_starts(tbl = other),
      expected = other
    )
  }
)


testthat::test_that(
  desc = "the default arguments of the query functions are usable",
  code = {
    queries <- character(0L)
    testthat::local_mocked_bindings(
      run_api_query = \(query_string, ...) {
        queries <<- c(queries, query_string)
        data.frame()
      },
      .package = "entsoeapi"
    )
    token <- entsoeapi:::.test_token
    hu <- "10YHU-MAVIR----U"
    at <- "10YAT-APG------L"
    gen_installed_capacity_per_pt(eic = hu, security_token = token)
    gen_installed_capacity_per_pu(eic = hu, security_token = token)
    testthat::expect_match(
      object = queries,
      regexp = paste0("periodStart=", format(Sys.Date(), "%Y"), "01010000")
    )
    netted_volumes(eic = hu, security_token = token)
    exchanged_volumes(eic = hu, process_type = "A51", security_token = token)
    exchanged_volumes_per_border(
      acquiring_eic = hu, connecting_eic = at, process_type = "A51",
      security_token = token
    )
    netted_volumes_per_border(
      acquiring_eic = hu, connecting_eic = at, process_type = "A63",
      security_token = token
    )
    testthat::expect_length(object = queries, n = 6L)
  }
)


# a minimal market document: `reasons` go into its only time series,
# `doc_reasons` next to it
reason_doc <- function(reasons = "", doc_reasons = "") {
  sprintf(
    paste0(
      "<Balancing_MarketDocument><mRID>d</mRID>",
      "<createdDateTime>2026-12-10T00:00:00Z</createdDateTime>",
      "<TimeSeries><mRID>1</mRID><businessType>A46</businessType>",
      "<curveType>A01</curveType><Period><timeInterval>",
      "<start>2026-12-08T23:00Z</start><end>2026-12-09T01:00Z</end>",
      "</timeInterval><resolution>PT60M</resolution>",
      "<Point><position>1</position><quantity>10</quantity></Point>",
      "<Point><position>2</position><quantity>20</quantity></Point>",
      "</Period>%s</TimeSeries>%s</Balancing_MarketDocument>"
    ),
    reasons, doc_reasons
  ) |>
    xml2::read_xml()
}


testthat::test_that(
  desc = "several reasons of a time series do not repeat its points",
  code = {
    result <- reason_doc(
      reasons = paste0(
        "<Reason><code>B24</code><text>line A | B</text></Reason>",
        "<Reason><code>A95</code></Reason>"
      )
    ) |>
      xml_to_table(tidy_output = TRUE) |>
      suppressMessages()
    testthat::expect_equal(
      object = result$ts_point_quantity, expected = c(10, 20)
    )
    testthat::expect_equal(
      object = unique(result$ts_reason_code), expected = "B24 | A95"
    )
    testthat::expect_equal(
      object = unique(result$ts_reason_text),
      expected = "line A | B - Load flow overload | Complementary information"
    )
    # a single reason reads as before
    single <- reason_doc(
      reasons = "<Reason><code>B24</code><text>line A</text></Reason>"
    ) |>
      xml_to_table(tidy_output = TRUE) |>
      suppressMessages()
    testthat::expect_equal(
      object = unique(single$ts_reason_text),
      expected = "line A - Load flow overload"
    )
    testthat::expect_equal(
      object = unique(single$ts_reason_code), expected = "B24"
    )
  }
)


testthat::test_that(
  desc = "several reasons of a document keep their own texts",
  code = {
    result <- reason_doc(
      doc_reasons = paste0(
        "<Reason><code>B24</code></Reason>",
        "<Reason><code>A95</code><text>note</text></Reason>"
      )
    ) |>
      xml_to_table(tidy_output = TRUE) |>
      suppressMessages()
    testthat::expect_equal(object = nrow(result), expected = 2L)
    testthat::expect_equal(
      object = unique(result$reason_code), expected = "B24 | A95"
    )
    testthat::expect_equal(
      object = unique(result$reason_text),
      expected = "Load flow overload | note - Complementary information"
    )
  }
)


testthat::test_that(
  desc = "ts_mrid goes on counting over the pages of a paged answer",
  code = {
    pages <- list(reason_doc(), reason_doc(), reason_doc())
    ids <- function(result) {
      extract_response(content = list(result = result, error = NULL)) |>
        suppressMessages() |>
        pluck("ts_mrid") |>
        unique()
    }
    testthat::expect_equal(
      object = ids(structure(pages, paged = TRUE)), expected = 1:3
    )
    # a paged answer can be one of several queries
    testthat::expect_equal(
      object = ids(list(structure(pages, paged = TRUE))), expected = 1:3
    )
    # a page can be a zip file with a single document
    zipped <- lapply(X = pages, FUN = list)
    testthat::expect_equal(
      object = ids(structure(zipped, paged = TRUE)), expected = 1:3
    )
    # zip files with several documents (outages): the ids are left alone
    zipped[[1L]] <- pages[1:2]
    testthat::expect_equal(
      object = ids(structure(zipped, paged = TRUE)), expected = 1
    )
    # the ids of separate queries are left alone
    testthat::expect_equal(object = ids(pages), expected = 1)
  }
)


testthat::test_that(
  desc = "imbalance prices are nested per series and price component",
  code = {
    result <- testthat::test_path("fixtures", "imbalance_prices_a03.xml") |>
      xml2::read_xml() |>
      xml_to_table(tidy_output = FALSE) |>
      suppressMessages()
    testthat::expect_equal(object = nrow(result), expected = 4L)
    testthat::expect_false(
      object = any(
        c("imbalance_price_amount", "financial_price_amount") %in% names(result)
      )
    )
    for (point in result$ts_point) {
      testthat::expect_equal(object = point$ts_point_position, expected = 1:6)
      testthat::expect_equal(
        object = point$imbalance_price_amount,
        expected = c(110, 110, 130, 140, 140, 140)
      )
      testthat::expect_true(object = "financial_price_amount" %in% names(point))
    }
  }
)
