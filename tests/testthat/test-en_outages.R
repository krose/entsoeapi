testthat::test_that(
  desc = "outages_both() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    testthat::expect_no_error(
      object = outages_both(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "outages_both() reports a failing part as a message, not an error",
  code = {
    messages <- character(0L)
    result <- withCallingHandlers(
      expr = outages_both(
        eic = "ABCDEFGHIJKLMNOP",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = TRUE
      ),
      message = \(m) {
        messages <<- c(messages, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    testthat::expect_s3_class(object = result, class = "tbl_df")
    testthat::expect_identical(object = nrow(result), expected = 0L)
    testthat::expect_true(
      object = any(grepl(
        pattern = "generation units error: Invalid EIC checksum",
        x = messages
      ))
    )
    testthat::expect_true(
      object = any(grepl(
        pattern = "production units error: Invalid EIC checksum",
        x = messages
      ))
    )
  }
)


testthat::test_that(
  desc = "outages_gen_units() validates inputs",
  code = {
    testthat::expect_error(
      object = outages_gen_units(
        eic = "10YFR-RTE------C",
        doc_status = "ABC",
        event_nature = "A54",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = outages_gen_units(
        eic = "10YFR-RTE------C",
        doc_status = "A05",
        event_nature = "A33",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = outages_gen_units(
        eic = "10YFR-RTE------C",
        doc_status = "A05",
        event_nature = "A54",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = outages_gen_units(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = outages_gen_units(
        eic = c("10YFR-RTE------C", "45Y000000000001C"),
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must have length 1"
    )
    testthat::expect_error(
      object = outages_gen_units(
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be of type 'string', not 'NULL'"
    )
  }
)


testthat::test_that(
  desc = "outages_gen_units() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    testthat::expect_no_error(
      object = outages_gen_units(
        eic = "10YFR-RTE------C",
        doc_status = "A05",
        event_nature = "A54",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = outages_gen_units(
        eic = "10YFR-RTE------C",
        doc_status = "A05",
        event_nature = "A54",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "outages_prod_units() validates inputs",
  code = {
    testthat::expect_error(
      object = outages_prod_units(
        eic = "10YFR-RTE------C",
        doc_status = "ABC",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = outages_prod_units(
        eic = "10YFR-RTE------C",
        doc_status = "A09",
        event_nature = "ABC",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = outages_prod_units(
        eic = "10YFR-RTE------C",
        doc_status = "A09",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = outages_prod_units(
        eic = c("10YFR-RTE------C", "45Y000000000001C"),
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must have length 1"
    )
    testthat::expect_error(
      object = outages_prod_units(
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be of type 'string', not 'NULL'"
    )
  }
)


testthat::test_that(
  desc = "outages_prod_units() validates inputs 2",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    testthat::expect_error(
      object = outages_prod_units(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "outages_prod_units() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    testthat::expect_no_error(
      object = outages_prod_units(
        eic = "10YFR-RTE------C",
        doc_status = "A09",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = outages_prod_units(
        eic = "10YFR-RTE------C",
        doc_status = "A09",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "outages_offshore_grid() validates inputs",
  code = {
    testthat::expect_error(
      object = outages_offshore_grid(
        eic = "10Y1001A1001A82H",
        doc_status = "ABC",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = outages_offshore_grid(
        eic = "10Y1001A1001A82H",
        doc_status = "A05",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = outages_offshore_grid(
        eic = c("10Y1001A1001A82H", "45Y000000000001C"),
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must have length 1"
    )
    testthat::expect_error(
      object = outages_offshore_grid(
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be of type 'string', not 'NULL'"
    )
  }
)


testthat::test_that(
  desc = "outages_offshore_grid() validates inputs 2",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    testthat::expect_error(
      object = outages_offshore_grid(
        eic = "10Y1001A1001A82H",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = ".*"
    )
  }
)


testthat::test_that(
  desc = "outages_offshore_grid() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    testthat::expect_no_error(
      object = outages_offshore_grid(
        eic = "10Y1001A1001A82H",
        doc_status = "A05",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = outages_offshore_grid(
        eic = "10Y1001A1001A82H",
        doc_status = "A05",
        period_start = lubridate::ymd(x = "2025-01-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2025-01-30", tz = "Europe/Brussels"),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "outages_cons_units() validates inputs",
  code = {
    testthat::expect_error(
      object = outages_cons_units(
        eic = "10YFI-1--------U",
        doc_status = "ABC",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = outages_cons_units(
        eic = "10YFI-1--------U",
        doc_status = "A09",
        event_nature = "ABC",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = outages_cons_units(
        eic = "10YFI-1--------U",
        doc_status = "A09",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = outages_cons_units(
        eic = c("10YFI-1--------U", "45Y000000000001C"),
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must have length 1"
    )
    testthat::expect_error(
      object = outages_cons_units(
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be of type 'string', not 'NULL'"
    )
  }
)


testthat::test_that(
  desc = "outages_cons_units() validates inputs 2",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    testthat::expect_error(
      object = outages_cons_units(
        eic = "10YFI-1--------U",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "outages_cons_units() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    testthat::expect_no_error(
      object = outages_cons_units(
        eic = "10YFI-1--------U",
        doc_status = "A09",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = outages_cons_units(
        eic = "10YFI-1--------U",
        doc_status = "A09",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "outages_transmission_grid() validates inputs",
  code = {
    testthat::expect_error(
      object = outages_transmission_grid(
        eic_in = "10YFR-RTE------C",
        eic_out = "10Y1001A1001A82H",
        doc_status = "ABC",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = outages_transmission_grid(
        eic_in = "10YFR-RTE------C",
        eic_out = "10Y1001A1001A82H",
        doc_status = "A09",
        event_nature = "ABC",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = outages_transmission_grid(
        eic_in = "10YFR-RTE------C",
        eic_out = NULL,
        doc_status = "A09",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = outages_transmission_grid(
        eic_in = NULL,
        eic_out = "10Y1001A1001A82H",
        doc_status = "A09",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = outages_transmission_grid(
        eic_in = "10YFR-RTE------C",
        eic_out = "10Y1001A1001A82H",
        doc_status = "A09",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = outages_transmission_grid(
        eic_in = c("10YFR-RTE------C", "45Y000000000001C"),
        eic_out = c("10Y1001A1001A82H"),
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must have length 1"
    )
    testthat::expect_error(
      object = outages_transmission_grid(
        eic_in = c("10Y1001A1001A82H"),
        eic_out = c("10YFR-RTE------C", "45Y000000000001C"),
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must have length 1"
    )
    testthat::expect_error(
      object = outages_transmission_grid(
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be of type 'string', not 'NULL'"
    )
  }
)


testthat::test_that(
  desc = "outages_transmission_grid() validates inputs 2",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    testthat::expect_error(
      object = outages_transmission_grid(
        eic_in = "10YFR-RTE------C",
        eic_out = "10Y1001A1001A82H",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "outages_transmission_grid() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    testthat::expect_no_error(
      object = outages_transmission_grid(
        eic_in = "10YFR-RTE------C",
        eic_out = "10Y1001A1001A82H",
        doc_status = "A09",
        event_nature = "A53",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-10-15", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-10-22", tz = "Europe/Brussels"
        ),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "outages_fallbacks() validates inputs",
  code = {
    testthat::expect_error(
      object = outages_fallbacks(
        eic = "10YBE----------2",
        process_type = "A63",
        event_nature = "C47",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = outages_fallbacks(
        eic = "10YBE----------2",
        process_type = "A01",
        event_nature = "C47",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = outages_fallbacks(
        eic = "10YBE----------2",
        process_type = "A63",
        event_nature = "C01",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = outages_fallbacks(
        eic = c("10YBE----------2", "45Y000000000001C"),
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must have length 1"
    )
    testthat::expect_error(
      object = outages_fallbacks(
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be of type 'string', not 'NULL'"
    )
  }
)


testthat::test_that(
  desc = "outages_fallbacks() validates inputs",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    testthat::expect_error(
      object = outages_fallbacks(
        eic = "10YBE----------2",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-24", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "outages_fallbacks() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    testthat::expect_no_error(
      object = outages_fallbacks(
        eic = "10YBE----------2",
        process_type = "A63",
        event_nature = "C47",
        period_start = lubridate::ymd(x = "2024-10-23", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-10-30", tz = "Europe/Brussels"),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "outages_both() covers happy path with mock",
  code = {
    httr2::local_mocked_responses(
      mock = function(req) {
        httr2::response(
          status_code = 503L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = charToRaw(
            paste0(
              '<?xml version="1.0" encoding="utf-8"?>',
              "<root><Reason>Service Unavailable</Reason></root>"
            )
          )
        )
      }
    )
    testthat::expect_no_error(
      object = outages_both(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      )
    )
  }
)


testthat::test_that(
  desc = "outages_gen_units() covers happy path with mock",
  code = {
    httr2::local_mocked_responses(
      mock = function(req) {
        httr2::response(
          status_code = 503L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = charToRaw(
            paste0(
              '<?xml version="1.0" encoding="utf-8"?>',
              "<root><Reason>Service Unavailable</Reason></root>"
            )
          )
        )
      }
    )
    testthat::expect_error(
      object = outages_gen_units(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "outages_prod_units() covers happy path with mock",
  code = {
    httr2::local_mocked_responses(
      mock = function(req) {
        httr2::response(
          status_code = 503L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = charToRaw(
            paste0(
              '<?xml version="1.0" encoding="utf-8"?>',
              "<root><Reason>Service Unavailable</Reason></root>"
            )
          )
        )
      }
    )
    testthat::expect_error(
      object = outages_prod_units(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "outages_offshore_grid() covers happy path with mock",
  code = {
    httr2::local_mocked_responses(
      mock = function(req) {
        httr2::response(
          status_code = 503L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = charToRaw(
            paste0(
              '<?xml version="1.0" encoding="utf-8"?>',
              "<root><Reason>Service Unavailable</Reason></root>"
            )
          )
        )
      }
    )
    testthat::expect_error(
      object = outages_offshore_grid(
        eic = "10Y1001A1001A82H",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "outages_cons_units() covers happy path with mock",
  code = {
    httr2::local_mocked_responses(
      mock = function(req) {
        httr2::response(
          status_code = 503L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = charToRaw(
            paste0(
              '<?xml version="1.0" encoding="utf-8"?>',
              "<root><Reason>Service Unavailable</Reason></root>"
            )
          )
        )
      }
    )
    testthat::expect_error(
      object = outages_cons_units(
        eic = "10YFI-1--------U",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-01-01", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-01-02", tz = "Europe/Brussels"
        ),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "outages_transmission_grid() covers happy path with mock",
  code = {
    httr2::local_mocked_responses(
      mock = function(req) {
        httr2::response(
          status_code = 503L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = charToRaw(
            paste0(
              '<?xml version="1.0" encoding="utf-8"?>',
              "<root><Reason>Service Unavailable</Reason></root>"
            )
          )
        )
      }
    )
    testthat::expect_error(
      object = outages_transmission_grid(
        eic_in = "10YFR-RTE------C",
        eic_out = "10Y1001A1001A82H",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        period_start_update = lubridate::ymd(
          x = "2024-01-01", tz = "Europe/Brussels"
        ),
        period_end_update = lubridate::ymd(
          x = "2024-01-02", tz = "Europe/Brussels"
        ),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "outages_fallbacks() covers happy path with mock",
  code = {
    httr2::local_mocked_responses(
      mock = function(req) {
        httr2::response(
          status_code = 503L,
          url = req$url,
          headers = list("content-type" = "application/xml"),
          body = charToRaw(
            paste0(
              '<?xml version="1.0" encoding="utf-8"?>',
              "<root><Reason>Service Unavailable</Reason></root>"
            )
          )
        )
      }
    )
    testthat::expect_error(
      object = outages_fallbacks(
        eic = "10YBE----------2",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)
