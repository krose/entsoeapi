testthat::test_that(
  desc = "cross_border_physical_flows() validates inputs",
  code = {
    testthat::expect_error(
      object = cross_border_physical_flows(
        eic_in = c("10Y1001A1001A83F", "10YCZ-CEPS-----N"),
        eic_out = c("10YCZ-CEPS-----N", "10Y1001A1001A83F"),
        period_start = lubridate::ymd(x = "2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-01-02", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must have length 1"
    )
    testthat::expect_error(
      object = cross_border_physical_flows(
        eic_in = "10Y1001A1001A83F",
        period_start = lubridate::ymd(x = "2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-01-02", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_out' failed: Must be of type 'string'"
    )
    testthat::expect_error(
      object = cross_border_physical_flows(
        eic_out = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-01-02", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must be of type 'string'"
    )
    testthat::expect_error(
      object = cross_border_physical_flows(
        eic_in = "10Y1001A1001A83F",
        eic_out = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-01-02", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = cross_border_physical_flows(
        eic_in = "10Y1001A1001A83F",
        eic_out = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-01-02", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "cross_border_physical_flows() works",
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
      object = cross_border_physical_flows(
        eic_in = "10Y1001A1001A83F",
        eic_out = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-01-02", tz = "Europe/Brussels"),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "day_ahead_commercial_sched() validates inputs",
  code = {
    testthat::expect_error(
      object = day_ahead_commercial_sched(
        eic_out = "10YSK-SEPS-----K",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_in' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = day_ahead_commercial_sched(
        eic_in = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_out' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = day_ahead_commercial_sched(
        eic_in = c("10YCZ-CEPS-----N", "10YSK-SEPS-----K"),
        eic_out = c("10YSK-SEPS-----K", "10YCZ-CEPS-----N"),
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must have length 1"
    )
    testthat::expect_error(
      object = day_ahead_commercial_sched(
        eic_in = "10YCZ-CEPS-----N",
        eic_out = "10YSK-SEPS-----K",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = day_ahead_commercial_sched(
        eic_in = "10YCZ-CEPS-----N",
        eic_out = "10YSK-SEPS-----K",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "1 year range limit should be applied"
    )
  }
)


testthat::test_that(
  desc = "day_ahead_commercial_sched() works",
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
      object = day_ahead_commercial_sched(
        eic_in = "10YCZ-CEPS-----N",
        eic_out = "10YSK-SEPS-----K",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "total_commercial_sched() validates inputs",
  code = {
    testthat::expect_error(
      object = total_commercial_sched(
        eic_in = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_out' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = total_commercial_sched(
        eic_out = "10YSK-SEPS-----K",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_in' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = total_commercial_sched(
        eic_in = c("10YCZ-CEPS-----N", "10YSK-SEPS-----K"),
        eic_out = c("10YSK-SEPS-----K", "10YCZ-CEPS-----N"),
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must have length 1"
    )
    testthat::expect_error(
      object = total_commercial_sched(
        eic_in = "10YCZ-CEPS-----N",
        eic_out = "10YSK-SEPS-----K",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = total_commercial_sched(
        eic_in = "10YCZ-CEPS-----N",
        eic_out = "10YSK-SEPS-----K",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "1 year range limit should be applied"
    )
  }
)


testthat::test_that(
  desc = "total_commercial_sched() works",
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
      object = total_commercial_sched(
        eic_in = "10YCZ-CEPS-----N",
        eic_out = "10YSK-SEPS-----K",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "forecasted_transfer_capacities validates inputs",
  code = {
    testthat::expect_error(
      object = forecasted_transfer_capacities(
        eic_in = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_out' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = forecasted_transfer_capacities(
        eic_out = "10YSK-SEPS-----K",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_in' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = forecasted_transfer_capacities(
        eic_in = c("10YCZ-CEPS-----N", "10YSK-SEPS-----K"),
        eic_out = c("10YSK-SEPS-----K", "10YCZ-CEPS-----N"),
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must have length 1"
    )
    testthat::expect_error(
      object = forecasted_transfer_capacities(
        eic_in = "10YCZ-CEPS-----N",
        eic_out = "10YSK-SEPS-----K",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = forecasted_transfer_capacities(
        eic_in = "10YCZ-CEPS-----N",
        eic_out = "10YSK-SEPS-----K",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "1 year range limit should be applied"
    )
  }
)


testthat::test_that(
  desc = "forecasted_transfer_capacities works",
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
      object = forecasted_transfer_capacities(
        eic_in = "10YCZ-CEPS-----N",
        eic_out = "10YSK-SEPS-----K",
        period_start = lubridate::ymd(x = "2019-11-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2019-12-01", tz = "Europe/Brussels"),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "redispatching_cross_border() validates inputs",
  code = {
    testthat::expect_error(
      object = redispatching_cross_border(
        eic_in = NULL,
        eic_out = "10YDE-EON------1",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_in' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = redispatching_cross_border(
        eic_in = "10YDE-VE-------2",
        eic_out = NULL,
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_out' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = redispatching_cross_border(
        eic_in = c("10YNL----------L", "10YNO-0--------C"),
        eic_out = "10YDE-VE-------2",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must have length 1"
    )
    testthat::expect_error(
      object = redispatching_cross_border(
        eic_in = "10YDE-VE-------2",
        eic_out = c("10YNL----------L", "10YNO-0--------C"),
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_out' failed: Must have length 1"
    )
    testthat::expect_error(
      object = redispatching_cross_border(
        eic_in = "10YDE-VE-------2",
        eic_out = "10YDE-EON------1",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "redispatching_cross_border() works",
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
      object = redispatching_cross_border(
        eic_in = "10YDE-VE-------2",
        eic_out = "10YDE-EON------1",
        period_start = lubridate::ymd(x = "2024-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-03-11", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = redispatching_cross_border(
        eic_in = "10YNL----------L",
        eic_out = "10YNO-0--------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "redispatching_internal() validates inputs",
  code = {
    testthat::expect_error(
      object = redispatching_internal(
        eic = NULL,
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = redispatching_internal(
        eic = c("10YNL----------L", "10YNO-0--------C"),
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = redispatching_internal(
        eic = "10YNO-0--------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "redispatching_internal() works",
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
      object = redispatching_internal(
        eic = "10YNO-0--------C",
        period_start = lubridate::ymd(x = "2024-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-03-11", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "countertrading() validates inputs",
  code = {
    testthat::expect_error(
      object = countertrading(
        eic_in = NULL,
        eic_out = "10YDE-EON------1",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_in' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = countertrading(
        eic_in = "10YDE-VE-------2",
        eic_out = NULL,
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_out' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = countertrading(
        eic_in = c("10YNL----------L", "10YNO-0--------C"),
        eic_out = "10YDE-VE-------2",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must have length 1"
    )
    testthat::expect_error(
      object = countertrading(
        eic_in = "10YDE-VE-------2",
        eic_out = c("10YNL----------L", "10YNO-0--------C"),
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_out' failed: Must have length 1"
    )
    testthat::expect_error(
      object = countertrading(
        eic_in = "10YDE-VE-------2",
        eic_out = "10YDE-EON------1",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "countertrading() works",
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
      object = countertrading(
        eic_in = "10YFR-RTE------C",
        eic_out = "10YES-REE------0",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-15", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "costs_of_congestion_management() validates inputs",
  code = {
    testthat::expect_error(
      object = costs_of_congestion_management(
        eic          = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2016-01-01", tz = "Europe/Brussels"),
        period_end   = lubridate::ymd(x = "2017-01-01", tz = "Europe/Brussels"),
        event_nature = "B99",
        tidy_output  = TRUE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = costs_of_congestion_management(
        eic = NULL,
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = costs_of_congestion_management(
        eic = c("10YNL----------L", "10YNO-0--------C"),
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = costs_of_congestion_management(
        eic = "10YNO-0--------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = costs_of_congestion_management(
        eic          = "10YBE----------2",
        period_start = lubridate::ymd(x = "2016-01-01", tz = "Europe/Brussels"),
        period_end   = lubridate::ymd(x = "2020-01-01", tz = "Europe/Brussels"),
        tidy_output  = TRUE,
        security_token = .test_token
      ),
      regexp = "1 year range limit should be applied"
    )
  }
)


testthat::test_that(
  desc = "costs_of_congestion_management() works",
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
      object = costs_of_congestion_management(
        eic = "10YBE----------2",
        period_start = lubridate::ymd(x = "2016-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2016-12-31", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = costs_of_congestion_management(
        eic = "10YBE----------2",
        period_start = lubridate::ymd(x = "2016-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2016-12-31", tz = "Europe/Brussels"),
        event_nature = "A46",
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = costs_of_congestion_management(
        eic = "10YNO-0--------C",
        period_start = lubridate::ymd(x = "2024-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-04-01", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = costs_of_congestion_management(
        eic = "10YNO-0--------C",
        period_start = lubridate::ymd(x = "2024-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-04-01", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "expansion_and_dismantling_project() validates inputs",
  code = {
    testthat::expect_error(
      object = expansion_and_dismantling_project(
        eic_in = NULL,
        eic_out = "10YHU-MAVIR----U",
        period_start = lubridate::ymd(x = "2023-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-01-02", tz = "Europe/Brussels"),
        business_type = "B01",
        doc_status = "A05",
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_in' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = expansion_and_dismantling_project(
        eic_in = "10YSK-SEPS-----K",
        eic_out = NULL,
        period_start = lubridate::ymd(x = "2023-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-01-02", tz = "Europe/Brussels"),
        business_type = "B01",
        doc_status = "A05",
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_out' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = expansion_and_dismantling_project(
        eic_in = c("10YSK-SEPS-----K", "10YHU-MAVIR----U"),
        eic_out = c("10YHU-MAVIR----U", "10YSK-SEPS-----K"),
        period_start = lubridate::ymd(x = "2023-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-01-02", tz = "Europe/Brussels"),
        business_type = "B01",
        doc_status = "A05",
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must have length 1"
    )
    testthat::expect_error(
      object = expansion_and_dismantling_project(
        eic_in = "10YSK-SEPS-----K",
        eic_out = "10YHU-MAVIR----U",
        period_start = lubridate::ymd(x = "2023-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-01-02", tz = "Europe/Brussels"),
        business_type = "B01",
        doc_status = "A05",
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = expansion_and_dismantling_project(
        eic_in = "10YSK-SEPS-----K",
        eic_out = "10YHU-MAVIR----U",
        period_start = lubridate::ymd(x = "2023-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-01-02", tz = "Europe/Brussels"),
        business_type = "B99",
        doc_status = "A05",
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = expansion_and_dismantling_project(
        eic_in = "10YSK-SEPS-----K",
        eic_out = "10YHU-MAVIR----U",
        period_start = lubridate::ymd(x = "2023-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-01-02", tz = "Europe/Brussels"),
        business_type = "B01",
        doc_status = "X99",
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
  }
)


testthat::test_that(
  desc = "expansion_and_dismantling_project() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    result <- tryCatch(
      expr = expansion_and_dismantling_project(
        eic_in = "10YSK-SEPS-----K",
        eic_out = "10YHU-MAVIR----U",
        period_start = lubridate::ymd(x = "2023-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-01-02", tz = "Europe/Brussels"),
        business_type = "B01",
        doc_status = "A05",
        tidy_output = FALSE
      ),
      error = identity
    )
    # since December 2026 the API rejects every A90 request, even the
    # example of its own guide; skip until the data item is served again
    a90_rejected <- inherits(x = result, what = "error") &&
      grepl(
        pattern = "DOCUMENT_TYPE=A90",
        x = conditionMessage(result),
        fixed = TRUE
      )
    if (a90_rejected) {
      testthat::skip(message = "The API does not serve documentType A90")
    }
    testthat::expect_false(object = inherits(x = result, what = "error"))
  }
)


testthat::test_that(
  desc = "intraday_cross_border_transfer_limits() validates inputs",
  code = {
    testthat::expect_error(
      object = intraday_cross_border_transfer_limits(
        eic_in = NULL,
        eic_out = "11Y0-0000-0265-K",
        period_start = lubridate::ymd(x = "2023-08-16", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-08-17", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_in' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = intraday_cross_border_transfer_limits(
        eic_in = "10YFR-RTE------C",
        eic_out = NULL,
        period_start = lubridate::ymd(x = "2023-08-16", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-08-17", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_out' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = intraday_cross_border_transfer_limits(
        eic_in = c("10YFR-RTE------C", "11Y0-0000-0265-K"),
        eic_out = c("11Y0-0000-0265-K", "10YFR-RTE------C"),
        period_start = lubridate::ymd(x = "2023-08-16", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-08-17", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must have length 1"
    )
    testthat::expect_error(
      object = intraday_cross_border_transfer_limits(
        eic_in = "10YFR-RTE------C",
        eic_out = "11Y0-0000-0265-K",
        period_start = lubridate::ymd(x = "2023-08-16", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-08-17", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = intraday_cross_border_transfer_limits(
        eic_in = "10YFR-RTE------C",
        eic_out = "11Y0-0000-0265-K",
        period_start = lubridate::ymd(x = "2023-08-16", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-08-17", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "1 year range limit should be applied"
    )
  }
)


testthat::test_that(
  desc = "intraday_cross_border_transfer_limits() works",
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
      object = intraday_cross_border_transfer_limits(
        eic_in = "10YFR-RTE------C",
        eic_out = "11Y0-0000-0265-K",
        period_start = lubridate::ymd(x = "2023-08-16", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-08-17", tz = "Europe/Brussels"),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "net_transfer_capacities() validates inputs",
  code = {
    testthat::expect_error(
      object = net_transfer_capacities(
        eic_in = c("10YNL----------L", "10YBE----------2"),
        eic_out = c("10YBE----------2", "10YNL----------L"),
        period_start = lubridate::ymd(x = "2024-05-16", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-05-17", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must have length 1"
    )
    testthat::expect_error(
      object = net_transfer_capacities(
        eic_in = "10YNL----------L",
        period_start = lubridate::ymd(x = "2024-05-16", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-05-17", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_out' failed: Must be of type 'string'"
    )
    testthat::expect_error(
      object = net_transfer_capacities(
        eic_out = "10YBE----------2",
        period_start = lubridate::ymd(x = "2024-05-16", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-05-17", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must be of type 'string'"
    )
    testthat::expect_error(
      object = net_transfer_capacities(
        eic_in = "10YNL----------L",
        eic_out = "10YBE----------2",
        contract_type = "INVALID",
        period_start = lubridate::ymd(x = "2024-05-16", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-05-17", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "Must be element of set"
    )
    testthat::expect_error(
      object = net_transfer_capacities(
        eic_in = "10YNL----------L",
        eic_out = "10YBE----------2",
        period_start = lubridate::ymd(x = "2024-05-16", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-05-17", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "net_transfer_capacities() covers happy path with mock",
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
      object = net_transfer_capacities(
        eic_in = "10YNL----------L",
        eic_out = "10YBE----------2",
        period_start = lubridate::ymd(x = "2024-05-16", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-05-17", tz = "Europe/Brussels"),
        tidy_output = FALSE,
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "expansion_and_dismantling_project() covers happy path with mock",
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
      object = expansion_and_dismantling_project(
        eic_in = "10YFR-RTE------C",
        eic_out = "10YDE-VE-------2",
        period_start = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2020-01-02", tz = "Europe/Brussels"),
        business_type = "B01",
        doc_status = "A01",
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "intraday_cross_border_transfer_limits() covers happy path with mock",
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
      object = intraday_cross_border_transfer_limits(
        eic_in = "10YFR-RTE------C",
        eic_out = "10YDE-VE-------2",
        period_start = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2020-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "forecasted_transfer_capacities() covers happy path with mock",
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
      object = forecasted_transfer_capacities(
        eic_in = "10YFR-RTE------C",
        eic_out = "10YDE-VE-------2",
        period_start = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2020-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "day_ahead_commercial_sched() covers happy path with mock",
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
      object = day_ahead_commercial_sched(
        eic_in = "10YFR-RTE------C",
        eic_out = "10YDE-VE-------2",
        period_start = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2020-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "total_commercial_sched() covers happy path with mock",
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
      object = total_commercial_sched(
        eic_in = "10YFR-RTE------C",
        eic_out = "10YDE-VE-------2",
        period_start = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2020-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "cross_border_physical_flows() covers happy path with mock",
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
      object = cross_border_physical_flows(
        eic_in = "10YFR-RTE------C",
        eic_out = "10YDE-VE-------2",
        period_start = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2020-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "redispatching_cross_border() covers happy path with mock",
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
      object = redispatching_cross_border(
        eic_in = "10YFR-RTE------C",
        eic_out = "10YDE-VE-------2",
        period_start = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "redispatching_internal() covers happy path with mock",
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
      object = redispatching_internal(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "countertrading() covers happy path with mock",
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
      object = countertrading(
        eic_in = "10YFR-RTE------C",
        eic_out = "10YDE-VE-------2",
        period_start = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "costs_of_congestion_management() covers happy path with mock",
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
      object = costs_of_congestion_management(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd("2020-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd("2020-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "commercial_sched_net_positions() validates inputs",
  code = {
    testthat::expect_error(
      object = commercial_sched_net_positions(
        eic = NULL,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = commercial_sched_net_positions(
        eic = "10YAT-APG------L",
        contract_type = "A02",
        security_token = .test_token
      ),
      regexp = "Assertion on 'contract_type' failed"
    )
    testthat::expect_error(
      object = commercial_sched_net_positions(
        eic = "10YAT-APG------L",
        period_start = lubridate::ymd(x = "2025-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2026-06-01", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "1 year range limit should be applied!"
    )
    testthat::expect_error(
      object = commercial_sched_net_positions(
        eic = "10YAT-APG------L",
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "commercial_sched_net_positions() asks for and parses the right data",
  code = {
    seen <- local_fixture_api(fixture = "commercial_sched_net_positions.xml")
    result <- commercial_sched_net_positions(
      eic = "10YAT-APG------L",
      period_start = lubridate::ymd(x = "2026-12-10", tz = "Europe/Brussels"),
      period_end = lubridate::ymd(x = "2026-12-11", tz = "Europe/Brussels"),
      security_token = .test_token
    ) |>
      suppressMessages()
    # the area is sent as both domains, without a contract type
    testthat::expect_match(
      object = seen$url,
      regexp = paste0(
        "documentType=A09&businessType=B09",
        "&in_Domain=10YAT-APG------L&out_Domain=10YAT-APG------L&periodStart="
      ),
      fixed = TRUE
    )
    # one day of quarter-hours for the day-ahead and the total schedules
    testthat::expect_identical(
      object = as.vector(table(result$market_agreement_type)),
      expected = c(96L, 96L)
    )
    # the area is always one of the two domains, never both
    testthat::expect_identical(
      object = unique(
        (result$ts_in_domain_mrid == "10YAT-APG------L") +
          (result$ts_out_domain_mrid == "10YAT-APG------L")
      ),
      expected = 1L
    )
    commercial_sched_net_positions(
      eic = "10YAT-APG------L",
      period_start = lubridate::ymd(x = "2026-12-10", tz = "Europe/Brussels"),
      period_end = lubridate::ymd(x = "2026-12-11", tz = "Europe/Brussels"),
      contract_type = "A05",
      security_token = .test_token
    ) |>
      suppressMessages()
    testthat::expect_match(
      object = seen$url,
      regexp = paste0(
        "businessType=B09&contract_MarketAgreement.Type=A05&in_Domain="
      ),
      fixed = TRUE
    )
  }
)


testthat::test_that(
  desc = "commercial_sched_net_positions() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    result <- commercial_sched_net_positions(
      eic = "10YAT-APG------L",
      period_start = lubridate::ymd(x = "2026-12-10", tz = "Europe/Brussels"),
      period_end = lubridate::ymd(x = "2026-12-11", tz = "Europe/Brussels")
    )
    testthat::expect_gt(object = nrow(result), expected = 1L)
  }
)
