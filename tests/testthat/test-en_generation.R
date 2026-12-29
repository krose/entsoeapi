testthat::test_that(
  desc = "gen_installed_capacity_per_pt() validates inputs",
  code = {
    testthat::expect_error(
      object = gen_installed_capacity_per_pt(
        eic = "10YFR-RTE------C",
        year = lubridate::year(x = Sys.Date()) - 3.4,
        psr_type = NULL,
        security_token = .test_token
      ),
      regexp = "Must be of type 'integerish'"
    )
    testthat::expect_error(
      object = gen_installed_capacity_per_pt(
        eic = NULL,
        year = lubridate::year(x = Sys.Date()),
        psr_type = NULL,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = gen_installed_capacity_per_pt(
        eic = "10YFR-RTE------C",
        year = lubridate::year(x = Sys.Date()),
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = gen_installed_capacity_per_pt(
        eic = c("10YFR-RTE------C", "10YDE-VE-------2"),
        year = lubridate::year(x = Sys.Date()),
        psr_type = NULL,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = gen_installed_capacity_per_pt(
        eic = "10YFR-RTE------C",
        year = c(
          lubridate::year(x = Sys.Date()),
          lubridate::year(x = Sys.Date()) - 1L
        ),
        psr_type = NULL,
        security_token = .test_token
      ),
      regexp = "Must have length 1"
    )
  }
)


testthat::test_that(
  desc = "gen_installed_capacity_per_pt() works",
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
      object = gen_installed_capacity_per_pt(
        eic = "10YFR-RTE------C",
        year = lubridate::year(x = Sys.Date()),
        psr_type = NULL
      )
    )
    testthat::expect_no_error(
      object = gen_installed_capacity_per_pt(
        eic = "10YFR-RTE------C",
        year = lubridate::year(x = Sys.Date()),
        psr_type = "B01"
      )
    )
  }
)


testthat::test_that(
  desc = "gen_installed_capacity_per_pu() validates inputs",
  code = {
    testthat::expect_error(
      object = gen_installed_capacity_per_pu(
        eic = "10YFR-RTE------C",
        year = lubridate::year(x = Sys.Date()) + 1.4,
        psr_type = NULL,
        security_token = .test_token
      ),
      regexp = "Must be of type 'integerish'"
    )
    testthat::expect_error(
      object = gen_installed_capacity_per_pu(
        eic = "10YFR-RTE------C",
        year = c(
          lubridate::year(x = Sys.Date()),
          lubridate::year(x = Sys.Date()) - 1L
        ),
        psr_type = NULL,
        security_token = .test_token
      ),
      regexp = "Must have length 1"
    )
    testthat::expect_error(
      object = gen_installed_capacity_per_pu(
        eic = "10YFR-RTE------C",
        year = lubridate::year(x = Sys.Date()) + 4L,
        psr_type = NULL,
        security_token = .test_token
      ),
      regexp = "Cannot be shown more than 3 years ahead"
    )
    testthat::expect_error(
      object = gen_installed_capacity_per_pu(
        eic = NULL,
        year = lubridate::year(x = Sys.Date()),
        psr_type = NULL,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = gen_installed_capacity_per_pu(
        eic = "10YFR-RTE------C",
        year = lubridate::year(x = Sys.Date()),
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = gen_installed_capacity_per_pu(
        eic = c("10YFR-RTE------C", "10YDE-VE-------2"),
        year = lubridate::year(x = Sys.Date()),
        psr_type = NULL,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
  }
)


testthat::test_that(
  desc = "gen_installed_capacity_per_pu() works",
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
      object = gen_installed_capacity_per_pu(
        eic = "10YFR-RTE------C",
        year = lubridate::year(x = Sys.Date()),
        psr_type = NULL
      )
    )
    testthat::expect_no_error(
      object = gen_installed_capacity_per_pu(
        eic = "10YFR-RTE------C",
        year = lubridate::year(x = Sys.Date()) + 3L,
        psr_type = NULL
      )
    )
    testthat::expect_no_error(
      object = gen_installed_capacity_per_pu(
        eic = "10YFR-RTE------C",
        year = 1492,
        psr_type = NULL
      )
    )
    testthat::expect_no_error(
      object = gen_installed_capacity_per_pu(
        eic = "10YFR-RTE------C",
        year = lubridate::year(x = Sys.Date()),
        psr_type = "B01"
      )
    )
  }
)


testthat::test_that(
  desc = "gen_storage_mean_filling_rate() validates inputs",
  code = {
    testthat::expect_error(
      object = gen_storage_mean_filling_rate(
        eic = c("10YFR-RTE------C", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = gen_storage_mean_filling_rate(
        eic = NULL,
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = gen_storage_mean_filling_rate(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = gen_storage_mean_filling_rate(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "380 days range limit should be applied"
    )
  }
)


testthat::test_that(
  desc = "gen_storage_mean_filling_rate() works",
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
      object = gen_storage_mean_filling_rate(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = gen_storage_mean_filling_rate(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd_hm(
          x = "2024-03-31 00:00", tz = "Europe/Brussels"
        ),
        period_end = lubridate::ymd_hm(
          x = "2024-03-31 16:00", tz = "Europe/Brussels"
        ),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = gen_storage_mean_filling_rate(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = FALSE
      )
    )
  }
)


testthat::test_that(
  desc = "gen_per_prod_type() validates inputs",
  code = {
    testthat::expect_error(
      object = gen_per_prod_type(
        eic = c("10YFR-RTE------C", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        gen_type = NULL,
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = gen_per_prod_type(
        eic = NULL,
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        gen_type = NULL,
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = gen_per_prod_type(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = gen_per_prod_type(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-03-01", tz = "Europe/Brussels"),
        gen_type = NULL,
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "1 year range limit should be applied"
    )
  }
)


testthat::test_that(
  desc = "gen_per_prod_type() works",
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
      object = gen_per_prod_type(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        gen_type = NULL,
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = gen_per_prod_type(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        gen_type = "B01",
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "gen_per_gen_unit() validates inputs",
  code = {
    testthat::expect_error(
      object = gen_per_gen_unit(
        eic = "10YDE-VE-------2",
        period_start = lubridate::ymd(x = "2020-01-31", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        gen_type = NULL,
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = gen_per_gen_unit(
        eic = NULL,
        period_start = lubridate::ymd(x = "2020-01-31", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        gen_type = NULL,
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = gen_per_gen_unit(
        eic = c("10YDE-VE-------2", "10YFR-RTE------C"),
        period_start = lubridate::ymd(x = "2020-01-31", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        gen_type = NULL,
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = gen_per_gen_unit(
        eic = "10YDE-VE-------2",
        period_start = lubridate::ymd(x = "2020-01-31", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        gen_type = NULL,
        tidy_output = TRUE,
        security_token = NULL
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "gen_per_gen_unit() works",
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
      object = gen_per_gen_unit(
        eic = "10YDE-VE-------2",
        period_start = lubridate::ymd(x = "2020-01-31", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        gen_type = NULL,
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = gen_per_gen_unit(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd_hm(
          x = "2020-01-31 02:00", tz = "Europe/Brussels"
        ),
        period_end = lubridate::ymd_hm(
          x = "2020-02-01 03:00", tz = "Europe/Brussels"
        ),
        gen_type = NULL,
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = gen_per_gen_unit(
        eic = "10YDE-VE-------2",
        period_start = lubridate::ymd(x = "2020-01-31", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-02", tz = "Europe/Brussels"),
        gen_type = c("B04", "B05"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = gen_per_gen_unit(
        eic = "10YDE-VE-------2",
        period_start = lubridate::ymd(x = "2020-01-31", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-02", tz = "Europe/Brussels"),
        gen_type = c("B03"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "gen_day_ahead_forecast() validates inputs",
  code = {
    testthat::expect_error(
      object = gen_day_ahead_forecast(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = gen_day_ahead_forecast(
        eic = NULL,
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = gen_day_ahead_forecast(
        eic = c("10YFR-RTE------C", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = gen_day_ahead_forecast(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2021-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "1 year range limit should be applied"
    )
  }
)


testthat::test_that(
  desc = "gen_day_ahead_forecast() works",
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
      object = gen_day_ahead_forecast(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "gen_wind_solar_forecasts() validates inputs",
  code = {
    testthat::expect_error(
      object = gen_wind_solar_forecasts(
        eic = c("10YFR-RTE------C", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = gen_wind_solar_forecasts(
        eic = NULL,
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = gen_wind_solar_forecasts(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = gen_wind_solar_forecasts(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2021-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "1 year range limit should be applied"
    )
  }
)


testthat::test_that(
  desc = "gen_wind_solar_forecasts() works",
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
      gen_wind_solar_forecasts(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "gen_installed_capacity_per_pt() covers happy path with mock",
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
      object = gen_installed_capacity_per_pt(
        eic = "10YFR-RTE------C",
        year = 2020L,
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "gen_installed_capacity_per_pu() covers happy path with mock",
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
      object = gen_installed_capacity_per_pu(
        eic = "10YDE-VE-------2",
        year = 2020L,
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "gen_per_prod_type() covers happy path with mock",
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
      object = gen_per_prod_type(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "gen_storage_mean_filling_rate() covers happy path with mock",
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
      object = gen_storage_mean_filling_rate(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "gen_per_gen_unit() covers happy path with mock",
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
      object = gen_per_gen_unit(
        eic = "10YDE-VE-------2",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "gen_day_ahead_forecast() covers happy path with mock",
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
      object = gen_day_ahead_forecast(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "gen_wind_solar_forecasts() covers happy path with mock",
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
      object = gen_wind_solar_forecasts(
        eic = "10YFR-RTE------C",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "production_and_generation_units() validates inputs",
  code = {
    testthat::expect_error(
      object = production_and_generation_units(
        eic = NULL,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = production_and_generation_units(
        eic = "10YBE----------2",
        implementation_date = "2026-13-01",
        security_token = .test_token
      ),
      regexp = "Assertion on 'implementation_date' failed"
    )
    testthat::expect_error(
      object = production_and_generation_units(
        eic = "10YBE----------2",
        implementation_date = "2026-01-01x",
        security_token = .test_token
      ),
      regexp = "Assertion on 'implementation_date' failed"
    )
    testthat::expect_error(
      object = production_and_generation_units(
        eic = "10YBE----------2",
        implementation_date = NULL,
        security_token = .test_token
      ),
      regexp = "Assertion on 'implementation_date' failed"
    )
    testthat::expect_error(
      object = production_and_generation_units(
        eic = "10YBE----------2",
        psr_type = "X01",
        security_token = .test_token
      ),
      regexp = "Assertion on 'psr_type' failed"
    )
    testthat::expect_error(
      object = production_and_generation_units(
        eic = "10YBE----------2",
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "production_and_generation_units() asks for and parses the right data",
  code = {
    seen <- local_fixture_api(fixture = "production_and_generation_units.xml")
    result <- production_and_generation_units(
      eic = "10YBE----------2",
      implementation_date = "2026-01-01",
      psr_type = "B14",
      security_token = .test_token
    ) |>
      suppressMessages()
    testthat::expect_match(
      object = seen$url,
      regexp = paste0(
        "documentType=A95&businessType=B11&BiddingZone_Domain=10YBE----------2",
        "&Implementation_DateAndOrTime=2026-01-01&psrType=B14"
      ),
      fixed = TRUE
    )
    # one row for each generation unit, with the data of its production unit
    coo <- result[result$ts_registered_resource_mrid == "22WCOOXII000070C", ]
    testthat::expect_identical(
      object = sort(coo$ts_generating_unit_name),
      expected = c("COO 4 T", "COO 5 T", "COO 6 T")
    )
    testthat::expect_equal(
      object = coo$ts_generating_unit_nominal_p,
      expected = rep(x = 230, times = 3L)
    )
    testthat::expect_equal(
      object = coo$ts_registered_resource_nominal_p,
      expected = rep(x = 690, times = 3L)
    )
    testthat::expect_identical(
      object = unique(coo$ts_generating_unit_psr_type),
      expected = "B10"
    )
    testthat::expect_identical(
      object = unique(coo$high_voltage_limit),
      expected = "380"
    )
    testthat::expect_false(object = anyNA(coo$ts_generating_unit_psr_type_def))
    # a change of the master data is a new record with its start of validity
    beringen <- result[
      result$ts_registered_resource_mrid == "22WT-POWE000244W",
    ]
    testthat::expect_identical(
      object = sort(beringen$ts_implementation_date),
      expected = as.Date(x = c("2018-07-01", "2026-07-01"))
    )
    # today is the default and the type is optional
    production_and_generation_units(
      eic = "10YBE----------2",
      security_token = .test_token
    ) |>
      suppressMessages()
    testthat::expect_match(
      object = seen$url,
      regexp = paste0("&Implementation_DateAndOrTime=", Sys.Date(), "$")
    )
  }
)


testthat::test_that(
  desc = "production_and_generation_units() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    result <- production_and_generation_units(
      eic = "10YBE----------2",
      implementation_date = "2026-01-01"
    )
    testthat::expect_gt(object = nrow(result), expected = 1L)
  }
)
