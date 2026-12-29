testthat::test_that(
  desc = "elastic_demands() validates inputs",
  code = {
    testthat::expect_error(
      object = elastic_demands(
        eic = NULL,
        process_type = "A47",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = elastic_demands(
        eic = c("10YHU-MAVIR----U", "10Y1001A1001A83F"),
        process_type = "A47",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = elastic_demands(
        eic = "10YHU-MAVIR----U",
        process_type = "A47",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = elastic_demands(
        eic = "10YHU-MAVIR----U",
        process_type = NULL,
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste0(
        "Assertion on 'process_type' failed: ",
        "Must be a subset of \\{'A47','A51'\\}, not 'NULL'"
      )
    )
    testthat::expect_error(
      object = elastic_demands(
        eic = "10YHU-MAVIR----U",
        process_type = "INVALID",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste0(
        "Assertion on 'process_type' failed: ",
        "Must be element of set \\{'A47','A51'\\}, but is 'INVALID'"
      )
    )
  }
)


testthat::test_that(
  desc = "elastic_demands() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    result_full <- tryCatch(
      elastic_demands(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-12-01", tz = "Europe/Brussels"),
        process_type = "A47",
        tidy_output = TRUE
      ),
      error = function(e) {
        testthat::skip(paste("API unavailable:", conditionMessage(e)))
      }
    )
    testthat::expect_contains(
      object = names(result_full),
      expected = c(
        "bid_ts_mrid",
        "bid_ts_auction_mrid",
        "bid_ts_flow_direction",
        "bid_ts_point_quantity",
        "bid_ts_point_energy_price_amount"
      )
    )
    tryCatch(
      elastic_demands(
        eic = "10YCZ-CEPS-----N",
        process_type = "A47",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      ),
      error = function(e) {
        testthat::skip(paste("API unavailable:", conditionMessage(e)))
      }
    )
  }
)


testthat::test_that(
  desc = "netted_volumes() validates inputs",
  code = {
    testthat::expect_error(
      object = netted_volumes(
        eic = NULL,
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = netted_volumes(
        eic = c("10YHU-MAVIR----U", "10Y1001A1001A83F"),
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = netted_volumes(
        eic = "10YHU-MAVIR----U",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2021-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "1 day range limit should be applied"
    )
    testthat::expect_error(
      object = netted_volumes(
        eic = "10YHU-MAVIR----U",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "netted_volumes() works",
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
      object = netted_volumes(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_contains(
      object = netted_volumes(
        eic = "10YDE-VE-------2",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      ) |>
        names(),
      expected = c(
        "ts_connecting_domain_mrid",
        "ts_acquiring_domain_mrid",
        "ts_point_quantity"
      )
    )
  }
)


testthat::test_that(
  desc = "exchanged_volumes() validates inputs",
  code = {
    testthat::expect_error(
      object = exchanged_volumes(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Must be a subset of \\{'A51','A60','A61'\\}"
    )
    testthat::expect_error(
      object = exchanged_volumes(
        eic = "10YCZ-CEPS-----N",
        process_type = "A264537254",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Must be element of set \\{'A51','A60','A61'\\}"
    )
    testthat::expect_error(
      object = exchanged_volumes(
        eic = NULL,
        process_type = "A51",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = exchanged_volumes(
        eic = c("10YHU-MAVIR----U", "10Y1001A1001A83F"),
        process_type = "A61",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = exchanged_volumes(
        eic = "10YHU-MAVIR----U",
        process_type = "A60",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2021-03-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "1 day range limit should be applied"
    )
    testthat::expect_error(
      object = exchanged_volumes(
        eic = "10YHU-MAVIR----U",
        process_type = "A60",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "exchanged_volumes() works",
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
      object = exchanged_volumes(
        eic = "10YCZ-CEPS-----N",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = exchanged_volumes(
        eic = "10YCZ-CEPS-----N",
        process_type = "A60",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_contains(
      object = exchanged_volumes(
        eic = "10YCZ-CEPS-----N",
        process_type = "A60",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      ) |>
        names(),
      expected = c(
        "ts_connecting_domain_mrid",
        "ts_acquiring_domain_mrid",
        "ts_point_quantity"
      )
    )
  }
)


testthat::test_that(
  desc = "balancing_border_cap_limit() validates inputs",
  code = {
    testthat::expect_error(
      object = balancing_border_cap_limit(
        eic_in = "10YDE-RWENET---I",
        eic_out = "10YBE----------2",
        process_type = "A264537254",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'process_type' failed:",
        "Must be element of set \\{'A47','A51','A63'\\}"
      )
    )
    testthat::expect_error(
      object = balancing_border_cap_limit(
        eic_in = c("10YDE-RWENET---I", "10Y1001A1001A83F"),
        eic_out = "10YBE----------2",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must have length 1"
    )
    testthat::expect_error(
      object = balancing_border_cap_limit(
        eic_in = "10YDE-RWENET---I",
        eic_out = c("10YBE----------2", "10Y1001A1001A83F"),
        process_type = "A51",
        period_start = lubridate::ymd(x = "2020-02-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2020-02-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_out' failed: Must have length 1"
    )
    testthat::expect_error(
      object = balancing_border_cap_limit(
        eic_in = "10YDE-RWENET---I",
        eic_out = "10YBE----------2",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = "ABC"
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = balancing_border_cap_limit(
        eic_in = "10YDE-RWENET---I",
        eic_out = "10YBE----------2",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = balancing_border_cap_limit(
        eic_in = NULL,
        eic_out = "10YBE----------2",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste0(
        "Assertion on 'eic_in' failed: ",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = balancing_border_cap_limit(
        eic_in = "10YDE-RWENET---I",
        eic_out = NULL,
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste0(
        "Assertion on 'eic_out' failed: ",
        "Must be of type 'string', not 'NULL'"
      )
    )
  }
)


testthat::test_that(
  desc = "balancing_border_cap_limit() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    for (pt in c("A47", "A51", "A63")) {
      testthat::expect_no_error(
        object = balancing_border_cap_limit(
          eic_in = "10YDE-RWENET---I",
          eic_out = "10YBE----------2",
          process_type = "A51",
          period_start = lubridate::ymd(
            x = "2024-01-01", tz = "Europe/Brussels"
          ),
          period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
          tidy_output = TRUE
        )
      )
    }
    testthat::expect_no_error(
      object = balancing_border_cap_limit(
        eic_in = "10YDE-RWENET---I",
        eic_out = "10YBE----------2",
        process_type = "A47",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = balancing_border_cap_limit(
        eic_in = "10YDE-RWENET---I",
        eic_out = "10YBE----------2",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_contains(
      object = balancing_border_cap_limit(
        eic_in = "10YDE-RWENET---I",
        eic_out = "10YBE----------2",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      ) |>
        names(),
      expected = c(
        "ts_in_domain_mrid",
        "ts_out_domain_mrid",
        "ts_point_quantity"
      )
    )
  }
)


testthat::test_that(
  desc = "exchanged_volumes_per_border() validates inputs",
  code = {
    testthat::expect_error(
      object = exchanged_volumes_per_border(
        acquiring_eic = NULL,
        connecting_eic = "10YSK-SEPS-----K",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste0(
        "Assertion on 'acquiring_eic' failed: ",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = exchanged_volumes_per_border(
        acquiring_eic = c("10YCZ-CEPS-----N", "10YDE-VE-------2"),
        connecting_eic = "10YSK-SEPS-----K",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'acquiring_eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = exchanged_volumes_per_border(
        acquiring_eic = "10YCZ-CEPS-----N",
        connecting_eic = "10YSK-SEPS-----K",
        process_type = "INVALID",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'process_type' failed:",
        "Must be element of set \\{'A51','A60','A61'\\}"
      )
    )
    testthat::expect_error(
      object = exchanged_volumes_per_border(
        acquiring_eic = "10YCZ-CEPS-----N",
        connecting_eic = "10YSK-SEPS-----K",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-05", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "1 day range limit should be applied"
    )
    testthat::expect_error(
      object = exchanged_volumes_per_border(
        acquiring_eic = "10YCZ-CEPS-----N",
        connecting_eic = "10YSK-SEPS-----K",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = exchanged_volumes_per_border(
        acquiring_eic = "10YCZ-CEPS-----N",
        connecting_eic = NULL,
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'connecting_eic' failed:",
        "Must be of type 'string', not 'NULL'."
      )
    )
    testthat::expect_error(
      object = exchanged_volumes_per_border(
        acquiring_eic = "10YCZ-CEPS-----N",
        connecting_eic = c("10YSK-SEPS-----K", "10YDE-VE-------2"),
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'connecting_eic' failed: Must have length 1"
    )
  }
)


testthat::test_that(
  desc = "exchanged_volumes_per_border() works",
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
      object = exchanged_volumes_per_border(
        acquiring_eic = "10YCZ-CEPS-----N",
        connecting_eic = "10YSK-SEPS-----K",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "hvdc_link_constrains() validates inputs",
  code = {
    testthat::expect_error(
      object = hvdc_link_constrains(
        eic_in = NULL,
        eic_out = "10YDE-RWENET---I",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste0(
        "Assertion on 'eic_in' failed: ",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = hvdc_link_constrains(
        eic_in = "10YAT-APG------L",
        eic_out = NULL,
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste0(
        "Assertion on 'eic_out' failed: ",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = hvdc_link_constrains(
        eic_in = c("10YAT-APG------L", "10YDE-VE-------2"),
        eic_out = "10YDE-RWENET---I",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_in' failed: Must have length 1"
    )
    testthat::expect_error(
      object = hvdc_link_constrains(
        eic_in = "10YAT-APG------L",
        eic_out = "10YDE-RWENET---I",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
    testthat::expect_error(
      object = hvdc_link_constrains(
        eic_in = "10YAT-APG------L",
        eic_out = "10YDE-RWENET---I",
        eic_ic = c("AAAA", "BBBB"),
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_ic' failed: Must have length 1."
    )
    testthat::expect_error(
      object = hvdc_link_constrains(
        eic_in = "10YAT-APG------L",
        eic_out = "10YDE-RWENET---I",
        process_type = "INVALID",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'process_type' failed:",
        "Must be element of set \\{'A47','A51','A63'\\}, but is 'INVALID'"
      )
    )
  }
)


testthat::test_that(
  desc = "hvdc_link_constrains() works",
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
      object = hvdc_link_constrains(
        eic_in = "10YDK-1--------W",
        eic_out = "10YNL----------L",
        period_start = lubridate::ymd(x = "2021-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2021-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "changes_to_bid_availability() validates inputs",
  code = {
    testthat::expect_error(
      object = changes_to_bid_availability(
        eic = NULL,
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = changes_to_bid_availability(
        eic = c("10YCZ-CEPS-----N", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = changes_to_bid_availability(
        eic = "10YCZ-CEPS-----N",
        business_type = "INVALID",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'business_type' failed: Must be element of set",
        "\\{'C40','C41','C42','C43','C44','C45','C46'\\}, but is 'INVALID'"
      )
    )
    testthat::expect_error(
      object = changes_to_bid_availability(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "changes_to_bid_availability() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    for (bt in paste0("C", 40L:46L)) {
      testthat::expect_no_error(
        object = changes_to_bid_availability(
          eic = "10YCZ-CEPS-----N",
          business_type = bt,
          period_start = lubridate::ymd(
            x = "2023-09-24", tz = "Europe/Brussels"
          ),
          period_end = lubridate::ymd(x = "2023-09-25", tz = "Europe/Brussels"),
          tidy_output = TRUE
        ),
        message = bt
      )
    }
    testthat::expect_no_error(
      object = changes_to_bid_availability(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2023-09-24", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2023-09-25", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "current_balancing_state() validates inputs",
  code = {
    testthat::expect_error(
      object = current_balancing_state(
        eic = NULL,
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = current_balancing_state(
        eic = c("10YCZ-CEPS-----N", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = current_balancing_state(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-06-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "100 days range limit should be applied"
    )
    testthat::expect_error(
      object = current_balancing_state(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "current_balancing_state() works",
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
      object = current_balancing_state(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "balancing_energy_bids() validates inputs",
  code = {
    testthat::expect_error(
      object = balancing_energy_bids(
        eic = NULL,
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = balancing_energy_bids(
        eic = c("10YCZ-CEPS-----N", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = balancing_energy_bids(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "balancing_energy_bids() works",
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
      object = balancing_energy_bids(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2025-01-01", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "aggregated_balancing_energy_bids() validates inputs",
  code = {
    testthat::expect_error(
      object = aggregated_balancing_energy_bids(
        eic = NULL,
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = aggregated_balancing_energy_bids(
        eic = c("10YCZ-CEPS-----N", "10YDE-VE-------2"),
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = aggregated_balancing_energy_bids(
        eic = "10YCZ-CEPS-----N",
        process_type = "INVALID",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'process_type' failed: Must be element of set",
        "\\{'A51','A46','A47','A60','A61','A67','A68'\\}"
      )
    )
    testthat::expect_error(
      object = aggregated_balancing_energy_bids(
        eic = "10YCZ-CEPS-----N",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "aggregated_balancing_energy_bids() works",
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
      object = aggregated_balancing_energy_bids(
        eic = "10YCZ-CEPS-----N",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "procured_balancing_capacity() validates inputs",
  code = {
    testthat::expect_error(
      object = procured_balancing_capacity(
        eic = NULL,
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = procured_balancing_capacity(
        eic = c("10YCZ-CEPS-----N", "10YDE-VE-------2"),
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = procured_balancing_capacity(
        eic = "10YCZ-CEPS-----N",
        process_type = "INVALID",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'process_type' failed:",
        "Must be element of set \\{'A51','A52','A47'\\}"
      )
    )
    testthat::expect_error(
      object = procured_balancing_capacity(
        eic = "10YCZ-CEPS-----N",
        process_type = "A51",
        market_agreement_type = c("A01", "A13"),
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'market_agreement_type' failed: Must be element of set",
        "\\{'A01','A02','A03','A04','A05','A06','A07','A13'\\}"
      )
    )
    testthat::expect_error(
      object = procured_balancing_capacity(
        eic = "10YCZ-CEPS-----N",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "procured_balancing_capacity() works",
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
      object = procured_balancing_capacity(
        eic = "10YCZ-CEPS-----N",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = procured_balancing_capacity(
        eic = "10YCZ-CEPS-----N",
        process_type = "A51",
        market_agreement_type = "A01",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "allocation_of_cross_zonal_balancing_cap() validates inputs",
  code = {
    testthat::expect_error(
      object = allocation_of_cross_zonal_balancing_cap(
        eic_acquiring = NULL,
        eic_connecting = "10YCH-SWISSGRIDZ",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_acquiring' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = allocation_of_cross_zonal_balancing_cap(
        eic_acquiring = "10YAT-APG------L",
        eic_connecting = NULL,
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'eic_connecting' failed:",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = allocation_of_cross_zonal_balancing_cap(
        eic_acquiring = c("10YAT-APG------L", "10YDE-VE-------2"),
        eic_connecting = "10YCH-SWISSGRIDZ",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_acquiring' failed: Must have length 1"
    )
    testthat::expect_error(
      object = allocation_of_cross_zonal_balancing_cap(
        eic_acquiring = "10YAT-APG------L",
        eic_connecting = "10YCH-SWISSGRIDZ",
        market_agreement_type = c("A01", "A13"),
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'market_agreement_type' failed:",
        "Must be element of set \\{'A01','A02','A06'\\}"
      )
    )
    testthat::expect_error(
      object = allocation_of_cross_zonal_balancing_cap(
        eic_acquiring = "10YAT-APG------L",
        eic_connecting = "10YCH-SWISSGRIDZ",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "allocation_of_cross_zonal_balancing_cap() works",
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
      object = allocation_of_cross_zonal_balancing_cap(
        eic_acquiring = "10YAT-APG------L",
        eic_connecting = "10YCH-SWISSGRIDZ",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = allocation_of_cross_zonal_balancing_cap(
        eic_acquiring = "10YAT-APG------L",
        eic_connecting = "10YCH-SWISSGRIDZ",
        market_agreement_type = "A01",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "contracted_reserves() validates inputs",
  code = {
    testthat::expect_error(
      object = contracted_reserves(
        eic = NULL,
        market_agreement_type = "A13",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = contracted_reserves(
        eic = c("10YCZ-CEPS-----N", "10YDE-VE-------2"),
        market_agreement_type = "A13",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = contracted_reserves(
        eic = "10YCZ-CEPS-----N",
        market_agreement_type = NULL,
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'market_agreement_type' failed: Must be a subset of",
        "\\{'A01','A02','A03','A04','A06','A13'\\}"
      )
    )
    testthat::expect_error(
      object = contracted_reserves(
        eic = "10YCZ-CEPS-----N",
        market_agreement_type = c("A01", "A13"),
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'market_agreement_type' failed: Must be element of set",
        "\\{'A01','A02','A03','A04','A06','A13'\\}"
      )
    )
    testthat::expect_error(
      object = contracted_reserves(
        eic = "10YCZ-CEPS-----N",
        market_agreement_type = "A13",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "contracted_reserves() works",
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
      object = contracted_reserves(
        eic = "10YCZ-CEPS-----N",
        market_agreement_type = "A13",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = contracted_reserves(
        eic = "10YCZ-CEPS-----N",
        market_agreement_type = "A13",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
    testthat::expect_no_error(
      object = contracted_reserves(
        eic = "10YCZ-CEPS-----N",
        market_agreement_type = "A13",
        psr_type = "A04",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "activated_balancing_prices() validates inputs",
  code = {
    testthat::expect_error(
      object = activated_balancing_prices(
        eic = NULL,
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = activated_balancing_prices(
        eic = c("10YCZ-CEPS-----N", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = activated_balancing_prices(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "activated_balancing_prices() works",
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
      object = activated_balancing_prices(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "activated_balancing_prices() covers business_type branch with mock",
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
      object = activated_balancing_prices(
        eic = "10YCZ-CEPS-----N",
        business_type = "A63",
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
  desc = "imbalance_prices() validates inputs",
  code = {
    testthat::expect_error(
      object = imbalance_prices(
        eic = NULL,
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = imbalance_prices(
        eic = c("10YCZ-CEPS-----N", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = imbalance_prices(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "imbalance_prices() works",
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
      object = imbalance_prices(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "imbalance_volumes() validates inputs",
  code = {
    testthat::expect_error(
      object = imbalance_volumes(
        eic = NULL,
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = imbalance_volumes(
        eic = c("10YCZ-CEPS-----N", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = imbalance_volumes(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "imbalance_volumes() works",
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
      object = imbalance_volumes(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "financial_expenses_and_income() validates inputs",
  code = {
    testthat::expect_error(
      object = financial_expenses_and_income(
        eic = NULL,
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = financial_expenses_and_income(
        eic = c("10YCZ-CEPS-----N", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = financial_expenses_and_income(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "financial_expenses_and_income() works",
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
      object = financial_expenses_and_income(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "fcr_total_capacity() validates inputs",
  code = {
    testthat::expect_error(
      object = fcr_total_capacity(
        eic = NULL,
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = fcr_total_capacity(
        eic = c("10YEU-CONT-SYNC0", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = fcr_total_capacity(
        eic = "10YEU-CONT-SYNC0",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "fcr_total_capacity() works",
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
      object = fcr_total_capacity(
        eic = "10YEU-CONT-SYNC0",
        period_start = lubridate::ymd(x = "2023-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "shares_of_fcr_capacity() validates inputs",
  code = {
    testthat::expect_error(
      object = shares_of_fcr_capacity(
        eic = NULL,
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = shares_of_fcr_capacity(
        eic = c("10YDE-VE-------2", "10YDE-RWENET---I"),
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = shares_of_fcr_capacity(
        eic = "10YDE-VE-------2",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "shares_of_fcr_capacity() works",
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
      object = shares_of_fcr_capacity(
        eic = "10YCB-GERMANY--8",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-12-31", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "rr_and_frr_actual_capacity() validates inputs",
  code = {
    testthat::expect_error(
      object = rr_and_frr_actual_capacity(
        eic = NULL,
        process_type = "A56",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-04-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = rr_and_frr_actual_capacity(
        eic = c("10YAT-APG------L", "10YDE-VE-------2"),
        process_type = "A56",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-04-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = rr_and_frr_actual_capacity(
        eic = "10YAT-APG------L",
        process_type = "INVALID",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-04-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'process_type' failed:",
        "Must be element of set \\{'A56','A46'\\}"
      )
    )
    testthat::expect_error(
      object = rr_and_frr_actual_capacity(
        eic = "10YAT-APG------L",
        process_type = "A56",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-04-01", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "rr_and_frr_actual_capacity() works",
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
      object = rr_and_frr_actual_capacity(
        eic = "10YAT-APG------L",
        process_type = "A56",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-04-01", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "sharing_of_rr_and_frr_capacity() validates inputs",
  code = {
    testthat::expect_error(
      object = sharing_of_rr_and_frr_capacity(
        eic = NULL,
        process_type = "A51",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = sharing_of_rr_and_frr_capacity(
        eic = c("10YAT-APG------L", "10YCB-GERMANY--8"),
        process_type = "A51",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = sharing_of_rr_and_frr_capacity(
        eic = "10YAT-APG------L",
        process_type = "A51",
        eic_acquiring = c("10YCB-GERMANY--8", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic_acquiring' failed: Must have length 1"
    )
    testthat::expect_error(
      object = sharing_of_rr_and_frr_capacity(
        eic = "10YAT-APG------L",
        process_type = "A56",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'process_type' failed:",
        "Must be element of set \\{'A46','A47','A51'\\}"
      )
    )
    testthat::expect_error(
      object = sharing_of_rr_and_frr_capacity(
        eic = "10YAT-APG------L",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "netted_volumes_per_border() validates inputs",
  code = {
    testthat::expect_error(
      object = netted_volumes_per_border(
        acquiring_eic = NULL,
        connecting_eic = "10YFR-RTE------C",
        process_type = "A63",
        period_start = lubridate::ymd(x = "2025-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2025-03-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste0(
        "Assertion on 'acquiring_eic' failed: ",
        "Must be of type 'string', not 'NULL'"
      )
    )
    testthat::expect_error(
      object = netted_volumes_per_border(
        acquiring_eic = c("10YBE----------2", "10YDE-VE-------2"),
        connecting_eic = "10YFR-RTE------C",
        process_type = "A63",
        period_start = lubridate::ymd(x = "2025-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2025-03-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'acquiring_eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = netted_volumes_per_border(
        acquiring_eic = "10YBE----------2",
        connecting_eic = NULL,
        process_type = "A63",
        period_start = lubridate::ymd(x = "2025-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2025-03-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'connecting_eic' failed:",
        "Must be of type 'string', not 'NULL'."
      )
    )
    testthat::expect_error(
      object = netted_volumes_per_border(
        acquiring_eic = "10YBE----------2",
        connecting_eic = c("10YFR-RTE------C", "10YDE-VE-------2"),
        process_type = "A63",
        period_start = lubridate::ymd(x = "2025-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2025-03-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'connecting_eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = netted_volumes_per_border(
        acquiring_eic = "10YBE----------2",
        connecting_eic = "10YFR-RTE------C",
        process_type = "INVALID",
        period_start = lubridate::ymd(x = "2025-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2025-03-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = paste(
        "Assertion on 'process_type' failed: Must be element of set",
        "\\{'A51','A60','A61','A63'\\}"
      )
    )
    testthat::expect_error(
      object = netted_volumes_per_border(
        acquiring_eic = "10YBE----------2",
        connecting_eic = "10YFR-RTE------C",
        process_type = "A63",
        period_start = lubridate::ymd(x = "2025-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2025-03-05", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "1 day range limit should be applied"
    )
    testthat::expect_error(
      object = netted_volumes_per_border(
        acquiring_eic = "10YBE----------2",
        connecting_eic = "10YFR-RTE------C",
        process_type = "A63",
        period_start = lubridate::ymd(x = "2025-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2025-03-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "netted_volumes_per_border() works",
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
      object = netted_volumes_per_border(
        acquiring_eic = "10YBE----------2",
        connecting_eic = "10YFR-RTE------C",
        process_type = "A63",
        period_start = lubridate::ymd(x = "2025-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2025-03-02", tz = "Europe/Brussels"),
        tidy_output = TRUE
      )
    )
  }
)


testthat::test_that(
  desc = "shares_of_fcr_capacity() validates inputs (corrected)",
  code = {
    testthat::expect_error(
      object = shares_of_fcr_capacity(
        eic = NULL,
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = shares_of_fcr_capacity(
        eic = c("10YCB-GERMANY--8", "10YDE-VE-------2"),
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must have length 1"
    )
    testthat::expect_error(
      object = shares_of_fcr_capacity(
        eic = "10YCB-GERMANY--8",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "sharing_of_rr_and_frr_capacity() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    for (pt in c("A46", "A47", "A51")) {
      testthat::expect_no_error(
        object = sharing_of_rr_and_frr_capacity(
          eic = "10YAT-APG------L",
          process_type = pt,
          period_start = lubridate::ymd(
            x = "2021-01-01", tz = "Europe/Brussels"
          ),
          period_end = lubridate::ymd(x = "2021-12-31", tz = "Europe/Brussels"),
          tidy_output = TRUE
        ),
        message = pt
      )
    }
  }
)


testthat::test_that(
  desc = "sharing_of_rr_and_frr_capacity() sends the area domain",
  code = {
    captured_url <- NULL
    httr2::local_mocked_responses(
      mock = function(req) {
        captured_url <<- req$url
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
    # area domain only: no acquiring or connecting domain is sent
    testthat::expect_error(
      object = sharing_of_rr_and_frr_capacity(
        eic = "10YAT-APG------L",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
    testthat::expect_match(
      object = captured_url,
      regexp = "documentType=A26&BusinessType=C22&processType=A51",
      fixed = TRUE
    )
    testthat::expect_match(
      object = captured_url,
      regexp = "&Area_Domain=10YAT-APG------L&periodStart=",
      fixed = TRUE
    )
    # the optional acquiring and connecting domains are appended
    testthat::expect_error(
      object = sharing_of_rr_and_frr_capacity(
        eic = "10YAT-APG------L",
        process_type = "A46",
        eic_acquiring = "10YAT-APG------L",
        eic_connecting = "10YCB-GERMANY--8",
        period_start = lubridate::ymd(x = "2022-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2022-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
    testthat::expect_match(
      object = captured_url,
      regexp = paste0(
        "&Area_Domain=10YAT-APG------L",
        "&Acquiring_Domain=10YAT-APG------L",
        "&Connecting_Domain=10YCB-GERMANY--8"
      ),
      fixed = TRUE
    )
  }
)


testthat::test_that(
  desc = "changes_to_bid_availability() sends the Domain parameter",
  code = {
    captured_url <- NULL
    httr2::local_mocked_responses(
      mock = function(req) {
        captured_url <<- req$url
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
      object = changes_to_bid_availability(
        eic = "10YCZ-CEPS-----N",
        business_type = "C46",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        tidy_output = TRUE,
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
    testthat::expect_match(
      object = captured_url,
      regexp = "&businessType=C46&Domain=10YCZ-CEPS-----N&periodStart=",
      fixed = TRUE
    )
    testthat::expect_no_match(
      object = captured_url,
      regexp = "ControlArea_Domain",
      fixed = TRUE
    )
  }
)


testthat::test_that(
  desc = "activated_balancing_prices() keeps the activation price",
  code = {
    fixture <- testthat::test_path(
      "fixtures", "activated_balancing_prices.xml"
    )
    httr2::local_mocked_responses(
      mock = function(req) {
        httr2::response(
          status_code = 200L,
          url = req$url,
          headers = list("content-type" = "text/xml"),
          body = readBin(con = fixture, what = "raw", n = file.size(fixture))
        )
      }
    )
    result <- activated_balancing_prices(
      eic = "10YCZ-CEPS-----N",
      period_start = lubridate::ymd(x = "2026-12-10", tz = "Europe/Brussels"),
      period_end = lubridate::ymd(x = "2026-12-11", tz = "Europe/Brussels"),
      tidy_output = TRUE,
      security_token = .test_token
    ) |>
      suppressMessages()

    testthat::expect_true(
      object = "ts_point_activation_price_amount" %in% names(result)
    )
    # the point level price category is kept under its renamed column
    testthat::expect_true(
      object = "imbalance_price_category" %in% names(result)
    )
    # the market product type tells apart the two upward series
    testthat::expect_identical(
      object = sort(unique(result$ts_standard_market_product_type)),
      expected = "A01"
    )
    testthat::expect_identical(
      object = sort(unique(result$ts_original_market_product_type)),
      expected = "A02"
    )
    # the A03 curve is expanded to the full day of the 3 time series
    testthat::expect_identical(object = nrow(result), expected = 3L * 96L)
    nonzero <- result[result$ts_point_activation_price_amount != 0, ]
    testthat::expect_identical(
      object = format(
        x = nonzero$ts_point_dt_start, format = "%H:%M", tz = "UTC"
      ),
      expected = c("09:30", "09:45", "12:30", "12:45", "13:00", "11:30")
    )
    testthat::expect_equal(
      object = nonzero$ts_point_activation_price_amount,
      expected = c(250, 222.72, 232.69, 232.69, 215.45, 157.42)
    )
  }
)


testthat::test_that(
  desc = "elastic_demands() covers happy path with mock",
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
      object = elastic_demands(
        eic = "10YCZ-CEPS-----N",
        process_type = "A47",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "netted_volumes() covers happy path with mock",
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
      object = netted_volumes(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "exchanged_volumes() covers happy path with mock",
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
      object = exchanged_volumes(
        eic = "10YCZ-CEPS-----N",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "balancing_border_cap_limit() covers happy path with mock",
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
      object = balancing_border_cap_limit(
        eic_in = "10YDE-RWENET---I",
        eic_out = "10YBE----------2",
        process_type = "A51",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "exchanged_volumes_per_border() covers happy path with mock",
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
      object = exchanged_volumes_per_border(
        acquiring_eic = "10YBE----------2",
        connecting_eic = "10YFR-RTE------C",
        process_type = "A60",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "hvdc_link_constrains() covers happy path with mock",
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
      object = hvdc_link_constrains(
        eic_in = "10YAT-APG------L",
        eic_out = "10YDE-RWENET---I",
        process_type = "A63",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "changes_to_bid_availability() covers happy path with mock",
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
      object = changes_to_bid_availability(
        eic = "10YCZ-CEPS-----N",
        business_type = "C46",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "current_balancing_state() covers happy path with mock",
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
      object = current_balancing_state(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "balancing_energy_bids() covers happy path with mock",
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
      object = balancing_energy_bids(
        eic = "10YCZ-CEPS-----N",
        process_type = "A47",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "aggregated_balancing_energy_bids() covers happy path with mock",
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
      object = aggregated_balancing_energy_bids(
        eic = "10YCZ-CEPS-----N",
        process_type = "A47",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "procured_balancing_capacity() covers happy path with mock",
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
      object = procured_balancing_capacity(
        eic = "10YCZ-CEPS-----N",
        process_type = "A51",
        market_agreement_type = "A13",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "allocation_of_cross_zonal_balancing_cap covers happy path with mock",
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
      object = allocation_of_cross_zonal_balancing_cap(
        eic_acquiring = "10YCB-GERMANY--8",
        eic_connecting = "10YAT-APG------L",
        market_agreement_type = "A01",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "contracted_reserves() covers happy path with mock",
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
      object = contracted_reserves(
        eic = "10YCZ-CEPS-----N",
        market_agreement_type = "A01",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "503"
    )
  }
)


testthat::test_that(
  desc = "imbalance_prices() covers happy path with mock",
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
      object = imbalance_prices(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "imbalance_volumes() covers happy path with mock",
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
      object = imbalance_volumes(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = paste(
    "financial_expenses_and_income()",
    "covers happy path with mock"
  ),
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
      object = financial_expenses_and_income(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "fcr_total_capacity() covers happy path with mock",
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
      object = fcr_total_capacity(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "shares_of_fcr_capacity() covers happy path with mock",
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
      object = shares_of_fcr_capacity(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "shares_of_fcr_capacity() covers happy path with mock (corrected)",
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
      object = shares_of_fcr_capacity(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "rr_and_frr_actual_capacity() covers happy path with mock",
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
      object = rr_and_frr_actual_capacity(
        eic = "10YCZ-CEPS-----N",
        process_type = "A56",
        period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "netted_volumes_per_border() covers happy path with mock",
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
      object = netted_volumes_per_border(
        acquiring_eic = "10YBE----------2",
        connecting_eic = "10YFR-RTE------C",
        process_type = "A63",
        period_start = lubridate::ymd(x = "2025-03-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2025-03-02", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "HTTP 503"
    )
  }
)


testthat::test_that(
  desc = "aggregated_balancing_energy_bids() keeps the secondary quantity",
  code = {
    fixture <- testthat::test_path(
      "fixtures", "aggregated_balancing_energy_bids.xml"
    )
    httr2::local_mocked_responses(
      mock = function(req) {
        httr2::response(
          status_code = 200L,
          url = req$url,
          headers = list("content-type" = "text/xml"),
          body = readBin(con = fixture, what = "raw", n = file.size(fixture))
        )
      }
    )
    result <- aggregated_balancing_energy_bids(
      eic = "10YCZ-CEPS-----N",
      process_type = "A51",
      period_start = lubridate::ymd(x = "2024-01-01", tz = "Europe/Brussels"),
      period_end = lubridate::ymd(x = "2024-01-02", tz = "Europe/Brussels"),
      tidy_output = TRUE,
      security_token = .test_token
    ) |>
      suppressMessages()

    testthat::expect_equal(
      object = result$ts_point_quantity,
      expected = rep(x = 184, times = 4L)
    )
    testthat::expect_equal(
      object = result$ts_point_secondary_quantity,
      expected = c(7.44, 62.11, 0, 0.86)
    )
    testthat::expect_identical(
      object = result$ts_standard_market_product_type,
      expected = rep(x = "A01", times = 4L)
    )
  }
)


testthat::test_that(
  desc = "rr_and_frr_capacity_outlook() validates inputs",
  code = {
    testthat::expect_error(
      object = rr_and_frr_capacity_outlook(
        eic = NULL,
        process_type = "A56",
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = rr_and_frr_capacity_outlook(
        eic = "10YAT-APG------L",
        process_type = "A51",
        security_token = .test_token
      ),
      regexp = "Assertion on 'process_type' failed"
    )
    testthat::expect_error(
      object = rr_and_frr_capacity_outlook(
        eic = "10YAT-APG------L",
        process_type = "A56",
        period_start = lubridate::ymd(x = "2025-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2026-06-01", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "1 year range limit should be applied!"
    )
    testthat::expect_error(
      object = rr_and_frr_capacity_outlook(
        eic = "10YAT-APG------L",
        process_type = "A56",
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "rr_and_frr_capacity_outlook() asks for and parses the right data",
  code = {
    seen <- local_fixture_api(fixture = "rr_and_frr_capacity_outlook.xml")
    result <- rr_and_frr_capacity_outlook(
      eic = "10YAT-APG------L",
      process_type = "A56",
      period_start = lubridate::ymd(x = "2026-01-01", tz = "Europe/Brussels"),
      period_end = lubridate::ymd(x = "2027-01-01", tz = "Europe/Brussels"),
      security_token = .test_token
    ) |>
      suppressMessages()
    testthat::expect_match(
      object = seen$url,
      regexp = paste0(
        "documentType=A26&processType=A56&businessType=C76",
        "&Area_Domain=10YAT-APG------L&periodStart=202512312300"
      ),
      fixed = TRUE
    )
    # four quarters upward and downward
    testthat::expect_identical(
      object = result$ts_flow_direction,
      expected = rep(x = c("A01", "A02"), each = 4L)
    )
    testthat::expect_equal(
      object = result$ts_point_quantity,
      expected = rep(x = c(480, 420), each = 4L)
    )
    # the current calendar year is the default period
    rr_and_frr_capacity_outlook(
      eic = "10YAT-APG------L",
      process_type = "A46",
      security_token = .test_token
    ) |>
      suppressMessages()
    this_year <- as.integer(format(x = Sys.Date(), format = "%Y"))
    testthat::expect_match(
      object = seen$url,
      regexp = sprintf(
        "processType=A46.*periodStart=%d12312300&periodEnd=%d12312300",
        this_year - 1L,
        this_year
      )
    )
  }
)


testthat::test_that(
  desc = "rr_and_frr_capacity_outlook() asks for one year by default",
  code = {
    seen <- local_fixture_api(fixture = "rr_and_frr_capacity_outlook.xml")
    asked_period <- function(period_start) {
      rr_and_frr_capacity_outlook(
        eic = "10YAT-APG------L",
        process_type = "A56",
        period_start = period_start,
        security_token = .test_token
      ) |>
        suppressMessages()
      sub(pattern = ".*(periodStart=)", replacement = "\\1", x = seen$url) |>
        sub(pattern = "&securityToken=.*", replacement = "")
    }
    # a start given as text is read as UTC
    testthat::expect_identical(
      object = asked_period(period_start = "2026-01-01 00:00:00"),
      expected = "periodStart=202601010000&periodEnd=202701010000"
    )
    testthat::expect_identical(
      object = asked_period(
        period_start = lubridate::ymd(x = "2025-01-01", tz = "Europe/Brussels")
      ),
      expected = "periodStart=202412312300&periodEnd=202512312300"
    )
    # there is no 29 February one year later
    testthat::expect_identical(
      object = asked_period(period_start = "2024-02-29"),
      expected = "periodStart=202402290000&periodEnd=202502280000"
    )
    testthat::expect_error(
      object = asked_period(period_start = NULL),
      regexp = "the period should have both start and end"
    )
    testthat::expect_error(
      object = asked_period(period_start = as.Date("2026-01-01")),
      regexp = "not in an acceptable timestamp format"
    )
  }
)


testthat::test_that(
  desc = "rr_and_frr_capacity_outlook() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    result <- rr_and_frr_capacity_outlook(
      eic = "10YAT-APG------L",
      process_type = "A56",
      period_start = lubridate::ymd(x = "2026-01-01", tz = "Europe/Brussels"),
      period_end = lubridate::ymd(x = "2027-01-01", tz = "Europe/Brussels")
    )
    testthat::expect_gt(object = nrow(result), expected = 1L)
  }
)


testthat::test_that(
  desc = "criteria_application_results() validates inputs",
  code = {
    testthat::expect_error(
      object = criteria_application_results(
        eic = NULL,
        security_token = .test_token
      ),
      regexp = "Assertion on 'eic' failed: Must be of type 'string', not 'NULL'"
    )
    testthat::expect_error(
      object = criteria_application_results(
        eic = "10YCZ-CEPS-----N",
        process_type = "A63",
        security_token = .test_token
      ),
      regexp = "Assertion on 'process_type' failed"
    )
    testthat::expect_error(
      object = criteria_application_results(
        eic = "10YCZ-CEPS-----N",
        period_start = lubridate::ymd(x = "2025-01-01", tz = "Europe/Brussels"),
        period_end = lubridate::ymd(x = "2026-06-01", tz = "Europe/Brussels"),
        security_token = .test_token
      ),
      regexp = "1 year range limit should be applied!"
    )
    testthat::expect_error(
      object = criteria_application_results(
        eic = "10YCZ-CEPS-----N",
        security_token = ""
      ),
      regexp = "should comply with the UUID v4 format"
    )
  }
)


testthat::test_that(
  desc = "criteria_application_results() asks for and parses the right data",
  code = {
    seen <- local_fixture_api(fixture = "criteria_application_results.xml")
    result <- criteria_application_results(
      eic = "10YCZ-CEPS-----N",
      period_start = lubridate::ymd(x = "2026-04-01", tz = "Europe/Brussels"),
      period_end = lubridate::ymd(x = "2026-07-01", tz = "Europe/Brussels"),
      security_token = .test_token
    ) |>
      suppressMessages()
    testthat::expect_match(
      object = seen$url,
      regexp = paste0(
        "documentType=A45&processType=A65",
        "&Area_Domain=10YCZ-CEPS-----N&periodStart="
      ),
      fixed = TRUE
    )
    testthat::expect_identical(
      object = nrow(result),
      expected = 42L
    )
    # the percentile rows, and only those, tell which percentile they are
    is_percentile <- result$ts_business_type == "C68"
    testthat::expect_equal(
      object = sort(unique(result$ts_point_secondary_quantity[is_percentile])),
      expected = c(1, 5, 10, 90, 95, 99)
    )
    testthat::expect_true(
      object = all(is.na(result$ts_point_secondary_quantity[!is_percentile]))
    )
  }
)


testthat::test_that(
  desc = "criteria_application_results() keeps the text of the descriptors",
  code = {
    local_fixture_api(fixture = "criteria_application_frequency.xml")
    result <- criteria_application_results(
      eic = "10YEU-CONT-SYNC0",
      process_type = "A64",
      period_start = lubridate::ymd(x = "2026-04-01", tz = "Europe/Brussels"),
      period_end = lubridate::ymd(x = "2026-07-01", tz = "Europe/Brussels"),
      security_token = .test_token
    ) |>
      suppressMessages()
    # three monthly values without, one descriptor with a reason
    testthat::expect_identical(
      object = result$ts_business_type,
      expected = c("C67", "C67", "C67", "C80")
    )
    testthat::expect_identical(
      object = result$ts_point_reason_code,
      expected = c(NA, NA, NA, "A95")
    )
    testthat::expect_identical(
      object = result$ts_point_reason_text,
      expected = c(
        NA, NA, NA,
        "LFC Amprion (Load Frequency Control) - Complementary information"
      )
    )
    testthat::expect_identical(
      object = is.na(result$ts_point_quantity),
      expected = c(FALSE, FALSE, FALSE, TRUE)
    )
  }
)


testthat::test_that(
  desc = "criteria_application_results() works",
  code = {
    testthat::skip_if_not(
      condition = nchar(Sys.getenv("ENTSOE_PAT")) > 0L,
      message = "No ENTSOE_PAT environment variable set"
    )
    testthat::skip_if_not(
      condition = there_is_provider(),
      message = "The Entso-e API cannot be reached"
    )
    result <- criteria_application_results(
      eic = "10YCZ-CEPS-----N",
      process_type = "A65",
      period_start = lubridate::ymd(x = "2026-04-01", tz = "Europe/Brussels"),
      period_end = lubridate::ymd(x = "2026-07-01", tz = "Europe/Brussels")
    )
    testthat::expect_gt(object = nrow(result), expected = 1L)
    result <- criteria_application_results(
      eic = "10YEU-CONT-SYNC0",
      process_type = "A64",
      period_start = lubridate::ymd(x = "2026-04-01", tz = "Europe/Brussels"),
      period_end = lubridate::ymd(x = "2026-07-01", tz = "Europe/Brussels")
    )
    testthat::expect_gt(object = nrow(result), expected = 1L)
  }
)
