# Answer every API request with a saved XML document until the calling test
# ends. The EIC names are not looked up, so no download is needed. The returned
# environment holds the last requested address in `url`.
local_fixture_api <- function(fixture, env = parent.frame()) {
  path <- testthat::test_path("fixtures", fixture)
  seen <- new.env()
  httr2::local_mocked_responses(
    mock = function(req) {
      seen$url <- req$url
      httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("content-type" = "text/xml"),
        body = readBin(con = path, what = "raw", n = file.size(path))
      )
    },
    env = env
  )
  testthat::local_mocked_bindings(
    add_eic_names = \(tbl) tbl,
    .package = "entsoeapi",
    .env = env
  )
  seen
}
