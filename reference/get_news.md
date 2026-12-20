# Display the ENTSO-E Transparency Platform news feed

Fetches the RSS news feed from the ENTSO-E Transparency Platform and
displays the entries in the console. Useful for checking platform
maintenance windows, data publication delays, and other announcements
that may affect API availability.

## Usage

``` r
get_news(feed_url = .feed_url, n = 5L)
```

## Arguments

- feed_url:

  the URL of the RSS news feed from the ENTSO-E Transparency Platform.

- n:

  Integer scalar. Maximum number of feed items to display. Defaults to
  `5L`. Use `Inf` to show all items.

## Value

A tibble of feed items with columns `title`, `pub_date`, and
`description`, returned invisibly.

## Examples

``` r
entsoeapi::get_news()
#> Error in req_perform(req_retry(req_timeout(req_user_agent(request(feed_url),     string = user_agent_string), seconds = 30L), max_tries = 3L,     is_transient = function(resp) resp_status(resp) == 503L,     backoff = function(x) 10)): Failed to perform HTTP request.
#> Caused by error in `curl::curl_fetch_memory()`:
#> ! Timeout was reached [external-api.tp.entsoe.eu]:
#> Operation timed out after 30002 milliseconds with 0 bytes received
```
