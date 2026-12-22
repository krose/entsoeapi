# Check if the ENTSO-E API provider is reachable

Sends a probe request to the ENTSO-E Transparency Platform API and
returns `TRUE` if the server responds with HTTP 401 Unauthorized
(meaning the endpoint is up but the dummy token was rejected). Returns
`FALSE` when there is no internet connection or when the server is
unreachable. Primarily intended as an `@examplesIf` guard in package
documentation.

The probe is as patient as the package's data requests: it waits up to
60 seconds for an answer and tries up to 3 times when the API answers
503, 527 or 599 (its gateway's "connect timeout"), which happens while
the API is busy, or when the request times out or the connection drops.
Rejecting the dummy token can take 30-45 seconds on a busy day. Its
result is cached for the rest of the R session, per API address, so that
many examples or tests in a row cost only one probe. Use
`use_cache = FALSE` to probe again.

## Usage

``` r
there_is_provider(
  api_scheme = .api_scheme,
  api_domain = .api_domain,
  api_name = .api_name,
  use_cache = TRUE
)
```

## Arguments

- api_scheme:

  Character. URL scheme, default `"https://"`.

- api_domain:

  Character. API host, default `"web-api.tp.entsoe.eu/"`.

- api_name:

  Character. API path prefix, default `"api?"`.

- use_cache:

  Logical. If `TRUE` (default), reuse the result of an earlier probe of
  the same address in this session, and cache a new one. If `FALSE`,
  always probe and leave the cache unchanged.

## Value

A single logical value.

## Examples

``` r
there_is_provider()
#> [1] TRUE
```
