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
#> 
#> ── ENTSO-E Transparency Platform News ──────────────────────────────────────────────────────────────────────────────────
#> 
#> ── Elia technical issues for Imbalance Prices & Total Imbalance Volumes data on 28/12/2026 ──
#> 
#> ℹ Mon, 28 Dec 2026 14:10:21 GMT
#> Dear Transparency Platform Users,Due to a technical issue, Elia experienced publication problems with the following
#> data on the Transparency Platform on 28/12/2026 between 03:30 and 08:00 CET for Imbalance Prices & Total Imbalance
#> Volumes [17.1.G] & [17.1.H].The data published during this period may be incorrect.The technical issue has now been
#> resolved. However, ex-post corrections may still be applied during the monthly validation process of the 15-minute
#> Imbalance Price data.Kind regards,Transparency Platform team on behalf of Elia
#> 
#> ── Publication issue on Spanish Unavailability of Production and Generation Units since 15/12/2026 ──
#> 
#> ℹ Tue, 22 Dec 2026 13:15:13 GMT
#> Dear Transparency Platform users,Due to a technical issue, Unavailability of Production and Generation Units (TR
#> 15.1.A, B, C & D) data for Spain published since 15/12/2026 may be partially or completely incorrect.REE are
#> investigating the issue and working to restore accurate data publication as soon as possible.In the meantime, users are
#> advised to take this limitation into account when consulting the affected data.REE apologize for any inconvenience
#> caused.Kind regards,ENTSO-E Transparency Platform team on behalf of REE
#> 
#> ── [Denmark] Update on Aggregated Generation per Type [16.1.B&C] ──
#> 
#> ℹ Mon, 21 Dec 2026 13:46:35 GMT
#> Dear Transparency Platform users, Energinet is aware of the missing publication of Aggregated Generation per Type
#> [16.1.B&C] data on the ENTSO-E Transparency Platform and is working to resolve the issue and restore data
#> publication.Kind regards,Transparency Platform team on behalf of Energinet
#> 
#> ── CEPS publication issues for DIs 15.1.ABCD and 16.1.A since 10/12/2026 ──
#> 
#> ℹ Tue, 15 Dec 2026 09:37:15 GMT
#> Dear Transparency Platform users,Due to the repeated publication of critical vulnerabilities in Microsoft technologies,
#> CEPS had to temporarily disable services for communicating with external entities (such as generation units and
#> production units) for preventive reasons.As a result, the publications of data items 15.1.ABCD and 16.1.A are suspended
#> from 10.12.2026 until further notice.CEPS will provide updates on how the situation develops.Kind regards,Transparency
#> Platform team on behalf of CEPS
#> 
#> ── Regeneration of File Library Extracts for allocation Data Items ──
#> 
#> ℹ Mon, 14 Dec 2026 10:01:04 GMT
#> Dear Transparency Platform users,Please be informed that since 11 December 2026, File Library extracts for the
#> following data items are being regenerated to resolve issues related to duplicate publications:Auction Revenue
#> [12.1.A]Energy Prices [12.1.D]Flow-based Allocations [11.1.B]Flow-based Allocations - Congestion Income
#> [12.1.E]Implicit Allocations - Congestion Income [12.1.E]Offered Transfer Capacities Continuous [11.1]Offered Transfer
#> Capacities Explicit [11.1]Offered Transfer Capacities Implicit [11.1]Total Capacity Already Allocated [12.1.C]Transfer
#> Capacities Allocated with Third Countries [12.1.H]Use of Transfer Capacity [12.1.A]As part of this correction, new
#> instance codes have been generated.Kind regards,Transparency Platform team
```
