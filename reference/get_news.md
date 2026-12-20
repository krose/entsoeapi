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
#> 
#> ── Terna: Update on the: Temporary Unavailability of Reports 15.1.A and 16.1.A Publications for Italy ──
#> 
#> ℹ Thu, 10 Dec 2026 14:46:53 GMT
#> Dear Transparency Platform users,Further to the notice published on 10 November 2026 concerning the temporary
#> unavailability of Reports 15.1.A and 16.1.A publications for Italy, Terna would like to inform you that the recovery of
#> the missing data has been completed.However, a limited number of dates related to Report 16.1.A remain outstanding due
#> to a technical issue affecting the publication process on the ENTSO-E Transparency Platform. The dates for which data
#> recovery is still pending are listed below:03/01/2026, 05/01/2026, 01/04/2026, 06/04/2026, 13/04/2026, 15/04/2026,
#> 17/04/2026, 19/04/2026, 20/04/2026, 27/04/2026, 01/05/2026, 10/05/2026, 17/05/2026, 24/05/2026, 01/06/2026, 08/06/2026,
#> 15/06/2026, 22/06/2026, 01/07/2026, 05/07/2026, 12/07/2026, 19/07/2026, 01/09/2026, 02/09/2026, 03/09/2026, 04/09/2026,
#> 05/09/2029, 16/10/2026, 17/10/2026, 18/10/2026, 19/10/2026, 20/10/2026, 05/11/2026, 06/11/2026 and 07/11/2026.The issue
#> has already been reported to ENTSO-E, which has involved its service provider to investigate and resolve it. A
#> technical fix has been identified and is currently planned for deployment in an upcoming platform release.The recovery
#> of the remaining data will be completed as soon as the technical issue has been resolved.Terna will continue to monitor
#> the situation and provide further updates as necessary.We apologise for any inconvenience caused and thank you for your
#> understanding.Best regardsTransparency Platform team
#> 
#> ── Deployment of TP R3.21.2 - Scheduled Outage on 10th December 2026 (17h00–18h30 CET) ──
#> 
#> ℹ Wed, 09 Dec 2026 16:48:15 GMT
#> Dear Transparency Platform users,The deployment of TP Release R3.21.2 on the Production (PROD) environment is scheduled
#> to begin on Thursday, 10th December 2026 at 17h00 CET.Please note that the platform is expected to be unavailable for
#> up to 90 minutes during this deployment window.Scope of Release R3.21.2 includes  bugs/Infrastructure/Vulnerability
#> fixes.Best regardsTransparency Platform team
#> 
#> ── Technical issues during deployment of TP R3.21.2 and Rolled back to TP ver R3.21.1 ──
#> 
#> ℹ Tue, 08 Dec 2026 16:42:03 GMT
#> Dear Transparency Platform users,Deployment activities of R3.21.2 could not progress due to an unexpected technical
#> issue. TP version is rolled back to previous production version which is R3.21.1.The GUI, Web API, and Subscription
#> services are all back online and operating normally.We apologize for the inconvenience and thank you for your
#> patience.Kind regards,Transparency Platform Team
```
