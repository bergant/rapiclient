## Test environments

* local Ubuntu 26.04 (linux): R 4.5.3 patched, R 4.6.2 patched, R devel (r91109)
* GitHub Actions (macOS Tahoe 26.7.3): R 4.6.2
* GitHub Actions (Windows Server 2022 x64): R 4.6.2 ucrt

## R CMD check results

0 errors | 0 warnings | 0 notes

On R 4.5.3 only, two NOTEs come from network access during the check:
the maintainer's ORCID URL returns 403 to automated requests, and the
current time could not be verified. Neither appears on R 4.6.2 or R devel.

## Reverse dependencies

There is one reverse dependency on CRAN, `geoflow`, which suggests
`rapiclient` and calls only `get_api()` and `get_operations()`. The
interfaces of these functions are unchanged in this release.
