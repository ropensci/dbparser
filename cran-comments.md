## Maintainer email

The maintainer email changes from mohammed.ali@interstellar-egypt.com to
mohammed.ali@interstellar-sci.com (the organisation's new domain); the old
address will confirm.

## Submission

This is a minor release (2.3.0 -> 2.4.0). It adds two parsers:

* `parseOpenTargets()` for the Open Targets Platform datasets (parquet), and
* `parseChEMBL()` for the ChEMBL SQLite database.

Both read files the user has downloaded. Their packages (`arrow` and `tidyr`;
`DBI` and `RSQLite`) are in Suggests, and each parser stops with a clear
message when they are missing. Examples, tests and vignettes download
nothing.

It also carries the unreleased 2.3.1 changes: the copyright holder line in
LICENSE, two DrugBank parsing fixes, and a migration article on the package
website.

## Suggested package not on CRAN

`dbparser.data` (in Suggests) holds small sample extracts of Open Targets and
ChEMBL under their own licences (CC0 1.0; CC BY-SA 3.0). It is kept out of
dbparser so that dbparser stays MIT with no third-party data. It is published
on r-universe and named in `Additional_repositories`
(https://interstellar-sci.r-universe.dev). Every test that uses it calls
`skip_if_not_installed("dbparser.data")`, and the vignette chunks that use it
run only when it is installed.

## Test environments

* local macOS 27.2 (aarch64), R 4.6.1, `R CMD check --as-cran`: see below
* GitHub Actions (r-lib/actions check-standard, `--as-cran`): macOS release,
  Windows release, Ubuntu devel, release and oldrel-1: RESULT
* win-builder, R-devel: RESULT

## R CMD check results

0 errors | 0 warnings | 1 note

* checking CRAN incoming feasibility ... NOTE
  New maintainer: Mohammed Ali <mohammed.ali@interstellar-sci.com>
  Old maintainer(s): Mohammed Ali <mohammed.ali@interstellar-egypt.com>

  The maintainer's email changes, as stated above.

  Suggests or Enhances not in mainstream repositories: dbparser.data
  Availability using Additional_repositories specification: see above.

## URLs

canada.ca and www.ebi.ac.uk may reject or briefly fail automated requests;
the URLs are valid in a browser.

## Reverse dependencies

There are no reverse dependencies on CRAN
(`tools::package_dependencies("dbparser", reverse = TRUE)`).
