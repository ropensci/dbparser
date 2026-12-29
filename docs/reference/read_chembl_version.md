# Release name and date from ChEMBL's version table

The table has one row per component; the release is the row named
ChEMBL\_\<number\>. NA when there is not exactly one such row.

## Usage

``` r
read_chembl_version(con, present)
```

## Arguments

- con:

  DBI connection

- present:

  table names in the database

## Value

list with release (character or NA) and release_date (character
"YYYY-MM-DD" or NA)
