# Read one ChEMBL table, leaving out some columns

Read one ChEMBL table, leaving out some columns

## Usage

``` r
read_chembl_table(con, table, drop = character())
```

## Arguments

- con:

  DBI connection

- table:

  table name

- drop:

  columns to leave out

## Value

tibble
