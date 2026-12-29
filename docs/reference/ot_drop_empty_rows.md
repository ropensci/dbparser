# Drop child rows whose value columns are all empty

A child table holds only real values: a row is kept when at least one
column other than the foreign key has a value.

## Usage

``` r
ot_drop_empty_rows(child, foreign_key)
```

## Arguments

- child:

  child table

- foreign_key:

  name of the key column pointing to the parent

## Value

child without its empty rows
