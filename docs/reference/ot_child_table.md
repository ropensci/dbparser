# Build one child table from an array column

Takes the parent key and one array column, keeps the rows that have a
value, unnests the arrays (and arrays inside them), unpacks their
structs and drops rows whose value columns are all empty.

## Usage

``` r
ot_child_table(df, id_col, col, foreign_key)
```

## Arguments

- df:

  parent table, structs already unpacked

- id_col:

  the parent's key column

- col:

  the array column

- foreign_key:

  name the key column takes in the child table

## Value

a tibble; it has no rows when the column holds no values
