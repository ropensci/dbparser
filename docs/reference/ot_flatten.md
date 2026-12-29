# Flatten one nested dataset into relational tables

Port of the Open Targets flattener: unpacks struct columns
(`<struct>_<field>`) and turns each array column into a child table
`<parent_name>_<column>` keyed by `<parent_name>_id`. Child rows whose
value columns are all empty are dropped.

## Usage

``` r
ot_flatten(df, parent_name, id_col = "id")
```

## Arguments

- df:

  data.frame, possibly with struct (data.frame) and list columns

- parent_name:

  name of the dataset

- id_col:

  preferred key column; the key is the first of id_col, transcriptId,
  targetId, diseaseId that is unique and has no NA, else an added
  surrogate_id (row number)

## Value

named list of tibbles, the parent table first
