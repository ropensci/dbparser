# Drop arrow's list classes, recursively

arrow returns nested arrays as `arrow_list` or `arrow_large_list`
vectors, and the two can't be combined when unnesting. This returns the
same values as plain lists and data.frames.

## Usage

``` r
ot_plain(x)
```

## Arguments

- x:

  a collected column, element or data.frame

## Value

x with plain lists
