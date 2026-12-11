# summary.LATEFILE

summary method for class "LATEFILE": totals

## Usage

``` r
# S3 method for class 'LATEFILE'
summary(object, ...)
```

## Arguments

- object:

  a LATEFILE class object. If a column needed for the totals has been
  removed, it is summarised as a plain data frame.

- ...:

  must be empty

## Value

a data frame of class `summary.LATEFILE` with the columns `returns`,
`tax_unpaid`, `late_fee`, `interest`, `total_cost`
