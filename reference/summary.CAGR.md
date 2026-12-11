# summary.CAGR

summary method for class "CAGR": totals

## Usage

``` r
# S3 method for class 'CAGR'
summary(object, ...)
```

## Arguments

- object:

  a CAGR class object. If a column needed for the totals has been
  removed, it is summarised as a plain data frame.

- ...:

  must be empty

## Value

a data frame of class `summary.CAGR` with the columns `rows`,
`start_value`, `end_value`
