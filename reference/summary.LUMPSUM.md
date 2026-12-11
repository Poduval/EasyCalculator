# summary.LUMPSUM

summary method for class "LUMPSUM": totals

## Usage

``` r
# S3 method for class 'LUMPSUM'
summary(object, ...)
```

## Arguments

- object:

  a LUMPSUM class object. If a column needed for the totals has been
  removed, it is summarised as a plain data frame.

- ...:

  must be empty

## Value

a data frame of class `summary.LUMPSUM` with the columns `rows`,
`amount`, `gain`, `value`
