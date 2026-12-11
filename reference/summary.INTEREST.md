# summary.INTEREST

summary method for class "INTEREST": totals for each `type`

## Usage

``` r
# S3 method for class 'INTEREST'
summary(object, ...)
```

## Arguments

- object:

  a INTEREST class object. If a column needed for the totals has been
  removed, it is summarised as a plain data frame.

- ...:

  must be empty

## Value

a data frame of class `summary.INTEREST` with the columns `type`,
`rows`, `principal`, `interest`, `value`
