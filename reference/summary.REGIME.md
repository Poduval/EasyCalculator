# summary.REGIME

summary method for class "REGIME": totals for each financial year. A
taxpayer with a missing income is counted in `missing` and left out of
the totals.

## Usage

``` r
# S3 method for class 'REGIME'
summary(object, ...)
```

## Arguments

- object:

  a REGIME class object. If a column needed for the totals has been
  removed, it is summarised as a plain data frame.

- ...:

  must be empty

## Value

a data frame of class `summary.REGIME` with the columns
`financial_year`, `taxpayers`, `missing`, `tax_new`, `tax_old`,
`better_new` and `better_old` (numbers of taxpayers)
