# summary.HRA

summary method for class "HRA": totals for each financial year

## Usage

``` r
# S3 method for class 'HRA'
summary(object, ...)
```

## Arguments

- object:

  an HRA class object. If a column needed for the totals has been
  removed, it is summarised as a plain data frame.

- ...:

  must be empty

## Value

a data frame of class `summary.HRA` with the columns `financial_year`,
`employees`, `hra_received`, `exempt_HRA` and `taxable_HRA`
