# summary.GRATUITY

summary method for class "GRATUITY": totals for each `financial_year`

## Usage

``` r
# S3 method for class 'GRATUITY'
summary(object, ...)
```

## Arguments

- object:

  a GRATUITY class object. If a column needed for the totals has been
  removed, it is summarised as a plain data frame.

- ...:

  must be empty

## Value

a data frame of class `summary.GRATUITY` with the columns
`financial_year`, `employees`, `received`, `exempt`, `taxable`
