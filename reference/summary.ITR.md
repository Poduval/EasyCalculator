# summary.ITR

summary method for class "ITR": totals for each financial year and
regime. A taxpayer with a missing income is counted in `missing` and
left out of the totals.

## Usage

``` r
# S3 method for class 'ITR'
summary(object, ...)
```

## Arguments

- object:

  an ITR class object. If a column needed for the totals has been
  removed, it is summarised as a plain data frame.

- ...:

  must be empty

## Value

a data frame of class `summary.ITR` with the columns `financial_year`,
`tax_regime`, `taxpayers`, `missing`, `annual_income`, `taxable_amount`,
`rebate_under_87A`, `surcharge`, `tax_value` and `effective_rate` (tax
as a share of income, `NA` where there is no income)
