# summary.HOUSE

summary method for class "HOUSE": totals for each `financial_year`

## Usage

``` r
# S3 method for class 'HOUSE'
summary(object, ...)
```

## Arguments

- object:

  a HOUSE class object. If a column needed for the totals has been
  removed, it is summarised as a plain data frame.

- ...:

  must be empty

## Value

a data frame of class `summary.HOUSE` with the columns `financial_year`,
`properties`, `annual_rent`, `interest_allowed`, `income_from_property`,
`loss_set_off`, `loss_carried_forward`
