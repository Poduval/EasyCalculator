# Things worth noticing in a set of taxpayers

Things worth noticing in a set of taxpayers

## Usage

``` r
tax_insights(x, margin = 50000)
```

## Arguments

- x:

  input of
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  as a data frame

- margin:

  how close to a rebate or surcharge limit counts as near, in rupees of
  taxable income

## Value

a data frame with one row for each insight: `insight`, `sentence`,
`count`, `amount` (rupees, `NA` where there is none) and `rows`, a list
column of the row numbers of `x`
