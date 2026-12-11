# Income from house property

Taxable income, or loss, from one property. Let out: rent less municipal
taxes paid, less 30% of that, less home loan interest. Self occupied: no
income, and interest up to a limit in the old regime only. A loss is set
off against other income up to a limit and carried forward in the old
regime only. The self occupied limit is applied to each row, so give a
taxpayer's self occupied homes as one row.

## Usage

``` r
house_property_income(x, ...)

# Default S3 method
house_property_income(
  x,
  municipal_tax = 0,
  loan_interest = 0,
  use = "let_out",
  tax_regime = "new",
  financial_year = 2026,
  ...
)

# S3 method for class 'data.frame'
house_property_income(x, ...)
```

## Arguments

- x:

  rent for the year, 0 if self occupied, as a numeric vector, or a data
  frame with the columns `id`, `annual_rent` and optionally
  `municipal_tax`, `loan_interest`, `use`, `tax_regime`,
  `financial_year` (`id` has no repeats)

- ...:

  must be empty

- municipal_tax:

  municipal taxes paid in the year by the owner, of length 1 or
  `length(x)`

- loan_interest:

  home loan interest for the year, of length 1 or `length(x)`

- use:

  `"let_out"` or `"self_occupied"`, of length 1 or `length(x)`

- tax_regime:

  `"new"` or `"old"`, of length 1 or `length(x)`

- financial_year:

  year the financial year starts in, 2023 to 2026, of length 1 or
  `length(x)`

## Value

a data frame of class `HOUSE` with the columns `id`, `financial_year`,
`tax_regime`, `use`, `annual_rent`, `municipal_tax`, `loan_interest`,
`net_annual_value`, `standard_deduction`, `interest_allowed`,
`income_from_property` (negative for a loss), `loss_set_off` and
`loss_carried_forward`

## Examples

``` r
library(EasyCalculator)
house_property_income(360000, municipal_tax = 20000, loan_interest = 500000, tax_regime = "old")
#>   id income_from_property loss_set_off loss_carried_forward
#> 1  1              -262000        2e+05                62000
```
