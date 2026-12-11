# Method to calculate final payable tax

Income tax calculator. Returns the tax amount payable under the old or
new regime, for a numeric vector of incomes or a data frame.

## Usage

``` r
tax_payable(x, ...)

# Default S3 method
tax_payable(x, financial_year = 2026, tax_regime = "new", age = NULL, ...)

# S3 method for class 'data.frame'
tax_payable(x, ...)
```

## Arguments

- x:

  annual income (numeric vector), or a data frame with the columns `id`
  (no repeats) and `annual_income`, and optionally `financial_year`,
  `tax_regime` and the investment columns `declared_NPS`,
  `declared_80C`, `declared_80D`, `declared_24B` and `declared_80TTA`
  (old regime only).

  Employer NPS contribution, 80CCD(2), goes in `declared_80CCD2` and
  applies in both regimes. It also needs `basic_da` (basic salary plus
  dearness allowance) and takes `employer_type`, `"other"` (default) or
  `"government"`; `annual_income` must include the contribution. Exempt
  HRA, for example from
  [`hra_exemption()`](https://poduval.github.io/EasyCalculator/reference/hra_exemption.md),
  goes in `exempt_HRA` and lowers old regime tax only.

  `age` is the age reached in the financial year, under 60 if not given.
  From 60 the old regime has higher nil slabs, and interest on deposits
  goes in `declared_80TTB` in place of `declared_80TTA`. New regime
  slabs do not depend on age.

  An income must be numeric, zero or more and finite; a missing (`NA`)
  income gives a missing tax. Without the optional columns the year is
  2026 and the regime is `"new"`; a value with no tax rules, including
  `NA`, is an error. A missing (`NA`) investment counts as 0, a negative
  one is an error, other `declared_` columns are ignored with a warning,
  and any other column is ignored.

- ...:

  must be empty; anything here gives a warning

- financial_year:

  financial year for which tax needs to be calculated, given as the year
  it starts in: 2026 means FY 2026-27. Available: 2023 to 2026. Used for
  numeric input; a data frame carries its own column.

- tax_regime:

  `"new"` or `"old"`. Used for numeric input; a data frame carries its
  own column.

- age:

  age reached in the financial year; `NULL` means under 60

## Value

a data frame of class `ITR`, one row per taxpayer, with the columns
`id`, `financial_year`, `tax_regime`, `annual_income`, `taxable_amount`,
`tax_value` (the tax payable, including cess),
`limit_under_basic_exmption` (the standard deduction),
`investments_declared`, `rebate_under_investments`,
`limit_under_investments`, `tax_from_income_slab`, `rebate_under_87A`,
`limit_under_87A`, `surcharge` (rupees) and `tax_surcharge` (cess rate).
The two `_under_investments` columns are `NA` where no deduction
applies, as in the new regime. `limit_under_87A` is the same amount as
`rebate_under_87A`, or `NA` where there is no rebate; it is not the
legal maximum. If `exempt_HRA` was supplied, it is returned too (`NA` in
the new regime). `age` is returned if it was supplied.

## Examples

``` r
library(EasyCalculator)
tax_payable(1150000)
#>   id taxable_amount tax_value financial_year
#> 1  1        1075000         0           2026
tax_payable(1150000, tax_regime = "old")
#>   id taxable_amount tax_value financial_year
#> 1  1        1100000    148200           2026

people <- data.frame(
  id = 1:3,
  annual_income = c(1400000, 2000000, 3000000)
)
tax_payable(people)
#>   id taxable_amount tax_value financial_year
#> 1  1        1325000     81900           2026
#> 2  2        1925000    192400           2026
#> 3  3        2925000    475800           2026
```
