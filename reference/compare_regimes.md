# Compare the old and new tax regimes

Works out income tax under both regimes, says which is lower, and finds
the break-even deduction: the total of deductions and exemptions (not
counting the standard deduction) at which the old regime tax is no more
than the new regime tax.

## Usage

``` r
compare_regimes(x, ...)

# Default S3 method
compare_regimes(x, financial_year = 2026, age = NULL, ...)

# S3 method for class 'data.frame'
compare_regimes(x, ...)
```

## Arguments

- x:

  annual income (numeric vector), or a data frame as for
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md).
  A `tax_regime` column is ignored with a warning.

- ...:

  must be empty

- financial_year:

  year the financial year starts in, for numeric input

- age:

  age reached in the financial year, for numeric input

## Value

a data frame of class `REGIME` with the columns `id`, `financial_year`,
`annual_income`, `tax_new`, `tax_old`, `better_regime` (`"new"`, `"old"`
or `"same"`), `tax_saving`, `old_deductions` (what the old regime
allowed) and `break_even_deduction`, rounded up to the rupee

## Examples

``` r
library(EasyCalculator)
compare_regimes(1500000)
#>   id tax_new tax_old better_regime tax_saving break_even_deduction
#> 1  1   97500  257400           new     159900               543750
compare_regimes(data.frame(
  id = 1,
  annual_income = 1500000,
  declared_80C = 150000,
  exempt_HRA = 300000
))
#>   id tax_new tax_old better_regime tax_saving break_even_deduction
#> 1  1   97500  117000           new      19500               543750
```
