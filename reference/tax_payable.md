# Method to calculate final payable tax

Income tax calculator. Returns the tax amount payable under the old or
new regime, for a numeric vector of incomes or a data frame.

default method for numeric vector input

Function to calculate final payable tax

## Usage

``` r
tax_payable(x, ...)

# Default S3 method
tax_payable(x, financial_year = 2026, tax_regime = "new", ...)

# S3 method for class 'data.frame'
tax_payable(x, ...)
```

## Arguments

- x:

  annual income (numeric vector), or a data frame with the columns `id`
  (no repeats) and `annual_income`, and optionally `financial_year`,
  `tax_regime` and the investment columns `declared_NPS`,
  `declared_80C`, `declared_80D`, `declared_24B` and `declared_80TTA`
  (old regime only). A missing (`NA`) investment counts as 0, a negative
  one is an error, other `declared_` columns are ignored with a warning,
  and any other column is ignored.

- ...:

  additional parameters

- financial_year:

  financial year for which tax needs to be calculated, given as the year
  it starts in: 2026 means FY 2026-27. Available: 2023 to 2026.

- tax_regime:

  new or old

## Examples

``` r
if (FALSE) { # \dontrun{
library(EasyCalculator)
tax_payable(1150000)
} # }
if (FALSE) { # \dontrun{
library(EasyCalculator)
x <- cbind.data.frame(id = c(1, 2, 3), annual_income = c(1400000, 2000000, 3000000))
tax_payable(x)
} # }
```
