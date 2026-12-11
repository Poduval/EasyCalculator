# Gratuity and its tax exemption

Gratuity due for years of service, and the part that is exempt from
income tax. Covered by the Payment of Gratuity Act: 15/26 of monthly
wages for each year, a part year above six months counting as a year.
Not covered: half a month's average wages for each completed year. The
exemption is the least of the formula amount, the amount received and
the limit; for government employees all of it is exempt. Eligibility
(generally five years) is not checked, and exemption used with an
earlier employer is not deducted.

## Usage

``` r
gratuity_payable(x, ...)

# Default S3 method
gratuity_payable(
  x,
  years,
  covered = TRUE,
  received = NA_real_,
  government = FALSE,
  financial_year = 2026,
  ...
)

# S3 method for class 'data.frame'
gratuity_payable(x, ...)
```

## Arguments

- x:

  last drawn monthly basic salary plus DA; if not covered, the average
  of the last 10 months, as a numeric vector, or a data frame with the
  columns `id`, `monthly_wages`, `years` and optionally `covered`,
  `received`, `government`, `financial_year` (`id` has no repeats)

- ...:

  must be empty

- years:

  years of service, part years as a fraction, of length 1 or `length(x)`

- covered:

  covered by the Payment of Gratuity Act?, of length 1 or `length(x)`

- received:

  gratuity actually received, `NA` for the formula amount, of length 1
  or `length(x)`

- government:

  government employee?, of length 1 or `length(x)`

- financial_year:

  year the financial year starts in, 2023 to 2026, of length 1 or
  `length(x)`

## Value

a data frame of class `GRATUITY` with the columns `id`,
`financial_year`, `monthly_wages`, `years`, `counted_years`, `covered`,
`government`, `payable`, `received`, `exempt` and `taxable`

## Examples

``` r
library(EasyCalculator)
gratuity_payable(50000, years = 7)
#>   id  payable   exempt taxable
#> 1  1 201923.1 201923.1       0
gratuity_payable(50000, years = 7, covered = FALSE, received = 300000)
#>   id payable exempt taxable
#> 1  1  175000 175000  125000
```
