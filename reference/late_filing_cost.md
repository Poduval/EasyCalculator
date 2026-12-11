# Cost of filing a return late

The late filing fee (section 234F) and interest on unpaid tax (section
234A): simple interest for each month or part of a month after the due
date. There is no fee up to an income of Rs 2,50,000, and a lower fee up
to Rs 5,00,000; above Rs 2,50,000 the return is assumed to have been
required. A return filed after 31 December of the year it is due is an
error, as it can no longer be filed this way.

## Usage

``` r
late_filing_cost(x, ...)

# Default S3 method
late_filing_cost(
  x,
  tax_unpaid,
  filing_date,
  due_date = NULL,
  financial_year = NULL,
  ...
)

# S3 method for class 'data.frame'
late_filing_cost(x, ...)
```

## Arguments

- x:

  total taxable income (rupees), as a numeric vector, or a data frame
  with the columns `id`, `total_income`, `tax_unpaid`, `filing_date` and
  optionally `due_date`, `financial_year` (`id` has no repeats)

- ...:

  must be empty

- tax_unpaid:

  tax still unpaid on the due date, of length 1 or `length(x)`

- filing_date:

  date of filing, a `Date` or `"YYYY-MM-DD"`, of length 1 or `length(x)`

- due_date:

  due date; if not given, 31 July after `financial_year`, of length 1 or
  `length(x)`

- financial_year:

  year the financial year starts in, needed only without `due_date`, of
  length 1 or `length(x)`

## Value

a data frame of class `LATEFILE` with the columns `id`, `total_income`,
`tax_unpaid`, `due_date`, `filing_date`, `months_late`, `late_fee`,
`interest` and `total_cost`

## Examples

``` r
library(EasyCalculator)
late_filing_cost(1200000, tax_unpaid = 20000, filing_date = "2026-09-15",
  financial_year = 2025)
#>   id months_late late_fee interest total_cost
#> 1  1           2     5000      400       5400
```
