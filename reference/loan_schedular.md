# Loan scheduler

Equal monthly instalment (EMI), interest and repayment schedule of a
reducing balance loan, with optional prepayments. Interest is charged
each month on the balance. The EMI is not rounded and the last
instalment clears the balance, so a lender's figures can differ
slightly.

## Usage

``` r
loan_schedular(x, ...)

# Default S3 method
loan_schedular(
  x,
  annual_rate,
  months,
  start_date = NULL,
  prepayments = NULL,
  prepay_mode = "tenure",
  ...
)

# S3 method for class 'data.frame'
loan_schedular(x, prepayments = NULL, prepay_mode = "tenure", ...)
```

## Arguments

- x:

  loan amounts (rupees), as a numeric vector, or a data frame with the
  columns `id` (no repeats), `principal`, `annual_rate`, `months` and
  optionally `start_date`

- ...:

  must be empty

- annual_rate:

  yearly rate in percent, of length 1 or `length(x)`

- months:

  term in months, of length 1 or `length(x)`

- start_date:

  date of the first EMI, needed for the yearly schedule

- prepayments:

  a data frame with the columns `month` (paid after that EMI) and
  `amount`; for several loans in a data frame also `id`. Without `id` it
  applies to every loan.

- prepay_mode:

  after a prepayment, `"tenure"` keeps the EMI and ends sooner; `"emi"`
  keeps the term and lowers the EMI

## Value

a data frame of class `LOAN` with the columns `id`, `principal`,
`annual_rate`, `months`, `emi` (before any prepayment), `months_paid`,
`total_interest`, `total_prepaid`, `total_paid` and `interest_saved`.
[`schedule()`](https://poduval.github.io/EasyCalculator/reference/schedule.md)
gives the month by month table.

## Examples

``` r
library(EasyCalculator)
loan <- loan_schedular(1000000, annual_rate = 9, months = 60,
  start_date = "2026-05-05")
loan
#>   id      emi months_paid total_interest total_paid
#> 1  1 20758.36          60       245501.3    1245501
head(schedule(loan))
#>   id month opening_balance      emi interest principal prepayment
#> 1  1     1       1000000.0 20758.36 7500.000  13258.36          0
#> 2  1     2        986741.6 20758.36 7400.562  13357.79          0
#> 3  1     3        973383.9 20758.36 7300.379  13457.98          0
#> 4  1     4        959925.9 20758.36 7199.444  13558.91          0
#> 5  1     5        946367.0 20758.36 7097.752  13660.60          0
#> 6  1     6        932706.4 20758.36 6995.298  13763.06          0
#>   closing_balance       date
#> 1        986741.6 2026-05-01
#> 2        973383.9 2026-06-01
#> 3        959925.9 2026-07-01
#> 4        946367.0 2026-08-01
#> 5        932706.4 2026-09-01
#> 6        918943.3 2026-10-01
schedule(loan, by = "year")
#>   id financial_year   interest principal prepayment
#> 1  1           2026 76906.0090 151435.90          0
#> 2  1           2027 69064.5080 180035.75          0
#> 3  1           2028 52175.9123 196924.35          0
#> 4  1           2029 33703.0499 215397.21          0
#> 5  1           2030 13497.3056 235602.96          0
#> 6  1           2031   154.5287  20603.83          0

loan_schedular(1000000, 9, 60,
  prepayments = data.frame(month = 12, amount = 100000))
#>   id      emi months_paid total_interest total_paid
#> 1  1 20758.36          54       205431.2    1205431
```
