# Repay loans month by month

all loans move forward one month at a time

## Usage

``` r
amortise(loans, prepayments, prepay_mode, keep = FALSE)
```

## Arguments

- loans:

  data frame with `id`, `principal`, `annual_rate`, `months` and
  `start_date`

- prepayments:

  from
  [`check_prepayments()`](https://poduval.github.io/EasyCalculator/reference/check_prepayments.md)

- prepay_mode:

  `"tenure"` or `"emi"`

- keep:

  also return the month by month rows?

## Value

a list of `interest`, `prepaid` and `months_paid` for each loan, and
`rows` (`NULL` unless `keep`)
