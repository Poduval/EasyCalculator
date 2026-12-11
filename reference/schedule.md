# Repayment schedule

the month by month, or financial year by year, table behind a result

## Usage

``` r
schedule(x, ...)

# S3 method for class 'LOAN'
schedule(x, by = "month", ...)
```

## Arguments

- x:

  a result with periods, such as one from
  [`loan_schedular()`](https://poduval.github.io/EasyCalculator/reference/loan_schedular.md)

- ...:

  passed to methods

- by:

  `"month"`, or `"year"` for totals by financial year (needs
  `start_date`)

## Value

a data frame

## Examples

``` r
library(EasyCalculator)
head(schedule(loan_schedular(100000, annual_rate = 12, months = 12)))
#>   id month opening_balance      emi  interest principal prepayment
#> 1  1     1       100000.00 8884.879 1000.0000  7884.879          0
#> 2  1     2        92115.12 8884.879  921.1512  7963.728          0
#> 3  1     3        84151.39 8884.879  841.5139  8043.365          0
#> 4  1     4        76108.03 8884.879  761.0803  8123.799          0
#> 5  1     5        67984.23 8884.879  679.8423  8205.037          0
#> 6  1     6        59779.19 8884.879  597.7919  8287.087          0
#>   closing_balance date
#> 1        92115.12 <NA>
#> 2        84151.39 <NA>
#> 3        76108.03 <NA>
#> 4        67984.23 <NA>
#> 5        59779.19 <NA>
#> 6        51492.11 <NA>
```
