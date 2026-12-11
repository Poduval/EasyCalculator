# Simple and compound interest

Interest on an amount at a rate you supply.

## Usage

``` r
interest_value(x, ...)

# Default S3 method
interest_value(x, rate, years, type = "simple", per_year = 1, ...)

# S3 method for class 'data.frame'
interest_value(x, ...)
```

## Arguments

- x:

  amount lent or invested (rupees), as a numeric vector, or a data frame
  with the columns `id`, `principal`, `rate`, `years` and optionally
  `type`, `per_year` (`id` has no repeats)

- ...:

  must be empty

- rate:

  yearly rate in percent, of length 1 or `length(x)`

- years:

  number of years, of length 1 or `length(x)`

- type:

  `"simple"` or `"compound"`, of length 1 or `length(x)`

- per_year:

  times a year compound interest is added, of length 1 or `length(x)`

## Value

a data frame of class `INTEREST` with the columns `id`, `principal`,
`rate`, `years`, `type`, `per_year`, `interest` and `value`

## Examples

``` r
library(EasyCalculator)
interest_value(100000, rate = 10, years = 3)
#>   id interest  value
#> 1  1    30000 130000
interest_value(100000, rate = 10, years = 3, type = "compound")
#>   id interest  value
#> 1  1    33100 133100
```
