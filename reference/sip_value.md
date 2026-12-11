# Value of a monthly investment (SIP)

What the same amount invested at the start of every month grows to, at a
yearly return you assume (a twelfth of it each month). The result is an
illustration, not a promise.

## Usage

``` r
sip_value(x, ...)

# Default S3 method
sip_value(x, rate, years, ...)

# S3 method for class 'data.frame'
sip_value(x, ...)
```

## Arguments

- x:

  amount invested each month (rupees), as a numeric vector, or a data
  frame with the columns `id`, `monthly`, `rate`, `years` (`id` has no
  repeats)

- ...:

  must be empty

- rate:

  assumed yearly return in percent, of length 1 or `length(x)`

- years:

  number of years, a whole number of months, of length 1 or `length(x)`

## Value

a data frame of class `SIP` with the columns `id`, `monthly`, `rate`,
`years`, `invested`, `gain` and `value`

## Examples

``` r
library(EasyCalculator)
sip_value(10000, rate = 12, years = 10)
#>   id invested    gain   value
#> 1  1  1200000 1123391 2323391
```
