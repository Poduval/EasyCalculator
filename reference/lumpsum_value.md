# Value of a one-time investment

What an amount invested once grows to, at a yearly return you assume.
The result is an illustration, not a promise.

## Usage

``` r
lumpsum_value(x, ...)

# Default S3 method
lumpsum_value(x, rate, years, ...)

# S3 method for class 'data.frame'
lumpsum_value(x, ...)
```

## Arguments

- x:

  amount invested (rupees), as a numeric vector, or a data frame with
  the columns `id`, `amount`, `rate`, `years` (`id` has no repeats)

- ...:

  must be empty

- rate:

  assumed yearly return in percent, of length 1 or `length(x)`

- years:

  number of years, of length 1 or `length(x)`

## Value

a data frame of class `LUMPSUM` with the columns `id`, `amount`, `rate`,
`years`, `gain` and `value`

## Examples

``` r
library(EasyCalculator)
lumpsum_value(100000, rate = 12, years = 5)
#>   id     gain    value
#> 1  1 76234.17 176234.2
```
