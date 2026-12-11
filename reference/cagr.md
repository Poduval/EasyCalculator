# Compound annual growth rate

The yearly rate that takes a starting value to an end value.

## Usage

``` r
cagr(x, ...)

# Default S3 method
cagr(x, end_value, years, ...)

# S3 method for class 'data.frame'
cagr(x, ...)
```

## Arguments

- x:

  value at the start, as a numeric vector, or a data frame with the
  columns `id`, `start_value`, `end_value`, `years` (`id` has no
  repeats)

- ...:

  must be empty

- end_value:

  value at the end, of length 1 or `length(x)`

- years:

  years between them, of length 1 or `length(x)`

## Value

a data frame of class `CAGR` with the columns `id`, `start_value`,
`end_value`, `years` and `cagr` (percent a year)

## Examples

``` r
library(EasyCalculator)
cagr(100000, end_value = 200000, years = 5)
#>   id     cagr
#> 1  1 14.86984
```
