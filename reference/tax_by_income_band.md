# Tax by income band

Tax by income band

## Usage

``` r
tax_by_income_band(
  result,
  breaks = c(0, 5e+05, 1e+06, 2e+06, 5e+06, 1e+07, Inf)
)
```

## Arguments

- result:

  a result of
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)

- breaks:

  band limits in rupees; each band includes its upper limit

## Value

a data frame of `band`, `taxpayers`, `annual_income`, `tax_value` and
`effective_rate`, one row per band
