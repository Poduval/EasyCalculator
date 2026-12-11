# Things worth noticing in a set of invoices

Things worth noticing in a set of invoices

## Usage

``` r
gst_insights(result, largest = 10)
```

## Arguments

- result:

  a result of
  [`gst_calculator()`](https://poduval.github.io/EasyCalculator/reference/gst_calculator.md)

- largest:

  how many of the largest invoices to pick out

## Value

a data frame with one row for each insight: `insight`, `sentence`,
`count`, `amount` (their total with GST, rupees) and `rows`, a list
column of the row numbers of `result`
