# GST totals by one grouping

GST totals by one grouping

## Usage

``` r
gst_by(result, by = c("rate", "month", "supply_type"))
```

## Arguments

- result:

  a result of
  [`gst_calculator()`](https://poduval.github.io/EasyCalculator/reference/gst_calculator.md)

- by:

  `"rate"`, `"month"` (of the invoice, as `"YYYY-MM"`) or
  `"supply_type"`

## Value

a data frame with the grouping column and the columns of
[`gst_indicators()`](https://poduval.github.io/EasyCalculator/reference/gst_indicators.md),
in order of the group
