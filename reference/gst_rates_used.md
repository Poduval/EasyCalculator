# GST rates used by a result, with their sources

GST rates used by a result, with their sources

## Usage

``` r
gst_rates_used(result = NULL)
```

## Arguments

- result:

  a result of
  [`gst_calculator()`](https://poduval.github.io/EasyCalculator/reference/gst_calculator.md),
  or `NULL` for every rate held

## Value

a data frame of `rate`, `note`, `effective_from`, `effective_to`,
`source_id`, `title`, `url` and `label`. With a result there is one row
for each `invoice_date` and `rate`, also giving `in_force`; the other
columns are `NA` for a rate that was not in force.
