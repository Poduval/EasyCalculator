# Check GST input row by row

finds every row that
[`gst_calculator()`](https://poduval.github.io/EasyCalculator/reference/gst_calculator.md)
would reject, so that the others can still be worked out. Numbers and
`TRUE`/`FALSE` held as text, as in an uploaded file, are converted in
the rows returned. A rate not in force is not an error.

## Usage

``` r
check_gst_rows(x)
```

## Arguments

- x:

  input of
  [`gst_calculator()`](https://poduval.github.io/EasyCalculator/reference/gst_calculator.md)
  as a data frame

## Value

a list of `good`, the rows without errors, and `errors`, a data frame
with the columns `row` (`NA` for a missing column), `column` and
`reason`
