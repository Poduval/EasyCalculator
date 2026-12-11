# Check HRA input row by row

finds every row that
[`hra_exemption()`](https://poduval.github.io/EasyCalculator/reference/hra_exemption.md)
would reject, so that the others can still be worked out. Numbers held
as text, as in an uploaded file, are converted in the rows returned.

## Usage

``` r
check_hra_rows(x)
```

## Arguments

- x:

  input of
  [`hra_exemption()`](https://poduval.github.io/EasyCalculator/reference/hra_exemption.md)
  as a data frame

## Value

a list of `good`, the rows without errors, and `errors`, a data frame
with the columns `row` (`NA` for a missing column), `column` and
`reason`
