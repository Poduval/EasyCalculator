# Check tax input row by row

finds every row that
[`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
would reject, so that the others can still be worked out. Numbers held
as text, as in an uploaded file, are converted in the rows returned.

## Usage

``` r
check_tax_rows(x)
```

## Arguments

- x:

  input of
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  as a data frame

## Value

a list of `good`, the rows without errors, and `errors`, a data frame
with the columns `row` (`NA` for a missing column), `column` and
`reason`
