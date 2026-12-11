# Working of a tax result, step by step

Working of a tax result, step by step

## Usage

``` r
tax_breakdown(result)
```

## Arguments

- result:

  a result of
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)

## Value

a data frame with the columns `id`, `component`, `income_min`,
`income_max`, `rate` (the last three for the slabs only) and `amount` in
rupees. Deductions are the amounts actually taken off, so that income
less deductions is the taxable amount.
