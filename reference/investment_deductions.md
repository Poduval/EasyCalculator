# Investment deductions, each capped at its limit

Investment deductions, each capped at its limit

## Usage

``` r
investment_deductions(declared, limit)
```

## Arguments

- declared:

  matrix of declared amounts, one column per deduction, with no missing
  values

- limit:

  matrix of limits of the same shape, `NA` where the regime has no such
  deduction

## Value

a list of `claimed` (the amount allowed) and `limit` (the total limit),
each with one value per row, `NA` where there are no limits
