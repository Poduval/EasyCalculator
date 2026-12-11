# Tax over a range of incomes

Tax over a range of incomes

## Usage

``` r
tax_curve(
  annual_income,
  financial_year = 2026,
  tax_regime = "new",
  points = 101,
  age = NULL
)
```

## Arguments

- annual_income:

  the income to place on the curve

- financial_year:

  year the financial year starts in

- tax_regime:

  `"new"` or `"old"`

- points:

  number of evenly spaced incomes

- age:

  age of the taxpayer, or `NULL` for under 60

## Value

a data frame of `annual_income`, `tax_value` and `effective_rate`, from
0 to twice the income given (at least 20 lakh), including that income
