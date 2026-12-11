# Tax rules for one regime and financial year

the rules in force on 1 April of the year

## Usage

``` r
tax_rules(regime, financial_year)
```

## Arguments

- regime:

  `"new"` or `"old"`

- financial_year:

  year the financial year starts in

## Value

a list of `slabs` and `surcharges` (sorted by `income_min`) and
`limits`, a one row data frame with a column for every rule in
`tax_limits` (`NA` where the rule does not apply)
