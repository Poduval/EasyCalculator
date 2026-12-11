# Tax rules for one regime and financial year

the rules in force on 1 April of the year

## Usage

``` r
tax_rules(regime, financial_year, age_from = 0)
```

## Arguments

- regime:

  `"new"` or `"old"`

- financial_year:

  year the financial year starts in

- age_from:

  0, or 60 or 80 for the senior citizen slabs of the old regime

## Value

a list of `slabs` and `surcharges` (sorted by `income_min`) and
`limits`, a one row data frame with a column for every rule in
`tax_limits` (`NA` where the rule does not apply)
