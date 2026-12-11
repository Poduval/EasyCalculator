# Rules in force on a date

rows of a rule table in force on `as_on`. Where a rule was corrected,
the rows with the latest `recorded_on` win: a correction to slabs or
surcharges restates every band of that regime.

## Usage

``` r
rule_lookup(table, as_on)
```

## Arguments

- table:

  a rule table with `effective_from`, `effective_to` and `recorded_on`
  columns

- as_on:

  a single `Date`

## Value

the matching rows of `table`
