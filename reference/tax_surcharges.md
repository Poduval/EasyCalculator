# Surcharge on high incomes

surcharge charged on tax when taxable income exceeds a threshold

## Format

A data frame:

- regime:

  `"old"` or `"new"`

- income_min:

  taxable income above which the rate applies

- rate:

  surcharge as a share of tax

- effective_from, effective_to:

  first and last day in force

- recorded_on:

  day the row was added; later rows correct earlier ones

- source_id:

  key into
  [rule_sources](https://poduval.github.io/EasyCalculator/reference/rule_sources.md)
