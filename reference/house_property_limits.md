# House property rules

used by
[`house_property_income()`](https://poduval.github.io/EasyCalculator/reference/house_property_income.md)

## Format

A data frame:

- rule, regime, value:

  shares, rupee limits, and `carry_forward` as 1 or 0

- effective_from, effective_to:

  first and last day in force

- recorded_on:

  day the row was added; later rows correct earlier ones

- source_id:

  key into
  [rule_sources](https://poduval.github.io/EasyCalculator/reference/rule_sources.md)
