# Old regime slabs for senior citizens

slabs for residents aged 60 to 79 (`age_from` 60) and 80 or over (80)

## Format

A data frame:

- regime, age_from, income_min, income_max, rate:

  as in
  [tax_slabs](https://poduval.github.io/EasyCalculator/reference/tax_slabs.md),
  with the age the slabs start at

- effective_from, effective_to:

  first and last day in force

- recorded_on:

  day the row was added; later rows correct earlier ones

- source_id:

  key into
  [rule_sources](https://poduval.github.io/EasyCalculator/reference/rule_sources.md)
