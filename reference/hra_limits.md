# HRA exemption rules

the shares of salary used by
[`hra_exemption()`](https://poduval.github.io/EasyCalculator/reference/hra_exemption.md)

## Format

A data frame:

- rule:

  `rent_over_salary` (rent counts above this share of salary), or
  `salary_share_` followed by a city in lower case, or `other`

- value:

  a share, so 0.5 is 50%

- effective_from, effective_to:

  first and last day in force

- recorded_on:

  day the row was added; later rows correct earlier ones

- source_id:

  key into
  [rule_sources](https://poduval.github.io/EasyCalculator/reference/rule_sources.md)
