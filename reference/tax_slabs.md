# Tax slabs

slab rates of the old and new regimes

## Format

A data frame:

- regime:

  `"old"` or `"new"`

- income_min:

  taxable income where the slab starts

- income_max:

  where the slab ends, `NA` for the top slab

- rate:

  tax rate as a share, so 0.05 is 5%

- effective_from, effective_to:

  first and last day in force

- recorded_on:

  day the row was added; later rows correct earlier ones

- source_id:

  key into
  [rule_sources](https://poduval.github.io/EasyCalculator/reference/rule_sources.md)
