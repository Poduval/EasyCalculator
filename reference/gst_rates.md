# GST rates and the period each was in force

used only to warn about an unexpected rate; the rate applied is always
the one supplied by the user

## Format

A data frame:

- rate:

  GST rate in percent

- note:

  comments

- effective_from, effective_to:

  first and last day in force, the last `NA` if still in force

- recorded_on:

  day the row was added; later rows correct earlier ones

- source_id:

  key into
  [rule_sources](https://poduval.github.io/EasyCalculator/reference/rule_sources.md)
