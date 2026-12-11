# Single value tax rules

deductions, the Section 87A rebate and the cess. The basic exemption is
not listed here: it is the 0% band in
[tax_slabs](https://poduval.github.io/EasyCalculator/reference/tax_slabs.md).

## Format

A data frame:

- rule:

  `standard_deduction`, `rebate_87a_max`, `rebate_87a_income_limit`
  (highest taxable income eligible), `rebate_87a_marginal_relief` (1 or
  0), `cess_rate`, or `deduction_` followed by the section, for example
  `deduction_80C`

- regime:

  `"old"` or `"new"`

- value:

  rupees, or a share for `cess_rate`

- effective_from, effective_to:

  first and last day in force

- recorded_on:

  day the row was added; later rows correct earlier ones

- source_id:

  key into
  [rule_sources](https://poduval.github.io/EasyCalculator/reference/rule_sources.md)
