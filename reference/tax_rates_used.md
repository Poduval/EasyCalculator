# Rules used by a tax result, with their sources

Rules used by a tax result, with their sources

## Usage

``` r
tax_rates_used(result = NULL, age = NULL)
```

## Arguments

- result:

  a result of
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  or
  [`compare_regimes()`](https://poduval.github.io/EasyCalculator/reference/compare_regimes.md)
  (both regimes), or `NULL` for every rule held

- age:

  ages, one for each row of `result` or one for all, where `result` has
  no `age` column, as with
  [`compare_regimes()`](https://poduval.github.io/EasyCalculator/reference/compare_regimes.md)

## Value

a data frame with the columns `financial_year` (`NA` when `result` is
`NULL`), `regime`, `age_from` (0, or the age from which senior citizen
slabs apply), `rule` (`slab`, `surcharge` or a rule of `tax_limits`),
`income_min`, `income_max`, `value`, `effective_from`, `effective_to`,
`source_id`, `title`, `url` and `label`
