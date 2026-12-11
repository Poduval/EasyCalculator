# HRA rules used by a result, with their sources

HRA rules used by a result, with their sources

## Usage

``` r
hra_rates_used(result = NULL)
```

## Arguments

- result:

  a result of
  [`hra_exemption()`](https://poduval.github.io/EasyCalculator/reference/hra_exemption.md),
  or `NULL` for every rule held

## Value

a data frame of `financial_year` (`NA` when `result` is `NULL`), `rule`,
`value`, `effective_from`, `effective_to`, `source_id`, `title`, `url`
and `label`
