# Check the prepayments of a loan

Check the prepayments of a loan

## Usage

``` r
check_prepayments(prepayments, ids)
```

## Arguments

- prepayments:

  `NULL` or a data frame with `month`, `amount` and optionally `id`

- ids:

  loan ids

## Value

a data frame with `id`, `month` and `amount`, one row for each loan and
month
