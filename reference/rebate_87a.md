# Section 87A rebate

the rebate up to the income limit. Above it, marginal relief (where
available) stops the tax from exceeding the income earned over that
limit.

## Usage

``` r
rebate_87a(taxable_amount, tax, rebate_max, income_limit, marginal_relief)
```

## Arguments

- taxable_amount:

  taxable incomes

- tax:

  slab tax, one for each `taxable_amount`

- rebate_max:

  largest rebate

- income_limit:

  largest taxable income that gets the rebate

- marginal_relief:

  1 where marginal relief applies, otherwise 0

## Value

the rebate in rupees, `NA` where `taxable_amount` is missing
