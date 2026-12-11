# slab_tax

tax over all the slabs, for many incomes at once

## Usage

``` r
slab_tax(income, slabs)
```

## Arguments

- income:

  taxable amounts

- slabs:

  rows of `tax_slabs` for one regime and year

## Value

the tax for each income, `NA` where `income` is missing
