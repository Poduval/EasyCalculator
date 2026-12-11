# make_surcharge

surcharge on tax, with marginal relief: tax plus surcharge cannot exceed
what is due at the threshold crossed, plus the income earned above that
threshold

## Usage

``` r
make_surcharge(income, tax, slabs, bands)
```

## Arguments

- income:

  taxable amounts

- tax:

  slab tax after the 87A rebate, one for each `income`

- slabs:

  rows of `tax_slabs` for one regime and year

- bands:

  rows of `tax_surcharges` for the same regime and year

## Value

the surcharge in rupees, `NA` where `income` is missing
