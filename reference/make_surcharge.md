# make_surcharge

surcharge on tax for one taxpayer, with marginal relief: tax plus
surcharge cannot exceed what is due at the threshold crossed, plus the
income earned above that threshold

## Usage

``` r
make_surcharge(income, tax, slabs, bands)
```

## Arguments

- income:

  taxable amount

- tax:

  slab tax after the 87A rebate

- slabs:

  rows of `data.taxslabs` for one regime and year

- bands:

  rows of `data.surcharge` for the same regime and year

## Value

the surcharge in rupees, `NA` if `income` is missing
