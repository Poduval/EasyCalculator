# Warn about unexpected GST rates

warns once about rates that are not in `data.gstrates` for the invoice
date

## Usage

``` r
warn_rate_not_in_force(rate, invoice_date)
```

## Arguments

- rate:

  GST rates in percent

- invoice_date:

  `Date` vector of the same length as `rate`

## Value

`NULL`, invisibly; called for the warning
