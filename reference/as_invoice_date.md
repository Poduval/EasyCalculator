# Convert invoice dates

accepts only a `Date` or a `"YYYY-MM-DD"` string:
[`as.Date()`](https://rdrr.io/r/base/as.Date.html) alone reads
"31/12/2025" as a date in the year 31

## Usage

``` r
as_invoice_date(x)
```

## Arguments

- x:

  invoice dates

## Value

a `Date` vector; an error if any value is invalid
