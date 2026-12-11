# summary.GST

summary method for class "GST": totals for each supply type and rate

## Usage

``` r
# S3 method for class 'GST'
summary(object, ...)
```

## Arguments

- object:

  a GST class object. If a column needed for the totals has been
  removed, it is summarised as a plain data frame.

- ...:

  must be empty

## Value

a data frame of class `summary.GST` with the columns `supply_type`,
`rate`, `bills`, `taxable_value`, `cgst`, `sgst`, `igst`, `gst_value`
and `total`
