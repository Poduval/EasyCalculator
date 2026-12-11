# Split GST into CGST, SGST and IGST

Split GST into CGST, SGST and IGST

## Usage

``` r
gst_split(gst, supply_type, round_tax = FALSE)
```

## Arguments

- gst:

  tax amounts

- supply_type:

  `"intra"` or `"inter"`, one for each `gst`

- round_tax:

  round each tax to the nearest rupee, 50 paise rounding up?

## Value

a list of `cgst`, `sgst` and `igst`
