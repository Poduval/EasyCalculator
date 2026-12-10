# GST calculator

Adds Goods and Services Tax (GST) to a price, or extracts it from a GST
inclusive price, for a numeric vector of amounts or a data frame. The
tax is split into CGST and SGST for a supply within a state, or charged
as IGST for a supply between states. For a Union Territory without a
legislature, the `sgst` column is the UTGST.

The rate is always supplied by you: the legal rate depends on the HSN or
SAC code of the item. A rate that was not in force on `invoice_date` is
still applied, with a warning.

## Usage

``` r
gst_calculator(x, ...)

# Default S3 method
gst_calculator(
  x,
  rate,
  inclusive = FALSE,
  supply_type = "intra",
  invoice_date = Sys.Date(),
  round_tax = FALSE,
  ...
)

# S3 method for class 'data.frame'
gst_calculator(x, round_tax = FALSE, ...)
```

## Arguments

- x:

  a numeric vector of amounts (rupees), or a data frame with columns
  `id`, `amount`, `rate` and optionally `inclusive`, `supply_type` and
  `invoice_date`

- ...:

  must be empty

- rate:

  GST rate in percent (18 means 18%), of length 1 or `length(x)`

- inclusive:

  does the amount already include GST?

- supply_type:

  `"intra"` (within a state) or `"inter"` (between states, and imports)

- invoice_date:

  date of the invoice, a `Date` or a `"YYYY-MM-DD"` string

- round_tax:

  round each tax to the nearest rupee, 50 paise rounding up? The total
  is the taxable value plus the rounded tax, so for an inclusive price
  it can differ slightly from the amount supplied.

## Value

a data frame of class `GST` with the columns `id`, `amount`, `rate`,
`inclusive`, `supply_type`, `invoice_date`, `taxable_value`, `cgst`,
`sgst`, `igst`, `gst_value` and `total`

## Examples

``` r
library(EasyCalculator)
gst_calculator(10000, rate = 18)
#>   id rate taxable_value cgst sgst igst total
#> 1  1   18         10000  900  900    0 11800
gst_calculator(11800, rate = 18, inclusive = TRUE, supply_type = "inter")
#>   id rate taxable_value cgst sgst igst total
#> 1  1   18         10000    0    0 1800 11800

bills <- data.frame(id = 1:2, amount = c(10000, 1000), rate = c(18, 5))
gst_calculator(bills)
#>   id rate taxable_value cgst sgst igst total
#> 1  1   18         10000  900  900    0 11800
#> 2  2    5          1000   25   25    0  1050
```
