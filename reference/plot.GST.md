# plot.GST

plot method for class "GST": bars of the taxable value with CGST, SGST
and IGST on top. Up to 20 bills are drawn as one bar each; more are
added up by rate.

## Usage

``` r
# S3 method for class 'GST'
plot(x, ...)
```

## Arguments

- x:

  a GST class object

- ...:

  passed to
  [`graphics::barplot()`](https://rdrr.io/r/graphics/barplot.html),
  replacing the defaults

## Value

`x`, invisibly
