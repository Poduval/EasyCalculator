# plot.REGIME

plot method for class "REGIME": the tax under each regime, side by side
for each taxpayer. Taxpayers with a missing income are left out.

## Usage

``` r
# S3 method for class 'REGIME'
plot(x, ...)
```

## Arguments

- x:

  a REGIME class object

- ...:

  passed to
  [`graphics::barplot()`](https://rdrr.io/r/graphics/barplot.html),
  replacing the defaults

## Value

`x`, invisibly
