# plot.ITR

plot method for class "ITR". Up to 20 taxpayers are drawn as one bar
each, the income split into tax and what is left; more are drawn as tax
against income. Taxpayers with a missing income are left out.

## Usage

``` r
# S3 method for class 'ITR'
plot(x, ...)
```

## Arguments

- x:

  an ITR class object

- ...:

  passed to
  [`graphics::barplot()`](https://rdrr.io/r/graphics/barplot.html) or
  [`graphics::plot.default()`](https://rdrr.io/r/graphics/plot.default.html),
  replacing the defaults

## Value

`x`, invisibly
