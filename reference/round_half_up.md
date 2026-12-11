# Round to the nearest rupee

50 paise goes up, unlike [`round()`](https://rdrr.io/r/base/Round.html)
which rounds half to even; the small tolerance absorbs floating point
error

## Usage

``` r
round_half_up(x)
```

## Arguments

- x:

  numeric vector of rupee amounts

## Value

`x` rounded to whole rupees
