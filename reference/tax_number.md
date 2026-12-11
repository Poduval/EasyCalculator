# Read a column as numbers

Read a column as numbers

## Usage

``` r
tax_number(value)
```

## Arguments

- value:

  a numeric, text or all missing column

## Value

a list of `value` (numeric, `NA` where blank or unreadable) and `bad`
(`TRUE` where something is there that is not a number)
