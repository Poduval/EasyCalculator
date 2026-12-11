# summary.SIP

summary method for class "SIP": totals

## Usage

``` r
# S3 method for class 'SIP'
summary(object, ...)
```

## Arguments

- object:

  a SIP class object. If a column needed for the totals has been
  removed, it is summarised as a plain data frame.

- ...:

  must be empty

## Value

a data frame of class `summary.SIP` with the columns `rows`, `invested`,
`gain`, `value`
