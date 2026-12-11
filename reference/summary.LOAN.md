# summary.LOAN

summary method for class "LOAN": totals over all loans

## Usage

``` r
# S3 method for class 'LOAN'
summary(object, ...)
```

## Arguments

- object:

  a LOAN class object. If a column needed for the totals has been
  removed, it is summarised as a plain data frame.

- ...:

  must be empty

## Value

a data frame of class `summary.LOAN` with the columns `loans`,
`principal`, `total_interest`, `total_prepaid`, `total_paid` and
`interest_saved`
