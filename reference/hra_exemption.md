# HRA exemption calculator

The part of House Rent Allowance (HRA) that is exempt from tax, for a
numeric vector or a data frame. It is the least of: the HRA received;
the rent paid above 10% of salary; and 50% of salary in a listed city,
or 40% elsewhere. The exemption exists in the **old** tax regime only:
put the result in the `exempt_HRA` column of
[`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md).

All amounts are for the whole year, for one city. Salary means basic
salary plus dearness allowance. The 50% cities are Delhi, Mumbai,
Kolkata and Chennai and, from financial year 2026, also Bengaluru,
Hyderabad, Pune and Ahmedabad.

## Usage

``` r
hra_exemption(x, ...)

# Default S3 method
hra_exemption(x, hra_received, rent_paid, city, financial_year = 2026, ...)

# S3 method for class 'data.frame'
hra_exemption(x, ...)
```

## Arguments

- x:

  a numeric vector of basic salary plus DA (rupees), or a data frame
  with the columns `id` (no repeats), `basic_da`, `hra_received`,
  `rent_paid`, `city` and optionally `financial_year`

- ...:

  must be empty

- hra_received:

  HRA received, of length 1 or `length(x)`

- rent_paid:

  rent paid, of length 1 or `length(x)`

- city:

  city of the rented home, of length 1 or `length(x)`. Case and common
  old names (such as Bombay or Bangalore) are understood. Any name not
  in the 50% list gets 40%, so check the spelling.

- financial_year:

  year the financial year starts in: 2023 to 2026

## Value

a data frame of class `HRA` with the columns `id`, `financial_year`,
`city`, `basic_da`, `hra_received`, `rent_paid`, `salary_share` (0.5 or
0.4), `rent_over_salary`, `share_of_salary`, `exempt_HRA` and
`taxable_HRA`

## Examples

``` r
library(EasyCalculator)
hra_exemption(600000, 300000, 360000, "Pune")
#>   id city exempt_HRA taxable_HRA financial_year
#> 1  1 Pune      3e+05           0           2026

staff <- data.frame(
  id = 1:2,
  basic_da = c(600000, 900000),
  hra_received = c(300000, 400000),
  rent_paid = c(360000, 240000),
  city = c("Mumbai", "Jaipur")
)
hra_exemption(staff)
#>   id   city exempt_HRA taxable_HRA financial_year
#> 1  1 Mumbai     300000           0           2026
#> 2  2 Jaipur     150000      250000           2026
```
