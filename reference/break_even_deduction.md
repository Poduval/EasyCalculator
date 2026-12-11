# Deductions at which the old regime matches a tax

found by halving the range, as old regime tax never rises when
deductions rise

## Usage

``` r
break_even_deduction(income, financial_year, target, age)
```

## Arguments

- income:

  annual incomes

- financial_year:

  financial years, one for each `income`

- target:

  tax to match, one for each `income`

- age:

  ages, one for each `income`

## Value

the smallest whole rupee of deductions, `NA` where `income` is missing
