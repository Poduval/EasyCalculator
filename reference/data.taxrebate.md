# tax rebates

amounts deducted from income before tax slab adjustments (the standard
deduction). The basic exemption is not listed here: it is the 0% band in
`data.taxslabs`.

tax rebates before tax slab adjustments

## Usage

``` r
data.taxrebate

data.taxrebate_under87A
```

## Format

data.taxrebate: A data frame (8, 6):

- rebate.id:

  rebate identification number

- rebate.code:

  rebate code/short name

- rebate.limit:

  maximum rebate

- tax_regime:

  old or new regime

- financial_year:

  financial year

- rebate.info:

  comments or additional information

data.taxrebate_under87A: A data frame (8, 8):

- rebate.id:

  rebate identification number

- rebate.code:

  rebate code/short name

- rebate.limit:

  maximum rebate

- income.limit:

  highest taxable income eligible for the rebate

- marginal.relief:

  whether relief applies just above `income.limit`

- tax_regime:

  old or new regime

- financial_year:

  year the financial year starts in

- rebate.info:

  comments or additional information
