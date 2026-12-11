# 🏘️ House property income, `house_property_income()`

Taxable income, or loss, from one property in one year.

> [!NOTE]
> These are estimates for learning, not professional tax advice.

## 🧮 How it works

| Step | Let out | Self occupied |
|---|---|---|
| Net annual value | Rent − municipal taxes paid by the owner | Nil |
| Standard deduction | 30% of it | Nil |
| Home loan interest | All of it | Up to ₹2,00,000 in the old regime; nil in the new |

A loss is set off against other income up to ₹2,00,000 in the old regime, and the rest is carried forward. In the new regime it is neither set off nor carried forward.

The interest and loss limits are **Official** for AY 2026-27; the 30% deduction and other years are **Secondary**.

## 📝 Worked example

Rent ₹3,60,000, municipal tax ₹20,000, interest ₹5,00,000: a loss of **₹2,62,000**. Old regime: ₹2,00,000 set off and ₹62,000 carried forward.

## 🔌 Using it

Give a vector of yearly rents, or a data frame with an `id` column (no repeats). `print()`, `summary()` and `plot()` work on the result.

### 📥 Inputs

| Input | Default | Meaning |
|---|---|---|
| `annual_rent` (`x` for a vector) | required | Rent for the year, 0 if self occupied |
| `municipal_tax` | `0` | Municipal taxes the owner paid |
| `loan_interest` | `0` | Home loan interest for the year |
| `use` | `"let_out"` | `"let_out"` or `"self_occupied"` |
| `tax_regime` | `"new"` | `"new"` or `"old"` |
| `financial_year` | `2026` | Year the financial year starts in: 2023 to 2026 |

### 📤 Outputs

| Column | Meaning |
|---|---|
| `id`, `financial_year`, `tax_regime`, `use`, `annual_rent`, `municipal_tax`, `loan_interest` | The inputs |
| `net_annual_value` | Rent less municipal taxes |
| `standard_deduction` | 30% of it |
| `interest_allowed` | Interest deducted |
| `income_from_property` | Income, negative for a loss |
| `loss_set_off` | Loss set against other income |
| `loss_carried_forward` | Loss kept for later years |

### ▶️ Example

```r
library(EasyCalculator)
house_property_income(360000, municipal_tax = 20000, loan_interest = 500000, tax_regime = "old")
```

### ⛔ Errors

A negative amount, rent on a self occupied home, or an unknown use, regime or year.

## 🚧 Left out

Expected rent and vacancy, unrealised rent, pre-construction interest, joint owners, deemed let out homes, and set-off of earlier years' losses. The self occupied limit is applied to each row, so give a taxpayer's self occupied homes as one row.

## 🔗 Sources

- **Official:** [Salaried individuals, AY 2026-27](https://www.incometax.gov.in/iec/foportal/help/individual/return-applicable-1)
- **Secondary:** [Income from house property (ICICI Bank)](https://icicibank.com/knowledge-base/tax/income-from-house-property)
