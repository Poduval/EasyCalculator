# ⚖️ Old or new regime, `compare_regimes()`

Which regime costs less, and how much you would need to claim for the old one to catch up.

> [!NOTE]
> These are estimates for learning, not professional tax advice.

## 🧮 How it works

Tax is worked out under both regimes with the rules of `tax_payable()` (see [income-tax.md](income-tax.md)). The **break-even deduction** is the smallest whole rupee of deductions and exemptions, not counting the standard deduction, at which the old regime tax is no more than the new regime tax. It is found by halving the range.

## 📝 Worked example

FY 2025-26, income ₹15,00,000: the new regime tax is ₹97,500. With ₹2,25,000 of deductions the old regime costs ₹1,87,200, so the new one saves ₹89,700. The old regime matches at a taxable income of ₹9,06,250, so the break-even is 15,00,000 − 50,000 − 9,06,250 = **₹5,43,750**.

## 🔌 Using it

Give a vector of incomes, or a data frame with an `id` column (no repeats). `print()`, `summary()` and `plot()` work on the result.

### 📥 Inputs

| Input | Default | Meaning |
|---|---|---|
| `annual_income` (`x` for a vector) | required | Yearly income, ₹ |
| `financial_year` | `2026` | Year the financial year starts in: 2023 to 2026 |
| `age` | under 60 | Age reached in the year |
| `declared_*`, `basic_da`, `employer_type`, `exempt_HRA` | none | As for `tax_payable()`, data frame only |

### 📤 Outputs

| Column | Meaning |
|---|---|
| `id`, `financial_year`, `annual_income` | The inputs |
| `tax_new`, `tax_old` | Tax under each regime |
| `better_regime` | `"new"`, `"old"` or `"same"` |
| `tax_saving` | Difference between the two |
| `old_deductions` | What the old regime allowed |
| `break_even_deduction` | Deductions at which the old regime costs no more |

### ▶️ Example

```r
library(EasyCalculator)
compare_regimes(1500000, financial_year = 2025)
compare_regimes(data.frame(id = 1, annual_income = 1500000, declared_80C = 150000))
```

### ⛔ Errors

As for `tax_payable()`. A `tax_regime` column is ignored with a warning.

## 🚧 Left out

The same gaps as `tax_payable()`. The break-even does not say whether you can actually claim that much.

## 🔗 Sources

The rules and their sources are in [income-tax.md](income-tax.md).
