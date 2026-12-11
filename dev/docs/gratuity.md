# 🏅 Gratuity, `gratuity_payable()`

The gratuity due for years of service, and how much of it is free of tax.

> [!NOTE]
> These are estimates for learning, not professional tax or legal advice. All rules here are **Secondary** (see `gratuity_secondary` in `rule_sources.csv`).

## 🧮 How it works

| Employee | Formula | Years counted |
|---|---|---|
| Covered by the Payment of Gratuity Act | 15/26 × monthly wages × years | A part year above six months counts as one |
| Not covered | ½ × average monthly wages (last 10 months) × years | Completed years only |

Wages are basic pay plus dearness allowance. The tax exemption is the least of the formula amount, the amount received and ₹20,00,000. For government employees all of it is exempt.

## 📝 Worked example

₹50,000 and 7 years give **₹2,01,923** if covered and **₹1,75,000** if not. A covered employee who receives ₹3,00,000 has ₹98,077 taxable.

## 🔌 Using it

Give a vector of monthly wages, or a data frame with an `id` column (no repeats). `print()`, `summary()` and `plot()` work on the result.

### 📥 Inputs

| Input | Default | Meaning |
|---|---|---|
| `monthly_wages` (`x` for a vector) | required | Basic salary plus DA a month, ₹ |
| `years` | required | Years of service, part years as a fraction |
| `covered` | `TRUE` | Covered by the Payment of Gratuity Act? |
| `received` | formula amount | Gratuity actually received |
| `government` | `FALSE` | Government employee? |
| `financial_year` | `2026` | Year the financial year starts in: 2023 to 2026 |

### 📤 Outputs

| Column | Meaning |
|---|---|
| `id`, `financial_year`, `monthly_wages`, `years`, `covered`, `government` | The inputs |
| `counted_years` | Years used in the formula |
| `payable` | Gratuity by the formula |
| `received` | Amount received |
| `exempt` | Exempt from tax |
| `taxable` | The rest |

### ▶️ Example

```r
library(EasyCalculator)
gratuity_payable(50000, years = 7)
gratuity_payable(50000, years = 7, covered = FALSE, received = 300000)
```

### ⛔ Errors

A negative amount, a missing `covered` or `government`, or an unsupported year.

## 🚧 Left out

Eligibility (generally five years), exemption already used with an earlier employer, and the government's own gratuity formula. One older source gives a ₹10,00,000 limit for employees not covered by the Act; confirm the ₹20,00,000 used here.

## 🔗 Sources

- **Secondary:** [Gratuity and tax exemption (BankBazaar)](https://www.bankbazaar.com/tax/gratuity-and-income-tax-exemptions.html)
