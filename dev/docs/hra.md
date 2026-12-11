# 🏠 HRA exemption, `hra_exemption()`

How much of a House Rent Allowance (HRA) is free of tax. Source labels are defined in [README.md](README.md#-how-sources-are-labelled).

> [!NOTE]
> These are estimates for learning, not professional tax advice.

## 🔄 The rule

The exemption exists in the **old regime only**. It is the least of:

| Amount | Notes |
|---|---|
| HRA received | |
| Rent paid less 10% of salary | Never below zero |
| 50% of salary in a listed city, 40% elsewhere | Salary is basic pay plus dearness allowance |

| Financial year | 50% cities | Label |
|---|---|---|
| 2023-24 to 2025-26 | Delhi, Mumbai, Kolkata, Chennai | **Secondary** |
| 2026-27 | The four above, Bengaluru, Hyderabad, Pune, Ahmedabad | **Secondary** (Income-tax Rules, 2026) |

The official Rule 279 page could not be read when this was written (11 December 2026). Confirm the 2026-27 list against it.

## 📝 Worked examples

Salary ₹6,00,000, HRA ₹3,00,000, rent ₹3,60,000. Rent less 10% of salary is ₹3,00,000.

| City | FY 2025-26 | FY 2026-27 |
|---|---:|---:|
| Mumbai | ₹3,00,000 | ₹3,00,000 |
| Pune | ₹2,40,000 (40%) | ₹3,00,000 (50%) |

## 🔌 Using it

Give a vector of salaries, or a data frame with an `id` column (no repeats). `print()`, `summary()` and `plot()` work on the result.

### 📥 Inputs

| Input | Default | Meaning |
|---|---|---|
| `basic_da` (`x` for a vector) | required | Yearly basic salary plus DA, ₹ |
| `hra_received` | required | HRA received in the year |
| `rent_paid` | required | Rent paid in the year |
| `city` | required | City of the rented home |
| `financial_year` | `2026` | Year the financial year starts in: 2023 to 2026 |

### 📤 Outputs

| Column | Meaning |
|---|---|
| `id`, `financial_year`, `city`, `basic_da`, `hra_received`, `rent_paid` | The inputs |
| `salary_share` | 0.5 or 0.4 |
| `rent_over_salary`, `share_of_salary` | Two of the three amounts compared |
| `exempt_HRA` | Exempt part |
| `taxable_HRA` | The rest |

### ▶️ Example

```r
library(EasyCalculator)
hra_exemption(600000, hra_received = 300000, rent_paid = 360000, city = "Pune")
```

### ⛔ Errors

A missing or negative amount, a blank city, a repeated `id` or an unsupported year.

Put `exempt_HRA` in `tax_payable()` or `compare_regimes()`. The calculators do not call each other.

## 🚧 Left out

- Month by month changes in salary, rent or city: amounts are for the whole year, in one city.
- Commission as a share of turnover, which counts as salary for some employees.
- Section 80GG, for people who pay rent and get no HRA.
- Spelling checks on city names: a name not in the list gets 40%.

## 🔗 Sources

- [HRA exemption and the 50% cities (TaxGuru)](https://taxguru.in/income-tax/hra-exemption-8-cities-qualify-50-percent-exemption-practical-guide.html)
- [Income-tax Rules 2026 notified (Upstox)](https://upstox.com/news/personal-finance/tax/final-income-tax-rules-2026-notified-hra-to-new-vs-old-regime-what-salaried-employees-must-know/article-191015)
- Official, not yet read: [Rule 279](https://www.incometaxindia.gov.in/w/rule-279-1)
