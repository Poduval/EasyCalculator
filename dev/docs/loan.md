# 🏦 Loan scheduler, `loan_schedular()`

Source labels are defined in [README.md](README.md). `loan_schedular` is the chosen function name; keep this spelling.

## 📑 Contents

1. [The idea](#1--the-idea)
2. [Formulas and examples](#2--formulas-and-examples)
3. [Rules that matter in India](#3--rules-that-matter-in-india)
4. [Suggested design](#4--suggested-design)
5. [Sources](#5--sources)

## 1. 💡 The idea

Most loans are paid back in equal monthly instalments (**EMI**). On a **reducing balance** loan, interest is charged only on what you still owe. The rest of the EMI pays back the loan itself (the **principal**). So early EMIs carry more interest than later ones. The month-by-month table is called the **amortisation schedule**.

```mermaid
flowchart LR
    B["💼 Balance owed"] --> I["📈 Interest<br/>balance × monthly rate"]
    E["💸 EMI"] --> I
    E --> P["🧱 Principal<br/>EMI − interest"]
    P --> N["📉 New, smaller balance"]
    N -->|next month| B
```

## 2. 🧮 Formulas and examples

`P` principal, `r` monthly rate (annual rate / 12), `n` number of months.

```
EMI           = P * r * (1 + r)^n / ((1 + r)^n - 1)      (P / n if r = 0)
interest_m    = balance_(m-1) * r
principal_m   = EMI - interest_m
balance_m     = balance_(m-1) - principal_m
total_interest = EMI * n - P
```

### 📝 Worked example: ₹10,00,000 at 9% for 60 months

EMI ₹20,758.36; total paid about ₹12,45,501; total interest about ₹2,45,501.

| Month | Interest | Principal | Balance |
|---|---|---|---|
| 1 | 7,500.00 | 13,258.36 | 9,86,741.64 |
| 2 | 7,400.56 | 13,357.79 | 9,73,383.85 |
| 3 | 7,300.38 | 13,457.98 | 9,59,925.88 |
| 12 | 6,364.23 | 14,394.12 | 8,34,169.98 |
| 60 | 154.53 | 20,603.83 | 0 |

Lenders round the EMI and adjust the last instalment, so their figures can differ slightly.

### 💰 Prepayment (paying early)

Prepaying ₹1,00,000 just after month 12 of the example:

| Option | Effect | Interest saved |
|---|---|---|
| Keep EMI, shorten tenure | 42 instalments left instead of 48 | about ₹40,070 |
| Keep tenure, lower EMI | EMI about ₹18,269.85 | about ₹19,448 |

### 🔔 Flat rate is not reducing rate

A **flat** rate charges interest on the original principal for the whole term: EMI = `(P + P * rate * years) / n`. A 9% flat rate on the example gives ₹24,166.67, equal to about **15.7%** on a reducing balance.

## 3. 📜 Rules that matter in India

| Topic | Rule |
|---|---|
| Cost disclosure | **Official.** For new retail and MSME term loans from 1 October 2024, lenders give a Key Facts Statement with the APR (interest plus all other charges, annualised), its computation and the amortisation schedule |
| Prepayment, floating rate | **Official.** For loans sanctioned or renewed from 1 January 2026: no charge on non-business loans to individuals. Relief for business loans to individuals and MSEs depends on the lender type; some categories apply it up to ₹50L. No minimum lock-in |
| Floating rate resets | **Secondary.** Borrowers are offered a higher EMI, a longer tenure, both, or a switch to fixed |
| Tax relief | Home-loan interest under 24(b), see [income-tax.md](income-tax.md). Principal repayment counts within 80C (old regime) |

## 4. 🔧 Design

**Inputs:** `principal`, `annual_rate` (percent), `months`; optional `start_date` (first EMI), `prepayments` (month, amount) and `prepay_mode` (`"tenure"` or `"emi"`). **Not built yet:** rate changes, flat rates and loan eligibility.

**Outputs:** one row for each loan (EMI, months paid, interest, total paid, interest saved), and `schedule()` for the month by month or financial year table. The yearly interest is what you claim under 24(b).

**Edge cases to test:** zero rate, one month, prepayment larger than the balance, an EMI too small to cover interest after a rate rise, rounding in the last instalment.

Daily-rest interest, broken-period interest and moratoriums can come later.

## 🔌 Using it

Give a vector of loan amounts, or a data frame with an `id` column (no repeats). `print()`, `summary()` and `plot()` work on the result.

### 📥 Inputs

| Input | Default | Meaning |
|---|---|---|
| `principal` (`x` for a vector) | required | Loan amount, ₹ |
| `annual_rate` | required | Yearly rate in percent |
| `months` | required | Term in months |
| `start_date` | none | Date of the first EMI |
| `prepayments` | none | Data frame of `month` and `amount`, with `id` to name a loan |
| `prepay_mode` | `"tenure"` | `"tenure"` keeps the EMI, `"emi"` keeps the term |

### 📤 Outputs

| Column | Meaning |
|---|---|
| `id`, `principal`, `annual_rate`, `months` | The inputs |
| `emi` | Instalment before any prepayment |
| `months_paid` | Instalments actually paid |
| `total_interest`, `total_prepaid`, `total_paid` | Totals |
| `interest_saved` | Against the same loan with no prepayment |

### ▶️ Example

```r
library(EasyCalculator)
loan <- loan_schedular(1000000, annual_rate = 9, months = 60, start_date = "2026-05-05")
head(schedule(loan))         # month by month
schedule(loan, by = "year")  # by financial year, for 24(b)
```

### ⛔ Errors

A negative amount or rate, a term that is not a whole number of months, a bad date or prepayment, or a yearly schedule without `start_date`.

## 5. 🔗 Sources

**Official**
- [RBI Pre-payment Charges on Loans Directions, 2025](https://www.rbi.org.in/Scripts/NotificationUser.aspx?Id=12878) (check the lender-wise conditions here before coding them)
- [RBI Key Facts Statement circular, 15 April 2024](https://www.rbi.org.in/Scripts/NotificationUser.aspx?Id=12663&Mode=0)

The formulas are standard annuity mathematics, and the example figures were computed in R.
