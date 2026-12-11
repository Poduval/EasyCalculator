# 🧮 Income tax calculator, `tax_payable()`

The rules `tax_payable()` follows, where they come from, and what the package leaves out. Figures are for **resident individuals** (people living in India). Source labels (**Official**, **Secondary**, **Unverified**) are defined in [README.md](README.md).

> [!NOTE]
> These are estimates for learning, not professional tax advice.

## 📑 Contents

1. [💡 The idea](#1--the-idea)
2. [🔄 How tax is worked out](#2--how-tax-is-worked-out)
3. [📊 Slab rates](#3--slab-rates)
4. [🎁 Standard deduction and 87A rebate](#4--standard-deduction-and-87a-rebate)
5. [💎 Surcharge](#5--surcharge)
6. [🔖 Deductions](#6--deductions)
7. [📝 Worked examples](#7--worked-examples)
8. [🚧 What the package leaves out](#8--what-the-package-leaves-out)
9. [🔗 Sources and where to check](#9--sources-and-where-to-check)

## 1. 💡 The idea

Income tax in India uses **slabs**. Income is cut into bands, and each rate applies only to the money inside its band. Higher bands have higher rates.

There are two **regimes** (sets of rules), and you can choose either one:

| | 🆕 New regime (Section 115BAC) | 🏛️ Old regime |
|---|---|---|
| Rates | Lower | Higher |
| Deductions and exemptions | Very few | Many: 80C, 80D, NPS, home-loan interest and more |
| Default? | Yes, from AY 2024-25 (**Official**), so you must opt out to use the old one | No |

This is why `tax_payable()` takes a `tax_regime` argument, and why investment deductions apply to the old regime only.

Read more: [Section 115BAC explained (ClearTax)](https://cleartax.in/s/section-115bac-features-new-tax-regime-benefits) · [Old vs new regime (ClearTax)](https://cleartax.in/s/old-tax-regime-vs-new-tax-regime)

The first band, taxed at 0%, **is** the basic exemption. Do not subtract it from income a second time.

### 📅 Year names

| Term | Meaning |
|---|---|
| Financial year (FY) | 1 April to 31 March, when income is earned |
| Assessment year (AY) | The year after, when you file. FY 2025-26 is AY 2026-27 |
| Tax year | Replaces both terms from 1 April 2026 under the Income-tax Act, 2025 (**Secondary**) |

The Income-tax Act, 2025 replaces the 1961 Act from 1 April 2026 and renumbers sections (**Secondary**): 115BAC → 202, 87A → 156, 80C → 123, 80CCD → 124, 80D → 126. Income up to 31 March 2026 stays under the 1961 Act. Section numbers below are the 1961 ones.

## 2. 🔄 How tax is worked out

```mermaid
flowchart TB
    A["💰 Gross income"] --> B["➖ Exemptions and<br/>standard deduction"]
    B --> Q{"🔀 Old regime?"}
    Q -->|Yes| C["💼 Less Chapter VI-A deductions,<br/>up to their limits"]
    Q -->|No| D["🟰 Taxable income"]
    C --> D
    D --> E["📊 Slab tax + special-rate tax"]
    E --> F["🎁 87A rebate and marginal relief"]
    F --> G["🏔️ Surcharge on high incomes"]
    G --> H["➕ 4% cess"]
    H --> I["✅ Tax to pay"]

    classDef input fill:#E3F2FD,stroke:#1E88E5,color:#0D47A1;
    classDef step fill:#FFF8E1,stroke:#FB8C00,color:#E65100;
    classDef out fill:#E8F5E9,stroke:#43A047,color:#1B5E20;
    class A input;
    class B,Q,C,D,E,F,G,H step;
    class I out;
```

This is the full rule. The package takes HRA as an input, and does not handle other exemptions or special-rate income ([section 8](#8--what-the-package-leaves-out)).

| Step | Rule | Where in the package |
|:---:|---|---|
| 1️⃣ | Subtract the **standard deduction** (salaried) | `tax_limits` |
| 2️⃣ | Old regime only: subtract declared deductions, each **capped** at its limit | `tax_limits` |
| 3️⃣ | Apply **slab rates** to each band of the taxable income | `tax_slabs`, `make_slab_adjustments()` |
| 4️⃣ | Subtract the **Section 87A rebate** if taxable income is within the limit; in the new regime, apply marginal relief just above it | `tax_limits` |
| 5️⃣ | Add **surcharge** above ₹50L, with marginal relief | `tax_surcharges`, `make_surcharge()` |
| 6️⃣ | Add **4% health and education cess** on tax plus surcharge (**Official**) | `tax_limits` (`cess_rate`) |

The order matters: slab tax first, then the 87A rebate, then surcharge and cess. If tax is zero after the rebate, the cess is zero too.

Official: [Computation of tax for individuals](https://www.incometaxindia.gov.in/w/computation-of-tax-for-individual-1) · [Income tax rates](https://www.incometaxindia.gov.in/w/tax-rates%E2%80%8B) · [How to compute total tax liability](https://www.incometaxindia.gov.in/w/how-to-compute-the-total-tax-liability-)

## 3. 📊 Slab rates

The package labels a year by when the FY starts: `2023` is FY 2023-24, up to `2026` for FY 2026-27.

### 🪜 How income fills the slabs

Here is how a taxable income of ₹14,25,000 fills the new regime slabs (FY 2025-26):

| Band | Rate | Money in this band (₹) | Tax (₹) |
|---|---|---:|---:|
| 🟩 up to ₹4L | 0% | 4,00,000 | 0 |
| 🟨 ₹4L–8L | 5% | 4,00,000 | 20,000 |
| 🟧 ₹8L–12L | 10% | 4,00,000 | 40,000 |
| 🟥 ₹12L–16L | 15% | 2,25,000 | 33,750 |
| **Total** | | **14,25,000** | **93,750** |

### New regime

| Rate | FY 2023-24 (**Official**) | FY 2024-25 (**Official**) | FY 2025-26 (**Official**) |
|---|---|---|---|
| Nil | up to ₹3L | up to ₹3L | up to ₹4L |
| 5% | ₹3L–6L | ₹3L–7L | ₹4L–8L |
| 10% | ₹6L–9L | ₹7L–10L | ₹8L–12L |
| 15% | ₹9L–12L | ₹10L–12L | ₹12L–16L |
| 20% | ₹12L–15L | ₹12L–15L | ₹16L–20L |
| 25% | none | none | ₹20L–24L |
| 30% | above ₹15L | above ₹15L | above ₹24L |

Budget 2026 left these slabs unchanged for tax year 2026-27 (**Secondary**).

The same new-regime slabs apply at every age. One official page ([senior citizens, AY 2026-27](https://www.incometax.gov.in/iec/foportal/help/individual/return-applicable-2)) also shows an inconsistent new-regime table for people aged 80 and over, which looks out of date.

### Old regime, FY 2025-26 (**Official**)

| Rate | Below 60 | 60 to 79 | 80 and over |
|---|---|---|---|
| Nil | up to ₹2.5L | up to ₹3L | up to ₹5L |
| 5% | ₹2.5L–5L | ₹3L–5L | none |
| 20% | ₹5L–10L | ₹5L–10L | ₹5L–10L |
| 30% | above ₹10L | above ₹10L | above ₹10L |

The package uses the below 60 column unless you give `age`. The senior columns are **Official** for FY 2025-26 and **Secondary** for other years. New regime slabs are the same at every age in the package. Interest on deposits is claimed as `declared_80TTB` (up to ₹50,000) from age 60, and savings interest as `declared_80TTA` under 60.

## 4. 🎁 Standard deduction and 87A rebate

| Item | FY 2023-24 | FY 2024-25 | FY 2025-26 |
|---|---|---|---|
| Standard deduction, new | ₹50,000 | ₹75,000 | ₹75,000 |
| Standard deduction, old | ₹50,000 | ₹50,000 | ₹50,000 |
| 87A, new: maximum / income limit | ₹25,000 / ₹7L | ₹25,000 / ₹7L | ₹60,000 / ₹12L |
| 87A, old: maximum / income limit | ₹12,500 / ₹5L | ₹12,500 / ₹5L | ₹12,500 / ₹5L |

The FY 2025-26 rebate figures are **Official**, and so are the FY 2024-25 income limits and old-regime maximum. The FY 2023-24 income limits are **Official** too. The rest are **Secondary**. For FY 2024-25 in the new regime the official page gives a maximum of ₹20,000, which equals the slab tax at ₹7L, so the ₹25,000 held by the package gives the same tax.

- The income limit is tested on total income, after deductions.
- **Marginal relief (new regime, Secondary):** just above the limit, slab tax cannot be more than the income above the limit. For FY 2025-26 this ends at about ₹12,70,588.
- From FY 2025-26 the rebate does not reduce tax on special-rate income such as capital gains (**Unverified**).

### 🤏 Marginal relief in numbers

| New regime | Income limit | Relief ends at about |
|---|---:|---:|
| FY 2023-24 | ₹7,00,000 | ₹7,27,778 |
| FY 2024-25 | ₹7,00,000 | ₹7,22,222 |
| FY 2025-26 and 2026-27 | ₹12,00,000 | ₹12,70,588 |

These are taxable incomes, worked out from the package's slab tables. FY 2026-27 uses the same standard deduction and rebate as FY 2025-26.

## 5. 💎 Surcharge

Extra tax on high incomes (**Official**, AY 2026-27).

| Total income | Surcharge on tax |
|---|---|
| up to ₹50L | nil |
| ₹50L–1Cr | 10% |
| ₹1Cr–2Cr | 15% |
| ₹2Cr–5Cr | 25% |
| above ₹5Cr | 25% new, 37% old |

Surcharge is capped at 15% on tax from dividends and from income under sections 111A, 112 and 112A. Marginal relief applies at each threshold.

## 6. 🔖 Deductions

Limits are **Official**, AY 2026-27.

| Section | What | Limit | New regime |
|---|---|---|---|
| 80C | PPF, EPF, ELSS, life premium and similar | ₹1.5L combined | No |
| 80CCD(1B) | Own additional NPS contribution | ₹50,000 | No |
| 80CCD(2) | Employer NPS contribution | % of salary: new 14%; old 10%, or 14% for government employers | Yes |
| 80D | Health insurance: self, spouse, children | ₹25,000 (₹50,000 if senior) | No |
| 80D | Health insurance: parents, additional | ₹25,000 (₹50,000 if senior) | No |
| 80D | Preventive check-up, within the limits above | ₹5,000 | No |
| 24(b) | Home-loan interest, self-occupied | ₹2L (₹30,000 for repairs) | No |
| 24(b) | Home-loan interest, let-out | No cap on interest; old regime sets off up to ₹2L of house-property loss and carries the rest forward 8 years | Interest allowed, loss not set off or carried forward |
| 80TTA | Savings interest, below 60 | ₹10,000 | No |
| 80TTB | Deposit interest, resident senior | ₹50,000 | No |

Employer NPS (80CCD(2)) is capped at a share of basic salary plus DA. The AY 2025-26 and 2026-27 rates are **Official**; FY 2023-24 (10% for other employers in both regimes) and FY 2026-27 are **Secondary**.

### 📦 What the package accepts

| Input column | Section | Limit in the package (₹) |
|---|---|---:|
| `declared_NPS` | 80CCD(1B) | 50,000 |
| `declared_80C` | 80C | 1,50,000 |
| `declared_80D` | 80D | 1,00,000 |
| `declared_24B` | 24(b) | 2,00,000 |
| `declared_80TTA` | 80TTA | 10,000 |
| `declared_80CCD2` with `basic_da` and `employer_type` | 80CCD(2), both regimes | 10% or 14% of `basic_da` |
| `exempt_HRA` (old regime) | 10(13A) | as supplied, see [hra.md](hra.md) |

### ⚖️ Comparing the regimes, `compare_regimes()`

It works out tax under both regimes and the **break-even deduction**: the total of deductions and exemptions, not counting the standard deduction, at which the old regime tax is no more than the new. For FY 2025-26 and gross ₹15,00,000, the new regime tax is ₹97,500. The old regime matches it at a taxable income of ₹9,06,250, so the break-even is 15,00,000 − 50,000 − 9,06,250 = **₹5,43,750**.

## 7. 📝 Worked examples

All are salaried, below 60, resident, with no special-rate income.

**FY 2025-26, new regime, gross ₹15,00,000**
Taxable = 15,00,000 − 75,000 = 14,25,000. Tax = 20,000 + 40,000 + 33,750 = 93,750. Cess 3,750. **Payable ₹97,500.**

**FY 2025-26, old regime, gross ₹15,00,000**, 80C ₹1,50,000, 80D ₹25,000, 80CCD(1B) ₹50,000
Taxable = 15,00,000 − 50,000 − 2,25,000 = 12,25,000. Tax = 12,500 + 1,00,000 + 67,500 = 1,80,000. Cess 7,200. **Payable ₹1,87,200.**

**FY 2025-26, new regime, marginal relief:** taxable ₹12,10,000
Slab tax = 61,500, but income above ₹12L is only 10,000, so tax is 10,000. Cess 400. **Payable ₹10,400.**

**FY 2023-24, new regime, gross ₹11,50,000**
Taxable = 11,00,000. Tax = 15,000 + 30,000 + 30,000 = 75,000. Cess 3,000. **Payable ₹78,000.** In the old regime with no deductions: **₹1,48,200.**

## 8. 🚧 What the package leaves out

Being open about gaps helps you trust the rest.

| Gap | Detail |
|---|---|
| ⚕️ **Simpler 80D** | One ₹1L limit, the highest possible. The real limit can be lower, as it depends on age and on whether parents are covered. Check the [Section 80D rules](https://cleartax.in/s/income-tax-savings) before relying on it |
| 📈 **Special-rate income** | Capital gains and the like, including their 15% surcharge cap |
| 🏠 **Exemptions** | LTA and others; HRA is worked out by [`hra_exemption()`](hra.md) |
| 🌏 **Non-residents** | Not handled |

For later work:

- **Capital gains** on transfers from 23 July 2024 (**Secondary**): listed equity short-term 20%; long-term 12.5% above ₹1.25L a year. For land or buildings bought before that date, a resident individual or HUF may choose 12.5% without indexation or 20% with it.

### ⚙️ Behaviour to know

- Rules cover FY 2023-24 to FY 2026-27. An unsupported year or regime is an error.
- The output column `limit_under_basic_exmption` holds only the standard deduction. The basic exemption is applied through the 0% slab.

## 🔌 Using it

Give a vector of incomes, or a data frame with an `id` column (no repeats). `print()`, `summary()` and `plot()` work on the result.

### 📥 Inputs

| Input | Default | Meaning |
|---|---|---|
| `annual_income` (`x` for a vector) | required | Yearly income, ₹ |
| `financial_year` | `2026` | Year the financial year starts in: 2023 to 2026 |
| `tax_regime` | `"new"` | `"new"` or `"old"` |
| `age` | under 60 | Age reached in the year |
| `declared_NPS`, `declared_80C`, `declared_80D`, `declared_24B` | none | Old regime deductions, data frame only |
| `declared_80TTA`, `declared_80TTB` | none | Interest deductions: under 60, and 60 or over |
| `declared_80CCD2`, `basic_da`, `employer_type` | none, none, `"other"` | Employer NPS, both regimes |
| `exempt_HRA` | none | Old regime only, for example from `hra_exemption()` |

### 📤 Outputs

| Column | Meaning |
|---|---|
| `id`, `financial_year`, `tax_regime`, `annual_income` | The inputs |
| `taxable_amount` | Income that is taxed |
| `tax_value` | Tax to pay, with surcharge and cess |
| `limit_under_basic_exmption` | Standard deduction |
| `investments_declared`, `rebate_under_investments`, `limit_under_investments` | Deductions declared, allowed and their limit |
| `tax_from_income_slab` | Tax from the slabs |
| `rebate_under_87A`, `limit_under_87A` | 87A rebate |
| `surcharge`, `tax_surcharge` | Surcharge in ₹, and the cess rate |
| `exempt_HRA`, `age` | Only if supplied |

### ▶️ Example

```r
library(EasyCalculator)
tax_payable(1500000)
tax_payable(1000000, tax_regime = "old", age = 65)
```

### ⛔ Errors

An unsupported year or regime, a negative or non-numeric amount, a repeated `id`, or `declared_80CCD2` without `basic_da`.

## 9. 🔗 Sources and where to check

Treat the [Income Tax Department](https://www.incometaxindia.gov.in/) and the Finance Act of the relevant year as the source of truth. Every other figure the package uses is in the CSV files in [data-raw/](../../data-raw/), each with its source, so you can compare them line by line.

The FY 2025-26 slabs and rebate were checked on the Income Tax Department page for AY 2026-27. The other years and the standard deduction rest on secondary sources.

**Official**
- [Salaried individuals, AY 2026-27](https://www.incometax.gov.in/iec/foportal/help/individual/return-applicable-1)
- [Salaried individuals, AY 2025-26](https://www.incometax.gov.in/iec/foportal/help/individual/return-applicable-3)
- [Senior and super senior citizens, AY 2026-27](https://www.incometax.gov.in/iec/foportal/help/individual/return-applicable-2)

- [Memorandum explaining the Finance Bill, 2023](https://www.indiabudget.gov.in/budget2023-24/doc/memo.pdf)
- [Highlights of Finance Act, 2023](https://www.incometaxindia.gov.in/documents/20117/14614782/Highlights-of-Finance-Act-2023.pdf/60ae4c1d-f3df-f820-b8ef-f7d795ddc767)

**Secondary**

- [Budget 2026: slabs unchanged (Upstox)](https://upstox.com/news/personal-finance/tax/budget-2026-no-change-in-income-tax-slab-this-year-here-are-the-details-of-new-and-old-tax-regimes/article-188679/)
- [Changes from April 2024 (ClearTax)](https://cleartax.in/s/income-tax-changes-from-april-2024)
- [Income-tax Act 1961 to 2025 section mapping (TaxGuru)](https://taxguru.in/income-tax/income-tax-act-2025-1961-section-mapping-cheat-sheet-sections-day.html)
- [HRA 50% cities (TaxGuru)](https://taxguru.in/income-tax/hra-exemption-8-cities-qualify-50-percent-exemption-practical-guide.html)
- [Capital gains changes, Finance (No. 2) Act 2024 (Taxmann)](https://www.taxmann.com/post/blog/key-amendments-to-capital-gains-provisions-under-the-finance-no-2-act)
- [Section 115BAC explained (ClearTax)](https://cleartax.in/s/section-115bac-features-new-tax-regime-benefits)
- [Old vs new regime (ClearTax)](https://cleartax.in/s/old-tax-regime-vs-new-tax-regime)
- [Section 80D rules (ClearTax)](https://cleartax.in/s/income-tax-savings)
