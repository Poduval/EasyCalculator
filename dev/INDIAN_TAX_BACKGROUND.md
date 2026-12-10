# 🧾 Indian income tax — the rules behind EasyCalculator

`tax_payable()` follows published rules of the Income Tax Act. Most numbers are kept in data tables, so you can check them against the sources below. This page lists the rules, where they come from, and what the package leaves out.

## 📑 Contents

1. [Two regimes, one choice](#1--two-regimes-one-choice)
2. [How tax is worked out](#2--how-tax-is-worked-out)
3. [The numbers the package uses](#3--the-numbers-the-package-uses)
4. [What is not covered](#4--what-is-not-covered)
5. [Where to check](#5--where-to-check)

## 1. 🔀 Two regimes, one choice

People living in India (resident individuals) can work out tax in one of two ways:

- **New regime** (Section 115BAC): lower rates, very few deductions. It has been the **default** since AY 2024-25, so you must opt out to use the old one.
- **Old regime**: higher rates, but some investments and expenses (80C, 80D, NPS, home-loan interest…) lower the income that is taxed.

This is why `tax_payable()` takes a `tax_regime` argument and why investment deductions are applied to the old regime only.

Read: [Section 115BAC explained (ClearTax)](https://cleartax.in/s/section-115bac-features-new-tax-regime-benefits) · [Old vs new regime (ClearTax)](https://cleartax.in/s/old-tax-regime-vs-new-tax-regime)

## 2. 🔄 How tax is worked out

```mermaid
flowchart TB
    A["💰 Yearly income"] --> B["➖ Standard deduction"]
    B --> Q{"Old regime?"}
    Q -->|Yes| C["➖ Investments, up to their limits"]
    Q -->|No| D["📊 Slab tax"]
    C --> D
    D --> E["🎁 Section 87A rebate"]
    E --> S["➕ Surcharge above ₹50L"]
    S --> F["➕ 4% cess"]
    F --> G["✅ Tax to pay"]
```

| Step | Rule | Where in the package |
|---|---|---|
| 1 | Subtract the **standard deduction** (salaried) | `data.taxrebate` |
| 2 | Old regime only: subtract declared deductions, each **capped** at its statutory limit | `data.rebate_on_investments` |
| 3 | Apply **slab rates**: each rate applies only to the income inside its band | `data.taxslabs`, `make_slab_adjustments()` |
| 4 | Subtract the **Section 87A rebate** if taxable income is under the limit; in the new regime apply marginal relief just above it | `data.taxrebate_under87A` |
| 5 | Add **surcharge** above ₹50L, with marginal relief | `data.surcharge`, `make_surcharge()` |
| 6 | Add **4% Health & Education Cess** on tax plus surcharge | `tax_surcharge` |

The order matters. The Income Tax Department shows tax first, then the 87A rebate, then cess. If tax is zero after the rebate, the cess is zero too.

Official: [Computation of tax for individuals](https://www.incometaxindia.gov.in/w/computation-of-tax-for-individual-1) · [Income tax rates](https://www.incometaxindia.gov.in/w/tax-rates%E2%80%8B) · [How to compute total tax liability](https://www.incometaxindia.gov.in/w/how-to-compute-the-total-tax-liability-)

## 3. 🔢 The numbers the package uses

`financial_year` is the year the FY starts in. Full slab tables are in the [README](../README.md#-tax-slabs).

| | `2023` | `2024` | `2025`, `2026` |
|---|---|---|---|
| New: basic exemption | ₹3L | ₹3L | ₹4L |
| New: standard deduction | ₹50,000 | ₹75,000 | ₹75,000 |
| New: 87A maximum / income limit | ₹25,000 / ₹7L | ₹25,000 / ₹7L | ₹60,000 / ₹12L |
| Old: slabs, standard deduction, 87A | ₹2.5L/5L/10L, ₹50,000, ₹12,500 / ₹5L | same | same |

Surcharge on tax: 10% above ₹50L, 15% above ₹1Cr, 25% above ₹2Cr, and 37% above ₹5Cr in the old regime only.

Old-regime deduction limits: 80C ₹1.5L · 80CCD(1B) ₹50,000 · 24(b) ₹2L · 80TTA ₹10,000.

The FY 2025-26 slabs and rebate were checked on the [Income Tax Department page for AY 2026-27](https://www.incometax.gov.in/iec/foportal/help/individual/return-applicable-1). The other years and the standard deduction rest on secondary sources, including [Budget 2026: slabs unchanged](https://upstox.com/news/personal-finance/tax/budget-2026-no-change-in-income-tax-slab-this-year-here-are-the-details-of-new-and-old-tax-regimes/article-188679/).

## 4. 🚧 What is not covered

Being open about gaps helps you trust the rest:

- **Simpler deductions.** 80D is stored as one ₹1.5L limit. The real limit depends on age and on whether parents are covered. Check the [Section 80D rules](https://cleartax.in/s/income-tax-savings) before relying on it.
- **Left out:** capital-gains rates, HRA/LTA and other exemptions, non-residents, and senior-citizen slabs.

## 5. 🔍 Where to check

Treat the [Income Tax Department](https://www.incometaxindia.gov.in/) and the Finance Act of the relevant year as the source of truth; the links above are secondary explainers. Every figure in the package lives in the `data.*` tables at the bottom of [R/tax_calculator.R](../R/tax_calculator.R), so you can compare them line by line. (The 4% cess is the exception: it is written in the function.)
