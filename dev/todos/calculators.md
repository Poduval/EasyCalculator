# 🗺️ Calculator to-do list

Which calculators to add, in what order, and the rate database that lets them work on past dates.
The app is planned separately in [shiny-app.md](shiny-app.md). Prepared on 11 December 2026.

## 📑 Contents

1. [Feedback on the idea](#1--feedback-on-the-idea)
2. [Phase 0: foundations](#2--phase-0-foundations)
3. [The rate database](#3-%EF%B8%8F-the-rate-database)
4. [Phase 1: pure maths](#4--phase-1-pure-maths)
5. [Phase 2: rules and rates](#5--phase-2-rules-and-rates)
6. [Phase 3: heavy rules](#6--phase-3-heavy-rules)
7. [Left out](#7--left-out)
8. [Done checklist for each calculator](#8--done-checklist-for-each-calculator)
9. [References](#9--references)

## 1. 💬 Feedback on the idea

The idea is sound, as long as the package does not try to be a smaller Groww. Websites already do one calculation at a time well. They are not built for:

| Strength to build on | What it means |
|---|---|
| ⚡ Bulk | One call for a whole payroll or loan book |
| 🕰️ Back-dating | The answer under the rules in force on a given date |
| 🔁 Reproducibility | The same inputs and rate version give the same answer later |
| 🔍 Audit trail | Each figure can be traced to a rate and a source |
| 🔒 Privacy | Salary data stays on the user's machine |

Risks to manage:

- **Upkeep is the real cost.** Each rate table must be kept current. Pure maths calculators cost almost nothing to maintain, so build them first.
- **38 calculators is too many.** Many are one formula with different labels, so about 20 functions cover what is worth having.
- **Wrong answers cost trust.** An unsupported year or regime must be an error, never a quiet substitute.
- **The law changed.** The Income-tax Act, 2025 applies from 1 April 2026, with a "tax year" and new section numbers (secondary sources). Back-dated tax needs both sets of labels.

## 2. 🧱 Phase 0: foundations

Do these before the next calculator, so that each new one is built once.

- [ ] 🚨 **Stop silent fallbacks in `tax_payable()`.** Table input turns FY 2019 into 2026 (warning only), and `tax_regime = "Old"` into `"new"` with no warning. Make both errors. This changes behaviour, so note it in `NEWS.md`.
- [ ] 🐢 **Vectorise slab tax and surcharge.** Both loop over rows. Measured on this machine:

  | Rows | `tax_payable()` | `gst_calculator()` |
  |---|---|---|
  | 1,000 | 0.12 s | 0.01 s |
  | 10,000 | 1.08 s | 0.10 s |
  | 50,000 | 5.24 s | 0.40 s |

  Group rows by regime and year, then run each slab over the whole group.
- [ ] 🗄️ **Build the rate database** (section 3) and move the `data.*` tables into it. The existing tests should pass unchanged.
- [ ] 🧩 **Agree one contract for every calculator** (below).
- [ ] ✅ **Add row-level validation** that returns every bad row and reason, for bulk input.

**The contract**

```r
calc(x, ...)            # x is a vector, or a data frame with an `id` column
calc(1e6, rate = 9, months = 60)   # simple: a few arguments, sensible defaults
calc(loans)                        # complex: optional columns add detail
summary(result)                    # totals
schedule(result)                   # month or year table, where it applies
plot(result)
```

Rate-based calculators also take a date (`as_on`, or `financial_year` for tax) and record the rate version in the result.

## 3. 🗄️ The rate database

CSV files now, a database later. Put them in `inst/extdata/rates/`, which ships with the package. `dev/` does not.

| File | Holds |
|---|---|
| `slabs.csv` | Tax slabs and surcharge bands |
| `limits.csv` | Single values: deductions, 87A, cess, gratuity ceiling, HRA percentages |
| `rates.csv` | Rates over time: PPF, SSY, SCSS, NSC, EPF |
| `gst_rates.csv` | GST rates |
| `sources.csv` | `source_id`, title, URL, label (Official, Secondary, Unverified), date checked |

Every rate row has the same date columns:

```csv
rule,regime,value,effective_from,effective_to,recorded_on,source_id
ppf_rate,,7.1,2026-10-01,2026-12-31,2026-12-11,upstox_q3_2026
epf_wage_ceiling,,25000,2026-09-17,,2026-12-11,epfo_so5109e
```

Rules:

- 📅 Look up by **effective date**, not just financial year. Several rates change mid-year.
- ➕ **Append, don't overwrite.** Close the old row with `effective_to` and add a new one.
- 🧷 For a correction, add a row with a later `recorded_on`, so an old result can be rebuilt.
- 🚫 No rate for the date means an error.
- 🔌 All reading goes through **one internal function**, such as `rule_lookup(rule, as_on)`. Moving to SQLite or DuckDB then changes only that function.
- 🧪 Test for gaps, overlaps and rows without a source.

```mermaid
flowchart LR
    CSV["🗂️ CSV files"] --> L["🔎 rule_lookup()"]
    L --> C["🧮 Calculators"]
    C --> R["📄 Result + rate version"]
    DB["🗄️ Database, later"] -.-> L
```

## 4. 🥇 Phase 1: pure maths

No rate tables. The user supplies the rate.

| Done | Calculator and function | Description | Covers on Groww |
|---|---|---|---|
| [ ] | 🏦 Loan, `loan_schedule()` | EMI, amortisation, prepayment, rate changes. See [loan.md](../docs/loan.md) | [EMI](https://groww.in/calculators/emi-calculator), [home](https://groww.in/calculators/home-loan-emi-calculator), [car](https://groww.in/calculators/car-loan-emi-calculator) |
| [ ] | ⚖️ `compare_regimes()` | Old against new, with the break-even deduction. Reuses `tax_payable()` | [Income tax](https://groww.in/calculators/income-tax-calculator) |
| [ ] | 📈 `sip_value()` | SIP, step-up SIP, and the monthly amount needed for a goal | [SIP](https://groww.in/calculators/sip-calculator), [step-up](https://groww.in/calculators/step-up-sip-calculator) |
| [ ] | 💰 `lumpsum_value()` | One-time investment | [Lumpsum](https://groww.in/calculators/lumpsum-calculator), [mutual fund](https://groww.in/calculators/mutual-fund-returns-calculator) |
| [ ] | 💸 `swp_value()` | Regular withdrawals from a corpus | [SWP](https://groww.in/calculators/swp-calculator) |
| [ ] | 🏧 `deposit_value()` | FD and RD maturity | [FD](https://groww.in/calculators/fd-calculator), [RD](https://groww.in/calculators/rd-calculator) |
| [ ] | ➗ `interest_value()` | Simple and compound interest | [Simple](https://groww.in/calculators/simple-interest-calculator), [compound](https://groww.in/calculators/compound-interest-calculator) |
| [ ] | 📊 `cagr()`, `xirr()` | Returns, including irregular cash flows (also IRR and ROI) | [CAGR](https://groww.in/calculators/cagr-calculator), [XIRR](https://groww.in/calculators/xirr-calculator), [IRR](https://groww.in/calculators/irr-calculator), [ROI](https://groww.in/calculators/roi-calculator) |
| [ ] | 🔔 `flat_to_reducing()` | The true rate behind a flat rate | [Flat vs reducing](https://groww.in/calculators/flat-vs-reducing-rate-calculator) |
| [ ] | 🎈 `inflation_value()` | Future cost and real value | [Inflation](https://groww.in/calculators/inflation-calculator) |

## 5. 🥈 Phase 2: rules and rates

Needs the rate database.

| Done | Calculator and function | Description | Reference |
|---|---|---|---|
| [ ] | 🏠 `hra_exemption()` | Feeds the tax calculator. The metro list differs by year (check the 2026 Rules) | [Groww](https://groww.in/calculators/hra-calculator), [ClearTax](https://cleartax.in/paytax/hracalculator) |
| [ ] | 🏅 `gratuity_payable()` | 15/26 formula, ceiling, rules before and after 21 November 2025 | [Groww](https://groww.in/calculators/gratuity-calculator), [TaxGuru](https://taxguru.in/corporate-law/gratuity-law-labour-code.html) |
| [ ] | 🐷 `ppf_value()` | 15 years, rate by quarter | [Groww](https://groww.in/calculators/ppf-calculator) |
| [ ] | 👧 `ssy_value()` | Sukanya Samriddhi | [Groww](https://groww.in/calculators/sukanya-samriddhi-yojana-calculator) |
| [ ] | 📜 `nsc_value()` | National Savings Certificate | [Groww](https://groww.in/calculators/nsc-calculator) |
| [ ] | 👵 `scss_value()` | Senior citizens' scheme | [Groww](https://groww.in/calculators/scss-calculator) |
| [ ] | 📮 `pomis_value()` | Post Office monthly income | [Groww](https://groww.in/calculators/post-office-monthly-income-scheme-calculator) |
| [ ] | 🌴 `retirement_corpus()` | Corpus needed, including a FIRE option | [Retirement](https://groww.in/calculators/retirement-calculator), [FIRE](https://groww.in/calculators/fire-calculator) |

## 6. 🥉 Phase 3: heavy rules

Many rules, frequent changes. Take one at a time, with Official sources only.

| Done | Calculator and function | Description | Reference |
|---|---|---|---|
| [ ] | 💼 `salary_breakup()` | CTC to take-home | [Groww](https://groww.in/calculators/salary-calculator) |
| [ ] | 🗓️ `advance_tax()` | Instalments and late-payment interest | [ClearTax](https://cleartax.in/paytax/advancetaxcalculator) |
| [ ] | ✂️ `tds_amount()` | Needs rates by payment type | [Groww](https://groww.in/calculators/tds-calculator) |
| [ ] | 🏛️ `epf_value()` | Wage ceiling changed on 17 September 2026 | [Groww](https://groww.in/calculators/epf-calculator), [EPFO circular](https://www.epfo.gov.in/notices/wage-ceiling-circular-28-09-2026/) |
| [ ] | 🧓 `nps_value()` | Corpus and pension; check current exit rules | [Groww](https://groww.in/calculators/nps-calculator) |
| [ ] | 🪙 `apy_contribution()` | Atal Pension Yojana table by age | [Groww](https://groww.in/calculators/apy-calculator) |
| [ ] | 📉 `capital_gains()` | Not in Groww's list, but real tax work needs it | To be researched |
| [ ] | 🧾 GST interest and late fee | Extends `gst_calculator()` | [gst.md](../docs/gst.md) |

## 7. 🚫 Left out

| Item | Why |
|---|---|
| [Brokerage](https://groww.in/calculators/brokerage-calculator), [margin](https://groww.in/calculators/margin-calculator), [MTF](https://groww.in/calculators/mtf-calculator) | Depend on one broker's tariffs |
| [Stock average](https://groww.in/calculators/stock-average-calculator) | A weighted mean, one line of R |
| ITR filing, as on [ClearTax](https://cleartax.in) | A filing service, with legal and security duties |

## 8. ☑️ Done checklist for each calculator

- [ ] Follows the contract, for one value and for a data frame
- [ ] Vectorised, and timed on 50,000 rows
- [ ] Hand-computed tests, including a back-dated case
- [ ] Every rate has a source and effective date
- [ ] README table, `_pkgdown.yml`, package doc, `DESCRIPTION` and `NEWS.md` updated
- [ ] Concept note in [docs/](../docs/README.md)

Use the `add-calculator` and `sync-function-changes` skills.

## 9. 🔗 References

**Calculator sites** (pages read on 11 December 2026)

- [Groww calculators](https://groww.in/calculators): 38 calculators
- [ClearTax calculators](https://cleartax.in/calculators): income tax, HRA and advance tax

These show which calculators people use. They are **not** sources for rates or rules.

**Rules and rates**

| Topic | Source | Label |
|---|---|---|
| Income tax | [Income Tax Department rates](https://www.incometaxindia.gov.in/w/tax-rates%E2%80%8B) | 🟢 Official |
| EPF wage ceiling | [EPFO circular](https://www.epfo.gov.in/notices/wage-ceiling-circular-28-09-2026/) | 🟢 Official |
| Loan prepayment | [RBI Directions, 2025](https://www.rbi.org.in/Scripts/NotificationUser.aspx?Id=12878) | 🟢 Official |
| Small savings, Oct to Dec 2026 | [Upstox](https://upstox.com/news/personal-finance/investing/small-savings-scheme-interest-rates-for-october-december-2026-announcement-on-september-30/article-200969/) | 🟡 Secondary |
| EPF interest, FY 2025-26 (8.25%) | [IGE Corner](https://igecorner.com/epf-interest-rate-approved-fy-2025-26-order/) | 🟡 Secondary |
| Income-tax Act, 2025 | [TaxGuru on TDS from April 2026](https://taxguru.in/income-tax/tds-tcs-1st-april-2026.html) | 🟡 Secondary |

More detail and sources are in [INDIAN_TAX_BACKGROUND.md](../INDIAN_TAX_BACKGROUND.md) and [docs/](../docs/README.md). Confirm any Secondary figure against the notification before coding it.
