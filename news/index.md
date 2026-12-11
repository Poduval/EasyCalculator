# Changelog

## EasyCalculator 0.0.1

🎉 This is the first release.

**📑 Contents:** [New features](#id_-new-features) · [Important
changes](#id_-important-changes) · [Fixes](#id_-fixes) · [Behind the
scenes](#id_-behind-the-scenes) · [Backlog](#id_-backlog)

### ✨ New features

- 🎨 New hex sticker and website icons: a calculator with a rupee sign.
- 🧾 New
  [`gst_calculator()`](https://poduval.github.io/EasyCalculator/reference/gst_calculator.md):
  adds GST to a price or extracts it from an inclusive price, split into
  CGST and SGST or charged as IGST, with optional rupee rounding.
- ⚖️ New
  [`compare_regimes()`](https://poduval.github.io/EasyCalculator/reference/compare_regimes.md):
  tax under both regimes, the cheaper one, and the break-even deduction.
- 🏠 New
  [`hra_exemption()`](https://poduval.github.io/EasyCalculator/reference/hra_exemption.md):
  the tax free part of House Rent Allowance.
- 👔
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  now takes employer NPS (`declared_80CCD2`, with `basic_da` and
  `employer_type`) and exempt HRA (`exempt_HRA`).
- 🏦 New
  [`loan_schedular()`](https://poduval.github.io/EasyCalculator/reference/loan_schedular.md)
  with
  [`schedule()`](https://poduval.github.io/EasyCalculator/reference/schedule.md):
  EMI, prepayments and yearly interest.
- 🏘️ New
  [`house_property_income()`](https://poduval.github.io/EasyCalculator/reference/house_property_income.md),
  ⏰
  [`late_filing_cost()`](https://poduval.github.io/EasyCalculator/reference/late_filing_cost.md)
  and 🏅
  [`gratuity_payable()`](https://poduval.github.io/EasyCalculator/reference/gratuity_payable.md).
- 📈 New
  [`interest_value()`](https://poduval.github.io/EasyCalculator/reference/interest_value.md),
  [`lumpsum_value()`](https://poduval.github.io/EasyCalculator/reference/lumpsum_value.md),
  [`sip_value()`](https://poduval.github.io/EasyCalculator/reference/sip_value.md)
  and
  [`cagr()`](https://poduval.github.io/EasyCalculator/reference/cagr.md).
- 🧓
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  and
  [`compare_regimes()`](https://poduval.github.io/EasyCalculator/reference/compare_regimes.md)
  take `age`, with senior citizen slabs and `declared_80TTB`.
- 📊 Results of all calculators now have
  [`summary()`](https://rdrr.io/r/base/summary.html) (totals) and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods, as
  well as [`print()`](https://rdrr.io/r/base/print.html).
- 🏔️ Surcharge on income above ₹50 lakh, with marginal relief
  (`tax_surcharges`). The output has a new `surcharge` column.
- 📅 Tax rules added for FY 2024-25, 2025-26 and 2026-27.
  `financial_year` is the year the financial year starts in.
- 🤏 Marginal relief added in the new regime: just above the 87A income
  limit, tax cannot be more than the extra income. The limit is stored
  in `tax_limits`.

### 💥 Important changes

These can change your results or break old code.

- The data earlier labelled `2024` was really FY 2023-24, so it is now
  `2023`. `2024` now means FY 2024-25.
- The default `financial_year` is now `2026`.
- In table input, a `financial_year` or `tax_regime` with no tax rules
  (including `NA` or `"Old"`) is now an error. It used to be replaced
  with `2026` or `"new"`.
- The first argument of
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  for numbers is now `x`, not `annual_income`. Arguments it does not use
  now give a warning.
- Only the calculator functions are public now. The rule tables are
  internal and renamed: `data.taxslabs` is now `tax_slabs`;
  `data.taxrebate`, `data.taxrebate_under87A` and
  `data.rebate_on_investments` are combined in `tax_limits`;
  `data.surcharge` is now `tax_surcharges`; `data.gstrates` is now
  `gst_rates`. Their columns changed too. Use
  `EasyCalculator:::tax_slabs` if you need one.

### 🐛 Fixes

- [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  now stops on a repeated `id` (it returned wrong tax), and on negative
  or non-numeric `declared_*` values.
- A missing `declared_*` value counts as 0 instead of cancelling all of
  that person’s deductions.
- Unsupported `declared_*` columns are ignored with a warning, and other
  extra columns can no longer change the tax.
- Empty input and missing incomes no longer fail.
- Declared amounts are no longer shown as `2e+05`. The package no longer
  sets `options(scipen)`.
- The basic exemption was taken off twice (once from income, again as
  the 0% slab), so tax came out too low. Now `taxable_amount` is income
  less the standard deduction (and old regime investments), and
  `limit_under_basic_exmption` holds only the standard deduction.
- The 4% cess is now added (tax was 4% too low).
- The 80D limit is now ₹1,00,000, not ₹1,50,000 (old regime tax could
  come out too low). The real limit can be lower: it depends on age and
  on who is insured.
- [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  now stops on an income that is negative, infinite or not a number, and
  on a missing `id`. Some of these used to give a tax of zero.
- `rebate_under_investments` is now `NA` for new regime rows, whatever
  the other rows hold.
- Printing a result now returns the whole result, not just the printed
  columns.
- [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  is much faster on large inputs.
- Printing a result after removing some of its columns no longer fails.
- `print.ITR` is now used when printing results (the class order was
  reversed).

### 🔧 Behind the scenes

- 🗄️ Rules are stored inside the package with effective dates and a
  source for each figure (`rule_sources`). The cess rate is now data
  too.
- 🧪 More tests: tax table checks, whole-range properties and investment
  deductions.
- 🗂️ Standard R package layout: maintainer material is in `dev/` (left
  out of the build) and the change log is `NEWS.md`.
- 🧪 Tests added with testthat (`tests/testthat/`).
- 📚 Added concept notes in `dev/docs/`, including the tax rules and
  sources in `income-tax.md`.
- 📖 The documents now present EasyCalculator as a set of calculators,
  with tables of contents, diagrams and simpler language.
- 🌐 The website now draws the diagrams, hides internal help pages, and
  no longer keeps old or agent-only files.

### 📌 Backlog

- 🧮 Advance tax and capital gains
- 📄 A cheat sheet
- 📘 A vignette (guide) with examples
- 💡 A vignette that explains the ideas used in the package
- 💻 A Shiny web app inside the package, for one person at a time
- 🔗 Links to the reference documents
