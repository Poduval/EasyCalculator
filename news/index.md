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
- 🏔️ Surcharge on income above ₹50 lakh, with marginal relief
  (`data.surcharge`). The output has a new `surcharge` column.
- 📅 Tax rules added for FY 2024-25, 2025-26 and 2026-27.
  `financial_year` is the year the financial year starts in.
- 🤏 Marginal relief added in the new regime: just above the 87A income
  limit, tax cannot be more than the extra income. The limit is now
  stored in `data.taxrebate_under87A`.

### 💥 Important changes

These can change your results or break old code.

- The data earlier labelled `2024` was really FY 2023-24, so it is now
  `2023`. `2024` now means FY 2024-25.
- The default `financial_year` is now `2026`. In table input, an unknown
  year uses 2026 and gives a warning.
- The first argument of
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  for numbers is now `x`, not `annual_income`. Arguments it does not use
  now give a warning.
- Only
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  and
  [`gst_calculator()`](https://poduval.github.io/EasyCalculator/reference/gst_calculator.md)
  are public now. The data tables (`data.taxslabs`, `data.taxrebate`,
  `data.taxrebate_under87A`, `data.rebate_on_investments`) are internal.
  Use `EasyCalculator:::data.taxslabs` if you need one.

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
- Printing a result after removing some of its columns no longer fails.
- `print.ITR` is now used when printing results (the class order was
  reversed).

### 🔧 Behind the scenes

- 🧪 More tests: tax table checks, whole-range properties and investment
  deductions.
- 🗂️ Standard R package layout: maintainer material is in `dev/` (left
  out of the build) and the change log is `NEWS.md`.
- 🧪 Tests added with testthat (`tests/testthat/`).
- 📚 Added `dev/INDIAN_TAX_BACKGROUND.md` (rules and sources) and
  concept notes in `dev/docs/`.
- 📖 The documents now present EasyCalculator as a set of calculators,
  with tables of contents, diagrams and simpler language.
- 🌐 The website now draws the diagrams, hides internal help pages, and
  no longer keeps old or agent-only files.

### 📌 Backlog

- 🏦 Loan scheduler: `loan_schedular()`
- 📊 `summary` and `plot` methods for the class `ITR`
- 📄 A cheat sheet
- 📘 A vignette (guide) with examples
- 💡 A vignette that explains the ideas used in the package
- 💻 A Shiny web app inside the package, for one person at a time
- 🔗 Links to the reference documents
