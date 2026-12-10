# Changelog

## EasyCalculator 0.0.1

This is the initial release.

### Development

- Reorganise to the standard R package layout: maintainer material moved
  to `dev/` (build-ignored) and the changelog to `NEWS.md`.

- Add testthat test suite (`tests/testthat/`).

- Add `dev/INDIAN_TAX_BACKGROUND.md` (rules and sources).

- Add calculator concept notes in `dev/docs/`.

- Fix: the basic exemption was deducted from income and applied again as
  the 0% slab, so
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  understated tax. `taxable_amount` is now income less the standard
  deduction (and old-regime investments), and
  `limit_under_basic_exmption` now holds only the standard deduction.

- Fix: 4% cess is now applied in
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  (tax was understated by 4%).

- Fix: `print.ITR` is now used when printing results (class order was
  reversed).

- Docs now present EasyCalculator as a collection of calculators (README
  calculators table, package-level help page, pkgdown “Overview” /
  “Income tax” sections, DESCRIPTION).

- Only
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  is exported now. The `data.*` tables (`data.taxslabs`,
  `data.taxrebate`, `data.taxrebate_under87A`,
  `data.rebate_on_investments`) are internal; use
  `EasyCalculator:::data.taxslabs` if needed. Internal topics are hidden
  from the pkgdown reference.

### Backlog

- Add GST calculator: `gst_calculator()`
- Add Loan scheduler: `loan_schedular()`
- Add print, summary, and plot methods for the class `taxcalculator`.
- Add a cheat sheet.
- Add a vignette with examples.
- Add a vignette with concepts implemented in the package.
- Add an embedded shiny app with a single appraisal.
- Add links to the reference documents.
