---
name: add-financial-year
description: Add tax slabs, exemptions, 87A rebate and investment limits for a new financial year to EasyCalculator. Use when asked to support a new FY (e.g. 2025) or update rates after a Budget.
---

# Add a financial year

1. Ask the user for (or confirm) the official figures per regime: slabs, basic exemption, standard deduction, 87A limit **and income threshold**, investment limits (old regime), cess/surcharge. Don't guess; cite the source.
2. In `dev/data-raw/`, add dated rows to `tax_slabs.csv`, `tax_surcharges.csv` and `tax_limits.csv` (standard deduction, 87A, cess, old regime `deduction_*`), and the source to `rule_sources.csv`. The basic exemption is the 0% slab; the top slab has an empty `income_max`. If a rule is unchanged and from the same source, extending its `effective_to` is enough. Every tax row needs an end date.
3. Follow the `update-rule-data` skill to rebuild and verify `R/sysdata.rda`, and update the last supported date in `tests/testthat/test-data-tables.R`.
4. `financial_year` is the year the FY starts in. The default (`2026`) appears in `tax_payable.default` and twice in the `.data.frame` method: update only if the user wants a new default.
5. Run `build-and-check`, then `verify-tax-calc` for both regimes with hand-computed cases at slab boundaries.
6. Add an entry in `NEWS.md`; don't bump the version without asking.
