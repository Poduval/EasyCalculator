---
name: add-financial-year
description: Add tax slabs, exemptions, 87A rebate and investment limits for a new financial year to EasyCalculator. Use when asked to support a new FY (e.g. 2025) or update rates after a Budget.
---

# Add a financial year

1. Ask the user for (or confirm) the official figures per regime: slabs, basic exemption, standard deduction, 87A limit **and income threshold**, investment limits (old regime), cess/surcharge. Don't guess; cite the source.
2. In `R/tax_calculator.R`, append rows for the new `financial_year` to `data.taxslabs`, `data.taxrebate`, `data.taxrebate_under87A`, `data.rebate_on_investments`, `data.surcharge`. `data.taxrebate` holds only deductions from income (standard deduction); the basic exemption goes in `data.taxslabs` as the 0% slab. Reuse `rebate.id`/`slab.id` numbering per (regime, year); last slab has `slab.max = NA`.
3. The 87A income limit and marginal-relief flag are columns of `data.taxrebate_under87A`. The 4% cess is hard-coded in `tax_payable.data.frame`; if it changes, move it into data rather than adding year branches.
4. `financial_year` is the year the FY starts in. The default (`2026`) appears in `tax_payable.default` and twice in the `.data.frame` method: update only if the user wants a new default.
5. Run `build-and-check`, then `verify-tax-calc` for both regimes with hand-computed cases at slab boundaries.
6. Add an entry in `NEWS.md`; don't bump the version without asking.
