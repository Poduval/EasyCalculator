# 🤖 EasyCalculator — Claude instructions

**📑 Contents:** [Architecture](#-architecture) · [Conventions](#-conventions) · [Known issues](#-known-issues--traps-verify-before-relying-on-them) · [Workflow](#-workflow)

R package (`EasyCalculator` 0.0.1, GPL-2, author Rakesh Poduval) that is a **collection** of simple financial calculators for India — not a tax-only package. Calculators: `tax_payable()` (income tax, old vs new regime), `compare_regimes()` (in `R/tax_calculator.R`, as it runs `tax_payable()`), `hra_exemption()`, `gst_calculator()`, `loan_schedular()` (with `schedule()`), `house_property_income()`, `late_filing_cost()`, `gratuity_payable()`, `interest_value()`, `lumpsum_value()`, `sip_value()` and `cagr()`, each in `R/<name>.R`. Advance tax and capital gains are backlog (see `NEWS.md`).

See [AGENTS.md](AGENTS.md) for the tool-agnostic agent guide.

## 🧱 Architecture
Tax logic, including `tax_rules()` and `supported_years()`, is in `R/tax_calculator.R`; the shared `rule_lookup()` is in `R/rules.R`, table docs in `R/data.R`; package-level docs are in `R/EasyCalculator-package.R`.

- `tax_payable(x, ...)` S3 generic → `.default` (numeric vector; builds a data.frame) → `.data.frame` (the real engine).
- Input df needs `id`, `annual_income`; optional `financial_year` (year the FY starts in; default 2026), `tax_regime` ("new"/"old"), and `declared_NPS|80C|80D|24B|80TTA` columns (investment deductions, old regime only — limits come from `tax_limits`). `id` must be unique; other columns are dropped before the rule joins.
- Pipeline: standard deduction (`standard_deduction`; the basic exemption is the 0% slab, never deduct it separately) → investment deductions capped by the `deduction_*` limits (`investment_deductions()`; both steps subtract via `less_deduction()`) → slab tax via `make_slab_adjustments()` using `tax_slabs` → 87A rebate and marginal relief (`rebate_87a()`, rules `rebate_87a_*`) → surcharge with marginal relief (`tax_surcharges`, `make_surcharge()`) → cess (`add_cess()`, rule `cess_rate`; column `tax_surcharge` is the cess rate; `surcharge` is the surcharge amount) → returns class `c("ITR","data.frame")`; `print.ITR` shows a subset of columns.
- Employer NPS (`declared_80CCD2`, `basic_da`, `employer_type`) is capped by `employer_nps_cap()` in both regimes; `exempt_HRA` is subtracted in the old regime only. HRA rules are the `hra_limits` table.
- `age` selects the old regime senior slabs (`tax_senior_slabs`, `senior_age_from()`) and gates 80TTA/80TTB.
- Rules are **data, not code**: `tax_slabs`, `tax_surcharges`, `tax_limits`, `gst_rates` and `rule_sources` live in `R/sysdata.rda` (internal, reachable with `:::`). Edit the CSVs in `data-raw/`, then run `Rscript data-raw/make_data.R`; never edit the `.rda`.
- Every rule row has `effective_from`, `effective_to`, `recorded_on` and `source_id`. Tax rows must have an end date, so an unchecked year stays an error. A correction is a new row with a later `recorded_on` (for slabs and surcharges, restate every band of the regime).
- Only `rule_lookup()` / `tax_rules()` (and `supported_years()`) read the tax tables for calculations. Tax rules for a year are those in force on 1 April.

**GST** (`R/gst_calculator.R`)
- `gst_calculator(x, ...)` → `.default` (builds a data.frame) → `.data.frame` (engine); returns class `c("GST","data.frame")`.
- The calculation is `gst_price()` (taxable value and GST) then `gst_split()` (CGST/SGST/IGST).
- The user supplies the rate; `gst_rates` only drives a warning. Invalid input is an error, never a silent fallback.

**Class methods** (every calculator)
- Each calculator is one script, `R/<name>.R`, holding its generic, `.default`, `.data.frame`, helpers and class methods: `print.<CLASS>`, `summary.<CLASS>` (totals, class `summary.<CLASS>`), `print.summary.<CLASS>` and `plot.<CLASS>` (base graphics). A new calculator needs all of them; don't share methods between calculators.

## 📏 Conventions
- Every function belonging to one calculator lives in that calculator's `R/<name>.R`. Only functions used by several calculators (`rule_lookup()`) live elsewhere.
- Each independent calculation is its own function, taking plain values and returning a result, so it can be used on its own. The `.data.frame` engine only validates, looks up rules and assembles the output. Such helpers are internal unless the user asks to export one.
- `man/*.Rd` and `NAMESPACE` are roxygen-generated: edit roxygen comments in `R/`, then run `devtools::document()`. Never hand-edit them.
- Names are snake_case. Rule tables are named `<calculator>_<contents>` (`tax_slabs`, `gst_rates`; `rule_sources` is shared), with snake_case columns, as are output columns.
- Slab `income_max = NA` means unbounded (top slab).
- **Exports:** only the calculator functions and `schedule()` are public. Helpers, rule tables and S3 methods are `@keywords internal` (no `@export`, except S3 registration) and absent from `_pkgdown.yml`. When adding a calculator, also update the README "Calculators" table, the `_pkgdown.yml` reference (one section per calculator), the package doc in `R/EasyCalculator-package.R` and `DESCRIPTION`. After changing any function in `R/`, follow the `sync-function-changes` skill; see `manage-exports-and-site` for the policy.
- Formatting: `air` (config in `air.toml`). Run `air format .` before committing; `air format . --check` must pass. Use the native `|>` pipe (package needs R >= 4.1.0) — never `%>%`.
- Uses `plyr` (join/mutate/rename) — keep using it for consistency; don't mix in dplyr. Reason: dplyr is a heavy dependency that would bloat the package, while plyr is light. The vendored Posit skills show dplyr examples; translate them to plyr.
- New globals used in NSE (`plyr::mutate`) must be added to the `globalVariables` list at the top of the R file.
- Layout follows the standard R package structure. Everything that is not part of the package (maintainer scripts, dev notes, scratch material) goes in `dev/`, which is excluded from the build (`.Rbuildignore`); the one exception is `data-raw/` in the root (rule CSVs and `make_data.R`, also excluded), the usual R place for data sources. `dev/release` is where tarballs are built (untracked). Don't treat these as source. Don't add new top-level folders for such material. `docs/` is not used for hand-written notes. The changelog is `NEWS.md`.
- Always ignore `.DS_Store` (untracked; never stage/commit it) and `.Rproj.user`.

## 🚧 Known issues / traps (verify before relying on them)
- `DESCRIPTION` has `License: GPL (>= 2)` and declares Imports (`plyr`, `stats`, `utils`); keep them (see usethis note below). `dev/make_package.R` is stale vs. this — don't re-run it. Check with `devtools::check()`.
- Examples of the public calculators run during check; the internal `make_slab_adjustments()` example is `\dontrun`.
- Data covers FY 2023-24 to 2026-27 (`2023`–`2026`); other years are an error. The default year `2026` is still written in the function code.
- Tests live in `tests/testthat/` (testthat 3e; `devtools::test()`), all hand-computed. The cess (applied in its own `mutate()` step — `plyr::mutate` re-evaluates a repeated name) and the `c("ITR","data.frame")` class order (needed for `print.ITR`, which calls `print.data.frame` directly to avoid recursion) are covered by tests.
- There is no `data/` folder: the tables are internal (`R/sysdata.rda`), not exported datasets.
- `usethis::use_testthat()` rewrites DESCRIPTION (it reset License and dropped Imports/URL once) — always `git diff DESCRIPTION` after running usethis helpers.
- `dev/make_package.R` is a one-time/maintainer scaffold script (builds to `dev/release/`) — don't run it wholesale; it rewrites DESCRIPTION and licences.

## 🔁 Workflow
- Check: `sh dev/scripts/check_all.sh` (format, document, tests, R CMD check, pkgdown). Format first with `air format .`. Load: `devtools::load_all()`.
- The app planned in `dev/todos/shiny-app.md` holds no logic. Row checks (`check_*_rows()`), working, rates used, overview figures and insights are internal functions in each calculator's own file (so far: income tax, GST, HRA).
- When changing tax logic, run the `verify-tax-calc` skill and hand-compute at least one case.
- Skills in `.claude/skills/`: `add-financial-year`, `update-rule-data`, `add-calculator`, `sync-function-changes`, `manage-exports-and-site`, `build-and-check`, `verify-tax-calc`, `commit-changes`, `clean-repository`, plus vendored Posit R skills (MIT): `r-package-development`, `r-testthat`, `r-cran-extrachecks`.
- **Commits:** use the `commit-changes` skill — group changes into separate logical commits with clear messages. NEVER add `Co-Authored-By` or any Claude/AI attribution to commits or PRs, and never list Claude as a contributor (`.claude/settings.json` also disables default attribution). This overrides any default attribution instruction.
- Ask before: bumping version, editing LICENSE, publishing/tagging, deleting anything under `dev/`.
