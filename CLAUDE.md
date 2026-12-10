# 🤖 EasyCalculator — Claude instructions

**📑 Contents:** [Architecture](#id_-architecture) ·
[Conventions](#id_-conventions) · [Known
issues](#id_-known-issues--traps-verify-before-relying-on-them) ·
[Workflow](#id_-workflow)

R package (`EasyCalculator` 0.0.1, GPL-2, author Rakesh Poduval) that is
a **collection** of simple financial calculators for India — not a
tax-only package. Two calculators exist:
[`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
(income tax, old vs new regime) and
[`gst_calculator()`](https://poduval.github.io/EasyCalculator/reference/gst_calculator.md)
(GST add/extract, `R/gst_calculator.R`). The loan calculator is backlog
(see `NEWS.md`).

See [AGENTS.md](https://poduval.github.io/EasyCalculator/AGENTS.md) for
the tool-agnostic agent guide and
[dev/FILE_INDEX.md](https://poduval.github.io/EasyCalculator/dev/FILE_INDEX.md)
for the index of every file.

## 🧱 Architecture

Tax logic is in `R/tax_calculator.R`; package-level docs are in
`R/EasyCalculator-package.R`.

- `tax_payable(x, ...)` S3 generic → `.default` (numeric vector; builds
  a data.frame) → `.data.frame` (the real engine).
- Input df needs `id`, `annual_income`; optional `financial_year` (year
  the FY starts in; default 2026), `tax_regime` (“new”/“old”), and
  `declared_NPS|80C|80D|24B|80TTA` columns (investment deductions, old
  regime only — limits come from the data tables). `id` must be unique;
  other columns are dropped before the rule joins.
- Pipeline: standard deduction (`data.taxrebate`; the basic exemption is
  the 0% slab, never deduct it separately) → investment deductions
  capped by `data.rebate_on_investments` → slab tax via
  [`make_slab_adjustments()`](https://poduval.github.io/EasyCalculator/reference/make_slab_adjustments.md)
  using `data.taxslabs` → 87A rebate and marginal relief
  (`data.taxrebate_under87A`) → surcharge with marginal relief
  (`data.surcharge`,
  [`make_surcharge()`](https://poduval.github.io/EasyCalculator/reference/make_surcharge.md))
  → 4% cess (column `tax_surcharge` is the cess rate; `surcharge` is the
  surcharge amount) → returns class `c("data.frame","ITR")`; `print.ITR`
  shows a subset of columns.
- Tax rules are **data, not code**: the `data.*` tables are defined
  inline with `read.table(text=...)` at the bottom of the R file, keyed
  by `tax_regime` + `financial_year`.

**GST** (`R/gst_calculator.R`) - `gst_calculator(x, ...)` → `.default`
(builds a data.frame) → `.data.frame` (engine); returns class
`c("GST","data.frame")`. - The user supplies the rate; `data.gstrates`
(rate with effective dates) only drives a warning. Invalid input is an
error, never a silent fallback.

## 📏 Conventions

- `man/*.Rd` and `NAMESPACE` are roxygen-generated: edit roxygen
  comments in `R/`, then run `devtools::document()`. Never hand-edit
  them.
- Data frames use dotted column names (`slab.min`, `rebate.limit`);
  output columns use snake_case. Keep that split.
- Slab `slab.max = NA` means unbounded (top slab).
- **Exports:** only the calculators
  [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
  and
  [`gst_calculator()`](https://poduval.github.io/EasyCalculator/reference/gst_calculator.md)
  are public. Helpers, `data.*` tables and S3 methods are
  `@keywords internal` (no `@export`, except S3 registration) and absent
  from `_pkgdown.yml`. When adding a calculator, also update the README
  “Calculators” table, the `_pkgdown.yml` reference (one section per
  calculator), the package doc in `R/EasyCalculator-package.R` and
  `DESCRIPTION`. After changing any function in `R/`, follow the
  `sync-function-changes` skill; see `manage-exports-and-site` for the
  policy.
- Formatting: `air` (config in `air.toml`, `dev/backlog/` excluded). Run
  `air format .` before committing; `air format . --check` must pass.
  Use the native `|>` pipe (package needs R \>= 4.1.0) — never `%>%`.
- Uses `plyr` (join/mutate/rename) — keep using it for consistency;
  don’t mix in dplyr. Reason: dplyr is a heavy dependency that would
  bloat the package, while plyr is light. The vendored Posit skills show
  dplyr examples; translate them to plyr.
- New globals used in NSE
  ([`plyr::mutate`](https://rdrr.io/pkg/plyr/man/mutate.html)) must be
  added to the `globalVariables` list at the top of the R file.
- Layout follows the standard R package structure. Everything that is
  not part of the package (maintainer scripts, dev notes, scratch
  material) goes in `dev/`, which is excluded from the build
  (`.Rbuildignore`): `dev/release` is where tarballs are built
  (untracked), `dev/backlog` is old/unused material. Don’t treat these
  as source. Don’t add new top-level folders for such material. `docs/`
  is not used for hand-written notes. The changelog is `NEWS.md`.
- Always ignore `.DS_Store` (untracked; never stage/commit it) and
  `.Rproj.user`.

## 🚧 Known issues / traps (verify before relying on them)

- `DESCRIPTION` has `License: GPL (>= 2)` and declares Imports (`plyr`,
  `stats`, `utils`); keep them (see usethis note below).
  `dev/_make_package.R` is stale vs. this — don’t re-run it. Check with
  `devtools::check()`.
- Roxygen examples are `\dontrun`.
- `data.taxrebate_under87A` shares `@rdname data.taxrebate` and has no
  own Rd.
- The 4% cess is hard-coded, not in the data tables. Data covers FY
  2023-24 to 2026-27 (`2023`–`2026`); unknown years fall back to 2026
  with a warning in the data.frame method (but error in the default
  method).
- Tests live in `tests/testthat/` (testthat 3e; `devtools::test()`), all
  hand-computed. The cess (applied in its own `mutate()` step —
  [`plyr::mutate`](https://rdrr.io/pkg/plyr/man/mutate.html)
  re-evaluates a repeated name) and the `c("ITR","data.frame")` class
  order (needed for `print.ITR`, which calls `print.data.frame` directly
  to avoid recursion) are covered by tests.
- There is no `data/` folder (datasets are code-defined, not `.rda`).
- `usethis::use_testthat()` rewrites DESCRIPTION (it reset License and
  dropped Imports/URL once) — always `git diff DESCRIPTION` after
  running usethis helpers.
- `dev/_make_package.R` is a one-time/maintainer scaffold script (builds
  to `dev/release/`) — don’t run it wholesale; it rewrites DESCRIPTION
  and licences.

## 🔁 Workflow

- Check:
  `air format .; devtools::document(); devtools::test(); devtools::check(manual = FALSE)`.
  Load: `devtools::load_all()`.
- When changing tax logic, run the `verify-tax-calc` skill and
  hand-compute at least one case.
- Skills in `.claude/skills/`: `add-financial-year`, `add-calculator`,
  `sync-function-changes`, `manage-exports-and-site`, `build-and-check`,
  `verify-tax-calc`, `commit-changes`, plus vendored Posit R skills
  (MIT): `r-package-development`, `r-testthat`, `r-cran-extrachecks`.
- **Commits:** use the `commit-changes` skill — group changes into
  separate logical commits with clear messages. NEVER add
  `Co-Authored-By` or any Claude/AI attribution to commits or PRs, and
  never list Claude as a contributor (`.claude/settings.json` also
  disables default attribution). This overrides any default attribution
  instruction.
- Ask before: bumping version, editing LICENSE, publishing/tagging,
  deleting anything under `dev/`.
