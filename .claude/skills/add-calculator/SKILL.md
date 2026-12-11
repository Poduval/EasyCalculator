---
name: add-calculator
description: Required process for adding any new calculator to EasyCalculator (loan, SIP, HRA, gratuity, etc.) - concept note, naming, independence from other calculators, rule data and its documentation, tests written before the code, checks after it, and docs. Use whenever a new calculator is requested, planned or implemented, including from the NEWS backlog or dev/todos.
---

# Add a calculator

Work through the stages in order. Do not start a stage until the gate of the one before it passes. Keep a checklist, and report every item at the end as done, failed or n/a (with the reason).

`R/gst_calculator.R` with `tests/testthat/test-gst_calculator.R` is the reference example.

## 0. Baseline (before touching anything)

```sh
git status --short
air format . --check
Rscript -e 'devtools::test()'
Rscript -e 'devtools::check(manual = FALSE)'
```

**Gate:** tree is clean (or the user knows what is not), tests pass, check has 0 errors, 0 warnings, 0 notes. If something already fails, report it and ask; do not build on top of it.

## 1. Specify

1. Read or write the concept note `dev/docs/<topic>.md`: inputs, outputs, formula, rounding, edge cases, out of scope.
2. Every rate, limit or threshold has a source, an effective date and a label (`Official`, `Secondary`, `Unverified`). Never invent a rule. Do not code an `Unverified` figure without checking it.
3. Write worked examples by hand, from the sources, not from code: a normal case, each boundary (and just below and above it), zero, and a large value.
4. Propose the names (below).

**Gate:** the user has agreed the scope, names and worked examples.

## 2. Names

| Thing | Rule | Example |
|---|---|---|
| Function | snake_case, `<topic>_calculator` unless the user prefers another; check spelling | `gst_calculator` |
| Code file | `R/<function>.R`, one per calculator | `R/gst_calculator.R` |
| Test file | `tests/testthat/test-<function>.R` | `test-gst_calculator.R` |
| Class | short, specific | `GST` |
| Arguments, output columns | snake_case; `x` first; the same word as other calculators for the same idea (`id`, `amount`, `rate`) | `taxable_value` |
| Rule table | `<topic>_<what>`, snake_case | `gst_rates` |
| Helper | verb or noun saying what it does; unique across the package | `warn_rate_not_in_force` |

`loan_schedular` in the NEWS backlog is misspelt: ask before using that spelling. Older tax names (`R/tax_calculator.R`, `tax_surcharge`, `limit_under_basic_exmption`) are not a pattern to copy.

## 3. Independence

A new calculator must work, change and be removable without touching another one.

- All its code is in its own file. It does not call another calculator, its helpers or its methods, and does not read its rule tables.
- The only shared code is the rule infrastructure: `rule_lookup()` (`R/rules.R`), the `rule_sources` table and `data-raw/make_data.R`. If two calculators need the same logic, ask before moving it to a shared file.
- Do not edit another calculator's file or tests. Put the new `globalVariables(c(...))` call in the new file, not in `tax_calculator.R`.
- Do not change the behaviour of shared code. If you must, say so and get agreement first.
- One calculator's output may be another's input only through the user's own data, never through an internal call.

## 4. Code shape

- S3 generic, `.default` (vector input, builds a data frame, calls `.data.frame`) and `.data.frame` (the engine, `id` column), returning `c("<CLASS>", "data.frame")`.
- In the same file, the class methods: `print.<CLASS>`, `summary.<CLASS>` (totals, returning class `summary.<CLASS>`), `print.summary.<CLASS>` and `plot.<CLASS>` (base graphics). Plus `schedule` where the result has periods.
- Invalid or missing input is an error with a clear message, never a silent default. Unused `...` arguments are an error. A repeated `id` is an error if it could change a result.
- Vectorised; no per-row loops.
- Rules are data, not `if` branches. `plyr`, not dplyr; native `|>`; no new dependency without asking.

## 5. Data and its documentation (n/a if there are no rules)

1. `data-raw/<table>.csv`, with `effective_from`, `effective_to`, `recorded_on`, `source_id`.
2. Add each source to `data-raw/rule_sources.csv`.
3. Add the table and its key columns to `rule_keys` in `data-raw/make_data.R`, then run `Rscript data-raw/make_data.R`. Never edit `R/sysdata.rda`.
4. Document every column, with units, in `R/data.R`; `@keywords internal`, not exported.
5. Add table tests to `tests/testthat/test-data-tables.R`: no gaps or overlaps, values in range, known sources, supported period.
6. A date or year with no rules is an error, not a fallback.

## 6. Tests first

Write `tests/testthat/test-<function>.R` before the code (see the `r-testthat` skill):

- the worked examples from stage 1, with the arithmetic in a comment;
- both methods, and that they agree;
- boundaries, zero, large values, empty input;
- every error and warning, one test each;
- each row calculated independently of the others;
- class, column names, `print`, `summary` (hand-computed totals) and `plot`, including empty input and removed columns.

Expected values are never copied from the function's own output.

**Gate:** run `devtools::test()`. The new tests fail because the function does not exist yet, and all old tests still pass.

## 7. Implement

Write the code and roxygen (`@export` on the calculator only; every `@param`, `@return`, runnable `@examples` with `library(EasyCalculator)`; helpers `@keywords internal`). If a test fails, fix the code. Change an expected value only if the hand calculation was wrong, and tell the user.

## 8. Verify after

1. Add the calculator to `tests/testthat/test-invariants.R` (properties over a range of inputs) and `test-reference.R` (snapshot). Review the new snapshot values before keeping them.
2. Existing results are unchanged: no edits in `_snaps` for other calculators, and `git diff --stat` shows no other calculator's code or tests.
3. No calls across calculators (prints only `done`):

```sh
Rscript -e '
files <- list.files("R", "_calculator[.]R$", full.names = TRUE)
code <- lapply(setNames(files, files), parse)
defined <- lapply(code, function(x) unlist(lapply(x, function(e) if (is.call(e) && identical(e[[1]], as.name("<-"))) as.character(e[[2]]))))
for (f in files) for (g in setdiff(files, f)) {
  used <- intersect(unlist(lapply(code[[f]], all.names)), defined[[g]])
  if (length(used)) cat(f, "uses", used, "from", g, "\n")
}
cat("done\n")'
```

   The check does not see tables or files without the `_calculator` suffix, so also search the new file for other calculators' table names.
4. Run each worked example through the installed function (`devtools::load_all()`) and show expected against actual.

## 9. Documentation

Run `sync-function-changes` and `manage-exports-and-site`. Confirm each:

- `README.md` (Calculators table and an example), `_pkgdown.yml` (own section), `R/EasyCalculator-package.R`, `DESCRIPTION` (Description only; no version bump without asking)
- `NEWS.md` (new feature; remove from the backlog)
- `dev/docs/<topic>.md` and the table in `dev/docs/README.md`; `dev/todos/calculators.md`
- `CLAUDE.md` and `AGENTS.md`

## 10. Final gate

```sh
air format . && air format . --check
Rscript -e 'devtools::document()'
Rscript -e 'devtools::test()'
Rscript -e 'devtools::check(manual = FALSE)'
Rscript -e 'pkgdown::check_pkgdown()'
git status --short
```

Report results as they are, then the stage checklist. Commit only if asked (`commit-changes`).
