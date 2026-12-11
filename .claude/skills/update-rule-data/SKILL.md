---
name: update-rule-data
description: Rebuild the package's stored rule data and prove it matches the raw CSV files. Use after adding, editing or removing anything in data-raw (rates, slabs, limits, sources, a new table), after changing data-raw/make_data.R, or before committing or releasing a data change.
---

# Update the rule data

`data-raw/*.csv` is the source. `R/sysdata.rda` is what the package ships and reads. A CSV edit changes nothing until the `.rda` is rebuilt.

## Steps

1. Edit only the CSV files. Never edit `R/sysdata.rda`.
   - Every rule row has `effective_from`, `effective_to`, `recorded_on` and a `source_id` listed in `rule_sources.csv`.
   - Don't invent figures; a figure with no source is `unlisted` (Unverified). Tell the user.
   - To correct a figure, add a row with a later `recorded_on` (for slabs and surcharges, restate every band of that regime).
2. For a **new table**: add it to `rule_keys` in `data-raw/make_data.R`, document it in `R/data.R`, and add checks to `tests/testthat/test-data-tables.R`.
3. Rebuild, from the package root:

   ```sh
   Rscript data-raw/make_data.R
   ```

4. Test (the required check):

   ```sh
   Rscript -e 'devtools::test()'
   ```

   `sysdata.rda holds exactly the data in data-raw`, in `test-data-tables.R`, fails if a CSV was edited without rebuilding, a CSV is not registered, or the `.rda` holds an extra object. It must pass, not be skipped. `R CMD check` skips it because `data-raw/` is left out of the build, so a clean check does not prove the data is aligned. If the test is missing, restore it, with its comment, before going on.
5. If results changed, hand-compute a case (`verify-tax-calc`), then review any snapshot difference with `testthat::snapshot_review("reference")`. Don't accept a snapshot without showing the user what changed.
6. Add a `NEWS.md` entry for any change that alters a result.

## Report and commit

Say which rows changed, their source and label, and the test result. Commit the CSV files and `R/sysdata.rda` together (`commit-changes`), only when asked.
