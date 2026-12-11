# 💻 Plan for the Shiny app

A local web app over the package's calculators. The calculator list is in [TODO_CALCULATORS.md](TODO_CALCULATORS.md). Prepared on 11 December 2026. Nothing here is built yet.

## 📑 Contents

1. [Principles](#1--principles)
2. [What to borrow from the two sites](#2--what-to-borrow-from-the-two-sites)
3. [Screens](#3-%EF%B8%8F-screens)
4. [Projects and jobs](#4--projects-and-jobs)
5. [Bulk data](#5--bulk-data)
6. [Structure and dependencies](#6--structure-and-dependencies)
7. [Build order](#7--build-order)
8. [Open questions](#8--open-questions)

## 1. 🧭 Principles

- 🧮 The app **calls the package functions** and holds no calculation logic.
- ✨ One value needs only a few fields. Extra detail sits under "More options".
- 🔒 It runs locally, and no data leaves the machine.
- 🕰️ Every calculator has an "as on" date or year, and every result shows which rates it used.

## 2. 🎨 What to borrow from the two sites

| Idea | From | In the app |
|---|---|---|
| Cards with a one-line description | Groww, ClearTax | Home page, plus grouping and search |
| Inputs and result on one page | Groww | Single mode, with a chart |
| Step by step: details, income, deductions | ClearTax | Income tax only |
| Old and new regime side by side | ClearTax | Compare view |
| Formula and worked example below | Groww | Collapsed "How it is worked out" |

Based on the pages' text, not on screenshots, so the visual style still needs a look in a browser. Borrow the layout ideas, not their branding.

## 3. 🖼️ Screens

**Home**

```
┌──────────────────────────────────────────────────────────────┐
│ 🧮 EasyCalculator      Project: [ Payroll FY26 ▾ ]   🔍       │
├──────────────────────────────────────────────────────────────┤
│ 🧾 Tax                                                        │
│  [ Income tax ]  [ GST ]  [ HRA ]  [ Advance tax ]            │
│ 🏦 Loans                                                      │
│  [ EMI and schedule ]  [ Flat vs reducing ]                   │
│ 📈 Savings                                                    │
│  [ SIP ]  [ FD and RD ]  [ PPF ]                              │
└──────────────────────────────────────────────────────────────┘
```

**Calculator**

```
┌──────────────────────────────────────────────────────────────┐
│ 🏦 Loan        [ Single ]  [ Bulk ]  [ Compare ]              │
├───────────────────────┬──────────────────────────────────────┤
│ Amount   [ 10,00,000 ]│  EMI              ₹20,758            │
│ Rate %   [ 9.0       ]│  Total interest   ₹2,45,501          │
│ Months   [ 60        ]│  [ chart ]                           │
│ ▸ More options        │  [ schedule table ]                  │
│ [ Save to project ]   │  [ Download ]   Rates: user supplied │
└───────────────────────┴──────────────────────────────────────┘
```

Show amounts in the Indian style (10,00,000).

## 4. 📁 Projects and jobs

A **project** groups work, such as "Payroll FY 2026-27". A **job** is one calculator run on one set of inputs.

```mermaid
flowchart LR
    P["📁 Project"] --> J1["🧾 Job: staff tax"]
    P --> J2["🏦 Job: loan book"]
    J1 --> S["📝 Draft → ✅ Checked → ▶️ Done / ⚠️ Failed"]
```

**Jobs page:** a table of name, calculator, rows, as-on date, status and last run, with open, copy, rerun, delete and download.

**On disk**, in plain files:

```
my-projects/
  payroll-fy26/
    project.csv          # job list and status
    jobs/staff-tax/
      input.csv
      result.csv
      run.csv            # package version, rate version, run time
```

- The user chooses the folder. The package writes nowhere without being asked.
- Rerun uses the saved rate version by default, with a choice of the latest.
- Large jobs run in the background (`shiny::ExtendedTask` with `mirai`), so other jobs stay usable.
- This covers **one person with many jobs**. Several people sharing one server would need logins and a database, which is a later and separate piece of work.

## 5. 📥 Bulk data

```mermaid
flowchart LR
    T["⬇️ Template"] --> U["⬆️ Upload"] --> M["🔗 Match columns"] --> V["✅ Check rows"] --> R["▶️ Run"] --> D["⬇️ Download"]
```

- Template per calculator, CSV first and Excel later.
- Checking lists **every** bad row and reason. The user fixes them or runs only the good rows, and the skipped rows are saved in a separate file.
- The upload is run as one data frame, never row by row.
- Show a preview and totals, and page the table rather than drawing every row.

⚠️ **Speed depends on the engine, not the app.** GST already does 50,000 rows in 0.4 s. Tax takes 5.2 s because it still loops over rows. Fix that first (Phase 0).

## 6. 🧱 Structure and dependencies

**One registry** describes each calculator: name, group, function, inputs (type, default, range) and template columns. The home page, forms, templates and checks are generated from it, so adding a calculator means adding one entry, not a new screen. Only unusual screens, such as the tax steps, are written by hand.

```
R/app.R                  # launcher, checks the optional packages
R/app_registry.R         # one entry per calculator
R/app_module_single.R    # form and result
R/app_module_bulk.R      # upload, check, run
R/app_jobs.R             # read and write projects
```

| Package | Use |
|---|---|
| `shiny`, `bslib` | App and layout |
| `DT` | Tables |
| `mirai` | Background jobs |
| `readxl`, `writexl` | Excel, later |

All go in `Suggests`, so using the calculators in code stays light. The launcher asks for them if missing.

**Name:** `app()` is short but generic and could clash with other packages. `calculator_app()` is safer. It would be a new exported function, so update the export policy.

## 7. 🪜 Build order

| Step | Delivers | Needs |
|---|---|---|
| 0 | Foundations: no silent fallbacks, faster tax, row-level checks | |
| 1 | Home, and single mode for income tax and GST | Registry |
| 2 | Bulk mode for both | Step 0 |
| 3 | Projects and jobs | Step 2 |
| 4 | Background runs, compare view, saved rate versions | Rate database |
| 5 | New calculators appear through the registry | Phase 1 onwards |

Start after step 0. Two calculators are enough to prove the design.

Test the file and checking functions with `testthat`, and the screens with `shinytest2`.

## 8. ❓ Open questions

1. Is this for one person on their own machine, or a hosted app for a team? The plan assumes the first.
2. Launcher name: `app()` or `calculator_app()`?
3. Should uploads and results be kept by default, given that they hold salary data?
