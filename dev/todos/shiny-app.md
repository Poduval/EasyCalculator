# 💻 Plan for the EasyCalculator app

One local app over every calculator in the package: guided wizards, single and bulk runs, interactive charts and an overview with filters. The calculator list is in [calculators.md](calculators.md).

**Status:** draft 4, 11 December 2026. Nothing is built yet.

## 📑 Contents

1. [How to run this plan](#1-%EF%B8%8F-how-to-run-this-plan)
2. [Decisions](#2--decisions)
3. [Principles](#3--principles)
4. [Theme and style](#4--theme-and-style)
5. [App map](#5-%EF%B8%8F-app-map)
6. [Wizards](#6--wizards)
7. [Bulk data](#7--bulk-data)
8. [Overview and analysis](#8--overview-and-analysis)
9. [Charts](#9--charts)
10. [Projects and jobs](#10--projects-and-jobs)
11. [Structure and dependencies](#11--structure-and-dependencies)
12. [Scripts and agent skills](#12-%EF%B8%8F-scripts-and-agent-skills)
13. [Build stages](#13--build-stages)
14. [Risks](#14-%EF%B8%8F-risks)

## 1. ▶️ How to run this plan

Ask for one stage at a time, for example: *"Implement stage 1 of dev/todos/shiny-app.md"*.

Whoever implements it must:

- Read section 2 first and keep to it. Ask if something the stage needs is not decided.
- Build only that stage, and tick its boxes when its "Done when" holds.
- Work on the `main` branch only; no feature branches.
- Do not change what the existing calculators return or reject. Stage 0 only adds to them, and their current tests must pass unedited.
- Follow `CLAUDE.md`: plyr not dplyr, `|>`, `air format .`, roxygen, and the `sync-function-changes` skill.
- Run `dev/scripts/check_all.sh` before reporting (until it exists, `devtools::test()` and `devtools::check(manual = FALSE)`).
- Update this file if the build differs from the plan.

## 2. ✅ Decisions

| Topic | Decision |
|---|---|
| Package | The app is part of `EasyCalculator`, kept manageable with the skills and scripts in section 12 |
| Launcher | `EasyCalculator::app()` |
| Where it runs | Standalone, on the user's own machine, one user at a time |
| Audience | Anyone interested in the calculators: individuals, accountants and payroll teams. Plain language first |
| Uploads | Never saved by the app. The user may save work, to their own machine only |
| Projects | Can be saved and then shared; no multi-user features |
| Language | English only |
| Reports | HTML now; Excel and PDF later |
| Logic | None in the app: it is only an interface to the package's R functions |
| Branding | Colours and fonts of section 4. No site name, logo, link or ownership statement in anything shipped |

## 3. 🧭 Principles

- 🧮 The app is **only an interface** to the package's R functions and holds no logic: no tax or finance rules, checks on values, totals, averages, comparisons or insights. It collects inputs, calls a function and shows what comes back. If a screen needs a new figure, add a tested function to the calculator's file first; it can stay internal.
- ✨ Simple first: a few fields give an answer. Detail sits under "More options".
- 📖 Every choice says **what it is, why it matters and what changes**.
- 🕰️ Every result shows the year or date and the rates used.
- 🔒 Nothing leaves the machine: no analytics, no online fonts or scripts. Nothing is saved unless the user asks.
- ♿ Works with a keyboard, in light and dark, and never relies on colour alone.

## 4. 🎨 Theme and style

These values are the reference for the theme. They have not been viewed rendered, so check them by eye in stage 1.

| Role | Light (default) | Dark |
|---|---|---|
| Background | `#FAFCFE` | `#0B1F33` |
| Card surface | `#FFFFFF` | `#12304A` |
| Soft section | `#E4EFF8` | `#0F2A42` |
| Button (white text) | `#2A5C85`, hover `#1F4A6D` | `#3A78A8`, hover `#2F6794` |
| Links and icons | `#2A5C85` | `#C5F07F` |
| Highlight (navy text only) | `#C5F07F` | `#C5F07F` |
| Text | `#0B1F33` | `#F2F7FB` |
| Muted text | `#3C5166` | `#A9BDCF` |
| Border | `#D5E2EE` | `#24445F` |
| Success, warning, error | `#2F855A`, `#B7791F`, `#C53030` | `#5FA86B`, `#F59E0B`, `#F87171` |

| Element | Style |
|---|---|
| Headings | Plus Jakarta Sans 700 |
| Body | Inter, line height 1.6 |
| Numbers in code | JetBrains Mono |
| Cards | Radius 1.5rem, 1px border, padding 2rem, soft blue shadow, slight grow on hover |
| Buttons | Pill shaped; primary filled, secondary outlined |
| Header | Fixed, translucent with blur |
| Motion | 200 to 400 ms; off when the system asks for reduced motion |

Implement with `bslib::bs_theme()`, one small `theme.css` holding these as CSS variables, and `bslib::input_dark_mode()`. Put the font files in `inst/app/www/fonts/` with their licences. `bslib::font_google()` is avoided because it can fetch from Google.

Amounts use Indian grouping (₹10,00,000), with a lakh and crore short form on cards.

## 5. 🗺️ App map

```mermaid
flowchart LR
    H["🏠 Home"] --> C["🧮 Calculator"]
    H --> O["📊 Overview"]
    H --> P["📁 Projects"]
    H --> L["📚 Rules and rates"]
    C --> S["✨ Single wizard"]
    C --> B["📥 Bulk"]
    S --> R["📄 Result"]
    B --> R
    R --> O
    R --> P
```

| Page | Holds |
|---|---|
| 🏠 Home | Search, cards by group, recent jobs |
| 🧮 Calculator | Tabs: **Single**, **Bulk**, **Learn** |
| 📊 Overview | Indicators, charts and filters for any result |
| 📁 Projects | Saved jobs |
| 📚 Rules and rates | Rate tables with effective dates and sources, read only |

```
┌────────────────────────────────────────────────────────────────┐
│ EasyCalculator   Home  Overview  Projects  Rules        ☀ / ☾  │
├────────────────────────────────────────────────────────────────┤
│ 🧮 Income tax        [ Single ]  [ Bulk ]  [ Learn ]            │
│  ① About you ── ② Income ── ③ Deductions ── ④ Result           │
├──────────────────────────────────┬─────────────────────────────┤
│ Financial year  [ 2026-27 ▾ ]    │ 💡 Why this matters          │
│ Regime   ( New ) ( Old ) (Both)  │ The new regime has lower     │
│                                  │ rates but few deductions...  │
│ [ Back ]               [ Next ]  │ Tax so far: ₹97,500          │
└──────────────────────────────────┴─────────────────────────────┘
```

On a phone the explanation moves under the inputs.

## 6. 🧙 Wizards

Every wizard has the same shape:

1. **Questions** in small steps, each with a default.
2. **Explanation panel** beside each step.
3. **Live estimate** once there is enough to calculate.
4. **Result**: headline figure, plain-language summary, chart, step-by-step working, "what if" controls, rates used, limits of the estimate.

Explanations are in English and live in `inst/app/content/<calculator>/<step>.md`, so you can edit wording without touching R. Each states its source.

### 🧮 Income tax

| Step | Choices | What to explain |
|---|---|---|
| About you | Financial year; regime: new, old or compare both; age | FY against tax year; new is the default regime; rules differ by year |
| Income | Annual salary income | Assumes a salaried resident; the standard deduction is taken for you |
| Deductions | NPS, 80C, 80D, 24(b), 80TTA or 80TTB (by age), employer NPS, exempt HRA | Old regime only; the cap for each, with a bar showing how much is used |
| Result | What if: income slider, switch regime or year | Slabs apply only to the income inside each band; 87A rebate; marginal relief; surcharge; 4% cess |

Highlights: which regime costs less and by how much, the deduction needed to break even, effective rate against top slab rate, and a warning near the rebate or surcharge limits.

**Always show what is left out**, taken from the current list in [income-tax.md](../docs/income-tax.md): for example capital gains, LTA, non-residents and the age-based 80D limits.

### 🧾 GST

| Step | Choices | What to explain |
|---|---|---|
| Direction | Add to a price, or take out of an inclusive price | The two give different tax on the same figure |
| Supply | Within a state, or between states | CGST and SGST (or UTGST) against IGST |
| Rate and date | Amount, rate, invoice date, round to rupee | You choose the rate from the HSN or SAC code; rates change by date |
| Result | What if: another rate or direction | Taxable value, each tax, total; warning if the rate was not in force |

### 🔌 Later calculators

Each new one supplies a registry entry, step text and its charts. Nothing is "done" until its wizard explains every input.

## 7. 📥 Bulk data

```mermaid
flowchart LR
    T["⬇️ Template"] --> U["⬆️ Upload"] --> M["🔗 Match columns"] --> V["✅ Check rows"] --> R["▶️ Run"] --> O["📊 Overview"]
```

| Step | Behaviour |
|---|---|
| Template | CSV per calculator with an example row and a column guide |
| Upload | CSV first, Excel later; pasting a table is also allowed |
| Match columns | Names matched automatically, the rest chosen from a list |
| Check | Lists **every** bad row and reason, with the file of rejects to download |
| Run | Only after the user confirms; good rows only if some failed; one vectorised call |
| Results | Table with search, sort and paging; download all or the filtered rows |

Also: defaults can be set for a whole file (year, regime), and a bulk run can compare both regimes for every person.

Uploaded files are not kept. Shiny holds an upload in a temporary file: the app reads it, deletes it straight away, and keeps the data in memory only until the session ends.

## 8. 📊 Overview and analysis

Works on one result or thousands. Filters at the top apply to every indicator, chart and table.

**Common filters:** job, income or amount range, year or date range, group columns found in the file (for example department or state), and search by `id`.

| | 🧮 Income tax | 🧾 GST |
|---|---|---|
| Indicators | People, total income, total tax, average and median tax, effective rate, share paying nothing | Invoices, taxable value, total GST, total with tax, average rate |
| Extra filters | Regime, surcharge band | Supply type, rate, add or extract |
| Charts | Tax by income band; effective rate against income; regime split | CGST, SGST and IGST split; GST by rate; GST by month |
| Insights | Saving if each person used the cheaper regime; unused deduction room; people near a threshold | Rates not in force on the invoice date; largest invoices |

With one entry, show the personal view: where the money goes, and where this income sits on the tax curve.

Indicators and insights are returned by package functions; the app only filters rows, passes them on and shows the result. Each insight has a plain sentence and a "show these rows" link. It describes results and is not tax advice.

## 9. 📈 Charts

Use `echarts4r`: interactive, themeable, and able to save images.

| Chart | Answers |
|---|---|
| Waterfall: income → deductions → tax → take-home | How did we get here? |
| Slab ladder | Which part of the income is taxed at what rate? |
| Old against new, side by side | Which regime is cheaper? |
| Tax and effective rate against income, with "you are here" | What happens if income changes? |
| Donut of tax parts | What makes up the total? |
| Histogram and band bars | How is the group spread? |
| Later, loans: balance and principal against interest | Where does each EMI go? |

Rules: one palette starting from `#2A5C85` and `#5FA86B`, checked for colour-blind safety in both themes; lime for highlight only; a table view for every chart; no 3D.

## 10. 📁 Projects and jobs

A **project** groups work. A **job** is one calculator run on one set of inputs.

```mermaid
flowchart LR
    P["📁 Project"] --> J1["🧾 Job: staff tax"]
    P --> J2["🧾 Job: March invoices"]
    J1 --> S["📝 Draft → ✅ Checked → ▶️ Done / ⚠️ Failed"]
```

```
my-projects/
  payroll-fy26/
    project.csv        # job list and status
    jobs/staff-tax/
      input.csv
      result.csv
      run.csv          # package version, rate version, run time
```

- Nothing is saved automatically. **Save** writes the project, with its input data, to a folder the user picks on their own machine.
- To share a project, send its folder; the other person opens it in their own app. The app warns that it holds the input data, which may include salaries.
- One user at a time: no accounts, locking or merging.
- Jobs page: open, copy, rerun, compare two, delete.
- Several jobs can be open. Long runs go to the background with `shiny::ExtendedTask` and `mirai`.
- Rerun shows what changed if the rules or package version differ.

### 📝 Reports

A result or a filtered overview can be downloaded as **one HTML file** that opens offline: inputs, results, charts as images, the rates and sources used, and the limits of the estimate. Its figures come from the package functions. It is built so that Excel and PDF can be added later as other writers of the same report content.

#### 🧾 Salary sheet (Excel report, later)

A layout for one salaried person, with both regimes side by side. Columns: **Particulars**, **Per annum**, **Old regime**, **New regime**.

| Block | Rows | Where the figures come from |
|---|---|---|
| Salary | Basic, HRA, LTA, special allowances, gross, employee PF, bonus, gross taxable | Entered; totals need a new function |
| Other income | Savings interest, other income, total income | Entered; total needs a new function |
| Standard deduction | One line | `tax_breakdown()` |
| HRA | Rent paid, HRA received, rent less 10% of basic, 40% or 50% of basic, exempt | `hra_exemption()` |
| Deductions | 24(b); 80C items (LIC, PF, PPF, NSC, ELSS, principal) and total; NPS; 80D; 80TTA or 80TTB | Entered; the amount allowed per section needs a new function (`tax_breakdown()` gives one combined line) |
| Tax | Taxable income, tax on slabs, 87A rebate, surcharge, cess, total | `tax_breakdown()` |
| Verdict | Which regime is cheaper and by how much; break-even deduction | `compare_regimes()` |

- The missing totals and per-section amounts become tested internal functions in `R/tax_calculator.R` when the report is built.
- LTA is shown as entered; the package gives no exemption for it.
- Cess and surcharge each get their own row, under their own names.
- HRA uses 50% of basic for the cities in `hra_limits` and 40% elsewhere.

## 11. 🧱 Structure and dependencies

**One registry** describes each calculator, and the screens are built from it.

```r
list(
  id = "gst", title = "GST", group = "Tax", status = "ready",
  run = gst_calculator,
  steps = list(
    list(id = "direction", inputs = "inclusive"),
    list(id = "supply", inputs = "supply_type"),
    list(id = "rate", inputs = c("amount", "rate", "invoice_date", "round_tax"))
  ),
  inputs = list(
    rate = list(type = "number", label = "GST rate (%)", min = 0, required = TRUE)
  ),
  indicators = gst_indicators, charts = gst_charts, filters = c("rate", "supply_type")
)
```

```
R/app.R                    # app(), the exported launcher; checks optional packages
R/app_registry.R           # one entry per calculator
R/app_theme.R              # bslib theme
R/app_format.R             # rupee, lakh and crore, dates
R/app_mod_wizard.R         # steps, explanations, result
R/app_mod_bulk.R           # upload, match, check, run
R/app_mod_overview.R       # filters, indicators, charts
R/app_mod_jobs.R           # projects on disk
R/app_report.R             # HTML report
inst/app/content/          # explanation text
inst/app/www/              # theme.css, fonts
tests/testthat/test-app-*.R
dev/scripts/               # terminal scripts, not part of the package
```

Users start the app with:

```r
EasyCalculator::app()
```

`app()` is the one export besides the calculators.

| Package | Use | Installed now |
|---|---|---|
| `shiny` (≥ 1.8.1), `bslib` | App, layout, theme | ✅ |
| `echarts4r` | Charts | ❌ |
| `reactable` | Tables | ❌ |
| `mirai` | Background runs | ❌ |
| `readxl`, `writexl` | Excel upload and report, later | not checked |
| `shinytest2` | Screen tests | ❌ |

All go in `Suggests`, so the calculators stay light. The launcher names any that are missing.

## 12. 🛠️ Scripts and agent skills

### Terminal scripts

All live in `dev/scripts/`, run from the repository root and exit with a non-zero status on failure. `dev/` is left out of the build, so package code and tests never depend on them.

| Script | What it does | Added in |
|---|---|---|
| `check_all.sh` | Format check, document, all tests, R CMD check, pkgdown check | Stage 0 |
| `check_app_deps.R` | Lists the optional packages the app needs and which are missing | Stage 1 |
| `run_app.R` | Loads the working copy and starts the app; takes a port and a no-browser option | Stage 1 |
| `test_app.R` | Runs only the app tests; screen tests are behind an option | Stage 1 |
| `smoke_app.R` | Starts the app in the background, checks the page answers and loads nothing from outside, then stops it | Stage 1 |
| `check_registry.R` | Every calculator has a registry entry, every input has an explanation, every supported year has text | Stage 2 |
| `make_sample_data.R` | Writes bulk test files, small and 50,000 rows, with known bad rows, to a temporary folder | Stage 3 |

```sh
Rscript dev/scripts/run_app.R
Rscript dev/scripts/test_app.R
sh dev/scripts/check_all.sh
```

### Agent skills

| Skill | Change | Added in |
|---|---|---|
| `maintain-app` (new) | Layout, registry, theme, the offline, no-logic and no-branding rules, how to add a screen or step | Stage 1 |
| `test-app` (new) | Which script to run when, and how to read a failure | Stage 1 |
| `add-calculator` | Add the registry entry, step text, charts and app tests | Stage 2 |
| `add-financial-year` | Add the year's explanation text and run `check_registry.R` | Stage 2 |
| `sync-function-changes` | Check the registry when an argument or output column changes | Stage 1 |
| `manage-exports-and-site` | Allow `app()` as an export and give it a `_pkgdown.yml` section | Stage 1 |
| `build-and-check` | Use `check_all.sh` | Stage 0 |
| `update-rule-data` | Run `check_registry.R` after a rate change | Stage 2 |
| `clean-repository` | Cover leftovers from app runs and screen tests | Stage 3 |

`CLAUDE.md` and `AGENTS.md` are updated with the same stage: the export rule, the `inst/app/` layout and the scripts.

## 13. 🪜 Build stages

### Stage 0: package groundwork

- [x] No silent fallbacks in `tax_payable()`
- [x] Vectorised tax
- [x] Row-level validation for both calculators, returning row, column and reason
- [x] A tax breakdown by slab, rebate, surcharge and cess, for the working and charts
- [x] `compare_regimes()`, from [calculators.md](calculators.md)
- [x] A way to list rates used, with sources (reads the rule tables and `rule_sources`)
- [x] Functions for the indicators and insights of section 8
- [x] `dev/scripts/check_all.sh`, and `build-and-check` points to it

**Done when:** the app needs no calculation of its own, with hand-computed tests.

Done for income tax, GST and HRA. `compare_regimes()` shipped as a public calculator. Calculators added since this plan was written get their row checks and overview functions in stage 7.

### Stage 1: shell and theme

- [ ] Launcher, registry, header, home cards, search, light and dark
- [ ] Theme, local fonts, rupee formatting
- [ ] Scripts and skills marked "Stage 1" in section 12, with `CLAUDE.md` and `AGENTS.md`

**Done when:** `EasyCalculator::app()` starts offline, shows both calculators, passes `smoke_app.R`, and its theme has been checked by eye in light and dark.

### Stage 2: single wizards

- [ ] Wizard module; income tax and GST steps and explanations
- [ ] Result page with working, "what if" and charts
- [ ] `check_registry.R` and the "Stage 2" skill updates

**Done when:** wizard figures equal the function output in tests, and every input has an explanation.

### Stage 3: bulk

- [ ] Template, upload, match, check, run, download
- [ ] `make_sample_data.R` and the "Stage 3" skill update

**Done when:** a 50,000 row file with some bad rows runs, and every bad row is listed.

### Stage 4: overview

- [ ] Filters, indicators, charts, insights, drill down

**Done when:** indicators match hand totals on a sample file, with and without filters.

### Stage 5: projects and background jobs

- [ ] Save, open, share, copy, rerun, compare; background runs

**Done when:** two jobs run at once and a saved job reopens after a restart.

### Stage 6: polish and reports

- [ ] Rules and rates page, HTML report, keyboard and contrast pass, user guide, README and `NEWS.md`

Later, not in this plan: Excel and PDF reports. The Excel report starts from the salary sheet layout in section 10.

### Stage 7: each new calculator

- [ ] Registry entry, step text, charts, indicators and tests, following `add-calculator`

## 14. ⚠️ Risks

| Risk | Answer |
|---|---|
| Explanations go out of date after a Budget | Keep text by year and test that each supported year has it |
| Users read estimates as advice | State limits on every result |
| Salary data left on disk or passed on | Uploads are deleted once read; saving is only on request; a warning on saved projects |
| Heavy dependencies | Everything for the app is optional |
| The app makes the package hard to maintain | Scripts and skills from section 12 are built with each stage, not afterwards |
| CRAN rules on writing files and example run time | Write only to a chosen folder; launch only in interactive sessions |
| Scope grows before anything ships | Stages 1 to 3 with two calculators are the first release |
