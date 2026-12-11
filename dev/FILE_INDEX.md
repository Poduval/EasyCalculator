# 🗂️ File index

Every tracked file (and notable untracked ones) in the repo. Keep up to date.

The repo follows the standard R package layout. Anything that is not part of the package goes in `dev/`.

**📑 Contents:** [Map](#-map) · [Root](#-root) · [R](#-r) · [man](#-man-generated--do-not-edit) · [tests](#-tests) · [pkgdown](#-pkgdown) · [.github](#-github) · [skills](#-claudeskills) · [dev](#-dev-build-ignored-not-part-of-the-package)

## 🧭 Map

```mermaid
flowchart LR
    repo["📦 EasyCalculator"] --> R["🧮 R/<br/>the code"]
    repo --> man["📖 man/<br/>help pages"]
    repo --> tests["🧪 tests/"]
    repo --> dev["🔧 dev/<br/>notes and scripts"]
    R -->|roxygen| man
    tests -->|check| R
    dev -->|make_figures.R draws the chart| man
    man --> web["🌐 website"]
```

## 🌳 Root
| File | Purpose |
|---|---|
| `DESCRIPTION` | Package metadata (EasyCalculator 0.0.1, deps R >= 4.1.0, roxygen2 8.1.1). License GPL (>= 2); Imports plyr/stats/utils; Suggests testthat (3e); URL/BugReports set. |
| `NAMESPACE` | Roxygen-generated: S3 methods (`print.ITR`, `print.GST`, `tax_payable.*`, `gst_calculator.*`), exports (`tax_payable`, `gst_calculator`), `import(plyr)`, stats imports. |
| `EasyCalculator.Rproj` | RStudio project file (build-ignored). |
| `.Rbuildignore` | Excludes Rproj, `.Rproj.user`, `.github`, `LICENSE.md`, `dev`, `.claude`, `AGENTS.md`, `CLAUDE.md`, `_pkgdown.yml`, `pkgdown`, `pkgdown-site`, `air.toml`, `.DS_Store`, `Rplots.pdf`. |
| `.gitignore` | Ignores `.Rproj.user`, `.Rhistory`, `.RData`, `.Ruserdata`, `.Renviron`, `.DS_Store`, `Rplots.pdf`, `pkgdown-site`, `*.Rcheck/`, root-level `*.tar.gz` and `dev/release/`. |
| `README.md` | Overview with contents, chart and diagrams, install via `devtools::install_github("Poduval/EasyCalculator")`, calculators overview table, usage guides for tax and GST, tax slab and GST rate tables, roadmap, "under review" notice. |
| `LICENSE.md` | GPL licence text. |
| `NEWS.md` | Changelog: 0.0.1 initial release + backlog (loan scheduler, summary/plot methods, vignettes, shiny app). |
| `_pkgdown.yml` | pkgdown site configuration (output `pkgdown-site/`, untracked). |
| `air.toml` | Formatter config (`dev/backlog` excluded). |
| `CLAUDE.md` / `AGENTS.md` | Agent instructions (this guidance set). |

## 🧮 R/
| File | Purpose |
|---|---|
| `R/EasyCalculator-package.R` | Package-level roxygen (`"_PACKAGE"`): overview of all calculators; generates `man/EasyCalculator-package.Rd`. Update when a calculator is added. |
| `R/gst_calculator.R` | GST calculator: generic `gst_calculator`, `.default` and `.data.frame` methods, input helpers, `print.GST` and the `data.gstrates` table. |
| `R/tax_calculator.R` | Income tax code: `globalVariables`, generic `tax_payable`, methods `.default` and `.data.frame` (engine), helpers `make_slab_adjustments` and `make_surcharge`, `print.ITR`, and datasets `data.taxrebate`, `data.rebate_on_investments`, `data.taxrebate_under87A`, `data.taxslabs`, `data.surcharge` (FY 2023-24 to 2026-27, old + new regime). |

## 📖 man/ (generated — do not edit)
| File | Purpose |
|---|---|
| `man/EasyCalculator-package.Rd` | Package overview help page (`?EasyCalculator`). |
| `man/gst_calculator.Rd` | Docs for the GST calculator and its methods. |
| `man/print.GST.Rd` | Docs for the GST print method (internal). |
| `man/data.gstrates.Rd` | Docs for the GST rate table (internal). |
| `man/tax_payable.Rd` | Docs for the generic and its two methods. |
| `man/make_slab_adjustments.Rd` | Docs for the slab helper (internal, hidden from pkgdown). |
| `man/print.ITR.Rd` | Docs for the print method. |
| `man/data.surcharge.Rd` | Docs for the surcharge table. |
| `man/make_surcharge.Rd` | Docs for the internal surcharge helper. |
| `man/data.taxrebate.Rd` | Docs for the standard deduction table (also covers `taxrebate_under87A` alias). |
| `man/data.rebate_on_investments.Rd` | Docs for investment deduction limits table. |
| `man/data.taxslabs.Rd` | Docs for slab table. |
| `man/figures/logo.png` | Hex sticker shown in the README and on the website (made by `dev/make_logo.R`). |
| `man/figures/regime-comparison.png` | Old vs new regime chart in README (made by `dev/make_figures.R`, not by roxygen). |

## 🧪 tests/
| File | Purpose |
|---|---|
| `tests/testthat.R` | testthat runner. |
| `tests/testthat/helper.R` | Shared test data builders (fixed GST date, old regime taxpayer, list of rule sets). |
| `tests/testthat/test-data-tables.R` | Shape of the `data.*` tables for every regime and year (slabs join up, surcharge rises, dates valid). |
| `tests/testthat/test-invariants.R` | Properties over many inputs: tax never falls with income, marginal relief, GST add/extract round trip. |
| `tests/testthat/test-make_slab_adjustments.R` | Unit tests for the slab helper (bounded/unbounded, vectorised). |
| `tests/testthat/test-gst_calculator.R` | Hand-computed GST cases: add/extract, intra/inter, rounding, rate dates, input errors, print. |
| `tests/testthat/test-tax_payable.R` | Hand-computed cases for FY 2023-24 to 2026-27 (new/old regime, 87A, 80C cap, validation). Also covers the 4% cess and `print.ITR`. |

## 🌐 pkgdown/
| File | Purpose |
|---|---|
| `pkgdown/favicon/` | Favicons for the pkgdown site (made by `dev/make_logo.R`). |

## 🤖 .github/
| File | Purpose |
|---|---|
| `.github/.gitignore` | Ignores rendered html. |
| `.github/workflows/check-standard.yaml` | R-CMD-check on macOS/Windows/Ubuntu (devel, release, oldrel). |
| `.github/workflows/test-coverage.yaml` | Coverage via covr. |
| `.github/workflows/pkgdown.yaml` | Builds/deploys pkgdown site. |

## 🧠 .claude/skills/
| Skill | Purpose |
|---|---|
| `add-financial-year` | Procedure to add a new FY's tax data. |
| `add-calculator` | Procedure to add a new calculator function. |
| `build-and-check` | document → check → build → install. |
| `verify-tax-calc` | Hand-check recipe for `tax_payable()`. |
| `sync-function-changes` | Checklist to propagate R function changes to man, NAMESPACE, tests, pkgdown, README, NEWS, docs. |
| `manage-exports-and-site` | Export policy and pkgdown index upkeep. |
| `clean-repository` | Find and remove junk, leftovers, caches and empty files or folders. |
| `commit-changes` | Group changes into logical commits; no AI attribution. |
| `.claude/settings.json` | Disables default commit/PR attribution (no Co-Authored-By). |

## 🔧 dev/ (build-ignored; not part of the package)
| File | Purpose |
|---|---|
| `dev/_make_package.R` | Maintainer scaffold script: usethis setup, build-ignore, GitHub actions, document/check/build/install, plus a commented demo block of usage examples. Not for wholesale execution. |
| `dev/FILE_INDEX.md` | This index. |
| `dev/TODO_CALCULATORS.md` | To-do list of calculators by phase, the rate database design and references. |
| `dev/PLAN_APP.md` | Plan for the Shiny app: screens, projects and jobs, bulk data. |
| `dev/make_figures.R` | Draws the README chart from `tax_payable()`. Re-run after tax rules change. |
| `dev/make_logo.R` | Draws the hex sticker and the favicons. |
| `dev/INDIAN_TAX_BACKGROUND.md` | Short research note: Indian tax rules the package implements, with source links and known gaps. |
| `dev/docs/README.md` | Index of the calculator concept notes; source labels and shared conventions. |
| `dev/docs/income-tax.md` | Income tax rules, worked examples, and how `tax_payable()` differs. |
| `dev/docs/gst.md` | GST concepts and the design of `gst_calculator()`. |
| `dev/docs/loan.md` | EMI and amortisation concepts and a suggested design for `loan_schedular()`. |
| `dev/docs/future-calculators.md` | Proposals for further calculators. |
| `dev/logo.png` | Large copy of the hex sticker (made by `dev/make_logo.R`). |
| `dev/backlog/data.xlsx` | Early tax data spreadsheet (2023). |
| `dev/backlog/logo_picture_indian_coin_back.png` | Coin image used by the old logo. |
| `dev/backlog/new_vs_old_tax_regime_12L.png`, `..._24L.png` | Charts comparing regimes at 12L / 24L income. |
| `dev/backlog/process_flow.drawio` | Draw.io diagram of the calculation flow. |
| `dev/backlog/sticker.R` | Old hexSticker script for the coin logo (replaced by `dev/make_logo.R`). |
| `dev/developments/New Comparison between Old and New Regime self analyse_without formula.xlsx` | Personal old-vs-new regime comparison workbook (2024); useful reference for expected values. |
