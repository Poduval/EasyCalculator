# File index

Every tracked file (and notable untracked ones) in the repo. Keep up to date.

The repo follows the standard R package layout. Anything that is not part of the package goes in `dev/`.

## Root
| File | Purpose |
|---|---|
| `DESCRIPTION` | Package metadata (EasyCalculator 0.0.1, deps R >= 4.1.0, roxygen 7.3.2). License GPL (>= 2); Imports plyr/stats/utils; Suggests testthat (3e); URL/BugReports set. |
| `NAMESPACE` | Roxygen-generated: S3 methods (`print.ITR`, `tax_payable.*`), export (`tax_payable` only), `import(plyr)`, stats imports. |
| `EasyCalculator.Rproj` | RStudio project file (build-ignored). |
| `.Rbuildignore` | Excludes Rproj, `.Rproj.user`, `.github`, `LICENSE.md`, `dev`, `.claude`, `AGENTS.md`, `CLAUDE.md`, `_pkgdown.yml`, `pkgdown`, `pkgdown-site`, `air.toml`. |
| `.gitignore` | Ignores `.Rproj.user`, `.Rhistory`, `.RData`, `.Ruserdata`, `.DS_Store`. |
| `README.md` | Short overview, install via `devtools::install_github("Poduval/EasyCalculator")`, calculators overview table, usage guide, tax slab tables, roadmap, "under review" notice. |
| `LICENSE.md` | GPL licence text. |
| `NEWS.md` | Changelog: 0.0.1 initial release + backlog (GST, loan scheduler, summary/plot methods, vignettes, shiny app). |
| `_pkgdown.yml` | pkgdown site configuration (output `pkgdown-site/`, untracked). |
| `air.toml` | Formatter config (`dev/backlog` excluded). |
| `.DS_Store` | macOS junk; always ignore (never stage). |
| `CLAUDE.md` / `AGENTS.md` | Agent instructions (this guidance set). |

## R/
| File | Purpose |
|---|---|
| `R/EasyCalculator-package.R` | Package-level roxygen (`"_PACKAGE"`): overview of all calculators; generates `man/EasyCalculator-package.Rd`. Update when a calculator is added. |
| `R/tax_calculator.R` | Entire package code: `globalVariables`, `options(scipen)`, generic `tax_payable`, methods `.default` and `.data.frame` (engine), helper `make_slab_adjustments`, `print.ITR`, and datasets `data.taxrebate`, `data.rebate_on_investments`, `data.taxrebate_under87A`, `data.taxslabs` (FY 2024, old + new regime). Trailing `if (FALSE)` block is scratch code. |

## man/ (generated — do not edit)
| File | Purpose |
|---|---|
| `man/EasyCalculator-package.Rd` | Package overview help page (`?EasyCalculator`). |
| `man/tax_payable.Rd` | Docs for the generic and its two methods. |
| `man/make_slab_adjustments.Rd` | Docs for the slab helper (internal, hidden from pkgdown). |
| `man/print.ITR.Rd` | Docs for the print method. |
| `man/data.taxrebate.Rd` | Docs for the standard deduction table (also covers `taxrebate_under87A` alias). |
| `man/data.rebate_on_investments.Rd` | Docs for investment deduction limits table. |
| `man/data.taxslabs.Rd` | Docs for slab table. |
| `man/figures/logo.png` | Logo shown in README. |

## tests/
| File | Purpose |
|---|---|
| `tests/testthat.R` | testthat runner. |
| `tests/testthat/test-make_slab_adjustments.R` | Unit tests for the slab helper (bounded/unbounded, vectorised). |
| `tests/testthat/test-tax_payable.R` | Hand-computed FY 2024 cases (new/old regime, 87A, 80C cap, validation). Also covers the 4% cess and `print.ITR`. |

## pkgdown/
| File | Purpose |
|---|---|
| `pkgdown/favicon/` | Favicons for the pkgdown site. |

## .github/
| File | Purpose |
|---|---|
| `.github/.gitignore` | Ignores rendered html. |
| `.github/workflows/check-standard.yaml` | R-CMD-check on macOS/Windows/Ubuntu (devel, release, oldrel). |
| `.github/workflows/test-coverage.yaml` | Coverage via covr. |
| `.github/workflows/pkgdown.yaml` | Builds/deploys pkgdown site. |

## .claude/skills/
| Skill | Purpose |
|---|---|
| `add-financial-year` | Procedure to add a new FY's tax data. |
| `add-calculator` | Procedure to add a new calculator function. |
| `build-and-check` | document → check → build → install. |
| `verify-tax-calc` | Hand-check recipe for `tax_payable()`. |
| `sync-function-changes` | Checklist to propagate R function changes to man, NAMESPACE, tests, pkgdown, README, NEWS, docs. |
| `manage-exports-and-site` | Export policy and pkgdown index upkeep. |
| `commit-changes` | Group changes into logical commits; no AI attribution. |
| `.claude/settings.json` | Disables default commit/PR attribution (no Co-Authored-By). |

## dev/ (build-ignored; not part of the package)
| File | Purpose |
|---|---|
| `dev/_make_package.R` | Maintainer scaffold script: usethis setup, build-ignore, GitHub actions, document/check/build/install, plus a commented demo block of usage examples. Not for wholesale execution. |
| `dev/FILE_INDEX.md` | This index. |
| `dev/INDIAN_TAX_BACKGROUND.md` | Short research note: Indian tax rules the package implements, with source links and known gaps. |
| `dev/docs/README.md` | Index of the calculator concept notes; source labels and shared conventions. |
| `dev/docs/income-tax.md` | Income tax rules, worked examples, and how `tax_payable()` differs. |
| `dev/docs/gst.md` | GST concepts and a suggested design for `gst_calculator()`. |
| `dev/docs/loan.md` | EMI and amortisation concepts and a suggested design for `loan_schedular()`. |
| `dev/docs/future-calculators.md` | Proposals for further calculators. |
| `dev/logo.png` | Package hex logo source (used by `use_logo` to make `man/figures/logo.png`). |
| `dev/backlog/data.xlsx` | Early tax data spreadsheet (2023). |
| `dev/backlog/logo_picture_indian_coin_back.png` | Source coin image for the logo. |
| `dev/backlog/new_vs_old_tax_regime_12L.png`, `..._24L.png` | Charts comparing regimes at 12L / 24L income. |
| `dev/backlog/openxlsx_4.2.5.2.tar` | Vendored openxlsx tarball (7 MB; unrelated to package code). |
| `dev/backlog/process_flow.drawio` | Draw.io diagram of the calculation flow. |
| `dev/backlog/sticker.R` | hexSticker script generating `logo.png` (run from `dev/`). |
| `dev/developments/New Comparison between Old and New Regime self analyse_without formula.xlsx` | Personal old-vs-new regime comparison workbook (2024); useful reference for expected values. |
| `dev/release/EasyCalculator_0.0.1.tar.gz` | Built source tarball of 0.0.1. |
