# EasyCalculator

![EasyCalculator hex sticker: a calculator with a rupee
sign](reference/figures/logo.png)

### 🇮🇳 Simple, transparent financial calculators for India — built in R

Money maths made easy. Work out **income tax**, **HRA**, **GST**,
**loans** and **investments**. One line of R works for one person or for
hundreds.

[![Documentation
site](https://img.shields.io/badge/docs-pkgdown-blue?logo=readthedocs&logoColor=white)](https://poduval.github.io/EasyCalculator/)
[![R-CMD-check](https://github.com/Poduval/EasyCalculator/actions/workflows/check-standard.yaml/badge.svg)](https://github.com/Poduval/EasyCalculator/actions/workflows/check-standard.yaml)
![Version
0.0.1](https://img.shields.io/badge/version-0.0.1-blue?logo=semanticweb&logoColor=white)![R
\>=
4.1.0](https://img.shields.io/badge/R-%E2%89%A5%204.1.0-276DC3?logo=r&logoColor=white)![License
GPL (\>=
2)](https://img.shields.io/badge/license-GPL%20%28%E2%89%A5%202%29-green?logo=gnu&logoColor=white)![Status:
early
development](https://img.shields.io/badge/status-early%20development-orange)![PRs
welcome](https://img.shields.io/badge/PRs-welcome-brightgreen)

> \[!WARNING\] **🚧 Work in progress.** EasyCalculator is still being
> reviewed and improved. Some results may not match the official rules
> yet. Sorry for any trouble 🙏 If you spot a problem, please [open an
> issue](https://github.com/Poduval/EasyCalculator/issues).

## 📑 Table of contents

- [✨ Why EasyCalculator?](#id_-why-easycalculator)
- [🧰 Calculators](#id_-calculators)
- [📦 Installation](#id_-installation)
- [🚀 Quick start](#id_-quick-start)
- [📊 Summary and charts](#id_-summary-and-charts)
- [🧮 Tax calculator](#id_-tax-calculator)
  - [📥 What you give](#id_-what-you-give)
  - [📤 What you get back](#id_-what-you-get-back)
  - [🔄 How it works](#id_-how-it-works)
  - [📊 New or old regime?](#id_-new-or-old-regime)
  - [📈 Tax slabs](#id_-tax-slabs)
  - [🔖 Deduction limits](#id_-deduction-limits)
- [⚖️ Compare regimes and HRA](#id_%EF%B8%8F-compare-regimes-and-hra)
- [🏦 Loans, property, filing and
  savings](#id_-loans-property-filing-and-savings)
- [🧾 GST calculator](#id_-gst-calculator)
  - [📥 What you give](#id_-what-you-give-1)
  - [📤 What you get back](#id_-what-you-get-back-1)
  - [🔄 How it works](#id_-how-it-works-1)
  - [📊 GST rates](#id_-gst-rates)
- [🧭 Roadmap](#id_-roadmap)
- [🔔 Good to know](#id_-good-to-know)
- [📚 Learn more](#id_-learn-more)
- [🤝 Contributing](#id_-contributing)
- [📄 License](#id_-license)

------------------------------------------------------------------------

## ✨ Why EasyCalculator?

|  | Feature | What it means for you |
|----|----|----|
| 🧰 | **One package, many calculators** | They all work in the same way. |
| ⚡ | **One line of code** | `tax_payable(1150000)` and you are done. |
| 👥 | **Many people at once** | Give it a table of people, get one table back. |
| 📊 | **Rules kept in tables** | Rates and limits are easy to check and update. |
| 🔍 | **Shows the working** | You see each step, not only the final number. |

------------------------------------------------------------------------

## 🧰 Calculators

| Calculator | Function | Status |
|----|----|:--:|
| 🧮 Income tax (old vs new regime) | [`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md) | ✅ Available |
| 🧾 GST | [`gst_calculator()`](https://poduval.github.io/EasyCalculator/reference/gst_calculator.md) | ✅ Available |
| ⚖️ Old vs new regime comparison | [`compare_regimes()`](https://poduval.github.io/EasyCalculator/reference/compare_regimes.md) | ✅ Available |
| 🏠 HRA exemption | [`hra_exemption()`](https://poduval.github.io/EasyCalculator/reference/hra_exemption.md) | ✅ Available |
| 🏦 Loan scheduler | [`loan_schedular()`](https://poduval.github.io/EasyCalculator/reference/loan_schedular.md) | ✅ Available |
| 🏘️ House property income | [`house_property_income()`](https://poduval.github.io/EasyCalculator/reference/house_property_income.md) | ✅ Available |
| ⏰ Late filing cost | [`late_filing_cost()`](https://poduval.github.io/EasyCalculator/reference/late_filing_cost.md) | ✅ Available |
| 🏅 Gratuity | [`gratuity_payable()`](https://poduval.github.io/EasyCalculator/reference/gratuity_payable.md) | ✅ Available |
| ➗ Interest | [`interest_value()`](https://poduval.github.io/EasyCalculator/reference/interest_value.md) | ✅ Available |
| 💰 One-time investment | [`lumpsum_value()`](https://poduval.github.io/EasyCalculator/reference/lumpsum_value.md) | ✅ Available |
| 📈 Monthly investment | [`sip_value()`](https://poduval.github.io/EasyCalculator/reference/sip_value.md) | ✅ Available |
| 📊 Growth rate | [`cagr()`](https://poduval.github.io/EasyCalculator/reference/cagr.md) | ✅ Available |

Each calculator is explained on the [reference
page](https://poduval.github.io/EasyCalculator/reference/index.html) of
the package website.

------------------------------------------------------------------------

## 📦 Installation

``` r

# install.packages("devtools")
devtools::install_github("Poduval/EasyCalculator")
```

``` r

library(EasyCalculator)
```

> 💡 Requires **R ≥ 4.1.0** and the
> [`plyr`](https://CRAN.R-project.org/package=plyr) package.

------------------------------------------------------------------------

## 🚀 Quick start

These examples use the income tax calculator, where amounts are in
rupees (₹) per year. For GST examples, see the [GST
calculator](#id_-gst-calculator).

### 👤 A single taxpayer

``` r

# New regime (default), FY 2026-27 (default)
tax_payable(1150000)

# Old regime
tax_payable(1150000, tax_regime = "old")
```

### 👥 Many taxpayers at once

``` r

people <- data.frame(
  id            = c(1, 2, 3),
  annual_income = c(1400000, 2000000, 3000000)
)

tax_payable(people)
```

### 💼 With investments (old regime)

``` r

person <- data.frame(
  id            = 1,
  annual_income = 1500000,
  tax_regime    = "old",
  declared_NPS  = 50000,
  declared_80C  = 150000,
  declared_80D  = 25000
)

tax_payable(person)
```

------------------------------------------------------------------------

## 📊 Summary and charts

Every result works with [`print()`](https://rdrr.io/r/base/print.html),
[`summary()`](https://rdrr.io/r/base/summary.html) and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html).

``` r

result <- tax_payable(c(800000, 1500000, 3000000))
summary(result)  # totals for each financial year and regime
plot(result)     # tax and income after tax

bills <- gst_calculator(c(10000, 1000), rate = c(18, 5))
summary(bills)   # totals for each supply type and rate
plot(bills)      # taxable value and GST
```

------------------------------------------------------------------------

## 🧮 Tax calculator

[`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)
works out Indian income tax under the **Old** and **New** regimes. A
**regime** is simply a set of tax rules, and you can choose either one.

### 📥 What you give

| Column | Needed? | What it is |
|----|:--:|----|
| `id` | ✅ | A number or name for each person, with no repeats |
| `annual_income` | ✅ | Total yearly income (₹) |
| `financial_year` | ➖ | Year the financial year starts: `2023` to `2026` (default) |
| `tax_regime` | ➖ | `"new"` (default) or `"old"` |
| `declared_NPS` `declared_80C` `declared_80D` `declared_24B` `declared_80TTA` | ➖ | Your investments and expenses that save tax (old regime only) |
| `declared_80CCD2` `basic_da` `employer_type` | ➖ | Employer NPS contribution (both regimes) |
| `exempt_HRA` | ➖ | Exempt HRA (old regime only) |
| `age` `declared_80TTB` | ➖ | Age in the year (under 60 if not given); deposit interest from 60 |

### 📤 What you get back

A table with a short, readable print-out. The full details are in these
columns:

| Column                        | What it means                               |
|-------------------------------|---------------------------------------------|
| 💰 `annual_income`            | The income you gave                         |
| 🧾 `taxable_amount`           | Income that is actually taxed               |
| 📉 `rebate_under_investments` | Investment deductions allowed, after limits |
| 🧮 `tax_from_income_slab`     | Tax worked out from the slabs               |
| 🎁 `rebate_under_87A`         | Tax waived under Section 87A                |
| 🏔️ `surcharge`                | Extra tax (₹) on income above ₹50 lakh      |
| 🏛️ `tax_surcharge`            | The 4% cess rate (an extra charge on tax)   |
| ✅ `tax_value`                | **The tax you pay**                         |

### 🔄 How it works

``` mermaid
flowchart LR
    A["👤 Income &<br/>declarations"] --> B["🧾 Standard<br/>deduction"]
    B --> C["💼 Investment deductions<br/>(capped, old regime)"]
    C --> D["📊 Slab tax"]
    D --> E["🎁 Section 87A<br/>rebate"]
    E --> F["🏛️ Surcharge<br/>+ 4% cess"]
    F --> G["✅ Tax payable"]

    classDef input fill:#E3F2FD,stroke:#1E88E5,color:#0D47A1;
    classDef step fill:#FFF8E1,stroke:#FB8C00,color:#E65100;
    classDef out fill:#E8F5E9,stroke:#43A047,color:#1B5E20;
    class A input;
    class B,C,D,E,F step;
    class G out;
```

| Word                   | Simple meaning                                     |
|------------------------|----------------------------------------------------|
| **Standard deduction** | A fixed amount taken off your income before tax    |
| **Slab**               | A band of income with its own tax rate             |
| **87A rebate**         | Tax waived if your taxable income is under a limit |
| **Surcharge**          | Extra tax when taxable income is above ₹50 lakh    |
| **Cess**               | An extra 4% charged on the tax and surcharge       |

**🔧 For developers:** this is how the code fits together. New
calculators follow the same pattern.

``` mermaid
flowchart TB
    G["tax_payable(x, ...)<br/><i>S3 generic</i>"] --> N["tax_payable.default<br/><i>numeric vector</i>"]
    G --> DF["tax_payable.data.frame<br/><i>the engine</i>"]
    N -->|builds a data frame| DF
    DF --> T[("📚 rule tables<br/>slabs · rebates · limits")]
    DF --> P["print.ITR<br/><i>friendly summary</i>"]
```

> 🧠 **Rules are data, not code.** Slabs, rebates and limits sit in
> tables, listed by regime and the dates they apply to. A new Budget
> mostly means adding new rows.

### 📊 New or old regime?

![Line chart of tax by income for FY 2026-27. The old regime with no
investments costs more than the new regime at higher
incomes.](reference/figures/regime-comparison.png)

This chart assumes **no investments** under the old regime. Your
investments lower the old regime tax, so check both with your own
numbers:

| Yearly income (₹) | New regime tax (₹) | Old regime tax, no investments (₹) |
|------------------:|-------------------:|-----------------------------------:|
|          8,00,000 |                  0 |                             65,000 |
|         12,00,000 |                  0 |                           1,63,800 |
|         15,00,000 |             97,500 |                           2,57,400 |
|         20,00,000 |           1,92,400 |                           4,13,400 |
|         30,00,000 |           4,75,800 |                           7,25,400 |

### 📈 Tax slabs

Each rate applies only to the income inside its band. `2026` means FY
2026-27 (April 2026 to March 2027).

**New regime**

| Rate | `2023` | `2024` | `2025`, `2026` |
|---:|----|----|----|
| 0% | up to 3,00,000 | up to 3,00,000 | up to 4,00,000 |
| 5% | 3–6 lakh | 3–7 lakh | 4–8 lakh |
| 10% | 6–9 lakh | 7–10 lakh | 8–12 lakh |
| 15% | 9–12 lakh | 10–12 lakh | 12–16 lakh |
| 20% | 12–15 lakh | 12–15 lakh | 16–20 lakh |
| 25% | none | none | 20–24 lakh |
| 30% | above 15 lakh | above 15 lakh | above 24 lakh |
| Standard deduction | 50,000 | 75,000 | 75,000 |
| 87A rebate (taxable income limit) | 25,000 (7 lakh) | 25,000 (7 lakh) | 60,000 (12 lakh) |

**Old regime** (below 60 years, unchanged from `2023` to `2026`; seniors
have higher nil slabs)

| Income (₹)           | Rate |
|----------------------|-----:|
| 0 – 2,50,000         |   0% |
| 2,50,000 – 5,00,000  |   5% |
| 5,00,000 – 10,00,000 |  20% |
| Above 10,00,000      |  30% |

Standard deduction ₹50,000; 87A rebate up to ₹12,500 for taxable income
up to ₹5 lakh.

### 🔖 Deduction limits

These apply to the **old regime** only.

|   Section    | Covers                   | Limit (₹) |
|:------------:|--------------------------|----------:|
|  🏦 **NPS**  | National Pension Scheme  |    50,000 |
|  🛡️ **80C**  | Tax-saving investments   |  1,50,000 |
|  ⚕️ **80D**  | Medical insurance        |  1,00,000 |
|  🏠 **24B**  | Home-loan interest       |  2,00,000 |
| 💳 **80TTA** | Savings-account interest |    10,000 |

------------------------------------------------------------------------

## ⚖️ Compare regimes and HRA

``` r

# which regime is cheaper, and the deductions at which the old one catches up
compare_regimes(1500000)

# HRA exemption (old regime), amounts for the whole year
rent <- hra_exemption(600000, hra_received = 300000, rent_paid = 360000, city = "Pune")

# use it in the comparison, with employer NPS
compare_regimes(data.frame(
  id              = 1,
  annual_income   = 1500000,
  declared_80C    = 150000,
  declared_80CCD2 = 80000,
  basic_da        = 600000,
  exempt_HRA      = rent$exempt_HRA
))
```

`basic_da` is basic salary plus dearness allowance.
`employer_type = "government"` raises the old regime employer NPS cap.
See the [HRA
note](https://github.com/Poduval/EasyCalculator/blob/main/dev/docs/hra.md).

------------------------------------------------------------------------

## 🏦 Loans, property, filing and savings

``` r

loan <- loan_schedular(1000000, annual_rate = 9, months = 60, start_date = "2026-05-05")
schedule(loan, by = "year")  # interest for each financial year

house_property_income(360000, municipal_tax = 20000, loan_interest = 500000, tax_regime = "old")
late_filing_cost(1200000, tax_unpaid = 20000, filing_date = "2026-09-15", financial_year = 2025)
gratuity_payable(50000, years = 7)

interest_value(100000, rate = 10, years = 3, type = "compound")
lumpsum_value(100000, rate = 12, years = 5)
sip_value(10000, rate = 12, years = 10)
cagr(100000, end_value = 200000, years = 5)

# senior citizens: give the age
tax_payable(1000000, tax_regime = "old", age = 65)
```

The rules and what is left out are in the [concept
notes](https://github.com/Poduval/EasyCalculator/blob/main/dev/docs/README.md).

------------------------------------------------------------------------

## 🧾 GST calculator

[`gst_calculator()`](https://poduval.github.io/EasyCalculator/reference/gst_calculator.md)
adds GST to a price, or takes it out of a price that already includes
it. You give the rate, because the legal rate depends on the HSN or SAC
code of the item.

``` r

# Add 18% within a state: CGST 900 + SGST 900, total 11800
gst_calculator(10000, rate = 18)

# Price already includes GST, sale between states
gst_calculator(11800, rate = 18, inclusive = TRUE, supply_type = "inter")

# Many bills at once
bills <- data.frame(id = 1:2, amount = c(10000, 1000), rate = c(18, 5))
gst_calculator(bills)
```

### 📥 What you give

For single values, pass the amounts first and then the rest by name. For
many bills, give a table with these columns (`amount` is the first
argument for single values).

| Input | Needed? | Default | What it is |
|----|:--:|----|----|
| `id` | ✅ (table only) |  | A number or name for each bill |
| `amount` | ✅ |  | Price in rupees, zero or more |
| `rate` | ✅ |  | GST rate in percent (`18` means 18%) |
| `inclusive` | ➖ | `FALSE` | Does the price already include GST? |
| `supply_type` | ➖ | `"intra"` | `"intra"` (within a state) or `"inter"` (between states, and imports) |
| `invoice_date` | ➖ | today | A `Date` or `"YYYY-MM-DD"` |

`round_tax = TRUE` rounds each tax to the nearest rupee, with 50 paise
going up. It is an argument of the function, not a table column. For a
price that includes GST, the rounded total can differ slightly from the
price you gave.

### 📤 What you get back

A table with a short print-out (`id`, `rate`, `taxable_value`, `cgst`,
`sgst`, `igst`, `total`). It also holds your inputs and these columns:

| Column | What it means |
|----|----|
| 🧾 `taxable_value` | Price before GST |
| 🏛️ `cgst` | Central GST (sales within a state) |
| 🏠 `sgst` | State GST; read it as UTGST in a Union Territory without a legislature |
| 🚚 `igst` | Integrated GST (sales between states, and imports) |
| 🧮 `gst_value` | Total GST |
| ✅ `total` | **Price including GST** |

### 🔄 How it works

``` mermaid
flowchart LR
    A["🧾 Amount<br/>and rate"] --> B{"💰 GST already<br/>included?"}
    B -->|No| C["➕ Add GST"]
    B -->|Yes| D["➗ Extract GST"]
    C --> E{"📍 Same state?"}
    D --> E
    E -->|Yes| F["CGST + SGST<br/>half each"]
    E -->|No| G["IGST<br/>full rate"]

    classDef input fill:#E3F2FD,stroke:#1E88E5,color:#0D47A1;
    classDef step fill:#FFF8E1,stroke:#FB8C00,color:#E65100;
    classDef out fill:#E8F5E9,stroke:#43A047,color:#1B5E20;
    class A input;
    class B,C,D,E step;
    class F,G out;
```

| Direction | Formula (`r` is the rate, 18% = 0.18) |
|----|----|
| Add GST to a price | GST = price × `r` |
| Extract GST from a price that includes it | price before GST = price ÷ (1 + `r`) |

### 📊 GST rates

You give the rate. The package only checks it against the rates in force
on `invoice_date`. A rate that is not on that list is still used, with a
warning.

| Rate | In force | Note |
|---:|----|----|
| 0% | from 1 July 2017 | Nil or exempt |
| 0.25% | from 1 July 2017 | Rough diamonds |
| 3% | from 1 July 2017 | Gold and jewellery |
| 5% | from 1 July 2017 | Merit rate |
| 12% | 1 July 2017 to 21 September 2025 | Replaced by GST 2.0 |
| 18% | from 1 July 2017 | Standard rate |
| 28% | 1 July 2017 to 31 January 2026 | Only tobacco and pan masala after 21 September 2025 |
| 40% | from 22 September 2025 | De-merit rate |

The legal rate depends on the HSN (goods) or SAC (services) code of the
item. The [GST concept
note](https://github.com/Poduval/EasyCalculator/blob/main/dev/docs/gst.md)
has examples and sources.

------------------------------------------------------------------------

## 🧭 Roadmap

``` mermaid
timeline
    title EasyCalculator journey
    section Done
        v0.0.1 : 🧮 Income tax calculator : 🧾 GST calculator : 📊 Summary and charts
    section Planned
        Calculators : 🧮 Advance tax : 📉 Capital gains
        Insights : 📘 Guides and cheat sheet
        Apps : 💻 Shiny web app : 🔗 Links to official rules
```

🧮 Income tax calculator,
[`tax_payable()`](https://poduval.github.io/EasyCalculator/reference/tax_payable.md)

📅 Rules for FY 2023-24 to FY 2026-27

🧾 GST calculator,
[`gst_calculator()`](https://poduval.github.io/EasyCalculator/reference/gst_calculator.md)

⚖️ Regime comparison and 🏠 HRA exemption

🏦 Loan, house property, late filing, gratuity, interest and investment
calculators

🧮 Advance tax and 📉 capital gains

📊 [`summary()`](https://rdrr.io/r/base/summary.html) and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods

📘 Vignettes (guides with examples) and a cheat sheet

💻 Shiny web app inside the package

More calculators are being considered, such as advance tax, capital
gains and retirement. See the [full calculator to-do
list](https://github.com/Poduval/EasyCalculator/blob/main/dev/todos/calculators.md).

------------------------------------------------------------------------

## 🔔 Good to know

- 📅 Rules cover **FY 2023-24 to FY 2026-27**. An unsupported year or
  regime is an error.
- 🧓 **Not covered yet:** income taxed at special rates (such as capital
  gains).
- 🧾 **GST not covered yet:** HSN or SAC rate lookup, compensation cess,
  input tax credit, composition scheme and returns.
- 🧑‍⚖️ Results are estimates for learning. They are **not** professional
  tax advice. Please check the Income Tax Department and GST (CBIC)
  rules or ask a tax expert.

------------------------------------------------------------------------

## 📚 Learn more

| I want to… | Read this |
|----|----|
| 🧾 Understand the tax rules used here | [Income tax notes](https://github.com/Poduval/EasyCalculator/blob/main/dev/docs/income-tax.md) |
| 🧾 Understand the GST rules used here | [GST concept note](https://github.com/Poduval/EasyCalculator/blob/main/dev/docs/gst.md) |
| 💡 Read the idea behind each calculator | [Concept notes](https://github.com/Poduval/EasyCalculator/blob/main/dev/docs/README.md) |
| 🆕 See what changed | [Change log](https://github.com/Poduval/EasyCalculator/blob/main/NEWS.md) |

------------------------------------------------------------------------

## 🤝 Contributing

Ideas, bug reports and code are all welcome! 🙌

1.  🍴 Fork the repo and create a feature branch
2.  🛠️ Make your change (edit roxygen comments in `R/`, then run
    `devtools::document()`)
3.  ✅ Run `devtools::check()`
4.  📬 Open a pull request

------------------------------------------------------------------------

## 📄 License

Released under the **GPL (version 2 or later)** license. See
[LICENSE.md](https://poduval.github.io/EasyCalculator/LICENSE.md).

Made with ❤️ in R by [Rakesh Poduval](https://github.com/Poduval)

⭐ If you find this useful, please consider starring the repository!
