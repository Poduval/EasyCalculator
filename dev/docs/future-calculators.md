# 🌱 Other calculators that could join the package

Source labels are defined in [README.md](README.md). These are ideas only; none is in the backlog yet.

## 📑 Contents

1. [Suggested order](#1--suggested-order)
2. [The ideas explained](#2--the-ideas-explained)
3. [Design notes](#3--design-notes)
4. [Sources](#4--sources)

## 1. 🧭 Suggested order

```mermaid
flowchart LR
    A["🥇 First<br/>EMI, regime comparison,<br/>SIP, FD and RD"] --> B["🥈 Next<br/>HRA, gratuity,<br/>savings schemes, retirement"]
    B --> C["🥉 Later<br/>capital gains, salary,<br/>EPF and NPS, GST interest"]
```

| Priority | Calculator | Why | Data upkeep |
|---|---|---|---|
| 1 | EMI and loan eligibility | Falls out of the loan scheduler | None |
| 1 | Old vs new regime comparison and break-even | Reuses `tax_payable()` | With tax data |
| 1 | SIP, lump sum, step-up SIP, goal planning | Pure maths | None |
| 1 | FD and RD maturity | Pure maths; user supplies the rate | None |
| 2 | HRA exemption | Feeds the tax calculator | Low |
| 2 | Gratuity | One formula | Low |
| 2 | PPF, SSY, SCSS, NSC | Popular savings schemes | Rates reviewed quarterly |
| 2 | Retirement corpus and inflation | Pure maths | None |
| 3 | Capital gains | Needed for realistic tax, many rules | High |
| 3 | Take-home salary, TDS, advance tax and interest | Builds on tax and EPF | High |
| 3 | EPF and NPS corpus | Depends on rates and contribution rules | Medium |
| 3 | GST interest and late fee | Extends the GST calculator | Medium |

## 2. 💡 The ideas explained

### 📈 Investment growth

With monthly rate `i` and `n` months:

```
lump sum        FV = P * (1 + r)^t
SIP (start of month)  FV = A * ((1 + i)^n - 1) / i * (1 + i)
FD (quarterly)  FV = P * (1 + r/4)^(4t)
inflation       future_cost = cost * (1 + inflation)^t
```

Take the return as an input and label results as illustrations, not promises.

### 🏠 HRA exemption (old regime)

Least of: HRA received; rent − 10% of salary; 50% (metro) or 40% of salary. See [income-tax.md](income-tax.md#8--what-the-package-leaves-out).

### 🏅 Gratuity

`15 / 26 * last drawn monthly wages * completed years of service`

The Code on Social Security, 2020 replaced the 1972 Gratuity Act from 21 November 2025. Eligibility is generally 5 years, with exceptions including fixed-term employment; the ceiling is ₹20 lakh (**Secondary**). Example: wages ₹50,000 and 7 years give ₹2,01,923.

### 👵 EPF

Employee and employer each contribute 12% of wages (**Official**). The wage ceiling rose from ₹15,000 to **₹25,000 a month on 17 September 2026** (**Official**, gazette S.O. 5109(E)). Part of the employer share goes to the pension scheme (8.33%, with 3.67% to EPF, **Unverified**). Look up the current EPF interest rate before building this.

### 🐷 Small savings rates, October to December 2026 (**Secondary**)

| Scheme | Rate |
|---|---|
| Sukanya Samriddhi (SSY) | 8.2% |
| Senior Citizens Savings (SCSS) | 8.2% |
| National Savings Certificate (NSC) | 7.7% |
| Kisan Vikas Patra | 7.5% |
| Post Office Monthly Income | 7.4% |
| Public Provident Fund (PPF) | 7.1% |

PPF accepts ₹500 to ₹1.5L a year for 15 years, with monthly interest on the lowest balance between the 5th and month end (**Unverified**).

## 3. 🔧 Design notes

- Name functions consistently, for example `sip_value()`, `gratuity_payable()`, `hra_exemption()`.
- Build shared compounding and EMI helpers once, as internal functions.
- Prefer calculators with no changing data first; each rate table is a maintenance commitment.

## 4. 🔗 Sources

**Official**
- [EPFO wage ceiling circular, September 2026](https://www.epfo.gov.in/notices/wage-ceiling-circular-28-09-2026/) and [PDF with the gazette notification](https://pmvbry-cdn.epfindia.gov.in/wp-content/uploads/2026/09/Wage-Ceiling-Circular-28.09.2026.pdf)

**Secondary**
- [Gratuity under the labour codes (TaxGuru)](https://taxguru.in/corporate-law/gratuity-law-labour-code.html)
- [Small savings rates, October to December 2026 (Upstox)](https://upstox.com/news/personal-finance/investing/small-savings-scheme-interest-rates-for-october-december-2026-announcement-on-september-30/article-200969/)
- [Small savings rates unchanged (Outlook Money)](https://www.outlookmoney.com/retirement/pension/small-savings-rates-unchanged-ppf-at-710-per-cent-nsc-at-770-per-cent)
