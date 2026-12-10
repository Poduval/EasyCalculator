# Income tax calculator, `tax_payable()`

Source labels are defined in [README.md](README.md). Figures are for **resident individuals**.

## 1. Concept

Income tax in India is charged at progressive slab rates: each rate applies only to the income inside its band. There are two regimes.

- **New regime:** lower rates, few deductions. Default from AY 2024-25 (**Official**).
- **Old regime:** higher rates, more deductions and exemptions.

The first band, taxed at 0%, **is** the basic exemption. It is not subtracted from income separately.

### Periods

| Term | Meaning |
|---|---|
| Financial year (FY) | 1 April to 31 March, when income is earned |
| Assessment year (AY) | The following year. FY 2025-26 is AY 2026-27 |
| Tax year | Replaces both terms from 1 April 2026 under the Income-tax Act, 2025 (**Secondary**) |

The Income-tax Act, 2025 replaces the 1961 Act from 1 April 2026 and renumbers sections (**Secondary**): 115BAC → 202, 87A → 156, 80C → 123, 80CCD → 124, 80D → 126. Income up to 31 March 2026 stays under the 1961 Act. Section numbers below are the 1961 ones.

## 2. Computation

1. Gross income.
2. Less exemptions and the standard deduction (salary).
3. Less Chapter VI-A deductions allowed in the chosen regime.
4. = Total (taxable) income.
5. Tax at slab rates, plus tax on special-rate income such as capital gains.
6. Less the Section 87A rebate, then any marginal relief.
7. Plus surcharge on high incomes, with its own marginal relief.
8. Plus 4% health and education cess on tax and surcharge (**Official**).

## 3. Slab rates

### New regime

| Rate | FY 2023-24 (**Secondary**) | FY 2024-25 (**Secondary**) | FY 2025-26 (**Official**) |
|---|---|---|---|
| Nil | up to ₹3L | up to ₹3L | up to ₹4L |
| 5% | ₹3L–6L | ₹3L–7L | ₹4L–8L |
| 10% | ₹6L–9L | ₹7L–10L | ₹8L–12L |
| 15% | ₹9L–12L | ₹10L–12L | ₹12L–16L |
| 20% | ₹12L–15L | ₹12L–15L | ₹16L–20L |
| 25% | none | none | ₹20L–24L |
| 30% | above ₹15L | above ₹15L | above ₹24L |

Budget 2026 left these slabs unchanged for tax year 2026-27 (**Secondary**).

The same new-regime slabs apply at every age. One official page ([senior citizens, AY 2026-27](https://www.incometax.gov.in/iec/foportal/help/individual/return-applicable-2)) also shows an inconsistent new-regime table for people aged 80 and over, which looks out of date.

### Old regime, FY 2025-26 (**Official**)

| Rate | Below 60 | 60 to 79 | 80 and over |
|---|---|---|---|
| Nil | up to ₹2.5L | up to ₹3L | up to ₹5L |
| 5% | ₹2.5L–5L | ₹3L–5L | none |
| 20% | ₹5L–10L | ₹5L–10L | ₹5L–10L |
| 30% | above ₹10L | above ₹10L | above ₹10L |

## 4. Standard deduction and 87A rebate

| Item | FY 2023-24 | FY 2024-25 | FY 2025-26 |
|---|---|---|---|
| Standard deduction, new | ₹50,000 | ₹75,000 | ₹75,000 |
| Standard deduction, old | ₹50,000 | ₹50,000 | ₹50,000 |
| 87A, new: maximum / income limit | ₹25,000 / ₹7L | ₹25,000 / ₹7L | ₹60,000 / ₹12L |
| 87A, old: maximum / income limit | ₹12,500 / ₹5L | ₹12,500 / ₹5L | ₹12,500 / ₹5L |

The FY 2025-26 rebate figures are **Official**. The rest are **Secondary**.

- The income limit is tested on total income, after deductions.
- **Marginal relief (new regime, Secondary):** just above the limit, slab tax cannot exceed the income above the limit. For FY 2025-26 this ends at about ₹12,70,588.
- From FY 2025-26 the rebate does not reduce tax on special-rate income such as capital gains (**Unverified**).

## 5. Surcharge (**Official**, AY 2026-27)

| Total income | Surcharge on tax |
|---|---|
| up to ₹50L | nil |
| ₹50L–1Cr | 10% |
| ₹1Cr–2Cr | 15% |
| ₹2Cr–5Cr | 25% |
| above ₹5Cr | 25% new, 37% old |

Surcharge is capped at 15% on tax from dividends and from income under sections 111A, 112 and 112A. Marginal relief applies at each threshold.

## 6. Deductions (**Official**, AY 2026-27)

| Section | What | Limit | New regime |
|---|---|---|---|
| 80C | PPF, EPF, ELSS, life premium and similar | ₹1.5L combined | No |
| 80CCD(1B) | Own additional NPS contribution | ₹50,000 | No |
| 80CCD(2) | Employer NPS contribution | % of salary: new 14%; old 10%, or 14% for government employers | Yes |
| 80D | Health insurance: self, spouse, children | ₹25,000 (₹50,000 if senior) | No |
| 80D | Health insurance: parents, additional | ₹25,000 (₹50,000 if senior) | No |
| 80D | Preventive check-up, within the limits above | ₹5,000 | No |
| 24(b) | Home-loan interest, self-occupied | ₹2L (₹30,000 for repairs) | No |
| 24(b) | Home-loan interest, let-out | No cap on interest; old regime sets off up to ₹2L of house-property loss and carries the rest forward 8 years | Interest allowed, loss not set off or carried forward |
| 80TTA | Savings interest, below 60 | ₹10,000 | No |
| 80TTB | Deposit interest, resident senior | ₹50,000 | No |

## 7. Not yet in the package

- **HRA exemption** (old regime): the least of HRA received, rent paid less 10% of salary, and 50% (metro) or 40% of salary. From FY 2026-27 the 50% cities are Delhi, Mumbai, Kolkata, Chennai, Bengaluru, Hyderabad, Pune and Ahmedabad (**Secondary**).
- **Capital gains** on transfers from 23 July 2024 (**Secondary**): listed equity short-term 20%; long-term 12.5% above ₹1.25L a year. For land or buildings bought before that date, a resident individual or HUF may choose 12.5% without indexation or 20% with it.

## 8. Worked examples

All are salaried, below 60, resident, with no special-rate income.

**FY 2025-26, new regime, gross ₹15,00,000**
Taxable = 15,00,000 − 75,000 = 14,25,000. Tax = 20,000 + 40,000 + 33,750 = 93,750. Cess 3,750. **Payable ₹97,500.**

**FY 2025-26, old regime, gross ₹15,00,000**, 80C ₹1,50,000, 80D ₹25,000, 80CCD(1B) ₹50,000
Taxable = 15,00,000 − 50,000 − 2,25,000 = 12,25,000. Tax = 12,500 + 1,00,000 + 67,500 = 1,80,000. Cess 7,200. **Payable ₹1,87,200.**

**FY 2025-26, new regime, marginal relief:** taxable ₹12,10,000
Slab tax = 61,500, but income above ₹12L is only 10,000, so tax is 10,000. Cess 400. **Payable ₹10,400.**

**FY 2023-24, new regime, gross ₹11,50,000**
Taxable = 11,00,000. Tax = 15,000 + 30,000 + 30,000 = 75,000. Cess 3,000. **Payable ₹78,000.** In the old regime with no deductions: **₹1,48,200.**

## 9. How the current code differs

The package's data is labelled `2024` and follows FY 2023-24 / AY 2024-25.

### Column name

`limit_under_basic_exmption` in the output now holds only the standard deduction. The basic exemption is applied through the 0% slab.

### Other gaps

- No marginal relief above the 87A limit. In the FY 2023-24 new regime, taxable income of ₹7,00,100 is charged ₹26,010, where relief would limit it to about ₹104.
- 80D is a single ₹1.5L cap, far above the real limits.
- No age slabs, surcharge, surcharge marginal relief, special-rate income, HRA or 80CCD(2).
- The 87A threshold and cess rate are hard-coded in the function, not held in data.
- The data frame method silently replaces an unknown year with 2024 and an unknown regime with "new".

## 10. Sources

**Official**
- [Salaried individuals, AY 2026-27](https://www.incometax.gov.in/iec/foportal/help/individual/return-applicable-1)
- [Senior and super senior citizens, AY 2026-27](https://www.incometax.gov.in/iec/foportal/help/individual/return-applicable-2)

**Secondary**
- [Budget 2026: slabs unchanged (Upstox)](https://upstox.com/news/personal-finance/tax/budget-2026-no-change-in-income-tax-slab-this-year-here-are-the-details-of-new-and-old-tax-regimes/article-188679/)
- [Changes from April 2024 (ClearTax)](https://cleartax.in/s/income-tax-changes-from-april-2024)
- [Income-tax Act 1961 to 2025 section mapping (TaxGuru)](https://taxguru.in/income-tax/income-tax-act-2025-1961-section-mapping-cheat-sheet-sections-day.html)
- [HRA 50% cities (TaxGuru)](https://taxguru.in/income-tax/hra-exemption-8-cities-qualify-50-percent-exemption-practical-guide.html)
- [Capital gains changes, Finance (No. 2) Act 2024 (Taxmann)](https://www.taxmann.com/post/blog/key-amendments-to-capital-gains-provisions-under-the-finance-no-2-act)
