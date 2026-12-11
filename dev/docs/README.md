# 💡 Calculator concept notes

What each calculator works out, the rules behind it, and where the rules come from.

**📑 Contents:** [The notes](#-the-notes) · [How the calculators fit](#-how-the-calculators-fit) · [Source labels](#-how-sources-are-labelled) · [Shared rules](#-rules-for-every-calculator)

## 📚 The notes

| Calculator | Status | Concept note |
|---|---|---|
| 🧮 Income tax, `tax_payable()` | ✅ Ready (FY 2023-24 to 2026-27) | [income-tax.md](income-tax.md) |
| 🧾 GST, `gst_calculator()` | ✅ Ready (add and extract) | [gst.md](gst.md) |
| ⚖️ Regime comparison, `compare_regimes()` | ✅ Ready | [compare-regimes.md](compare-regimes.md) |
| 🏠 HRA exemption, `hra_exemption()` | ✅ Ready | [hra.md](hra.md) |
| 🏦 Loan scheduler, `loan_schedular()` | ✅ Ready | [loan.md](loan.md) |
| 🏘️ House property, `house_property_income()` | ✅ Ready | [house-property.md](house-property.md) |
| ⏰ Late filing, `late_filing_cost()` | ✅ Ready | [late-filing.md](late-filing.md) |
| 🏅 Gratuity, `gratuity_payable()` | ✅ Ready | [gratuity.md](gratuity.md) |
| ➗ Interest, `interest_value()` | ✅ Ready | [interest.md](interest.md) |
| 💰 One-time investment, `lumpsum_value()` | ✅ Ready | [lumpsum.md](lumpsum.md) |
| 📈 Monthly investment, `sip_value()` | ✅ Ready | [sip.md](sip.md) |
| 📊 Growth rate, `cagr()` | ✅ Ready | [cagr.md](cagr.md) |
| 🌱 Other ideas | 💭 Ideas | [To-do list](../todos/calculators.md) |

## 🧭 How the calculators fit

```mermaid
flowchart LR
    P["📦 EasyCalculator"] --> T["🧮 Tax, HRA, house property,<br/>late filing, gratuity"]
    P --> G["🧾 GST"]
    P --> L["🏦 Loan"]
    P --> S["📈 Interest and investments"]
    L -.->|home-loan interest| T
```

## 🔖 How sources are labelled

Rules were researched on **10 December 2026**. Each figure carries one of these labels:

| Label | Meaning |
|---|---|
| 🟢 **Official** | Read on a government, regulator or GST Council page or PDF. |
| 🟡 **Secondary** | Taken from a professional or news explainer. Confirm against the Act or notification before coding it. |
| 🔴 **Unverified** | General knowledge, not checked against a source in this research. Do not code it without checking. |

The research tools could not open some official sites (PIB, incometaxindia.gov.in, India Code, labour.gov.in, NSI). That is why some items rest on secondary sources.

## 📏 Rules for every calculator

- Keep rules in data tables, listed by the period they apply to, not as `if` branches in code.
- Record the effective date and source with each rate or limit.
- Rates change by notification, often mid-year. List GST and small-savings data by effective date, not only by financial year.
- Make only the calculator function public. See the `add-calculator` skill.
- These are estimates, not tax, legal or investment advice.
