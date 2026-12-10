# Calculator concept notes

What each EasyCalculator calculator computes, the rules behind it, and where those rules come from.

| Calculator | Status | Concept note |
|---|---|---|
| Income tax, `tax_payable()` | Implemented (one data year) | [income-tax.md](income-tax.md) |
| GST, `gst_calculator()` | Planned | [gst.md](gst.md) |
| Loan scheduler, `loan_schedular()` | Planned | [loan.md](loan.md) |
| Other candidates | Ideas | [future-calculators.md](future-calculators.md) |

## How sources are labelled

Rules were researched on **10 December 2026**. Each figure carries one of these labels:

| Label | Meaning |
|---|---|
| **Official** | Read on a government, regulator or GST Council page or PDF. |
| **Secondary** | Taken from a professional or news explainer. Confirm against the Act or notification before coding it. |
| **Unverified** | General knowledge, not checked against a source in this research. Do not code it without checking. |

Several official sites (PIB, incometaxindia.gov.in, India Code, labour.gov.in, NSI) could not be opened by the research tools, which is why some items rest on secondary sources.

## Conventions for every calculator

- Rules are data, keyed by the period they apply to, not branches in code.
- Record the effective date and source with each rate or limit.
- Rates change by notification, often mid-year. Key GST and small-savings data by effective date, not only by financial year.
- Only the calculator function is exported. See the `add-calculator` skill.
- These are estimates, not tax, legal or investment advice.
