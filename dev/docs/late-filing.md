# ⏰ Late filing cost, `late_filing_cost()`

| Part | Rule | Label |
|---|---|---|
| Fee (234F) | None up to ₹2,50,000 of income; ₹1,000 up to ₹5,00,000; ₹5,000 above | ₹5,000 **Official**, the rest **Secondary** |
| Interest (234A) | 1% of unpaid tax for each month or part month after the due date | **Secondary** |
| Due date | 31 July after the financial year, unless you give `due_date` | **Secondary** |

**Example:** income ₹12,00,000, ₹20,000 unpaid, filed 15 September 2026: fee ₹5,000 and interest ₹400.

**Left out:** returns filed after 31 December (an error), interest under 234B and 234C, and rounding the unpaid tax. The fee assumes a return was required when income is above ₹2,50,000; your basic exemption may be higher. Some taxpayers have a later due date (for example business or audit cases).

**Sources:** [ITR-1 FAQ](https://www.incometax.gov.in/iec/foportal/help/all-topics/e-filing-services/ITR1-FAQ) · [Interest and fees (IndiaFilings)](https://www.indiafilings.com/income-tax/interest-fee-penalty)
