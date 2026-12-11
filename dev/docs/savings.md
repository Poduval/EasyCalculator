# 📈 Interest and investment calculators

Pure maths: you supply the rate, so there are no rule tables. Results are illustrations, not promises. Rates are percent a year; amounts are in rupees.

| Function | Works out | Formula | Example |
|---|---|---|---|
| `interest_value()` | Simple or compound interest | `P·r·t` or `P·((1 + r/m)^(m·t) − 1)` | ₹1,00,000 at 10% for 3 years: ₹30,000 or ₹33,100 |
| `lumpsum_value()` | A one-time investment | `P·(1 + r)^t` | ₹1,00,000 at 12% for 5 years: ₹1,76,234 |
| `sip_value()` | The same amount at the start of every month | `A·((1 + i)^n − 1)/i·(1 + i)`, `i = r/12` | ₹10,000 at 12% for 10 years: ₹23,23,391 |
| `cagr()` | Yearly growth between two values | `(end/start)^(1/t) − 1` | ₹1,00,000 to ₹2,00,000 in 5 years: 14.87% |

**Left out:** step-up SIP, goal planning, XIRR, fund charges and tax on returns.
