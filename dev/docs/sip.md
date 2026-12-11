# 📈 Monthly investment (SIP), `sip_value()`

What the same amount invested every month may grow to. The return is your assumption, not a promise.

> [!NOTE]
> These are illustrations, not investment advice.

## 🧮 How it works

With monthly rate `i = r / 12` and `n` months, paid at the **start** of each month:

```
value = A · ((1 + i)^n − 1) / i · (1 + i)
```

With a zero return the value is `A · n`.

## 📝 Worked example

₹10,000 a month at 12% for 10 years: invested ₹12,00,000, value **₹23,23,391**.

## 🔌 Using it

Give a vector of monthly amounts, or a data frame with an `id` column (no repeats). `print()`, `summary()` and `plot()` work on the result.

### 📥 Inputs

| Input | Default | Meaning |
|---|---|---|
| `monthly` (`x` for a vector) | required | Amount each month, ₹ |
| `rate` | required | Assumed yearly return in percent |
| `years` | required | Years, a whole number of months |

### 📤 Outputs

| Column | Meaning |
|---|---|
| `id`, `monthly`, `rate`, `years` | The inputs |
| `invested` | Total paid in |
| `gain` | Value less invested |
| `value` | Final value |

### ▶️ Example

```r
library(EasyCalculator)
sip_value(10000, rate = 12, years = 10)
```

### ⛔ Errors

A negative or missing number, or a part month.

## 🚧 Left out

Step-up SIP, the monthly amount needed for a goal, fund charges and tax.

## 🔗 Sources

Standard financial mathematics; there are no rule tables.
