# 💰 One-time investment, `lumpsum_value()`

What an amount invested once may grow to. The return is your assumption, not a promise.

> [!NOTE]
> These are illustrations, not investment advice.

## 🧮 How it works

```
value = amount · (1 + r)^t
```

## 📝 Worked example

₹1,00,000 at 12% for 5 years: **₹1,76,234**, a gain of ₹76,234.

## 🔌 Using it

Give a vector of amounts, or a data frame with an `id` column (no repeats). `print()`, `summary()` and `plot()` work on the result.

### 📥 Inputs

| Input | Default | Meaning |
|---|---|---|
| `amount` (`x` for a vector) | required | Amount invested, ₹ |
| `rate` | required | Assumed yearly return in percent |
| `years` | required | Number of years |

### 📤 Outputs

| Column | Meaning |
|---|---|
| `id`, `amount`, `rate`, `years` | The inputs |
| `gain` | Value less amount |
| `value` | Final value |

### ▶️ Example

```r
library(EasyCalculator)
lumpsum_value(100000, rate = 12, years = 5)
```

### ⛔ Errors

A negative or missing number.

## 🚧 Left out

Fund charges, exit load, tax on gains and inflation.

## 🔗 Sources

Standard financial mathematics; there are no rule tables.
