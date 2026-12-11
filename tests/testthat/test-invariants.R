# Properties that must hold for any input, checked over a range of values rather
# than hand-computed cases.

# incomes around every 87A and surcharge threshold, plus a coarse sweep
income_grid <- function() {
  near <- c(5, 7, 12, 50, 100, 200, 500) * 1e5
  offsets <- c(seq(-1000, 1000, by = 500), 50000 + 0:3, 75000 + 0:3)
  sort(unique(c(seq(0, 3e6, by = 25000), outer(near, offsets, "+"))))
}

test_that("tax never falls as income rises, and is never negative", {
  income <- income_grid()
  rules <- tax_rule_sets()
  for (i in seq_len(nrow(rules))) {
    res <- tax_payable(
      income,
      financial_year = rules$financial_year[i],
      tax_regime = rules$tax_regime[i]
    )
    label <- paste(rules$tax_regime[i], rules$financial_year[i])

    expect_true(all(res$tax_value >= 0), label = label)
    expect_true(all(diff(res$tax_value) >= -1e-6), label = label)
    expect_true(all(res$surcharge >= -1e-6), label = label)
  }
})

test_that("new regime: marginal relief leaves no jump in tax", {
  income <- income_grid()
  for (fy in supported_years()) {
    tax <- tax_payable(income, financial_year = fy)$tax_value
    # extra tax is at most the extra income, plus the cess on it
    expect_true(all(diff(tax) <= diff(income) * 1.04 + 1e-6), label = fy)
  }
})

test_that("old regime: tax jumps once past the 87A limit (no relief)", {
  # taxable 500000 and 500001
  res <- tax_payable(c(550000, 550001), tax_regime = "old")
  expect_equal(res$tax_value, c(0, (12500 + 0.2) * 1.04))
})

test_that("each row is taxed independently of the others", {
  income <- c(3e5, 1285000, 6e6, 6e7)
  together <- tax_payable(income)$tax_value
  alone <- vapply(income, function(v) tax_payable(v)$tax_value, numeric(1))
  expect_equal(together, alone)
})

test_that("extracting GST reverses adding it", {
  amount <- c(0, 0.01, 1, 99.99, 12345.67, 1e9)
  for (rate in c(0, 0.25, 3, 5, 18, 40)) {
    added <- gst_calculator(amount, rate, invoice_date = gst_day)
    back <- gst_calculator(
      added$total,
      rate,
      inclusive = TRUE,
      invoice_date = gst_day
    )
    expect_equal(back$taxable_value, amount, label = rate)
    expect_equal(back$gst_value, added$gst_value, label = rate)
  }
})

test_that("GST heads add up to the total, with and without rounding", {
  x <- data.frame(
    id = 1:6,
    amount = c(1, 50, 999.99, 1000, 12345.67, 1e7),
    rate = c(3, 5, 18, 5, 40, 18),
    inclusive = c(TRUE, FALSE),
    supply_type = c("intra", "intra", "inter"),
    invoice_date = gst_day
  )
  for (round_tax in c(FALSE, TRUE)) {
    res <- gst_calculator(x, round_tax = round_tax)
    expect_equal(res$gst_value, res$cgst + res$sgst + res$igst)
    expect_equal(res$total, res$taxable_value + res$gst_value)
    expect_equal(res$cgst, res$sgst)
  }
})

test_that("break-even deduction is the smallest that matches the new regime", {
  income <- income_grid()
  for (fy in supported_years()) {
    res <- compare_regimes(income, financial_year = fy)
    old_tax <- function(deduction) {
      tax_payable(
        pmax(0, income - deduction),
        financial_year = fy,
        tax_regime = "old"
      )$tax_value
    }
    d <- res$break_even_deduction
    expect_true(all(old_tax(d) <= res$tax_new + 0.01), label = fy)
    short <- old_tax(pmax(0, d - 1)) > res$tax_new + 0.005
    expect_true(all(short[d > 0]), label = fy)
  }
})

test_that("exempt HRA stays within each of its limits", {
  x <- expand.grid(
    basic_da = c(0, 3e5, 1e7),
    hra_received = c(0, 1e5, 5e6),
    rent_paid = c(0, 5e4, 6e5),
    city = c("Delhi", "Pune", "Nagpur"),
    financial_year = 2023:2026,
    stringsAsFactors = FALSE
  )
  x$id <- seq_len(nrow(x))
  res <- hra_exemption(x)
  expect_true(all(res$exempt_HRA >= 0 & res$exempt_HRA <= res$hra_received))
  expect_true(all(res$exempt_HRA <= res$salary_share * res$basic_da))
  expect_true(all(res$exempt_HRA <= res$rent_paid))
})

test_that("older taxpayers never pay more", {
  income <- income_grid()
  for (fy in supported_years()) {
    tax <- function(age) {
      tax_payable(income, fy, "old", age = age)$tax_value
    }
    expect_true(all(tax(60) <= tax(40) + 1e-6), label = fy)
    expect_true(all(tax(80) <= tax(60) + 1e-6), label = fy)
    expect_true(all(diff(tax(80)) >= -1e-6), label = fy)
  }
})

test_that("a loan is repaid in full whatever the terms", {
  x <- expand.grid(
    principal = c(1, 1e5, 1e8),
    annual_rate = c(0, 0.5, 9, 36),
    months = c(1, 12, 360)
  )
  x$id <- seq_len(nrow(x))
  res <- loan_schedular(x)
  repaid <- rowsum(schedule(res)$principal, schedule(res)$id)
  expect_equal(as.vector(repaid), x$principal)
})
