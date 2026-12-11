# Row checks, working, rates and overview figures behind the app. Expected
# values are hand-computed. FY 2026-27 unless stated otherwise.

test_that("every bad tax row is listed, and the others still run", {
  x <- data.frame(
    id = c(1, 2, 2, 4, 5, 6),
    annual_income = c("1500000", "abc", "100", "-5", "", "900000"),
    financial_year = c(2026, 2026, 2026, 2026, 2026, 1999),
    tax_regime = c("new", "new", "new", "new", "old", "Old")
  )
  checked <- check_tax_rows(x)
  expect_equal(checked$errors$row, c(2, 2, 3, 4, 6, 6))
  expect_equal(
    checked$errors$column,
    c(
      "id",
      "annual_income",
      "id",
      "annual_income",
      "financial_year",
      "tax_regime"
    )
  )
  # row 5 has no income, which the calculator allows
  expect_equal(checked$good$id, c(1, 5))
  expect_equal(tax_payable(checked$good)$tax_value, c(97500, NA))
})

test_that("a missing tax column rejects the file", {
  checked <- check_tax_rows(data.frame(id = 1, declared_80CCD2 = 10))
  expect_equal(checked$errors$column, c("annual_income", "basic_da"))
  expect_equal(nrow(checked$good), 0)
})

test_that("employer NPS and HRA columns are checked", {
  x <- data.frame(
    id = 1:3,
    annual_income = 1500000,
    declared_80CCD2 = c(50000, 50000, 0),
    basic_da = c(600000, NA, NA),
    employer_type = c("other", "other", "state"),
    exempt_HRA = c(0, 0, -1)
  )
  checked <- check_tax_rows(x)
  expect_equal(checked$errors$row, c(2, 3, 3))
  expect_equal(
    checked$errors$column,
    c("basic_da", "exempt_HRA", "employer_type")
  )
})

test_that("the working adds up", {
  # taxable 1425000: slabs 0, 20000, 40000 and 33750, then 4% cess
  working <- tax_breakdown(tax_payable(1500000))
  amount <- function(name) working$amount[working$component == name]
  expect_equal(amount("standard_deduction"), 75000)
  expect_equal(amount("taxable_amount"), 1425000)
  expect_equal(amount("slab"), c(0, 20000, 40000, 33750, 0, 0, 0))
  expect_equal(amount("cess"), 3750)
  expect_equal(amount("tax_value"), 97500)
  expect_equal(amount("after_tax"), 1402500)
})

test_that("working keeps rows apart and allows a missing income", {
  working <- tax_breakdown(tax_payable(c(NA, 1500000)))
  expect_equal(unique(working$id), 1:2)
  expect_true(all(is.na(working$amount[working$id == 1])))
  expect_equal(nrow(tax_breakdown(tax_payable(numeric()))), 0)
})

test_that("tax rates used carry their sources", {
  # new regime FY 2026-27: 7 slabs and 3 surcharge bands, then single values
  used <- tax_rates_used(tax_payable(1500000))
  expect_equal(sum(used$rule == "slab"), 7)
  expect_equal(sum(used$rule == "surcharge"), 3)
  expect_equal(used$value[used$rule == "standard_deduction"], 75000)
  expect_equal(used$value[used$rule == "cess_rate"], 0.04)
  expect_false(anyNA(used$label))
  expect_setequal(
    tax_rates_used(compare_regimes(1500000))$regime,
    c("new", "old")
  )
  expect_equal(
    nrow(tax_rates_used()),
    nrow(tax_slabs) +
      nrow(tax_senior_slabs) +
      nrow(tax_surcharges) +
      nrow(tax_limits)
  )
})

test_that("tax figures for the overview", {
  # tax 97500 on 1500000, none on 1000000, one missing
  result <- tax_payable(c(1500000, 1000000, NA))
  figures <- tax_indicators(result)
  expect_equal(figures$taxpayers, 3)
  expect_equal(figures$missing, 1)
  expect_equal(figures$tax_value, 97500)
  expect_equal(figures$average_tax, 48750)
  expect_equal(figures$median_tax, 48750)
  expect_equal(figures$effective_rate, 97500 / 2500000)
  expect_equal(figures$share_zero_tax, 0.5)
  expect_equal(tax_effective_rate(result), c(0.065, 0, NA))

  bands <- tax_by_income_band(result)
  expect_equal(bands$taxpayers, c(0, 1, 1, 0, 0, 0))
  expect_equal(bands$tax_value, c(0, 0, 97500, 0, 0, 0))
  expect_equal(
    bands$band[c(1, 2, 6)],
    c("up to 5 lakh", "5 to 10 lakh", "above 100 lakh")
  )

  expect_equal(tax_indicators(tax_payable(numeric()))$average_tax, NA_real_)
  expect_equal(tax_surcharge_band(tax_payable(c(1500000, 6000000))), c(0, 0.1))
})

test_that("the tax curve includes the income asked for", {
  curve <- tax_curve(1500000, points = 3)
  expect_equal(curve$annual_income, c(0, 1500000, 1500000 + 0, 3000000)[-3])
  expect_equal(curve$tax_value[2], 97500)
})

test_that("tax insights name the rows", {
  # row 1 pays 257400 in the old regime against 97500 in the new, and has all
  # 510000 of limits unused. Row 2 is 5000 above the 12 lakh rebate limit.
  x <- data.frame(
    id = c("a", "b"),
    annual_income = c(1500000, 1280000),
    tax_regime = c("old", "new")
  )
  found <- tax_insights(x)
  expect_equal(found$count, c(1, 1, 1))
  expect_equal(found$rows[[1]], 1)
  expect_equal(found$rows[[2]], 1)
  expect_equal(found$rows[[3]], 2)
  expect_equal(found$amount, c(159900, 510000, NA))
})

test_that("age picks the senior citizen slabs", {
  # old regime, 65, taxable 1450000: 0 + 10000 + 100000 + 135000 = 245000
  result <- tax_payable(1500000, tax_regime = "old", age = 65)
  working <- tax_breakdown(result)
  expect_equal(
    working$amount[working$component == "slab"],
    c(0, 10000, 100000, 135000)
  )
  expect_equal(working$amount[working$component == "tax_value"], 254800)

  used <- tax_rates_used(result)
  expect_equal(used$income_max[used$rule == "slab"][1], 300000)
  expect_equal(unique(used$age_from[used$rule == "slab"]), 60)
  # the new regime has no senior slabs
  both <- tax_rates_used(compare_regimes(1500000, age = 65), age = 65)
  expect_equal(unique(both$age_from[both$regime == "new"]), 0)

  curve <- tax_curve(1500000, tax_regime = "old", points = 3, age = 65)
  expect_equal(curve$tax_value[curve$annual_income == 1500000], 254800)

  x <- data.frame(id = 1:3, annual_income = 1500000, age = c("65", "", "-1"))
  checked <- check_tax_rows(x)
  expect_equal(checked$errors$row, c(2, 3))
  expect_equal(checked$errors$column, c("age", "age"))
})
