# Expected values are hand-computed. `financial_year` is the year the FY
# starts in. The cases below use FY 2023-24 unless stated otherwise.
# Both regimes: standard deduction 50000. The basic exemption is the 0% slab
# (up to 300000 new, 250000 old) and must not be deducted from income as well.
# Pre-cess tax is checked via `tax_from_income_slab`; cess has its own test.

tax_2023 <- function(x, ...) tax_payable(x, financial_year = 2023, ...)

test_that("new regime: income 11.5 lakh", {
  # taxable 1100000 -> 300k*5% + 300k*10% + 200k*15% = 75000
  res <- tax_2023(1150000)
  expect_equal(res$taxable_amount, 1100000)
  expect_equal(res$tax_from_income_slab, 75000)
})

test_that("new regime: income 30 lakh reaches the top slab", {
  # taxable 2950000 -> 15000+30000+45000+60000+1450000*30% = 585000
  expect_equal(tax_2023(3000000)$tax_from_income_slab, 585000)
})

test_that("new regime: zero tax at or below the exemption", {
  res <- tax_2023(c(0, 350000, 500000))
  expect_equal(res$tax_value, c(0, 0, 0))
  expect_equal(res$taxable_amount, c(0, 300000, 450000))
})

test_that("new regime: 87A rebate wipes out tax up to 7 lakh taxable", {
  # taxable 700000 -> tax 15000 + 10000 = 25000, rebate capped at 25000
  res <- tax_2023(750000)
  expect_equal(res$tax_from_income_slab, 25000)
  expect_equal(res$rebate_under_87A, 25000)
  expect_equal(res$tax_value, 0)
})

test_that("basic exemption is not deducted from income", {
  # only the standard deduction is taken off before the slabs
  res_new <- tax_2023(1000000)
  res_old <- tax_2023(1000000, tax_regime = "old")
  expect_equal(res_new$taxable_amount, 950000)
  expect_equal(res_old$taxable_amount, 950000)
})

test_that("new regime: marginal relief just above 7 lakh taxable", {
  # taxable 700100: tax is limited to the 100 earned above the limit
  res <- tax_2023(750100)
  expect_equal(res$tax_value, 100 * 1.04)
})

test_that("old regime: 87A rebate wipes out tax up to 5 lakh taxable", {
  # taxable 500000 -> 250k*5% = 12500, rebate capped at 12500
  res <- tax_2023(550000, tax_regime = "old")
  expect_equal(res$tax_from_income_slab, 12500)
  expect_equal(res$tax_value, 0)
})

test_that("old regime: income 10 lakh without investments", {
  # taxable 950000 -> 250k*5% + 450k*20% = 102500
  res <- tax_2023(1000000, tax_regime = "old")
  expect_equal(res$taxable_amount, 950000)
  expect_equal(res$tax_from_income_slab, 102500)
})

test_that("old regime: declared 80C is capped at its limit", {
  # declared 200000 capped to 150000 -> taxable 800000
  # tax = 12500 + 300k*20% = 72500
  x <- data.frame(
    id = 1,
    financial_year = 2023,
    annual_income = 1000000,
    tax_regime = "old",
    declared_80C = 200000
  )
  res <- tax_payable(x)
  expect_equal(res$rebate_under_investments, 150000)
  expect_equal(res$taxable_amount, 800000)
  expect_equal(res$tax_from_income_slab, 72500)
})

test_that("data.frame method keeps one row per id with mixed regimes", {
  x <- data.frame(
    id = 1:2,
    financial_year = 2023,
    annual_income = c(1150000, 1000000),
    tax_regime = c("new", "old")
  )
  res <- tax_payable(x)
  expect_equal(res$id, 1:2)
  expect_equal(res$tax_from_income_slab, c(75000, 102500))
})

test_that("4% cess is added on top of tax after rebate", {
  expect_equal(tax_2023(1150000)$tax_value, 75000 * 1.04)
  expect_equal(
    tax_2023(1000000, tax_regime = "old")$tax_value,
    102500 * 1.04
  )
})

test_that("output has class ITR and expected columns", {
  res <- tax_2023(1150000)
  expect_s3_class(res, "ITR")
  expect_s3_class(res, "data.frame")
  expect_true(all(
    c(
      "id",
      "financial_year",
      "tax_regime",
      "annual_income",
      "taxable_amount",
      "tax_value"
    ) %in%
      names(res)
  ))
})

test_that("print.ITR shows a subset unless partial = FALSE", {
  res <- tax_2023(1150000)
  expect_false(any(grepl("annual_income", capture.output(print(res)))))
  expect_true(any(grepl(
    "annual_income",
    capture.output(print(res, partial = FALSE))
  )))
})

test_that("input validation", {
  expect_error(tax_payable(data.frame(id = 1)), "Mandatory fields")
  expect_error(tax_2023(1000000, tax_regime = "bogus"))
  expect_error(tax_payable(1000000, financial_year = 1999))
})

test_that("FY 2024-25 new regime: revised slabs and 75000 deduction", {
  # taxable 1425000 -> 20000+30000+30000+45000 = 125000
  res <- tax_payable(1500000, financial_year = 2024)
  expect_equal(res$taxable_amount, 1425000)
  expect_equal(res$tax_from_income_slab, 125000)
})

test_that("FY 2025-26 and 2026-27 new regime slabs", {
  for (fy in 2025:2026) {
    # taxable 1425000 -> 20000+40000+225000*15% = 93750
    expect_equal(
      tax_payable(1500000, financial_year = fy)$tax_from_income_slab,
      93750
    )
    # taxable 2500000 -> 300000 up to 24 lakh + 100000*30%
    expect_equal(
      tax_payable(2575000, financial_year = fy)$tax_from_income_slab,
      330000
    )
  }
})

test_that("FY 2025-26 new regime: 87A rebate and marginal relief", {
  # taxable 1200000, 1210000 and 1300000
  res <- tax_payable(c(1275000, 1285000, 1375000), financial_year = 2025)
  expect_equal(res$tax_value, c(0, 10000, 75000) * 1.04)
})

test_that("old regime is the same in every year", {
  tax <- sapply(2023:2026, function(fy) {
    tax_payable(1500000, financial_year = fy, tax_regime = "old")$tax_value
  })
  expect_equal(tax, rep(247500 * 1.04, 4))
})

test_that("default year is 2026 and unknown years warn", {
  expect_equal(tax_payable(1500000)$financial_year, 2026)
  x <- data.frame(id = 1, annual_income = 1500000, financial_year = 1999)
  expect_warning(res <- tax_payable(x), "No tax rules")
  expect_equal(res$financial_year, 2026)
})

test_that("surcharge: none up to 50 lakh, 10% above it", {
  expect_equal(tax_payable(5075000)$surcharge, 0)
  # taxable 5925000 -> tax 1357500, surcharge 10%
  res <- tax_payable(6000000)
  expect_equal(res$surcharge, 135750)
  expect_equal(res$tax_value, (1357500 + 135750) * 1.04)
})

test_that("surcharge: marginal relief just above a threshold", {
  # taxable 5010000: tax 1083000, but only 10000 over the tax at 50 lakh
  res <- tax_payable(5085000)
  expect_equal(res$surcharge, 7000)
  expect_equal(res$tax_value, (1080000 + 10000) * 1.04)
  # old regime, taxable 10010000: limit is 2812500 * 1.1 + 10000
  res <- tax_payable(10060000, tax_regime = "old")
  expect_equal(res$surcharge, 2812500 * 1.1 + 10000 - 2815500)
})

test_that("surcharge: top rate is 25% new and 37% old", {
  new <- tax_payable(60000000)
  old <- tax_payable(60000000, tax_regime = "old")
  expect_equal(new$surcharge, 17557500 * 0.25)
  expect_equal(old$surcharge, 17797500 * 0.37)
})

test_that("unused arguments warn instead of being silently ignored", {
  x <- data.frame(id = 1, annual_income = 1500000)
  expect_warning(tax_payable(x, financial_year = 2024), "disregarded")
})
