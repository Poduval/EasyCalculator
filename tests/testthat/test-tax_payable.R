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

test_that("default year is 2026 and unknown years are errors", {
  expect_equal(tax_payable(1500000)$financial_year, 2026)
  x <- data.frame(
    id = 1:3,
    annual_income = 1500000,
    financial_year = c(2019, 2026, NA)
  )
  expect_error(tax_payable(x), "No tax rules for financial_year 2019, NA;")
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

test_that("every investment deduction is capped at its limit", {
  # 50000 + 150000 + 100000 + 200000 + 10000 = 510000 allowed
  # taxable 2000000 - 50000 - 510000 = 1440000 -> 12500+100000+132000 = 244500
  x <- old_taxpayer(
    2000000,
    declared_NPS = 1e6,
    declared_80C = 1e6,
    declared_80D = 1e6,
    declared_24B = 1e6,
    declared_80TTA = 1e6
  )
  res <- tax_payable(x)
  expect_equal(res$rebate_under_investments, 510000)
  expect_equal(res$limit_under_investments, 510000)
  expect_equal(res$taxable_amount, 1440000)
  expect_equal(res$tax_value, 244500 * 1.04)
})

test_that("80D is capped at 1 lakh in every year", {
  # taxable 1000000 - 50000 - 100000 = 850000 -> 12500 + 70000 = 82500
  x <- old_taxpayer(
    rep(1000000, 4),
    financial_year = 2023:2026,
    declared_80D = 150000
  )
  res <- tax_payable(x)
  expect_equal(res$rebate_under_investments, rep(100000, 4))
  expect_equal(res$tax_value, rep(82500 * 1.04, 4))
})

test_that("declarations are applied row by row", {
  x <- old_taxpayer(
    c(1000000, 1000000),
    declared_80C = c(180000, 10000),
    declared_NPS = c(60000, 0)
  )
  res <- tax_payable(x)
  expect_equal(res$rebate_under_investments, c(200000, 10000))
  expect_equal(res$tax_from_income_slab, c(62500, 100500))
  expect_equal(
    res$investments_declared,
    c("80C:180000,NPS:60000", "80C:10000,NPS:0")
  )
})

test_that("investment declarations are ignored in the new regime", {
  x <- data.frame(id = 1, annual_income = 1500000, declared_80C = 150000)
  res <- tax_payable(x)
  expect_equal(res$taxable_amount, 1425000)
  expect_equal(res$tax_value, 93750 * 1.04)
})

test_that("input row order and ids are kept", {
  x <- data.frame(id = c("z", "a", "m"), annual_income = c(6e6, 3e5, 1.5e6))
  res <- tax_payable(x)
  expect_equal(res$id, c("z", "a", "m"))
  expect_equal(res$annual_income, x$annual_income)
})

test_that("an unknown regime in table input is an error", {
  x <- data.frame(id = 1:2, annual_income = 1500000, tax_regime = c("Old", NA))
  expect_error(tax_payable(x), "No tax rules for tax_regime Old, NA;")
})

test_that("many rows at once match one row at a time", {
  x <- expand.grid(
    annual_income = c(NA, 0, 750100, 1500000, 5085000, 10060000, 60000000),
    financial_year = 2023:2026,
    tax_regime = c("new", "old"),
    stringsAsFactors = FALSE
  )
  x$id <- seq_len(nrow(x))
  one_by_one <- lapply(x$id, function(i) tax_payable(x[i, ])$tax_value)
  expect_equal(tax_payable(x)$tax_value, unlist(one_by_one))
})

test_that("output columns are stable", {
  expect_named(
    tax_payable(1500000),
    c(
      "id",
      "financial_year",
      "tax_regime",
      "annual_income",
      "taxable_amount",
      "tax_value",
      "limit_under_basic_exmption",
      "investments_declared",
      "rebate_under_investments",
      "limit_under_investments",
      "tax_from_income_slab",
      "rebate_under_87A",
      "limit_under_87A",
      "surcharge",
      "tax_surcharge"
    )
  )
})

test_that("surcharge helper: unknown income, no band and a threshold", {
  rules <- tax_rules("new", 2026)
  slabs <- rules$slabs
  bands <- rules$surcharges

  expect_equal(make_surcharge(NA_real_, 0, slabs, bands), NA_real_)
  # exactly 50 lakh is not "above" 50 lakh
  expect_equal(make_surcharge(5000000, 1080000, slabs, bands), 0)
  # several incomes in one call: 5010000 gets marginal relief
  expect_equal(
    make_surcharge(
      c(NA, 5000000, 5010000),
      c(0, 1080000, 1083000),
      slabs,
      bands
    ),
    c(NA, 0, 7000)
  )
})

test_that("repeated ids are an error", {
  x <- data.frame(id = c(1, 1, 2), annual_income = c(1e6, 2e6, 3e6))
  expect_error(tax_payable(x), "`id` must be unique; repeated: 1")
})

test_that("a missing declaration does not cancel the other deductions", {
  x <- old_taxpayer(1000000, declared_80C = 150000, declared_NPS = NA)
  res <- tax_payable(x)
  expect_equal(res$rebate_under_investments, 150000)
  expect_equal(res$investments_declared, "80C:150000,NPS:NA")
})

test_that("an unsupported declared_* column is ignored with a warning", {
  x <- old_taxpayer(1000000, declared_80C = 1000, declared_80E = 1000)
  expect_warning(res <- tax_payable(x), "declared_80E")
  expect_equal(res$rebate_under_investments, 1000)
  expect_equal(res$investments_declared, "80C:1000")
})

test_that("negative or non-numeric declarations are errors", {
  x <- old_taxpayer(1000000, declared_80C = -100000)
  expect_error(tax_payable(x), "`declared_80C` must not be negative")
  x <- old_taxpayer(1000000, declared_80C = "1,50,000")
  expect_error(tax_payable(x), "`declared_80C` must be numeric")
})

test_that("an extra input column does not change the tax", {
  x <- data.frame(id = 1, annual_income = 1000000, cess_rate = 5)
  expect_equal(tax_payable(x)$tax_value, 0)
})

test_that("empty input gives an empty result with the usual columns", {
  res <- tax_payable(numeric(0))
  expect_s3_class(res, "ITR")
  expect_equal(nrow(res), 0)
  expect_named(res, names(tax_payable(1500000)))
  expect_equal(nrow(tax_payable(data.frame(id = 1, annual_income = 1)[0, ])), 0)
})

test_that("a missing income gives a missing tax", {
  expect_equal(tax_payable(NA_real_)$tax_value, NA_real_)
  expect_equal(tax_payable(c(NA, 2000000))$tax_value, c(NA, 192400))
})

test_that("declared amounts are not shown in scientific notation", {
  withr::local_options(scipen = 0)
  x <- old_taxpayer(1000000, declared_80C = 200000)
  expect_equal(tax_payable(x)$investments_declared, "80C:200000")
})

test_that("a factor tax_regime is read as text", {
  x <- data.frame(id = 1, annual_income = 1e6, tax_regime = factor("old"))
  expect_no_warning(res <- tax_payable(x))
  expect_equal(res$tax_regime, "old")
})

test_that("printing a result with columns removed does not fail", {
  result <- tax_payable(1500000)
  expect_output(print(result[, c("id", "tax_value")]), "97500")
  expect_output(print(result[, c("annual_income", "surcharge")]), "1500000")
})

test_that("declared amounts are listed without padding or exponents", {
  x <- data.frame(
    id = 1:3,
    annual_income = 1500000,
    tax_regime = "old",
    declared_80C = c(NA, 200000, 1234.5)
  )
  expect_equal(
    tax_payable(x)$investments_declared,
    c("80C:NA", "80C:200000", "80C:1234.5")
  )
})

test_that("an income that is not a number is an error", {
  for (income in list("1500000", factor("1500000"), TRUE)) {
    expect_error(tax_payable(income), "`annual_income` must be numeric")
  }
})

test_that("a negative or infinite income is an error", {
  for (income in c(-1, Inf, -Inf)) {
    expect_error(
      tax_payable(c(1000000, income)),
      "`annual_income` must be zero or a positive number"
    )
  }
})

test_that("a missing id is an error", {
  x <- data.frame(id = c(1, NA), annual_income = 2000000)
  expect_error(tax_payable(x), "`id` must not be missing")
})

test_that("investment columns do not depend on the other rows", {
  x <- data.frame(
    id = 1:2,
    annual_income = 1500000,
    tax_regime = c("new", "old"),
    declared_80C = 1000
  )
  together <- tax_payable(x)
  alone <- tax_payable(x[1, ])
  expect_equal(together$rebate_under_investments, c(NA, 1000))
  expect_equal(alone$rebate_under_investments, NA_real_)
  expect_equal(together$taxable_amount[1], alone$taxable_amount)
})

test_that("print returns the whole result invisibly", {
  result <- tax_payable(1500000)
  capture.output(returned <- withVisible(print(result)))
  expect_false(returned$visible)
  expect_identical(returned$value, result)
})

test_that("summary() totals each financial year and regime", {
  # new 2026: 1150000 pays 0; 1500000 pays 97500. old 2026: 800000 pays 65000
  x <- data.frame(
    id = 1:4,
    annual_income = c(1150000, 1500000, 800000, NA),
    tax_regime = c("new", "new", "old", "new")
  )
  s <- summary(tax_payable(x))
  expect_s3_class(s, "summary.ITR")
  expect_equal(s$tax_regime, c("new", "old"))
  expect_equal(s$taxpayers, c(3, 1))
  expect_equal(s$missing, c(1, 0))
  expect_equal(s$annual_income, c(2650000, 800000))
  expect_equal(s$tax_value, c(97500, 65000))
  expect_equal(s$effective_rate, c(97500 / 2650000, 65000 / 800000))
  expect_output(print(s), "Income tax summary")
})

test_that("summary() handles empty, zero income and removed columns", {
  expect_equal(nrow(summary(tax_payable(numeric(0)))), 0)
  expect_identical(summary(tax_payable(0))$effective_rate, NA_real_)
  expect_s3_class(summary(tax_payable(1)[, c("id", "tax_value")]), "table")
})

test_that("plot() draws few and many taxpayers", {
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  few <- tax_payable(c(1500000, NA))
  expect_identical(expect_invisible(plot(few)), few)
  expect_no_error(plot(few, main = "Mine"))
  expect_no_error(plot(tax_payable(seq(1e5, 5e6, length.out = 30))))
  expect_error(plot(tax_payable(numeric(0))), "Nothing to plot")
  expect_error(plot(few[, c("id", "tax_value")]), "needs the columns")
})

# FY 2025-26, gross 15 lakh, basic plus DA 6 lakh, employer NPS 1 lakh
with_nps <- function(regime = "new", ...) {
  data.frame(
    id = 1,
    annual_income = 1500000,
    financial_year = 2025,
    tax_regime = regime,
    declared_80CCD2 = 100000,
    basic_da = 600000,
    ...
  )
}

test_that("employer NPS is capped at a share of basic plus DA", {
  # new: 14% = 84000; taxable 1341000; tax 81150 + cess
  res <- tax_payable(with_nps())
  expect_equal(res$rebate_under_investments, 84000)
  expect_equal(res$limit_under_investments, 84000)
  expect_equal(res$taxable_amount, 1341000)
  expect_equal(res$tax_value, 84396)
  # old: 10% = 60000; taxable 1390000; tax 229500 + cess
  expect_equal(tax_payable(with_nps("old"))$tax_value, 238680)
  # old, government employer: 14%; taxable 1366000; tax 222300 + cess
  res <- tax_payable(with_nps("old", employer_type = "government"))
  expect_equal(res$tax_value, 231192)
})

test_that("employer NPS in FY 2023-24 new regime is capped at 10%", {
  x <- with_nps()
  x$financial_year <- 2023
  expect_equal(tax_payable(x)$rebate_under_investments, 60000)
  x$employer_type <- "government"
  expect_equal(tax_payable(x)$rebate_under_investments, 84000)
})

test_that("employer NPS adds to the other old regime deductions", {
  res <- tax_payable(with_nps("old", declared_80C = 150000))
  expect_equal(res$rebate_under_investments, 210000)
  expect_equal(res$limit_under_investments, 210000)
})

test_that("employer NPS input is checked", {
  x <- with_nps()
  x$basic_da <- NULL
  expect_error(tax_payable(x), "basic_da")
  x$basic_da <- NA_real_
  expect_error(tax_payable(x), "basic_da")
  x$basic_da <- -1
  expect_error(tax_payable(x), "basic_da")
  expect_error(tax_payable(with_nps(employer_type = "psu")), "employer_type")
  # no contribution, so basic_da is not needed
  x$basic_da <- NA_real_
  x$declared_80CCD2 <- 0
  expect_equal(tax_payable(x)$tax_value, 97500)
})

test_that("exempt HRA lowers old regime tax only", {
  x <- data.frame(
    id = 1:2,
    annual_income = 1500000,
    financial_year = 2025,
    tax_regime = c("old", "new"),
    exempt_HRA = 300000
  )
  res <- tax_payable(x)
  # old: taxable 1150000; tax 157500 + cess
  expect_equal(res$taxable_amount, c(1150000, 1425000))
  expect_equal(res$tax_value, c(163800, 97500))
  expect_equal(res$exempt_HRA, c(300000, NA))
  x$exempt_HRA <- NA
  expect_equal(tax_payable(x)$exempt_HRA, c(0, NA))
  x$exempt_HRA <- -1
  expect_error(tax_payable(x), "exempt_HRA")
  expect_false("exempt_HRA" %in% names(tax_payable(1500000)))
})

# FY 2025-26 old regime, income 10 lakh: taxable 950000
test_that("senior citizens have higher nil slabs in the old regime", {
  tax <- function(age, regime = "old") {
    tax_payable(1e6, financial_year = 2025, tax_regime = regime, age = age)
  }
  expect_equal(tax(59)$tax_value, 106600)
  expect_equal(tax(60)$tax_value, 104000)
  expect_equal(tax(79)$tax_value, 104000)
  expect_equal(tax(80)$tax_value, 93600)
  expect_equal(tax(80, "new")$tax_value, tax(30, "new")$tax_value)
  expect_error(tax(-1), "age")
  expect_error(tax(NA), "age")
})

test_that("80TTA is for those under 60 and 80TTB from 60", {
  x <- data.frame(
    id = 1:2,
    annual_income = 1e6,
    tax_regime = "old",
    age = c(40, 65),
    declared_80TTB = 80000
  )
  expect_warning(res <- tax_payable(x), "80TTB")
  expect_equal(res$rebate_under_investments, c(0, 50000))
  x$declared_80TTA <- 20000
  x$declared_80TTB <- NULL
  expect_warning(res <- tax_payable(x), "80TTA")
  expect_equal(res$rebate_under_investments, c(10000, 0))
})

test_that("compare_regimes() takes age", {
  res <- compare_regimes(1e6, financial_year = 2025, age = 65)
  expect_equal(res$tax_old, 104000)
  # new tax is nil, so the old regime needs taxable income of 5 lakh
  expect_equal(res$break_even_deduction, 450000)
})
