# FY 2025-26, income 15 lakh. New: taxable 1425000, tax 93750 + cess = 97500.
# Old with 225000 of deductions: taxable 1225000, tax 180000 + cess = 187200.

declared <- function(...) {
  data.frame(
    id = 1,
    annual_income = 1500000,
    financial_year = 2025,
    declared_NPS = 50000,
    declared_80C = 150000,
    declared_80D = 25000,
    ...
  )
}

test_that("both regimes are compared", {
  res <- compare_regimes(declared())
  expect_s3_class(res, c("REGIME", "data.frame"), exact = TRUE)
  expect_equal(res$tax_new, 97500)
  expect_equal(res$tax_old, 187200)
  expect_equal(res$better_regime, "new")
  expect_equal(res$tax_saving, 89700)
  expect_equal(res$old_deductions, 225000)
  # old tax 93750 before cess needs taxable 500000 + 81250 / 0.2 = 906250,
  # so deductions of 1500000 - 50000 - 906250
  expect_equal(res$break_even_deduction, 543750)
})

test_that("break-even is where the old regime catches up", {
  at <- function(hra) compare_regimes(declared(exempt_HRA = hra))
  # 225000 + 318750 = 543750
  expect_equal(at(318750)$better_regime, "same")
  expect_equal(at(318750)$tax_saving, 0)
  expect_equal(at(318751)$better_regime, "old")
  expect_equal(at(318749)$better_regime, "new")
  expect_equal(at(318750)$old_deductions, 543750)
})

test_that("a nil new regime tax needs taxable income of 5 lakh in the old", {
  res <- compare_regimes(1200000, financial_year = 2025)
  expect_equal(res$tax_new, 0)
  # 1200000 - 50000 - 500000
  expect_equal(res$break_even_deduction, 650000)
})

test_that("zero, missing, large and empty input", {
  res <- compare_regimes(c(0, NA, 1e8))
  expect_equal(res$better_regime[1:2], c("same", NA))
  expect_equal(res$break_even_deduction[1:2], c(0, NA))
  # at 10 crore the old regime tax matches only with some deductions
  expect_gt(res$break_even_deduction[3], 0)
  expect_equal(nrow(compare_regimes(numeric())), 0)
})

test_that("rows are independent and keep their id", {
  income <- c(900000, 1500000, 6000000)
  together <- compare_regimes(income)
  alone <- lapply(income, compare_regimes)
  expect_equal(
    together$break_even_deduction,
    vapply(alone, function(r) r$break_even_deduction, numeric(1))
  )
})

test_that("a tax_regime column is ignored with a warning", {
  expect_warning(
    res <- compare_regimes(declared(tax_regime = "old")),
    "tax_regime"
  )
  expect_equal(res$tax_new, 97500)
})

test_that("invalid input is an error", {
  expect_error(compare_regimes(data.frame(id = 1)), "Mandatory")
  expect_error(compare_regimes(-1), "annual_income")
  expect_error(compare_regimes(1, financial_year = 2022), "2022")
  expect_error(compare_regimes(1, regime = "old"), "unused")
})

test_that("print, summary and plot", {
  res <- compare_regimes(c(1500000, 1200000), financial_year = 2025)
  expect_output(print(res), "better_regime")
  expect_output(print(res[c("id", "tax_new")]), "tax_new")
  s <- summary(res)
  expect_s3_class(s, "summary.REGIME")
  expect_equal(s$taxpayers, 2)
  expect_equal(s$tax_new, 97500)
  # old, no deductions: 257400 and 163800
  expect_equal(s$tax_old, 421200)
  expect_equal(s$better_new, 2)
  expect_equal(s$better_old, 0)
  expect_output(print(s), "regime")
  expect_equal(nrow(summary(res[0, ])), 0)

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_identical(plot(res), res)
  expect_error(plot(res[0, ]), "Nothing")
  expect_error(plot(res["id"]), "columns")
})
