late <- function(income = 1200000, unpaid = 20000, filed = "2026-09-15") {
  late_filing_cost(income, unpaid, filed, financial_year = 2025)
}

test_that("fee and interest", {
  res <- late()
  expect_equal(res$due_date, as.Date("2026-07-31"))
  expect_equal(res$months_late, 2)
  expect_equal(res$late_fee, 5000)
  expect_equal(res$interest, 400)
  expect_equal(res$total_cost, 5400)
})

test_that("on time costs nothing and part months count", {
  expect_equal(late(filed = "2026-07-31")$total_cost, 0)
  expect_equal(late(filed = "2026-08-01")$months_late, 1)
  expect_equal(late(filed = "2026-08-31")$months_late, 1)
  expect_equal(late(filed = "2026-09-01")$months_late, 2)
  res <- late_filing_cost(0, 0, "2026-09-16", due_date = "2026-08-15")
  expect_equal(res$months_late, 2)
})

test_that("fee depends on income", {
  fee <- function(income) late(income, 0)$late_fee
  expect_equal(fee(250000), 0)
  expect_equal(fee(250001), 1000)
  expect_equal(fee(500000), 1000)
  expect_equal(fee(500001), 5000)
})

test_that("invalid input is an error", {
  expect_error(late(filed = "2027-01-01"), "31 December")
  expect_error(late(filed = "soon"), "filing_date")
  expect_error(late(unpaid = -1), "tax_unpaid")
  expect_error(late_filing_cost(1, 1, "2026-09-01"), "financial_year")
  expect_equal(nrow(late_filing_cost(numeric(), 1, "a", financial_year = 1)), 0)
})

test_that("print, summary and plot", {
  res <- late_filing_cost(
    c(1200000, 400000),
    0,
    "2026-09-15",
    financial_year = 2025
  )
  expect_s3_class(res, c("LATEFILE", "data.frame"), exact = TRUE)
  expect_output(print(res), "late_fee")
  expect_output(print(res["id"]), "id")
  s <- summary(res)
  expect_s3_class(s, "summary.LATEFILE")
  expect_equal(sum(s$returns), nrow(res))
  expect_equal(sum(s$late_fee), 6000)
  expect_output(print(s))
  expect_equal(nrow(summary(res[0, ])), 0)

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_identical(plot(res), res)
  expect_error(plot(res[0, ]), "Nothing")
  expect_error(plot(res["id"]), "columns")
})
