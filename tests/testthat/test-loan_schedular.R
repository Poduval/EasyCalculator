loan <- function(...) {
  loan_schedular(1000000, 9, 60, start_date = "2026-05-05", ...)
}
prepay <- data.frame(month = 12, amount = 100000)

test_that("EMI, interest and schedule", {
  res <- loan()
  expect_equal(round(res$emi, 2), 20758.36)
  expect_equal(round(res$total_interest), 245501)
  expect_equal(res$months_paid, 60)
  s <- schedule(res)
  expect_equal(nrow(s), 60)
  # first month: 1000000 * 0.09 / 12
  expect_equal(s$interest[1], 7500)
  expect_equal(round(s$principal[1], 2), 13258.36)
  expect_equal(s$closing_balance[60], 0)
  expect_equal(s$date[c(1, 60)], as.Date(c("2026-05-01", "2031-04-01")))
})

test_that("yearly totals follow the financial year", {
  y <- schedule(loan(), by = "year")
  expect_equal(y$financial_year, 2026:2031)
  expect_equal(sum(y$principal), 1000000)
  # April 2027 belongs to FY 2027-28
  expect_equal(y$interest[1], sum(schedule(loan())$interest[1:11]))
  expect_error(
    schedule(loan_schedular(1000, 9, 12), by = "year"),
    "start_date"
  )
})

test_that("prepayment shortens the term or lowers the EMI", {
  res <- loan(prepayments = prepay)
  expect_equal(res$months_paid, 54)
  expect_equal(round(res$interest_saved, -1), 40070)
  res <- loan(prepayments = prepay, prepay_mode = "emi")
  expect_equal(res$months_paid, 60)
  expect_equal(round(res$interest_saved), 19448)
  expect_equal(round(schedule(res)$emi[13], 2), 18269.85)
  # more than the balance closes the loan
  res <- loan(prepayments = data.frame(month = 1, amount = 5e6))
  expect_equal(res$months_paid, 1)
  expect_equal(res$total_paid, 1007500)
})

test_that("zero rate, one month and many loans", {
  expect_equal(loan_schedular(1200, 0, 12)$emi, 100)
  expect_equal(loan_schedular(1000, 12, 1)$total_paid, 1010)
  both <- loan_schedular(c(1000000, 500000), 9, c(60, 12))
  alone <- loan_schedular(500000, 9, 12)
  expect_equal(both$total_interest[2], alone$total_interest)
  expect_equal(nrow(schedule(both[2, ])), 12)
  expect_equal(nrow(loan_schedular(numeric(), 9, 12)), 0)
})

test_that("invalid input is an error", {
  expect_error(loan_schedular(-1, 9, 12), "principal")
  expect_error(loan_schedular(1, 9, 0), "months")
  expect_error(loan_schedular(1, 9, 12, prepay_mode = "x"), "prepay_mode")
  expect_error(
    loan_schedular(1, 9, 12, prepayments = data.frame(month = 0, amount = 1)),
    "month"
  )
  expect_error(loan_schedular(1, 9, 12, start_date = "May"), "start_date")
  expect_error(schedule(loan(), by = "week"), "by")
})

test_that("print, summary and plot", {
  res <- loan_schedular(c(1200, 2400), 0, 12)
  expect_s3_class(res, c("LOAN", "data.frame"), exact = TRUE)
  expect_output(print(res), "emi")
  expect_output(print(res["id"]), "id")
  s <- summary(res)
  expect_s3_class(s, "summary.LOAN")
  expect_equal(sum(s$loans), nrow(res))
  expect_equal(sum(s$principal), 3600)
  expect_output(print(s))
  expect_equal(nrow(summary(res[0, ])), 0)

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_identical(plot(res), res)
  expect_error(plot(res[0, ]), "Nothing")
  expect_error(plot(res["id"]), "columns")
})
