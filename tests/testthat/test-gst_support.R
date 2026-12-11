# Row checks, rates and overview figures behind the app, hand-computed.

bills <- data.frame(
  id = 1:3,
  amount = c(1000, 2000, 500),
  rate = c(18, 12, 5),
  supply_type = c("intra", "inter", "intra"),
  invoice_date = c("2026-04-01", "2026-04-01", "2026-05-10")
)
# 12% was withdrawn in September 2025
result <- suppressWarnings(gst_calculator(bills))

test_that("every bad GST row is listed, and the others still run", {
  x <- data.frame(
    id = 1:4,
    amount = c("1000", "abc", "-1", ""),
    rate = 18,
    inclusive = c("FALSE", "yes", "TRUE", "TRUE"),
    supply_type = c("intra", "intra", "local", "intra"),
    invoice_date = c("2026-04-01", "2026-04-01", "2026-04-01", "2026-02-30")
  )
  checked <- check_gst_rows(x)
  expect_equal(checked$errors$row, c(2, 2, 3, 3, 4, 4))
  expect_equal(
    checked$errors$column,
    c("amount", "inclusive", "amount", "supply_type", "amount", "invoice_date")
  )
  expect_equal(gst_calculator(checked$good)$total, 1180)
  expect_equal(check_gst_rows(x["id"])$errors$column, c("amount", "rate"))
})

test_that("GST rates used say whether each was in force", {
  used <- gst_rates_used(result)
  expect_equal(used$in_force, c(TRUE, FALSE, TRUE))
  expect_equal(is.na(used$source_id), c(FALSE, TRUE, FALSE))
  expect_equal(nrow(gst_rates_used()), nrow(gst_rates))
  expect_equal(nrow(gst_rates_used(result[0, ])), 0)
})

test_that("GST figures for the overview", {
  # GST 180 + 240 + 25 = 445 on 3500
  figures <- gst_indicators(result)
  expect_equal(figures$invoices, 3)
  expect_equal(figures$taxable_value, 3500)
  expect_equal(figures$igst, 240)
  expect_equal(figures$cgst, 102.5)
  expect_equal(figures$total, 3945)
  expect_equal(figures$average_rate, 100 * 445 / 3500)

  months <- gst_by(result, "month")
  expect_equal(months$month, c("2026-04", "2026-05"))
  expect_equal(months$gst_value, c(420, 25))
  expect_equal(gst_by(result, "rate")$rate, c(5, 12, 18))
  expect_equal(nrow(gst_by(result[0, ], "rate")), 0)
})

test_that("GST insights name the rows", {
  found <- gst_insights(result, largest = 2)
  expect_equal(found$rows[[1]], 2)
  expect_equal(found$rows[[2]], c(2, 1))
  expect_equal(found$amount, c(2240, 3420))
})
