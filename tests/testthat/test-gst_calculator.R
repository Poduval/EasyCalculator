# Expected values are hand-computed. `gst_day` is defined in helper.R.

test_that("GST is added and split into CGST and SGST within a state", {
  res <- gst_calculator(10000, rate = 18, invoice_date = gst_day)
  expect_equal(res$taxable_value, 10000)
  expect_equal(res$cgst, 900)
  expect_equal(res$sgst, 900)
  expect_equal(res$igst, 0)
  expect_equal(res$gst_value, 1800)
  expect_equal(res$total, 11800)
})

test_that("supply between states is charged as IGST", {
  res <- gst_calculator(
    10000,
    rate = 18,
    supply_type = "inter",
    invoice_date = gst_day
  )
  expect_equal(res$cgst, 0)
  expect_equal(res$sgst, 0)
  expect_equal(res$igst, 1800)
  expect_equal(res$total, 11800)
})

test_that("GST is extracted from an inclusive price", {
  res <- gst_calculator(
    11800,
    rate = 18,
    inclusive = TRUE,
    invoice_date = gst_day
  )
  expect_equal(res$taxable_value, 10000)
  expect_equal(res$gst_value, 1800)
  expect_equal(res$total, 11800)

  # 1000 / 1.05 = 952.38, GST 47.62, each half 23.81
  res <- gst_calculator(
    1000,
    rate = 5,
    inclusive = TRUE,
    invoice_date = gst_day
  )
  expect_equal(round(res$taxable_value, 2), 952.38)
  expect_equal(round(res$cgst, 2), 23.81)
  expect_equal(round(res$sgst, 2), 23.81)
  expect_equal(res$total, 1000)
})

test_that("rounding is per tax head, to the nearest rupee", {
  # 23.81 + 23.81 round to 24 + 24, so the total is 952.38 + 48
  res <- gst_calculator(
    1000,
    rate = 5,
    inclusive = TRUE,
    invoice_date = gst_day,
    round_tax = TRUE
  )
  expect_equal(res$cgst, 24)
  expect_equal(res$sgst, 24)
  expect_equal(round(res$total, 2), 1000.38)
})

test_that("50 paise rounds up", {
  # 5% of 50 is 2.50 (round() would give 2)
  res <- gst_calculator(
    50,
    rate = 5,
    supply_type = "inter",
    invoice_date = gst_day,
    round_tax = TRUE
  )
  expect_equal(res$igst, 3)
})

test_that("vector input recycles single values and takes one rate per amount", {
  res <- gst_calculator(c(1000, 2000), rate = c(5, 18), invoice_date = gst_day)
  expect_equal(res$id, 1:2)
  expect_equal(res$gst_value, c(50, 360))
})

test_that("data.frame method handles mixed rows and keeps id order", {
  x <- data.frame(
    id = c("b", "a"),
    amount = c(10000, 11800),
    rate = c(18, 18),
    inclusive = c(FALSE, TRUE),
    supply_type = c("intra", "inter"),
    invoice_date = gst_day
  )
  res <- gst_calculator(x)
  expect_equal(res$id, c("b", "a"))
  expect_equal(res$cgst, c(900, 0))
  expect_equal(res$igst, c(0, 1800))
  expect_equal(res$total, c(11800, 11800))
})

test_that("data.frame method defaults to an exclusive intra-state supply", {
  res <- suppressWarnings(
    gst_calculator(data.frame(id = 1, amount = 100, rate = 18))
  )
  expect_false(res$inclusive)
  expect_equal(res$supply_type, "intra")
  expect_equal(res$invoice_date, Sys.Date())
  expect_equal(res$total, 118)
})

test_that("rates warn only outside the period they were in force", {
  expect_no_warning(gst_calculator(100, 28, invoice_date = "2026-01-31"))
  expect_warning(
    gst_calculator(100, 28, invoice_date = "2026-02-01"),
    "28% on 2026-02-01"
  )
  expect_no_warning(gst_calculator(100, 12, invoice_date = "2025-09-21"))
  expect_warning(gst_calculator(100, 12, invoice_date = "2025-09-22"), "12%")
  expect_no_warning(gst_calculator(100, 40, invoice_date = "2025-09-22"))
  expect_warning(gst_calculator(100, 40, invoice_date = "2025-09-21"), "40%")
  expect_warning(gst_calculator(100, 5, invoice_date = "2017-06-30"), "5%")
})

test_that("a rate that is not in force is still applied", {
  expect_warning(res <- gst_calculator(100, 7, invoice_date = gst_day), "7%")
  expect_equal(res$total, 107)
})

test_that("input validation", {
  expect_error(gst_calculator(data.frame(id = 1)), "Mandatory fields")
  expect_error(gst_calculator(100), "`rate` is required")
  expect_error(gst_calculator("100", 18), "`x` must be numeric")
  expect_error(gst_calculator(-1, 18), "`amount`")
  expect_error(gst_calculator(NA_real_, 18), "`amount`")
  expect_error(gst_calculator(100, -5), "`rate`")
  expect_error(gst_calculator(100, 18, inclusive = NA), "`inclusive`")
  expect_error(gst_calculator(100, 18, supply_type = "bogus"), "supply_type")
  expect_error(gst_calculator(c(1, 2, 3), c(5, 18)), "length")
  expect_error(gst_calculator(100, 18, round_tax = NA), "`round_tax`")
  expect_error(
    gst_calculator(100, 18, invoice_date = "31/12/2025"),
    "invoice_date"
  )
  expect_error(gst_calculator(100, 18, inclusve = TRUE), "unused argument")
  expect_error(
    gst_calculator(data.frame(id = 1, amount = 1, rate = 5), rate = 18),
    "unused argument"
  )
})

test_that("output has class GST and prints a subset of columns", {
  res <- gst_calculator(100, 18, invoice_date = gst_day)
  expect_s3_class(res, "GST")
  expect_s3_class(res, "data.frame")
  expect_false(any(grepl("invoice_date", capture.output(print(res)))))
  expect_true(any(grepl("rate", capture.output(print(res)))))
  expect_true(any(grepl(
    "invoice_date",
    capture.output(print(res, partial = FALSE))
  )))
})

test_that("invoice dates are accepted as Date, string or factor", {
  for (day in list(as.Date(gst_day), gst_day, factor(gst_day))) {
    res <- gst_calculator(100, 18, invoice_date = day)
    expect_equal(res$invoice_date, as.Date("2026-04-01"))
  }
  expect_error(
    gst_calculator(100, 18, invoice_date = "2026-02-30"),
    "invoice_date"
  )
})

test_that("each rate warning case is reported once", {
  expect_warning(
    gst_calculator(c(1, 2, 3), 7, invoice_date = gst_day),
    "applied anyway\\): 7% on 2026-04-01$"
  )
})

test_that("empty input gives an empty result", {
  res <- gst_calculator(numeric(0), 18, invoice_date = gst_day)
  expect_s3_class(res, "GST")
  expect_equal(nrow(res), 0)
})

test_that("output columns are stable", {
  expect_named(
    gst_calculator(100, 18, invoice_date = gst_day),
    c(
      "id",
      "amount",
      "rate",
      "inclusive",
      "supply_type",
      "invoice_date",
      "taxable_value",
      "cgst",
      "sgst",
      "igst",
      "gst_value",
      "total"
    )
  )
})

test_that("printing a result with columns removed does not fail", {
  result <- gst_calculator(100, rate = 18)
  expect_output(print(result[, c("id", "amount")]), "amount")
  expect_output(print(result[, c("amount", "total")]), "118")
})

test_that("print returns the whole result invisibly", {
  result <- gst_calculator(100, 18, invoice_date = gst_day)
  capture.output(returned <- withVisible(print(result)))
  expect_false(returned$visible)
  expect_identical(returned$value, result)
})

test_that("summary() totals each supply type and rate", {
  # intra 18%: 1000 + 2000, GST 540. inter 5%: 100, GST 5
  res <- gst_calculator(
    c(1000, 100, 2000),
    rate = c(18, 5, 18),
    supply_type = c("intra", "inter", "intra"),
    invoice_date = gst_day
  )
  s <- summary(res)
  expect_s3_class(s, "summary.GST")
  expect_equal(s$supply_type, c("inter", "intra"))
  expect_equal(s$rate, c(5, 18))
  expect_equal(s$bills, c(1, 2))
  expect_equal(s$taxable_value, c(100, 3000))
  expect_equal(s$cgst, c(0, 270))
  expect_equal(s$igst, c(5, 0))
  expect_equal(s$total, c(105, 3540))
  expect_output(print(s), "GST summary")
})

test_that("summary() handles empty input and removed columns", {
  empty <- gst_calculator(numeric(0), 18, invoice_date = gst_day)
  expect_equal(nrow(summary(empty)), 0)
  res <- gst_calculator(100, 18, invoice_date = gst_day)
  expect_s3_class(summary(res[, c("id", "total")]), "table")
})

test_that("plot() draws few and many bills", {
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  few <- gst_calculator(c(100, 200), 18, invoice_date = gst_day)
  expect_identical(expect_invisible(plot(few)), few)
  expect_no_error(plot(few, main = "Mine"))
  expect_no_error(plot(gst_calculator(1:30, 18, invoice_date = gst_day)))
  expect_error(
    plot(gst_calculator(numeric(0), 18, invoice_date = gst_day)),
    "Nothing to plot"
  )
  expect_error(plot(few[, c("id", "total")]), "needs the columns")
})
