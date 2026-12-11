# A record of what the calculators return today, so that a refactor cannot
# change a result unnoticed. It does not show the values are right: the
# hand-computed tests do that. After an intended change, review the difference
# with `testthat::snapshot_review("reference")`.

test_that("tax_payable() results are unchanged", {
  x <- expand.grid(
    annual_income = c(0, 550001, 750100, 1285000, 5085000, 60000000),
    financial_year = 2023:2026,
    tax_regime = c("new", "old"),
    stringsAsFactors = FALSE
  )
  x$id <- seq_len(nrow(x))
  x$declared_80C <- rep_len(c(0, 200000, NA), nrow(x))
  x$declared_NPS <- rep_len(c(60000, 0), nrow(x))

  expect_snapshot_value(
    as.list(tax_payable(x)),
    style = "json2",
    tolerance = 1e-8
  )
})

test_that("gst_calculator() results are unchanged", {
  x <- expand.grid(
    amount = c(0, 50, 999.99, 12345.67),
    rate = c(0.25, 5, 18, 40),
    inclusive = c(FALSE, TRUE),
    supply_type = c("intra", "inter"),
    stringsAsFactors = FALSE
  )
  x$id <- seq_len(nrow(x))
  x$invoice_date <- gst_day

  for (round_tax in c(FALSE, TRUE)) {
    res <- gst_calculator(x, round_tax = round_tax)
    res$invoice_date <- format(res$invoice_date)
    expect_snapshot_value(as.list(res), style = "json2", tolerance = 1e-8)
  }
})
