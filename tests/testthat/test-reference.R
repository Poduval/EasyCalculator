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

test_that("compare_regimes() results are unchanged", {
  res <- compare_regimes(
    data.frame(
      id = 1:5,
      annual_income = c(0, 1285000, 1500000, 5085000, 60000000),
      declared_80C = 150000
    )
  )
  expect_snapshot_value(as.list(res), style = "json2", tolerance = 1e-8)
})

test_that("hra_exemption() results are unchanged", {
  res <- hra_exemption(
    c(600000, 600000, 900000),
    c(300000, 300000, 100000),
    c(360000, 240000, 600000),
    c("Mumbai", "Pune", "Jaipur"),
    financial_year = 2025
  )
  expect_snapshot_value(as.list(res), style = "json2", tolerance = 1e-8)
})

test_that("the other calculators' results are unchanged", {
  results <- list(
    loan = loan_schedular(c(1e6, 5e5), 9, c(60, 12)),
    late = late_filing_cost(
      1200000,
      20000,
      "2026-09-15",
      financial_year = 2025
    ),
    house = house_property_income(360000, 20000, 500000, tax_regime = "old"),
    gratuity = gratuity_payable(c(50000, 520000), c(7, 20)),
    interest = interest_value(1e5, 10, 3, type = "compound"),
    lumpsum = lumpsum_value(1e5, 12, 5),
    sip = sip_value(10000, 12, 10),
    growth = cagr(1e5, 2e5, 5)
  )
  results$late$due_date <- format(results$late$due_date)
  results$late$filing_date <- format(results$late$filing_date)
  for (res in results) {
    expect_snapshot_value(
      as.list(as.data.frame(res)),
      style = "json2",
      tolerance = 1e-8
    )
  }
})
