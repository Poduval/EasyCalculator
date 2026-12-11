# Row checks, rates and overview figures behind the app, hand-computed.

staff <- data.frame(
  id = 1:2,
  basic_da = c(600000, 900000),
  hra_received = c(300000, 400000),
  rent_paid = c(360000, 240000),
  city = c("Mumbai", "Jaipur")
)

test_that("every bad HRA row is listed, and the others still run", {
  x <- staff[c(1, 2, 2), ]
  x$id <- 1:3
  x$basic_da <- c("600000", "x", "900000")
  x$city <- c("Mumbai", "Jaipur", " ")
  x$financial_year <- c(2026, 2026, 1999)
  checked <- check_hra_rows(x)
  expect_equal(checked$errors$row, c(2, 3, 3))
  expect_equal(checked$errors$column, c("basic_da", "city", "financial_year"))
  expect_equal(hra_exemption(checked$good)$id, 1)
  expect_equal(
    check_hra_rows(staff["id"])$errors$column,
    c("basic_da", "hra_received", "rent_paid", "city")
  )
})

test_that("HRA figures and rates for the overview", {
  # exempt: least of 300000, 300000, 300000 and of 400000, 150000, 360000
  result <- hra_exemption(staff)
  figures <- hra_indicators(result)
  expect_equal(figures$exempt_HRA, 450000)
  expect_equal(figures$taxable_HRA, 250000)
  expect_equal(figures$share_exempt, 450000 / 700000)

  used <- hra_rates_used(result)
  expect_equal(used$value[used$rule == "rent_over_salary"], 0.1)
  expect_false(anyNA(used$label))
  expect_equal(nrow(hra_rates_used()), nrow(hra_limits))
})
