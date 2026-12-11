# Annual amounts; salary is basic plus DA. Exempt HRA is the least of: HRA
# received, rent above 10% of salary, and 50% or 40% of salary.

hra <- function(rent = 360000, city = "Mumbai", fy = 2025, received = 300000) {
  hra_exemption(600000, received, rent, city, financial_year = fy)
}

test_that("the least of the three amounts is exempt", {
  # min(300000, 360000 - 60000, 50% of 600000)
  expect_equal(hra()$exempt_HRA, 300000)
  # HRA received is least
  expect_equal(hra(received = 100000)$exempt_HRA, 100000)
  # rent: 240000 - 60000
  res <- hra(rent = 240000)
  expect_equal(res$exempt_HRA, 180000)
  expect_equal(res$taxable_HRA, 120000)
  # share of salary: 40% of 600000
  expect_equal(hra(city = "Jaipur")$exempt_HRA, 240000)
})

test_that("rent at or below 10% of salary exempts nothing", {
  expect_equal(hra(rent = 60000)$exempt_HRA, 0)
  expect_equal(hra(rent = 60001)$exempt_HRA, 1)
  expect_equal(hra(rent = 0)$exempt_HRA, 0)
})

test_that("the 50% cities depend on the financial year", {
  for (city in c("Bengaluru", "Hyderabad", "Pune", "Ahmedabad")) {
    expect_equal(hra(city = city)$exempt_HRA, 240000, label = city)
    expect_equal(hra(city = city, fy = 2026)$exempt_HRA, 300000, label = city)
  }
})

test_that("city names ignore case, spaces and old spellings", {
  cities <- c(
    " DELHI ",
    "New Delhi",
    "Bombay",
    "Calcutta",
    "Madras",
    "Bangalore"
  )
  res <- hra_exemption(
    rep(600000, 6),
    300000,
    360000,
    cities,
    financial_year = 2026
  )
  expect_equal(res$salary_share, rep(0.5, 6))
})

test_that("both methods agree and each row stands alone", {
  x <- data.frame(
    id = c("a", "b"),
    basic_da = 600000,
    hra_received = 300000,
    rent_paid = 360000,
    city = "Pune",
    financial_year = c(2025, 2026)
  )
  res <- hra_exemption(x)
  expect_s3_class(res, c("HRA", "data.frame"), exact = TRUE)
  expect_equal(res$exempt_HRA, c(240000, 300000))
  expect_equal(res$id, c("a", "b"))
  # the default year is 2026
  x$financial_year <- NULL
  expect_equal(hra_exemption(x)$exempt_HRA, c(300000, 300000))
})

test_that("zero, large and empty input", {
  expect_equal(hra_exemption(0, 0, 0, "Delhi")$exempt_HRA, 0)
  # min(5e7, 6e7 - 1e7, 5e7)
  expect_equal(hra_exemption(1e8, 5e7, 6e7, "Delhi")$exempt_HRA, 5e7)
  expect_equal(nrow(hra_exemption(numeric(), numeric(), numeric(), "a")), 0)
})

test_that("invalid input is an error", {
  expect_error(hra_exemption(-1, 0, 0, "Delhi"), "basic_da")
  expect_error(hra_exemption(1, NA_real_, 0, "Delhi"), "hra_received")
  expect_error(hra_exemption(1, 0, Inf, "Delhi"), "rent_paid")
  expect_error(hra_exemption("1", 0, 0, "Delhi"), "basic_da")
  expect_error(hra_exemption(1, 0, 0, NA), "city")
  expect_error(hra_exemption(1, 0, 0, " "), "city")
  expect_error(hra_exemption(1, 0, 0, "Delhi", financial_year = 2022), "2022")
  expect_error(hra_exemption(c(1, 2, 3), c(1, 2), 0, "a"), "hra_received")
  expect_error(hra_exemption(1, 0, 0, "Delhi", other = 2), "unused")
  expect_error(hra_exemption(data.frame(id = 1)), "Mandatory")
  x <- data.frame(
    id = c(1, 1),
    basic_da = 1,
    hra_received = 1,
    rent_paid = 1,
    city = "Delhi"
  )
  expect_error(hra_exemption(x), "unique")
})

test_that("print, summary and plot", {
  res <- hra_exemption(
    c(600000, 600000),
    300000,
    c(360000, 240000),
    "Delhi",
    financial_year = 2025
  )
  expect_output(print(res), "exempt_HRA")
  expect_output(print(res[c("id", "city")]), "Delhi")
  s <- summary(res)
  expect_s3_class(s, "summary.HRA")
  expect_equal(s$employees, 2)
  expect_equal(s$hra_received, 600000)
  expect_equal(s$exempt_HRA, 480000)
  expect_equal(s$taxable_HRA, 120000)
  expect_output(print(s), "HRA")
  expect_equal(nrow(summary(res[0, ])), 0)

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_identical(plot(res), res)
  expect_error(plot(res[0, ]), "Nothing")
  expect_error(plot(res["id"]), "columns")
})
