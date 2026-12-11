test_that("gratuity for covered and other employees", {
  # 15 / 26 * 50000 * 7, and 0.5 * 50000 * 7
  res <- gratuity_payable(50000, 7)
  expect_equal(round(res$payable), 201923)
  expect_equal(res$taxable, 0)
  expect_equal(gratuity_payable(50000, 7, covered = FALSE)$payable, 175000)
  res <- gratuity_payable(50000, 7, received = 300000)
  expect_equal(round(res$taxable), 98077)
})

test_that("part years count only above six months, if covered", {
  expect_equal(gratuity_payable(26000, 7.5)$counted_years, 7)
  expect_equal(gratuity_payable(26000, 7 + 7 / 12)$counted_years, 8)
  expect_equal(gratuity_payable(26000, 7.9, covered = FALSE)$counted_years, 7)
  expect_equal(gratuity_payable(26000, 7 + 7 / 12)$payable, 120000)
})

test_that("limit and government employees", {
  # 15 / 26 * 520000 * 20 = 6000000, above the 20 lakh limit
  res <- gratuity_payable(520000, 20, received = 6e6)
  expect_equal(res$exempt, 2e6)
  expect_equal(res$taxable, 4e6)
  expect_equal(gratuity_payable(520000, 20)$payable, 2e6)
  res <- gratuity_payable(520000, 20, government = TRUE, received = 6e6)
  expect_equal(res$exempt, 6e6)
  expect_error(gratuity_payable(1, 1, financial_year = 2022), "2022")
  expect_error(gratuity_payable(1, 1, covered = NA), "covered")
  expect_error(gratuity_payable(1, 1, received = -1), "received")
})

test_that("print, summary and plot", {
  res <- gratuity_payable(c(26000, 52000), 10)
  expect_s3_class(res, c("GRATUITY", "data.frame"), exact = TRUE)
  expect_output(print(res), "payable")
  expect_output(print(res["id"]), "id")
  s <- summary(res)
  expect_s3_class(s, "summary.GRATUITY")
  expect_equal(sum(s$employees), nrow(res))
  expect_equal(sum(s$exempt), 450000)
  expect_output(print(s))
  expect_equal(nrow(summary(res[0, ])), 0)

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_identical(plot(res), res)
  expect_error(plot(res[0, ]), "Nothing")
  expect_error(plot(res["id"]), "columns")
})
