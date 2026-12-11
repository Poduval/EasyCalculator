test_that("growth rate between two values", {
  # 2^(1/5) - 1
  expect_equal(round(cagr(1e5, 2e5, 5)$cagr, 2), 14.87)
  expect_equal(cagr(100, 121, 2)$cagr, 10)
  expect_equal(cagr(100, 0, 2)$cagr, -100)
  expect_error(cagr(0, 1, 1), "start_value")
  expect_error(cagr(1, 1, 0), "years")
})

test_that("print, summary and plot", {
  res <- cagr(c(100, 200), c(121, 242), 2)
  expect_s3_class(res, c("CAGR", "data.frame"), exact = TRUE)
  expect_output(print(res), "cagr")
  expect_output(print(res["id"]), "id")
  s <- summary(res)
  expect_s3_class(s, "summary.CAGR")
  expect_equal(sum(s$rows), nrow(res))
  expect_equal(sum(s$end_value), 363)
  expect_output(print(s))
  expect_equal(nrow(summary(res[0, ])), 0)

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_identical(plot(res), res)
  expect_error(plot(res[0, ]), "Nothing")
  expect_error(plot(res["id"]), "columns")
})
