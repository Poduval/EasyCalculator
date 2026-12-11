test_that("a one-time investment compounds yearly", {
  # 100000 * 1.12^5
  expect_equal(lumpsum_value(1e5, 12, 5)$value, 176234.16832)
  expect_equal(lumpsum_value(1e5, 12, 5)$gain, 76234.16832)
  expect_equal(lumpsum_value(1e5, 12, 0)$value, 1e5)
  expect_equal(lumpsum_value(0, 12, 5)$value, 0)
  expect_error(lumpsum_value(1, -1, 5), "rate")
  expect_error(lumpsum_value(1, 1, 5, foo = 1), "unused")
})

test_that("print, summary and plot", {
  res <- lumpsum_value(c(1e5, 2e5), 10, 1)
  expect_s3_class(res, c("LUMPSUM", "data.frame"), exact = TRUE)
  expect_output(print(res), "value")
  expect_output(print(res["id"]), "id")
  s <- summary(res)
  expect_s3_class(s, "summary.LUMPSUM")
  expect_equal(sum(s$rows), nrow(res))
  expect_equal(sum(s$gain), 30000)
  expect_output(print(s))
  expect_equal(nrow(summary(res[0, ])), 0)

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_identical(plot(res), res)
  expect_error(plot(res[0, ]), "Nothing")
  expect_error(plot(res["id"]), "columns")
})
