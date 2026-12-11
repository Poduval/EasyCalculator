test_that("monthly investments grow from the start of each month", {
  # 10000 * (1.01^120 - 1) / 0.01 * 1.01
  res <- sip_value(10000, 12, 10)
  expect_equal(round(res$value), 2323391)
  expect_equal(res$invested, 1200000)
  # one month: 10000 * 1.01
  expect_equal(sip_value(10000, 12, 1 / 12)$value, 10100)
  expect_equal(sip_value(10000, 0, 2)$value, 240000)
  expect_error(sip_value(1, 1, 0.1), "whole number of months")
  expect_error(sip_value(-1, 1, 1), "monthly")
})

test_that("print, summary and plot", {
  res <- sip_value(c(1000, 2000), 0, 1)
  expect_s3_class(res, c("SIP", "data.frame"), exact = TRUE)
  expect_output(print(res), "value")
  expect_output(print(res["id"]), "id")
  s <- summary(res)
  expect_s3_class(s, "summary.SIP")
  expect_equal(sum(s$rows), nrow(res))
  expect_equal(sum(s$invested), 36000)
  expect_output(print(s))
  expect_equal(nrow(summary(res[0, ])), 0)

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_identical(plot(res), res)
  expect_error(plot(res[0, ]), "Nothing")
  expect_error(plot(res["id"]), "columns")
})
