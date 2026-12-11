let_out <- function(regime, interest = 500000) {
  house_property_income(
    360000,
    municipal_tax = 20000,
    loan_interest = interest,
    tax_regime = regime
  )
}

test_that("let out property: loss set off in the old regime only", {
  # 340000 - 102000 - 500000
  res <- let_out("old")
  expect_equal(res$net_annual_value, 340000)
  expect_equal(res$standard_deduction, 102000)
  expect_equal(res$income_from_property, -262000)
  expect_equal(res$loss_set_off, 200000)
  expect_equal(res$loss_carried_forward, 62000)
  res <- let_out("new")
  expect_equal(res$income_from_property, -262000)
  expect_equal(res$loss_set_off, 0)
  expect_equal(res$loss_carried_forward, 0)
  # a profit has nothing to set off
  expect_equal(let_out("new", 0)$income_from_property, 238000)
})

test_that("self occupied property", {
  own <- function(regime) {
    house_property_income(
      0,
      loan_interest = 250000,
      use = "self_occupied",
      tax_regime = regime
    )
  }
  expect_equal(own("old")$income_from_property, -200000)
  expect_equal(own("old")$loss_carried_forward, 0)
  expect_equal(own("new")$income_from_property, 0)
  expect_error(
    house_property_income(1, use = "self_occupied"),
    "annual_rent"
  )
})

test_that("invalid input is an error", {
  expect_error(house_property_income(-1), "annual_rent")
  expect_error(house_property_income(1, use = "empty"), "use")
  expect_error(house_property_income(1, tax_regime = "x"), "tax_regime")
  expect_error(house_property_income(1, financial_year = 2022), "2022")
})

test_that("print, summary and plot", {
  res <- house_property_income(c(100000, 200000))
  expect_s3_class(res, c("HOUSE", "data.frame"), exact = TRUE)
  expect_output(print(res), "income_from_property")
  expect_output(print(res["id"]), "id")
  s <- summary(res)
  expect_s3_class(s, "summary.HOUSE")
  expect_equal(sum(s$properties), nrow(res))
  expect_equal(sum(s$income_from_property), 210000)
  expect_output(print(s))
  expect_equal(nrow(summary(res[0, ])), 0)

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_identical(plot(res), res)
  expect_error(plot(res[0, ]), "Nothing")
  expect_error(plot(res["id"]), "columns")
})
