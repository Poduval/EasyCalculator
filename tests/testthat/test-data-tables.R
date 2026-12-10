# Tax rules are data, so a typo in a table is a bug. These tests check the shape
# of the tables for every year, including years added later.

test_that("every regime and year is present in every tax table", {
  key <- function(d) sort(unique(paste(d$tax_regime, d$financial_year)))
  expected <- key(data.taxslabs)

  expect_equal(key(data.taxrebate), expected)
  expect_equal(key(data.taxrebate_under87A), expected)
  expect_equal(key(data.surcharge), expected)
  # investment deductions exist in the old regime only
  expect_equal(
    key(data.rebate_on_investments),
    grep("^old ", expected, value = TRUE)
  )
})

test_that("slabs start at 0, join up and end unbounded", {
  rules <- tax_rule_sets()
  for (i in seq_len(nrow(rules))) {
    s <- plyr::join(
      rules[i, ],
      data.taxslabs,
      by = c("tax_regime", "financial_year"),
      type = "inner"
    )
    label <- paste(rules$tax_regime[i], rules$financial_year[i])
    n <- nrow(s)

    expect_equal(s$slab.min[1], 0, label = label)
    expect_equal(s$slab.percent[1], 0, label = label)
    expect_equal(s$slab.min[-1], s$slab.max[-n], label = label)
    expect_equal(is.na(s$slab.max), seq_len(n) == n, label = label)
    expect_false(is.unsorted(s$slab.percent, strictly = TRUE), label = label)
  }
})

test_that("surcharge bands rise with income", {
  bands <- split(
    data.surcharge,
    paste(data.surcharge$tax_regime, data.surcharge$financial_year)
  )
  for (label in names(bands)) {
    b <- bands[[label]]
    expect_false(is.unsorted(b$income.min, strictly = TRUE), label = label)
    expect_false(
      is.unsorted(b$surcharge.percent, strictly = TRUE),
      label = label
    )
  }
})

test_that("there is one standard deduction and one 87A rule per regime and year", {
  for (d in list(data.taxrebate, data.taxrebate_under87A)) {
    expect_equal(anyDuplicated(d[c("tax_regime", "financial_year")]), 0)
  }
})

test_that("GST rate periods are valid dates in order", {
  from <- as.Date(data.gstrates$effective_from)
  to <- as.Date(data.gstrates$effective_to)

  expect_false(anyNA(from))
  expect_equal(is.na(to), is.na(data.gstrates$effective_to))
  expect_true(all(is.na(to) | to >= from))
  expect_equal(anyDuplicated(data.gstrates$rate), 0)
})
