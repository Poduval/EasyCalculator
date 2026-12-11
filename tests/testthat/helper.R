# Shared by all test files. testthat sources this before running the tests.

# a fixed invoice date, so results do not depend on the day the tests run
gst_day <- "2026-04-01"

# one old regime taxpayer; pass `declared_*` columns through `...`
old_taxpayer <- function(annual_income, ...) {
  data.frame(
    id = seq_along(annual_income),
    annual_income = annual_income,
    tax_regime = "old",
    ...
  )
}

# every regime and financial year that has tax slabs
tax_rule_sets <- function() {
  expand.grid(
    tax_regime = unique(tax_slabs$regime),
    financial_year = supported_years(),
    stringsAsFactors = FALSE
  )
}
