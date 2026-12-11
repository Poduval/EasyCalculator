# Tax rules are data, so a typo in a table is a bug. These tests check the shape
# of the tables for every year, including years added later.

test_that("every regime and year has every rule", {
  sets <- tax_rule_sets()
  for (i in seq_len(nrow(sets))) {
    rules <- tax_rules(sets$tax_regime[i], sets$financial_year[i])
    label <- paste(sets$tax_regime[i], sets$financial_year[i])

    expect_gt(nrow(rules$slabs), 0, label = label)
    expect_gt(nrow(rules$surcharges), 0, label = label)
    # investment deductions exist in the old regime only
    deduction <- grepl("^deduction_", names(rules$limits))
    values <- unlist(rules$limits)
    expect_false(anyNA(values[!deduction]), label = label)
    expect_equal(
      all(!is.na(values[deduction])),
      sets$tax_regime[i] == "old",
      label = label
    )
  }
})

test_that("slabs start at 0, join up and end unbounded", {
  sets <- tax_rule_sets()
  for (i in seq_len(nrow(sets))) {
    s <- tax_rules(sets$tax_regime[i], sets$financial_year[i])$slabs
    label <- paste(sets$tax_regime[i], sets$financial_year[i])
    n <- nrow(s)

    expect_equal(s$income_min[1], 0, label = label)
    expect_equal(s$rate[1], 0, label = label)
    expect_equal(s$income_min[-1], s$income_max[-n], label = label)
    expect_equal(is.na(s$income_max), seq_len(n) == n, label = label)
    expect_false(is.unsorted(s$rate, strictly = TRUE), label = label)
  }
})

test_that("surcharge bands rise with income", {
  sets <- tax_rule_sets()
  for (i in seq_len(nrow(sets))) {
    b <- tax_rules(sets$tax_regime[i], sets$financial_year[i])$surcharges
    label <- paste(sets$tax_regime[i], sets$financial_year[i])

    expect_false(is.unsorted(b$income_min, strictly = TRUE), label = label)
    expect_false(is.unsorted(b$rate, strictly = TRUE), label = label)
  }
})

test_that("every rule has a known source", {
  for (d in list(
    tax_slabs,
    tax_surcharges,
    tax_limits,
    gst_rates,
    hra_limits
  )) {
    expect_true(all(d$source_id %in% rule_sources$source_id))
  }
})

test_that("tax rules stop at the last year that was checked", {
  for (d in list(tax_slabs, tax_surcharges, tax_limits)) {
    expect_false(anyNA(d$effective_to))
    expect_equal(max(d$effective_to), as.Date("2027-03-31"))
  }
  expect_equal(supported_years(), 2023:2026)
})

test_that("rule_lookup() includes both ends of a period", {
  rate_on <- function(day) rule_lookup(gst_rates, as.Date(day))$rate
  expect_true(12 %in% rate_on("2025-09-21"))
  expect_false(12 %in% rate_on("2025-09-22"))
  expect_true(40 %in% rate_on("2025-09-22"))
  expect_length(rate_on("2017-06-30"), 0)
})

test_that("rule_lookup() takes the latest correction", {
  rules <- data.frame(
    rule = "a",
    regime = "new",
    value = c(1, 2),
    effective_from = as.Date("2026-04-01"),
    effective_to = as.Date("2027-03-31"),
    recorded_on = as.Date(c("2026-04-01", "2026-05-01"))
  )
  expect_equal(rule_lookup(rules, as.Date("2026-06-01"))$value, 2)
  expect_equal(rule_lookup(rules[2:1, ], as.Date("2026-06-01"))$value, 2)
})

# The calculators read R/sysdata.rda, not the CSV files people edit. These two
# lines of defence stop the files drifting apart: a CSV edited without running
# data-raw/make_data.R, or a new CSV that was never added to `rule_keys` and so would
# silently not ship. Procedure: .claude/skills/update-rule-data/SKILL.md
test_that("sysdata.rda holds exactly the data in data-raw", {
  script <- test_path("..", "..", "data-raw", "make_data.R")
  # dev/ is not part of the built package, so this is skipped in R CMD check
  skip_if_not(file.exists(script))
  csv_dir <- test_path("..", "..", "data-raw")

  build <- new.env()
  sys.source(script, envir = build)
  tables <- build$check_rules(build$read_rules(csv_dir))

  # the file itself, not the loaded namespace, which may be an older install
  shipped <- new.env()
  load(test_path("..", "..", "R", "sysdata.rda"), envir = shipped)

  expect_setequal(
    names(tables),
    sub("[.]csv$", "", list.files(csv_dir, "[.]csv$"))
  )
  expect_setequal(ls(shipped), names(tables))
  for (name in names(tables)) {
    expect_equal(shipped[[name]], tables[[name]], info = name)
  }
})

test_that("HRA rules are shares for every supported year", {
  expect_true(all(hra_limits$value > 0 & hra_limits$value < 1))
  expect_false(anyNA(hra_limits$effective_to))
  for (fy in 2023:2026) {
    d <- rule_lookup(hra_limits, as.Date(paste0(fy, "-04-01")))
    expect_true(all(c("rent_over_salary", "salary_share_other") %in% d$rule))
    expect_false(anyDuplicated(d$rule) > 0)
    expect_equal(sum(d$value == 0.5), if (fy == 2026) 8 else 4, label = fy)
  }
})

test_that("senior slabs join up for every year", {
  for (fy in supported_years()) {
    for (age in c(60, 80)) {
      slabs <- tax_rules("old", fy, age)$slabs
      n <- nrow(slabs)
      expect_equal(slabs$income_min[1], 0)
      expect_equal(slabs$rate[1], 0)
      expect_equal(slabs$income_min[-1], slabs$income_max[-n])
      expect_true(is.na(slabs$income_max[n]))
    }
  }
})
