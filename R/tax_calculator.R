# ==== GLOBAL VARIABLES ====
#' @importFrom utils globalVariables
NULL

globalVariables(c(
  "annual_income",
  "taxable_amount",
  "tax_value",
  "limit_under_basic_exmption",
  "standard_deduction",
  "rebate_under_investments",
  "rebate_under_87A",
  "limit_under_87A",
  "rebate_87a_max",
  "rebate_87a_income_limit",
  "rebate_87a_marginal_relief",
  "cess_rate",
  "tax_surcharge",
  "surcharge",
  # rule tables in sysdata.rda
  "tax_slabs",
  "tax_senior_slabs",
  "tax_surcharges",
  "tax_limits",
  "basic_da",
  "employer_type"
))

# ==== FUNCTIONS ====

#' @rdname tax_payable
#' @name tax_payable
#' @title Method to calculate final payable tax
#' @description Income tax calculator. Returns the tax amount payable under the
#' old or new regime, for a numeric vector of incomes or a data frame.
#' @param x annual income (numeric vector), or a data frame with the columns
#'   `id` (no repeats) and `annual_income`, and optionally `financial_year`,
#'   `tax_regime` and the investment columns `declared_NPS`, `declared_80C`,
#'   `declared_80D`, `declared_24B` and `declared_80TTA` (old regime only).
#'
#'   Employer NPS contribution, 80CCD(2), goes in `declared_80CCD2` and applies
#'   in both regimes. It also needs `basic_da` (basic salary plus dearness
#'   allowance) and takes `employer_type`, `"other"` (default) or
#'   `"government"`; `annual_income` must include the contribution. Exempt HRA,
#'   for example from [hra_exemption()], goes in `exempt_HRA` and lowers old
#'   regime tax only.
#'
#'   `age` is the age reached in the financial year, under 60 if not given. From
#'   60 the old regime has higher nil slabs, and interest on deposits goes in
#'   `declared_80TTB` in place of `declared_80TTA`. New regime slabs do not
#'   depend on age.
#'
#'   An income must be numeric, zero or more and finite; a missing (`NA`)
#'   income gives a missing tax. Without the optional columns the year is 2026
#'   and the regime is `"new"`; a value with no tax rules, including `NA`, is an
#'   error.
#'   A missing (`NA`) investment counts as 0, a negative one is an error, other
#'   `declared_` columns are ignored with a warning, and any other column is
#'   ignored.
#' @param ... must be empty; anything here gives a warning
#'
#' @return a data frame of class `ITR`, one row per taxpayer, with the columns
#'   `id`, `financial_year`, `tax_regime`, `annual_income`, `taxable_amount`,
#'   `tax_value` (the tax payable, including cess),
#'   `limit_under_basic_exmption` (the standard deduction),
#'   `investments_declared`, `rebate_under_investments`,
#'   `limit_under_investments`, `tax_from_income_slab`, `rebate_under_87A`,
#'   `limit_under_87A`, `surcharge` (rupees) and `tax_surcharge` (cess rate).
#'   The two `_under_investments` columns are `NA` where no deduction applies,
#'   as in the new regime. `limit_under_87A` is the same amount as
#'   `rebate_under_87A`, or `NA` where there is no rebate; it is not the legal
#'   maximum. If `exempt_HRA` was supplied, it is returned too (`NA` in the new
#'   regime). `age` is returned if it was supplied.
#'
#' @examples
#' library(EasyCalculator)
#' tax_payable(1150000)
#' tax_payable(1150000, tax_regime = "old")
#'
#' people <- data.frame(
#'   id = 1:3,
#'   annual_income = c(1400000, 2000000, 3000000)
#' )
#' tax_payable(people)
#'
#' @export
#'
tax_payable <- function(x, ...) UseMethod("tax_payable")

#' @rdname tax_payable
#' @param financial_year financial year for which tax needs to be calculated,
#'   given as the year it starts in: 2026 means FY 2026-27. Available: 2023 to
#'   2026. Used for numeric input; a data frame carries its own column.
#' @param tax_regime `"new"` or `"old"`. Used for numeric input; a data frame
#'   carries its own column.
#' @param age age reached in the financial year; `NULL` means under 60
#' @export
#'
tax_payable.default <- function(
  x,
  financial_year = 2026,
  tax_regime = "new",
  age = NULL,
  ...
) {
  chkDots(...)
  stopifnot(
    length(tax_regime) == 1,
    length(financial_year) == 1,
    tax_regime %in% unique(tax_slabs$regime),
    financial_year %in% supported_years()
  )

  n <- length(x)
  x <- data.frame(
    id = seq_along(x),
    annual_income = x,
    financial_year = rep(financial_year, n),
    tax_regime = rep(tax_regime, n)
  )
  if (!is.null(age)) {
    stopifnot(length(age) == 1)
    x$age <- rep(age, n)
  }

  tax_payable.data.frame(x)
}

#' @rdname tax_payable
#' @export
#'
tax_payable.data.frame <- function(x, ...) {
  chkDots(...)
  if (!all(c("id", "annual_income") %in% names(x))) {
    stop("Mandatory fields are missing: id, annual_income\n")
  }

  x <- as.data.frame(x)
  if (anyNA(x$id)) {
    stop("`id` must not be missing")
  }
  repeated <- unique(x$id[duplicated(x$id)])
  if (length(repeated) > 0) {
    stop("`id` must be unique; repeated: ", toString(repeated))
  }
  n <- nrow(x)

  # handle missing fields ====
  if (!"financial_year" %in% names(x)) {
    x$financial_year <- rep(2026, n)
  }
  if (!"tax_regime" %in% names(x)) {
    x$tax_regime <- rep("new", n)
  }
  x$tax_regime <- as.character(x$tax_regime)

  # investment declarations ====
  declared <- grep("^declared_", names(x), value = TRUE)
  deductions <- grep("^deduction_", unique(tax_limits$rule), value = TRUE)
  supported <- c(sub("^deduction_", "declared_", deductions), "declared_80CCD2")
  unsupported <- setdiff(declared, supported)
  if (length(unsupported) > 0) {
    warning("Ignoring unsupported column(s): ", toString(unsupported))
  }
  investment_declarations <- intersect(declared, supported)
  for (column in investment_declarations) {
    check_amount(x[[column]], column)
  }

  has_age <- "age" %in% names(x)
  if (has_age && !(is.numeric(x$age) && all(is.finite(x$age) & x$age >= 0))) {
    stop("`age` must be zero or a positive number")
  }
  has_nps <- "declared_80CCD2" %in% investment_declarations
  if (has_nps) {
    x <- check_employer_nps(x)
  }
  has_hra <- "exempt_HRA" %in% names(x)
  if (has_hra) {
    check_amount(x$exempt_HRA, "exempt_HRA")
    x$exempt_HRA <- ifelse(is.na(x$exempt_HRA), 0, as.numeric(x$exempt_HRA))
  }

  # other columns are dropped: one named like a rule column (`cess_rate`)
  # would otherwise be used in place of the rule
  x <- x[c(
    "id",
    "annual_income",
    "financial_year",
    "tax_regime",
    investment_declarations,
    if (has_nps) c("basic_da", "employer_type"),
    if (has_hra) "exempt_HRA",
    if (has_age) "age"
  )]

  # validate required fields: no fallbacks, a guessed value would give a wrong
  # tax ====
  stop_unsupported(x$financial_year, "financial_year", supported_years())
  stop_unsupported(x$tax_regime, "tax_regime", unique(tax_slabs$regime))

  # a missing income is allowed and gives a missing tax
  income <- x$annual_income
  if (!is.numeric(income) && !(is.logical(income) && all(is.na(income)))) {
    stop("`annual_income` must be numeric")
  }
  if (any(income < 0 | is.infinite(income), na.rm = TRUE)) {
    stop("`annual_income` must be zero or a positive number")
  }
  x$annual_income <- as.numeric(income)

  # defining output structure ====
  empty <- rep(NA_real_, n)
  output <- data.frame(
    id = x$id,
    financial_year = x$financial_year,
    tax_regime = x$tax_regime,
    annual_income = x$annual_income,
    taxable_amount = empty,
    tax_value = empty,
    limit_under_basic_exmption = empty,
    investments_declared = rep(NA_character_, n),
    rebate_under_investments = empty,
    limit_under_investments = empty,
    tax_from_income_slab = empty,
    rebate_under_87A = empty,
    limit_under_87A = empty,
    surcharge = empty,
    tax_surcharge = empty
  )
  if (has_hra) {
    output$exempt_HRA <- empty
  }
  if (has_age) {
    output$age <- x$age
  }
  if (n == 0) {
    return(structure(output, class = c("ITR", "data.frame")))
  }

  if (length(investment_declarations) > 0) {
    labelled <- lapply(investment_declarations, function(column) {
      # formatC() takes the whole column at once; trimws() drops its padding
      amount <- trimws(
        formatC(as.numeric(x[[column]]), digits = 7, format = "fg")
      )
      paste0(sub("^declared_", "", column), ":", amount)
    })
    output$investments_declared <- do.call(paste, c(labelled, sep = ","))

    # a missing declaration counts as nothing invested
    for (column in investment_declarations) {
      x[[column]][is.na(x[[column]])] <- 0
    }
  }

  # calculation of payable tax ====
  key_vars <- c("tax_regime", "financial_year", "age_from")
  x$age_from <- if (has_age) senior_age_from(x$age) else rep(0, n)

  ## rules for each regime and financial year present ====
  ## one pass per rule set, not per row, so large inputs stay fast
  rule_set <- paste(x$tax_regime, x$financial_year, x$age_from)
  groups <- split(seq_len(n), rule_set)
  rules <- lapply(groups, function(rows) {
    first <- rows[1]
    tax_rules(x$tax_regime[first], x$financial_year[first], x$age_from[first])
  })
  by_rule_set <- function(calculate) {
    result <- rep(NA_real_, n)
    for (set in names(groups)) {
      rows <- groups[[set]]
      result[rows] <- calculate(rows, rules[[set]])
    }
    result
  }

  # the single value rules, one row per rule set, joined on once
  limits <- do.call(
    rbind,
    lapply(names(groups), function(set) {
      first <- groups[[set]][1]
      cbind(x[first, key_vars], rules[[set]]$limits)
    })
  )

  ## standard deduction ====
  xx <- x |>
    plyr::join(limits, by = key_vars, type = "left") |>
    plyr::mutate(
      limit_under_basic_exmption = standard_deduction,
      taxable_amount = less_deduction(annual_income, limit_under_basic_exmption)
    )

  ## exempt HRA, in the regime that has deductions ====
  if (has_hra) {
    xx$exempt_HRA <- ifelse(xx$tax_regime == "old", xx$exempt_HRA, NA_real_)
    xx$taxable_amount <- less_deduction(
      xx$taxable_amount,
      ifelse(is.na(xx$exempt_HRA), 0, xx$exempt_HRA)
    )
  }

  ## tax rebates based on investment declaration ====
  ## the old regime limits, and the employer NPS cap in both regimes
  if (length(investment_declarations) > 0) {
    if (has_nps) {
      rate <- ifelse(
        xx$employer_type == "government",
        xx$employer_nps_rate_government,
        xx$employer_nps_rate_other
      )
      xx$deduction_80CCD2 <- employer_nps_cap(xx$basic_da, rate)
    }
    # 80TTA is for those under 60, 80TTB for 60 and over
    senior <- xx$age_from > 0
    for (section in c("80TTA", "80TTB")) {
      column <- paste0("declared_", section)
      if (column %in% investment_declarations) {
        eligible <- if (section == "80TTB") senior else !senior
        if (any(!eligible & xx$tax_regime == "old" & xx[[column]] > 0)) {
          warning("`", column, "` is not allowed at this age and counts as 0")
        }
        limit_name <- paste0("deduction_", section)
        xx[[limit_name]] <- ifelse(
          eligible | is.na(xx[[limit_name]]),
          xx[[limit_name]],
          0
        )
      }
    }
    limit_columns <- sub("^declared_", "deduction_", investment_declarations)
    limit <- as.matrix(xx[limit_columns])

    claim <- investment_deductions(
      as.matrix(xx[investment_declarations]),
      limit
    )
    xx$rebate_under_investments <- claim$claimed
    xx$limit_under_investments <- claim$limit
    # nothing to subtract where there is nothing to claim
    xx$taxable_amount <- less_deduction(
      xx$taxable_amount,
      ifelse(is.na(claim$claimed), 0, claim$claimed)
    )
  }

  ## tax based slab adjustments ====
  xx$tax_from_income_slab <- by_rule_set(function(rows, rules) {
    slab_tax(xx$taxable_amount[rows], rules$slabs)
  })
  xx$tax_value <- xx$tax_from_income_slab

  # tax adjustment with 87A ====
  xx <- xx |>
    plyr::mutate(
      rebate_under_87A = rebate_87a(
        taxable_amount,
        tax_value,
        rebate_87a_max,
        rebate_87a_income_limit,
        rebate_87a_marginal_relief
      ),
      limit_under_87A = ifelse(
        rebate_under_87A == 0,
        NA_real_,
        rebate_under_87A
      ),
      tax_surcharge = cess_rate,
      tax_value = pmax(0, tax_value - rebate_under_87A)
    )
  # surcharge on high incomes ====
  xx$surcharge <- by_rule_set(function(rows, rules) {
    make_surcharge(
      xx$taxable_amount[rows],
      xx$tax_value[rows],
      rules$slabs,
      rules$surcharges
    )
  })

  # cess applies on tax plus surcharge (separate step: plyr::mutate
  # would otherwise evaluate the duplicated `tax_value` expression twice)
  xx <- xx |>
    plyr::mutate(tax_value = add_cess(tax_value + surcharge, tax_surcharge))

  # output structure ====
  update_rows <- match(output$id, xx$id)
  update_cols <- intersect(names(output), names(xx))
  output[update_rows, update_cols] <- xx[, update_cols]

  structure(output, class = c("ITR", "data.frame"))
}

#' Income left after a deduction
#' @param income amounts before the deduction
#' @param deduction amounts to subtract; the result is `NA` where this is `NA`
#' @return `income` less `deduction`, never below zero
#' @keywords internal
#'
less_deduction <- function(income, deduction) {
  pmax(0, income - deduction)
}

#' Investment deductions, each capped at its limit
#' @param declared matrix of declared amounts, one column per deduction, with no
#'   missing values
#' @param limit matrix of limits of the same shape, `NA` where the regime has no
#'   such deduction
#' @return a list of `claimed` (the amount allowed) and `limit` (the total
#'   limit), each with one value per row, `NA` where there are no limits
#' @keywords internal
#'
investment_deductions <- function(declared, limit) {
  has_limits <- rowSums(!is.na(limit)) > 0
  list(
    claimed = ifelse(
      has_limits,
      rowSums(pmin(declared, limit), na.rm = TRUE),
      NA_real_
    ),
    limit = ifelse(has_limits, rowSums(limit, na.rm = TRUE), NA_real_)
  )
}

#' Section 87A rebate
#' @description the rebate up to the income limit. Above it, marginal relief
#'   (where available) stops the tax from exceeding the income earned over that
#'   limit.
#' @param taxable_amount taxable incomes
#' @param tax slab tax, one for each `taxable_amount`
#' @param rebate_max largest rebate
#' @param income_limit largest taxable income that gets the rebate
#' @param marginal_relief 1 where marginal relief applies, otherwise 0
#' @return the rebate in rupees, `NA` where `taxable_amount` is missing
#' @keywords internal
#'
rebate_87a <- function(
  taxable_amount,
  tax,
  rebate_max,
  income_limit,
  marginal_relief
) {
  ifelse(
    taxable_amount <= income_limit,
    pmin(tax, rebate_max),
    ifelse(
      marginal_relief == 1,
      pmax(0, tax - (taxable_amount - income_limit)),
      0
    )
  )
}

#' Add the health and education cess
#' @param tax tax including surcharge
#' @param rate cess rate, as a fraction
#' @return the tax including cess
#' @keywords internal
#'
add_cess <- function(tax, rate) {
  tax * (1 + rate)
}

#' Largest employer NPS deduction
#' @param basic_da basic salary plus dearness allowance
#' @param rate share allowed for the regime, year and employer type
#' @return the cap in rupees, `NA` where `basic_da` is missing
#' @keywords internal
#'
employer_nps_cap <- function(basic_da, rate) {
  basic_da * rate
}

#' Stop on an amount that cannot be a deduction
#' @param value a column of amounts; `NA` is allowed
#' @param name name of the column
#' @return `NULL`, invisibly; called for the error
#' @keywords internal
#'
check_amount <- function(value, name) {
  if (!is.numeric(value) && !all(is.na(value))) {
    stop("`", name, "` must be numeric", call. = FALSE)
  }
  if (any(value < 0, na.rm = TRUE)) {
    stop("`", name, "` must not be negative", call. = FALSE)
  }
  invisible()
}

#' Check the columns that employer NPS needs
#' @param x input of `tax_payable()` with a `declared_80CCD2` column
#' @return `x` with `basic_da` numeric and `employer_type` filled in
#' @keywords internal
#'
check_employer_nps <- function(x) {
  if (!"basic_da" %in% names(x)) {
    stop("`declared_80CCD2` needs a `basic_da` column", call. = FALSE)
  }
  check_amount(x$basic_da, "basic_da")
  x$basic_da <- as.numeric(x$basic_da)
  declared <- !is.na(x$declared_80CCD2) & x$declared_80CCD2 > 0
  if (anyNA(x$basic_da[declared])) {
    stop(
      "`basic_da` is missing where `declared_80CCD2` is given",
      call. = FALSE
    )
  }
  x$employer_type <- if ("employer_type" %in% names(x)) {
    as.character(x$employer_type)
  } else {
    rep("other", nrow(x))
  }
  if (!all(x$employer_type %in% c("other", "government"))) {
    stop("`employer_type` must be \"other\" or \"government\"", call. = FALSE)
  }
  x
}

#' Age band of the senior citizen slabs
#' @param age ages
#' @return 0 under 60, 60 from 60, 80 from 80
#' @keywords internal
#'
senior_age_from <- function(age) {
  ifelse(age >= 80, 80, ifelse(age >= 60, 60, 0))
}

#' @title make_slab_adjustments
#' @rdname make_slab_adjustments
#' @name make_slab_adjustments
#' @description function to calculate tax between slabs
#' @param x taxable amount after basic rebate adjustments
#' @param slab_min slab minimum
#' @param slab_max slab maximum
#' @param slab_pct percentage of tax to be paid
#' @return numeric vector: the tax falling in each slab
#'
#' @examples
#' \dontrun{
#' library(EasyCalculator)
#' make_slab_adjustments(2000000, 1200000, 1500000, 0.3)
#' make_slab_adjustments(2000000, 1500000, Inf, 0.3)
#' }
#'
#' @keywords internal
#'
make_slab_adjustments <- function(x, slab_min = 0, slab_max = 0, slab_pct = 0) {
  slab_max <- pmax(slab_min, slab_max)
  slab_min[!is.finite(slab_min)] <- 0
  is_slab_max_finite <- is.finite(slab_max)
  x <- pmax(0, x - slab_min)
  x[is_slab_max_finite] <- pmin(
    x[is_slab_max_finite],
    slab_max[is_slab_max_finite] - slab_min[is_slab_max_finite]
  )
  x * slab_pct
}

#' @title make_surcharge
#' @rdname make_surcharge
#' @name make_surcharge
#' @description surcharge on tax, with marginal relief: tax plus surcharge
#' cannot exceed what is due at the threshold crossed, plus the income earned
#' above that threshold
#' @param income taxable amounts
#' @param tax slab tax after the 87A rebate, one for each `income`
#' @param slabs rows of `tax_slabs` for one regime and year
#' @param bands rows of `tax_surcharges` for the same regime and year
#' @return the surcharge in rupees, `NA` where `income` is missing
#' @keywords internal
#'
make_surcharge <- function(income, tax, slabs, bands) {
  band <- findInterval(income, bands$income_min, left.open = TRUE)
  surcharge <- ifelse(is.na(income), NA_real_, 0)
  high <- which(band > 0)
  band <- band[high]

  threshold <- bands$income_min[band]
  lower_rate <- c(0, bands$rate)[band]
  limit <- slab_tax(threshold, slabs) *
    (1 + lower_rate) +
    (income[high] - threshold)
  surcharge[high] <- pmin(
    tax[high] * bands$rate[band],
    limit - tax[high]
  )
  surcharge
}

#' @title slab_tax
#' @name slab_tax
#' @description tax over all the slabs, for many incomes at once
#' @param income taxable amounts
#' @param slabs rows of `tax_slabs` for one regime and year
#' @return the tax for each income, `NA` where `income` is missing
#' @keywords internal
#'
slab_tax <- function(income, slabs) {
  tax <- numeric(length(income))
  for (j in seq_len(nrow(slabs))) {
    tax <- tax +
      make_slab_adjustments(
        income,
        slabs$income_min[j],
        slabs$income_max[j],
        slabs$rate[j]
      )
  }
  tax
}

#' Stop on values with no tax rules
#' @description an error naming the unsupported values and the supported ones
#' @param value values supplied
#' @param name name of the column holding them
#' @param supported values that have rules
#' @return `NULL`, invisibly; called for the error
#' @keywords internal
#'
stop_unsupported <- function(value, name, supported) {
  unsupported <- unique(value[!value %in% supported])
  if (length(unsupported) > 0) {
    stop(
      "No tax rules for ",
      name,
      " ",
      toString(unsupported),
      "; supported: ",
      toString(supported),
      call. = FALSE
    )
  }
  invisible()
}

#' Tax rules for one regime and financial year
#' @description the rules in force on 1 April of the year
#' @param regime `"new"` or `"old"`
#' @param financial_year year the financial year starts in
#' @param age_from 0, or 60 or 80 for the senior citizen slabs of the old regime
#' @return a list of `slabs` and `surcharges` (sorted by `income_min`) and
#'   `limits`, a one row data frame with a column for every rule in
#'   `tax_limits` (`NA` where the rule does not apply)
#' @keywords internal
#'
tax_rules <- function(regime, financial_year, age_from = 0) {
  as_on <- as.Date(paste0(financial_year, "-04-01"))
  in_force <- function(table) {
    d <- rule_lookup(table, as_on)
    d[d$regime == regime, ]
  }
  slabs <- in_force(tax_slabs)
  if (regime == "old" && age_from > 0) {
    senior <- in_force(tax_senior_slabs)
    slabs <- senior[senior$age_from == age_from, ]
  }
  surcharges <- in_force(tax_surcharges)
  limits <- in_force(tax_limits)
  rules <- unique(tax_limits$rule)

  list(
    slabs = slabs[order(slabs$income_min), ],
    surcharges = surcharges[order(surcharges$income_min), ],
    limits = as.data.frame(
      as.list(stats::setNames(limits$value[match(rules, limits$rule)], rules)),
      check.names = FALSE
    )
  )
}

#' Financial years with tax rules
#' @return the years, each given as the year it starts in
#' @keywords internal
#'
supported_years <- function() {
  year <- function(date) as.integer(format(date, "%Y"))
  years <- seq(
    min(year(tax_slabs$effective_from)),
    max(year(tax_slabs$effective_to))
  )
  covered <- vapply(
    years,
    function(y) nrow(rule_lookup(tax_slabs, as.Date(paste0(y, "-04-01")))) > 0,
    logical(1)
  )
  years[covered]
}

#' @title Compare the old and new tax regimes
#' @description Works out income tax under both regimes, says which is lower,
#' and finds the break-even deduction: the total of deductions and exemptions
#' (not counting the standard deduction) at which the old regime tax is no more
#' than the new regime tax.
#' @param x annual income (numeric vector), or a data frame as for
#'   [tax_payable()]. A `tax_regime` column is ignored with a warning.
#' @param ... must be empty
#' @param financial_year year the financial year starts in, for numeric input
#' @param age age reached in the financial year, for numeric input
#' @return a data frame of class `REGIME` with the columns `id`,
#'   `financial_year`, `annual_income`, `tax_new`, `tax_old`, `better_regime`
#'   (`"new"`, `"old"` or `"same"`), `tax_saving`, `old_deductions` (what the old
#'   regime allowed) and `break_even_deduction`, rounded up to the rupee
#' @examples
#' library(EasyCalculator)
#' compare_regimes(1500000)
#' compare_regimes(data.frame(
#'   id = 1,
#'   annual_income = 1500000,
#'   declared_80C = 150000,
#'   exempt_HRA = 300000
#' ))
#' @export
#'
compare_regimes <- function(x, ...) UseMethod("compare_regimes")

#' @rdname compare_regimes
#' @export
#'
compare_regimes.default <- function(x, financial_year = 2026, age = NULL, ...) {
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    length(financial_year) == 1
  )
  stop_unsupported(financial_year, "financial_year", supported_years())
  n <- length(x)
  input <- data.frame(
    id = seq_len(n),
    annual_income = x,
    financial_year = rep(financial_year, n)
  )
  if (!is.null(age)) {
    stopifnot(length(age) == 1)
    input$age <- rep(age, n)
  }
  compare_regimes.data.frame(input)
}

#' @rdname compare_regimes
#' @export
#'
compare_regimes.data.frame <- function(x, ...) {
  stopifnot("unused argument(s)" = ...length() == 0)
  x <- as.data.frame(x)
  if ("tax_regime" %in% names(x)) {
    warning("Ignoring `tax_regime`: both regimes are worked out")
  }
  new <- tax_payable.data.frame(replace_regime(x, "new"))
  old <- tax_payable.data.frame(replace_regime(x, "old"))

  allowed <- function(column) {
    value <- if (column %in% names(old)) old[[column]] else rep(0, nrow(old))
    ifelse(is.na(value), 0, value)
  }
  difference <- new$tax_value - old$tax_value
  output <- data.frame(
    id = new$id,
    financial_year = new$financial_year,
    annual_income = new$annual_income,
    tax_new = new$tax_value,
    tax_old = old$tax_value,
    better_regime = better_regime(difference),
    tax_saving = abs(difference),
    old_deductions = allowed("rebate_under_investments") +
      allowed("exempt_HRA"),
    break_even_deduction = break_even_deduction(
      new$annual_income,
      new$financial_year,
      new$tax_value,
      if ("age" %in% names(x)) x$age else rep(0, nrow(new))
    )
  )
  structure(output, class = c("REGIME", "data.frame"))
}

#' The same taxpayers under one regime
#' @param x input of `tax_payable()`
#' @param regime `"new"` or `"old"`
#' @return `x` with `tax_regime` set to `regime`
#' @keywords internal
#'
replace_regime <- function(x, regime) {
  x$tax_regime <- rep(regime, nrow(x))
  x
}

#' Which regime has the lower tax
#' @param difference new regime tax less old regime tax
#' @return `"new"`, `"old"` or `"same"` (within half a paisa), `NA` where
#'   `difference` is missing
#' @keywords internal
#'
better_regime <- function(difference) {
  ifelse(
    abs(difference) < 0.005,
    "same",
    ifelse(difference < 0, "new", "old")
  )
}

#' Deductions at which the old regime matches a tax
#' @description found by halving the range, as old regime tax never rises when
#' deductions rise
#' @param income annual incomes
#' @param financial_year financial years, one for each `income`
#' @param target tax to match, one for each `income`
#' @param age ages, one for each `income`
#' @return the smallest whole rupee of deductions, `NA` where `income` is missing
#' @keywords internal
#'
break_even_deduction <- function(income, financial_year, target, age) {
  result <- rep(NA_real_, length(income))
  known <- which(!is.na(income))
  if (length(known) == 0) {
    return(result)
  }
  reaches <- function(deduction) {
    old <- tax_payable.data.frame(data.frame(
      id = seq_along(known),
      annual_income = pmax(0, income[known] - deduction),
      financial_year = financial_year[known],
      tax_regime = "old",
      age = age[known]
    ))
    old$tax_value <= target[known] + 0.005
  }
  # `low` never reaches the target and `high` always does
  low <- rep(-1, length(known))
  high <- ceiling(income[known])
  while (any(high - low > 1)) {
    middle <- ifelse(high - low > 1, floor((low + high) / 2), high)
    enough <- reaches(middle)
    high <- ifelse(enough, middle, high)
    low <- ifelse(enough, low, middle)
  }
  result[known] <- high
  result
}

# ==== ROW CHECKS, WORKING AND OVERVIEW ====

#' Check tax input row by row
#' @description finds every row that [tax_payable()] would reject, so that the
#'   others can still be worked out. Numbers held as text, as in an uploaded
#'   file, are converted in the rows returned.
#' @param x input of `tax_payable()` as a data frame
#' @return a list of `good`, the rows without errors, and `errors`, a data frame
#'   with the columns `row` (`NA` for a missing column), `column` and `reason`
#' @keywords internal
#'
check_tax_rows <- function(x) {
  x <- as.data.frame(x)
  n <- nrow(x)
  errors <- list(tax_flag(integer(), "", ""))
  flag <- function(bad, column, reason) {
    errors[[length(errors) + 1]] <<- tax_flag(which(bad), column, reason)
  }

  nps <- "declared_80CCD2" %in% names(x)
  needed <- c("id", "annual_income", if (nps) "basic_da")
  absent <- setdiff(needed, names(x))
  if (length(absent) > 0) {
    errors <- data.frame(
      row = NA_integer_,
      column = absent,
      reason = "column is missing"
    )
    return(list(good = x[0, , drop = FALSE], errors = errors))
  }

  flag(is.na(x$id), "id", "is missing")
  repeated <- duplicated(x$id) | duplicated(x$id, fromLast = TRUE)
  flag(repeated & !is.na(x$id), "id", "is repeated")

  # amounts: missing is allowed, as it is by the calculator
  deductions <- grep("^deduction_", unique(tax_limits$rule), value = TRUE)
  amounts <- intersect(
    c(
      "annual_income",
      sub("^deduction_", "declared_", deductions),
      "declared_80CCD2",
      "exempt_HRA",
      if (nps) "basic_da"
    ),
    names(x)
  )
  for (column in amounts) {
    number <- tax_number(x[[column]])
    flag(number$bad, column, "is not a number")
    flag(!is.na(number$value) & number$value < 0, column, "is negative")
    if (column == "annual_income") {
      flag(is.infinite(number$value), column, "is not finite")
    }
    x[[column]] <- number$value
  }

  if (nps) {
    declared <- !is.na(x$declared_80CCD2) & x$declared_80CCD2 > 0
    flag(
      declared & is.na(x$basic_da),
      "basic_da",
      "is needed with declared_80CCD2"
    )
    if ("employer_type" %in% names(x)) {
      x$employer_type <- as.character(x$employer_type)
      flag(
        !x$employer_type %in% c("other", "government"),
        "employer_type",
        "must be other or government"
      )
    }
  }

  if ("age" %in% names(x)) {
    age <- tax_number(x$age)$value
    flag(
      !is.finite(age) | age < 0,
      "age",
      "must be zero or a positive number"
    )
    x$age <- age
  }
  if ("financial_year" %in% names(x)) {
    year <- tax_number(x$financial_year)$value
    flag(
      !year %in% supported_years(),
      "financial_year",
      paste("must be one of", toString(supported_years()))
    )
    x$financial_year <- year
  }
  if ("tax_regime" %in% names(x)) {
    x$tax_regime <- as.character(x$tax_regime)
    flag(
      !x$tax_regime %in% unique(tax_slabs$regime),
      "tax_regime",
      "must be new or old"
    )
  }

  errors <- do.call(rbind, errors)
  errors <- errors[order(errors$row), ]
  rownames(errors) <- NULL
  list(good = x[!seq_len(n) %in% errors$row, , drop = FALSE], errors = errors)
}

#' Rows with one kind of error
#' @param rows row numbers
#' @param column column at fault
#' @param reason what is wrong with it
#' @return a data frame of `row`, `column` and `reason`
#' @keywords internal
#'
tax_flag <- function(rows, column, reason) {
  data.frame(
    row = rows,
    column = rep(column, length(rows)),
    reason = rep(reason, length(rows))
  )
}

#' Read a column as numbers
#' @param value a numeric, text or all missing column
#' @return a list of `value` (numeric, `NA` where blank or unreadable) and `bad`
#'   (`TRUE` where something is there that is not a number)
#' @keywords internal
#'
tax_number <- function(value) {
  if (is.numeric(value)) {
    return(list(value = as.numeric(value), bad = rep(FALSE, length(value))))
  }
  text <- trimws(as.character(value))
  text[!nzchar(text)] <- NA
  number <- suppressWarnings(as.numeric(text))
  list(value = number, bad = !is.na(text) & is.na(number))
}

#' Working of a tax result, step by step
#' @param result a result of `tax_payable()`
#' @return a data frame with the columns `id`, `component`, `income_min`,
#'   `income_max`, `rate` (the last three for the slabs only) and `amount` in
#'   rupees. Deductions are the amounts actually taken off, so that income less
#'   deductions is the taxable amount.
#' @keywords internal
#'
tax_breakdown <- function(result) {
  n <- nrow(result)
  income <- result$annual_income
  standard <- pmin(income, result$limit_under_basic_exmption)
  hra <- if ("exempt_HRA" %in% names(result)) result$exempt_HRA else rep(0, n)
  hra <- pmin(income - standard, ifelse(is.na(hra), 0, hra))
  rebate <- result$rebate_under_87A
  cess <- result$tax_value -
    (result$tax_from_income_slab - rebate + result$surcharge)

  step <- function(order, component, amount, rows = seq_len(n), slab = NULL) {
    data.frame(
      row = rows,
      order = rep(order, length(rows)),
      id = result$id[rows],
      component = rep(component, length(rows)),
      income_min = rep(
        if (is.null(slab)) NA else slab$income_min,
        length(rows)
      ),
      income_max = rep(
        if (is.null(slab)) NA else slab$income_max,
        length(rows)
      ),
      rate = rep(if (is.null(slab)) NA else slab$rate, length(rows)),
      amount = amount
    )
  }

  steps <- list(
    step(1, "annual_income", income),
    step(2, "standard_deduction", standard),
    step(3, "hra_exemption", hra),
    step(
      4,
      "investment_deductions",
      income - standard - hra - result$taxable_amount
    ),
    step(5, "taxable_amount", result$taxable_amount),
    step(100, "tax_from_income_slab", result$tax_from_income_slab),
    step(101, "rebate_87A", rebate),
    step(102, "surcharge", result$surcharge),
    step(103, "cess", cess),
    step(104, "tax_value", result$tax_value),
    step(105, "after_tax", income - result$tax_value)
  )

  age_from <- if ("age" %in% names(result)) {
    senior_age_from(result$age)
  } else {
    rep(0, n)
  }
  groups <- split(
    seq_len(n),
    paste(result$tax_regime, result$financial_year, age_from)
  )
  for (rows in groups) {
    first <- rows[1]
    slabs <- tax_rules(
      result$tax_regime[first],
      result$financial_year[first],
      age_from[first]
    )$slabs
    for (j in seq_len(nrow(slabs))) {
      amount <- make_slab_adjustments(
        result$taxable_amount[rows],
        slabs$income_min[j],
        slabs$income_max[j],
        slabs$rate[j]
      )
      steps[[length(steps) + 1]] <- step(
        5 + j,
        "slab",
        amount,
        rows,
        slabs[j, ]
      )
    }
  }

  output <- do.call(rbind, steps)
  output <- output[order(output$row, output$order), -(1:2)]
  rownames(output) <- NULL
  output
}

#' Rules used by a tax result, with their sources
#' @param result a result of `tax_payable()` or `compare_regimes()` (both
#'   regimes), or `NULL` for every rule held
#' @param age ages, one for each row of `result` or one for all, where `result`
#'   has no `age` column, as with `compare_regimes()`
#' @return a data frame with the columns `financial_year` (`NA` when `result` is
#'   `NULL`), `regime`, `age_from` (0, or the age from which senior citizen
#'   slabs apply), `rule` (`slab`, `surcharge` or a rule of `tax_limits`),
#'   `income_min`, `income_max`, `value`, `effective_from`, `effective_to`,
#'   `source_id`, `title`, `url` and `label`
#' @keywords internal
#'
tax_rates_used <- function(result = NULL, age = NULL) {
  rows <- function(table, rule, value, financial_year) {
    data.frame(
      financial_year = rep(financial_year, nrow(table)),
      regime = table$regime,
      age_from = if (is.null(table$age_from)) {
        rep(0, nrow(table))
      } else {
        table$age_from
      },
      rule = rep(rule, length.out = nrow(table)),
      income_min = if (is.null(table$income_min)) {
        rep(NA_real_, nrow(table))
      } else {
        table$income_min
      },
      income_max = if (is.null(table$income_max)) {
        rep(NA_real_, nrow(table))
      } else {
        table$income_max
      },
      value = value,
      effective_from = table$effective_from,
      effective_to = table$effective_to,
      source_id = table$source_id
    )
  }
  all_three <- function(slabs, surcharges, limits, year) {
    rbind(
      rows(slabs, "slab", slabs$rate, year),
      rows(surcharges, "surcharge", surcharges$rate, year),
      rows(limits, limits$rule, limits$value, year)
    )
  }

  output <- if (is.null(result)) {
    senior <- tax_senior_slabs
    rbind(
      all_three(tax_slabs, tax_surcharges, tax_limits, NA_real_),
      rows(senior, "slab", senior$rate, NA_real_)
    )
  } else {
    n <- nrow(result)
    if (is.null(age)) {
      age <- if ("age" %in% names(result)) result$age else 0
    }
    taxpayers <- data.frame(
      financial_year = result$financial_year,
      age_from = senior_age_from(rep_len(age, n))
    )
    # a result with no regime column compares both
    taxpayers <- if ("tax_regime" %in% names(result)) {
      cbind(taxpayers, regime = result$tax_regime)
    } else {
      do.call(
        rbind,
        lapply(unique(tax_slabs$regime), function(regime) {
          cbind(taxpayers, regime = rep(regime, n))
        })
      )
    }
    # senior citizen slabs exist in the old regime only
    taxpayers$age_from[taxpayers$regime != "old"] <- 0
    used <- unique(taxpayers)
    do.call(
      rbind,
      lapply(seq_len(nrow(used)), function(i) {
        year <- used$financial_year[i]
        as_on <- as.Date(paste0(year, "-04-01"))
        in_force <- function(table) {
          d <- rule_lookup(table, as_on)
          d[d$regime == used$regime[i], ]
        }
        slabs <- if (used$age_from[i] > 0) {
          senior <- in_force(tax_senior_slabs)
          senior[senior$age_from == used$age_from[i], ]
        } else {
          in_force(tax_slabs)
        }
        all_three(
          slabs,
          in_force(tax_surcharges),
          in_force(tax_limits),
          year
        )
      })
    )
  }
  source <- match(output$source_id, rule_sources$source_id)
  output <- cbind(output, rule_sources[source, c("title", "url", "label")])
  rownames(output) <- NULL
  output
}

#' Tax as a share of income
#' @param result a result of `tax_payable()`
#' @return one share for each row, `NA` where there is no income
#' @keywords internal
#'
tax_effective_rate <- function(result) {
  ifelse(
    result$annual_income > 0,
    result$tax_value / result$annual_income,
    NA_real_
  )
}

#' Surcharge band of each taxpayer
#' @param result a result of `tax_payable()`
#' @return the surcharge rate of the band, 0 below the first, `NA` where the
#'   taxable amount is missing
#' @keywords internal
#'
tax_surcharge_band <- function(result) {
  band <- rep(NA_real_, nrow(result))
  groups <- split(
    seq_len(nrow(result)),
    paste(result$tax_regime, result$financial_year)
  )
  for (rows in groups) {
    bands <- tax_rules(
      result$tax_regime[rows[1]],
      result$financial_year[rows[1]]
    )$surcharges
    at <- findInterval(
      result$taxable_amount[rows],
      bands$income_min,
      left.open = TRUE
    )
    band[rows] <- c(0, bands$rate)[at + 1]
  }
  band
}

#' Headline figures of a tax result
#' @param result a result of `tax_payable()`
#' @return a one row data frame of `taxpayers`, `missing` (no income, and left
#'   out of the rest), `annual_income`, `tax_value`, `average_tax`,
#'   `median_tax`, `effective_rate` and `share_zero_tax`
#' @keywords internal
#'
tax_indicators <- function(result) {
  known <- !is.na(result$tax_value)
  tax <- result$tax_value[known]
  income <- sum(result$annual_income[known])
  any_known <- length(tax) > 0
  data.frame(
    taxpayers = nrow(result),
    missing = sum(!known),
    annual_income = income,
    tax_value = sum(tax),
    average_tax = if (any_known) mean(tax) else NA_real_,
    median_tax = if (any_known) stats::median(tax) else NA_real_,
    effective_rate = if (income > 0) sum(tax) / income else NA_real_,
    share_zero_tax = if (any_known) mean(tax == 0) else NA_real_
  )
}

#' Tax by income band
#' @param result a result of `tax_payable()`
#' @param breaks band limits in rupees; each band includes its upper limit
#' @return a data frame of `band`, `taxpayers`, `annual_income`, `tax_value` and
#'   `effective_rate`, one row per band
#' @keywords internal
#'
tax_by_income_band <- function(
  result,
  breaks = c(0, 5e5, 1e6, 2e6, 5e6, 1e7, Inf)
) {
  lakh <- breaks / 1e5
  last <- length(breaks)
  labels <- c(
    paste("up to", lakh[2], "lakh"),
    if (last > 3) paste(lakh[2:(last - 2)], "to", lakh[3:(last - 1)], "lakh"),
    paste("above", lakh[last - 1], "lakh")
  )
  d <- as.data.frame(result)[!is.na(result$tax_value), ]
  band <- cut(
    d$annual_income,
    breaks,
    labels = labels,
    include.lowest = TRUE
  )
  total <- function(x) as.vector(tapply(x, band, sum, default = 0))
  income <- total(d$annual_income)
  tax <- total(d$tax_value)
  data.frame(
    band = labels,
    taxpayers = as.vector(table(band)),
    annual_income = income,
    tax_value = tax,
    effective_rate = ifelse(income > 0, tax / income, NA_real_)
  )
}

#' Tax over a range of incomes
#' @param annual_income the income to place on the curve
#' @param financial_year year the financial year starts in
#' @param tax_regime `"new"` or `"old"`
#' @param points number of evenly spaced incomes
#' @param age age of the taxpayer, or `NULL` for under 60
#' @return a data frame of `annual_income`, `tax_value` and `effective_rate`,
#'   from 0 to twice the income given (at least 20 lakh), including that income
#' @keywords internal
#'
tax_curve <- function(
  annual_income,
  financial_year = 2026,
  tax_regime = "new",
  points = 101,
  age = NULL
) {
  upper <- max(2e6, 2 * annual_income)
  income <- sort(unique(c(
    seq(0, upper, length.out = points),
    annual_income
  )))
  result <- tax_payable.default(income, financial_year, tax_regime, age = age)
  data.frame(
    annual_income = income,
    tax_value = result$tax_value,
    effective_rate = tax_effective_rate(result)
  )
}

#' Things worth noticing in a set of taxpayers
#' @param x input of `tax_payable()` as a data frame
#' @param margin how close to a rebate or surcharge limit counts as near, in
#'   rupees of taxable income
#' @return a data frame with one row for each insight: `insight`, `sentence`,
#'   `count`, `amount` (rupees, `NA` where there is none) and `rows`, a list
#'   column of the row numbers of `x`
#' @keywords internal
#'
tax_insights <- function(x, margin = 50000) {
  x <- as.data.frame(x)
  result <- tax_payable.data.frame(x)
  n <- nrow(result)

  # saving by moving to the cheaper regime; any warning was given above
  both <- suppressWarnings(compare_regimes.data.frame(
    x[names(x) != "tax_regime"]
  ))
  saving <- result$tax_value - pmin(both$tax_new, both$tax_old)
  cheaper <- which(saving > 0.005)

  room <- rep(0, n)
  near <- logical(n)
  groups <- split(
    seq_len(n),
    paste(result$tax_regime, result$financial_year)
  )
  for (rows in groups) {
    regime <- result$tax_regime[rows[1]]
    rules <- tax_rules(regime, result$financial_year[rows[1]])
    limits <- unlist(rules$limits[grep("^deduction_", names(rules$limits))])
    for (rule in names(limits)[!is.na(limits)]) {
      column <- sub("^deduction_", "declared_", rule)
      declared <- if (column %in% names(x)) x[[column]][rows] else 0
      declared <- ifelse(is.na(declared), 0, declared)
      # 80TTA is for those under 60, 80TTB for 60 and over
      age <- if ("age" %in% names(x)) x$age[rows] else rep(0, length(rows))
      eligible <- switch(
        rule,
        deduction_80TTA = age < 60,
        deduction_80TTB = age >= 60,
        TRUE
      )
      room[rows] <- room[rows] +
        ifelse(eligible, pmax(0, limits[[rule]] - declared), 0)
    }
    thresholds <- c(
      rules$limits$rebate_87a_income_limit,
      rules$surcharges$income_min
    )
    near[rows] <- vapply(
      result$taxable_amount[rows],
      function(amount) any(abs(amount - thresholds) <= margin),
      logical(1)
    )
  }
  unused <- which(room > 0 & result$tax_value > 0)
  near <- which(near)

  rows <- list(cheaper, unused, near)
  count <- lengths(rows)
  data.frame(
    insight = c("cheaper_regime", "unused_deductions", "near_threshold"),
    sentence = paste(
      count,
      c(
        "would pay less tax in the other regime",
        "pay tax and have deduction limits left unused",
        "are close to a rebate or surcharge limit"
      )
    ),
    count = count,
    amount = c(sum(saving[cheaper]), sum(room[unused]), NA_real_),
    rows = I(rows)
  )
}

# ==== METHODS ====

#' print.ITR
#' @description print method for class "ITR"
#' @param x an ITR class object
#' @param partial logical, whether to print only the main columns. If any of
#'   them has been removed from `x`, every remaining column is printed.
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.ITR <- function(x, partial = TRUE, ...) {
  cols_to_print <- c("id", "taxable_amount", "tax_value", "financial_year")
  if (partial && all(cols_to_print %in% names(x))) {
    print.data.frame(x[, cols_to_print], ...)
  } else {
    print.data.frame(x, ...)
  }
  invisible(x)
}

#' summary.ITR
#' @description summary method for class "ITR": totals for each financial year
#'   and regime. A taxpayer with a missing income is counted in `missing` and
#'   left out of the totals.
#' @param object an ITR class object. If a column needed for the totals has been
#'   removed, it is summarised as a plain data frame.
#' @param ... must be empty
#' @return a data frame of class `summary.ITR` with the columns
#'   `financial_year`, `tax_regime`, `taxpayers`, `missing`, `annual_income`,
#'   `taxable_amount`, `rebate_under_87A`, `surcharge`, `tax_value` and
#'   `effective_rate` (tax as a share of income, `NA` where there is no income)
#' @keywords internal
#' @export
#'
summary.ITR <- function(object, ...) {
  keys <- c("financial_year", "tax_regime")
  amounts <- c(
    "annual_income",
    "taxable_amount",
    "rebate_under_87A",
    "surcharge",
    "tax_value"
  )
  if (!all(c(keys, amounts) %in% names(object))) {
    return(NextMethod())
  }
  chkDots(...)

  totals <- function(d) {
    known <- !is.na(d$tax_value)
    sums <- colSums(as.matrix(d[known, amounts, drop = FALSE]))
    data.frame(
      taxpayers = nrow(d),
      missing = sum(!known),
      as.list(sums),
      effective_rate = if (sums[["annual_income"]] > 0) {
        sums[["tax_value"]] / sums[["annual_income"]]
      } else {
        NA_real_
      }
    )
  }

  x <- as.data.frame(object)[c(keys, amounts)]
  output <- if (nrow(x) > 0) {
    plyr::ddply(x, keys, totals)
  } else {
    cbind(x[1, keys], totals(x))[0, ]
  }
  structure(output, class = c("summary.ITR", "data.frame"))
}

#' print.summary.ITR
#' @description print method for class "summary.ITR"
#' @param x a summary.ITR class object
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.summary.ITR <- function(x, ...) {
  cat("Income tax summary (rupees)\n")
  print.data.frame(x, row.names = FALSE, ...)
  invisible(x)
}

#' plot.ITR
#' @description plot method for class "ITR". Up to 20 taxpayers are drawn as one
#'   bar each, the income split into tax and what is left; more are drawn as tax
#'   against income. Taxpayers with a missing income are left out.
#' @param x an ITR class object
#' @param ... passed to [graphics::barplot()] or [graphics::plot.default()],
#'   replacing the defaults
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
plot.ITR <- function(x, ...) {
  needed <- c("id", "annual_income", "tax_value", "tax_regime")
  if (!all(needed %in% names(x))) {
    stop("To plot, `x` needs the columns: ", toString(needed))
  }
  d <- as.data.frame(x)[!is.na(x$tax_value), ]
  if (nrow(d) == 0) {
    stop("Nothing to plot: there is no taxpayer with an income")
  }
  income <- d$annual_income / 1e5
  tax <- d$tax_value / 1e5

  old <- graphics::par(mar = c(5, 4.5, 5, 1))
  on.exit(graphics::par(old))

  if (nrow(d) <= 20) {
    colours <- c("#D95F02", "#9ECAE1")
    settings <- list(
      height = rbind(tax, pmax(0, income - tax)),
      names.arg = d$id,
      col = colours,
      xlim = c(0, 1.2 * max(nrow(d), 5)),
      ylim = c(0, max(pretty(c(0, income, tax, 1)))),
      main = "Income and tax",
      xlab = "id",
      ylab = "Rs lakh"
    )
    do.call(graphics::barplot, utils::modifyList(settings, list(...)))
    graphics::legend(
      "top",
      legend = c("Tax", "Income after tax"),
      fill = colours,
      inset = -0.12,
      horiz = TRUE,
      bty = "n",
      xpd = TRUE
    )
  } else {
    regimes <- sort(unique(d$tax_regime))
    colours <- c("#1F78B4", "#D95F02")[seq_along(regimes)]
    settings <- list(
      x = income,
      y = tax,
      col = colours[match(d$tax_regime, regimes)],
      pch = 19,
      main = "Tax by income",
      xlab = "Annual income (Rs lakh)",
      ylab = "Tax (Rs lakh)"
    )
    do.call(graphics::plot.default, utils::modifyList(settings, list(...)))
    graphics::legend(
      "topleft",
      legend = paste(regimes, "regime"),
      col = colours,
      pch = 19,
      bty = "n"
    )
  }
  invisible(x)
}

#' print.REGIME
#' @description print method for class "REGIME"
#' @param x a REGIME class object
#' @param partial logical, whether to print only the main columns, if all of
#'   them are there
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.REGIME <- function(x, partial = TRUE, ...) {
  cols <- c(
    "id",
    "tax_new",
    "tax_old",
    "better_regime",
    "tax_saving",
    "break_even_deduction"
  )
  if (partial && all(cols %in% names(x))) {
    print.data.frame(x[, cols], ...)
  } else {
    print.data.frame(x, ...)
  }
  invisible(x)
}

#' summary.REGIME
#' @description summary method for class "REGIME": totals for each financial
#'   year. A taxpayer with a missing income is counted in `missing` and left out
#'   of the totals.
#' @param object a REGIME class object. If a column needed for the totals has
#'   been removed, it is summarised as a plain data frame.
#' @param ... must be empty
#' @return a data frame of class `summary.REGIME` with the columns
#'   `financial_year`, `taxpayers`, `missing`, `tax_new`, `tax_old`,
#'   `better_new` and `better_old` (numbers of taxpayers)
#' @keywords internal
#' @export
#'
summary.REGIME <- function(object, ...) {
  needed <- c("financial_year", "tax_new", "tax_old", "better_regime")
  if (!all(needed %in% names(object))) {
    return(NextMethod())
  }
  chkDots(...)
  totals <- function(d) {
    data.frame(
      taxpayers = nrow(d),
      missing = sum(is.na(d$better_regime)),
      tax_new = sum(d$tax_new, na.rm = TRUE),
      tax_old = sum(d$tax_old, na.rm = TRUE),
      better_new = sum(d$better_regime == "new", na.rm = TRUE),
      better_old = sum(d$better_regime == "old", na.rm = TRUE)
    )
  }
  x <- as.data.frame(object)[needed]
  output <- if (nrow(x) > 0) {
    plyr::ddply(x, "financial_year", totals)
  } else {
    cbind(x[1, "financial_year", drop = FALSE], totals(x))[0, ]
  }
  structure(output, class = c("summary.REGIME", "data.frame"))
}

#' print.summary.REGIME
#' @description print method for class "summary.REGIME"
#' @param x a summary.REGIME class object
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.summary.REGIME <- function(x, ...) {
  cat("Old and new regime summary (rupees)\n")
  print.data.frame(x, row.names = FALSE, ...)
  invisible(x)
}

#' plot.REGIME
#' @description plot method for class "REGIME": the tax under each regime, side
#'   by side for each taxpayer. Taxpayers with a missing income are left out.
#' @param x a REGIME class object
#' @param ... passed to [graphics::barplot()], replacing the defaults
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
plot.REGIME <- function(x, ...) {
  needed <- c("id", "tax_new", "tax_old")
  if (!all(needed %in% names(x))) {
    stop("To plot, `x` needs the columns: ", toString(needed))
  }
  d <- as.data.frame(x)[!is.na(x$tax_new), ]
  if (nrow(d) == 0) {
    stop("Nothing to plot: there is no taxpayer with an income")
  }
  colours <- c("#1F78B4", "#D95F02")
  settings <- list(
    height = rbind(d$tax_new, d$tax_old) / 1e5,
    beside = TRUE,
    names.arg = d$id,
    col = colours,
    main = "Tax by regime",
    xlab = "id",
    ylab = "Rs lakh",
    legend.text = c("New regime", "Old regime"),
    args.legend = list(x = "topleft", bty = "n")
  )
  do.call(graphics::barplot, utils::modifyList(settings, list(...)))
  invisible(x)
}
