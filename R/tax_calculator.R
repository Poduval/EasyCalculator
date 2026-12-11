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
  "tax_surcharges",
  "tax_limits"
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
#'   maximum.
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
#' @export
#'
tax_payable.default <- function(
  x,
  financial_year = 2026,
  tax_regime = "new",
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
  supported <- sub("^deduction_", "declared_", deductions)
  unsupported <- setdiff(declared, supported)
  if (length(unsupported) > 0) {
    warning("Ignoring unsupported column(s): ", toString(unsupported))
  }
  investment_declarations <- intersect(declared, supported)
  for (column in investment_declarations) {
    value <- x[[column]]
    if (!is.numeric(value) && !all(is.na(value))) {
      stop("`", column, "` must be numeric")
    }
    if (any(value < 0, na.rm = TRUE)) {
      stop("`", column, "` must not be negative")
    }
  }

  # other columns are dropped: one named like a rule column (`cess_rate`)
  # would otherwise be used in place of the rule
  x <- x[c(
    "id",
    "annual_income",
    "financial_year",
    "tax_regime",
    investment_declarations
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
  key_vars <- c("tax_regime", "financial_year")

  ## rules for each regime and financial year present ====
  ## one pass per rule set, not per row, so large inputs stay fast
  rule_set <- paste(x$tax_regime, x$financial_year)
  groups <- split(seq_len(n), rule_set)
  rules <- lapply(groups, function(rows) {
    tax_rules(x$tax_regime[rows[1]], x$financial_year[rows[1]])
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

  ## tax rebates based on investment declaration ====
  ## only where the regime has deduction limits (the old regime)
  if (length(investment_declarations) > 0) {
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
    claimed = ifelse(has_limits, rowSums(pmin(declared, limit)), NA_real_),
    limit = ifelse(has_limits, rowSums(limit), NA_real_)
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
#' @return a list of `slabs` and `surcharges` (sorted by `income_min`) and
#'   `limits`, a one row data frame with a column for every rule in
#'   `tax_limits` (`NA` where the rule does not apply)
#' @keywords internal
#'
tax_rules <- function(regime, financial_year) {
  as_on <- as.Date(paste0(financial_year, "-04-01"))
  in_force <- function(table) {
    d <- rule_lookup(table, as_on)
    d[d$regime == regime, ]
  }
  slabs <- in_force(tax_slabs)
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
