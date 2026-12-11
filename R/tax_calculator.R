# ==== GLOBAL VARIABLES ====
#' @importFrom utils globalVariables
NULL

globalVariables(c(
  "annual_income",
  "taxable_amount",
  "tax_value",
  "limit_under_basic_exmption",
  "rebate_under_87A",
  "limit_under_87A",
  "income.limit",
  "marginal.relief",
  "rebate_under_investments",
  "tax_from_income_slab",
  "tax_surcharge",
  "surcharge",
  # DATASETS
  "data.taxrebate",
  "data.taxrebate_under87A",
  "data.rebate_on_investments",
  "tax_regime",
  "financial_year",
  "rebate.id",
  "rebate.code",
  "rebate.limit",
  "rebate.info",
  "data.taxslabs",
  "data.surcharge",
  "tax_regime",
  "financial_year",
  "slab.id",
  "slab.min",
  "slab.max",
  "slab.percent",
  "slab.info"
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
#'   Without these columns the year is 2026 and the regime is `"new"`; a value
#'   with no tax rules, including `NA`, is an error.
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
#'   `limit_under_87A`, `surcharge` (rupees) and `tax_surcharge` (cess rate)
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
    tax_regime %in% unique(data.taxslabs$tax_regime),
    financial_year %in% unique(data.taxslabs$financial_year)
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
#' @import plyr
#' @importFrom stats aggregate reshape
#' @export
#'
tax_payable.data.frame <- function(x, ...) {
  chkDots(...)
  if (!all(c("id", "annual_income") %in% names(x))) {
    stop("Mandatory fields are missing: id, annual_income\n")
  }

  x <- as.data.frame(x)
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
  supported <- paste0(
    "declared_",
    unique(data.rebate_on_investments$rebate.code)
  )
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

  # other columns are dropped: one named like a rule column (`income.limit`)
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
  stop_unsupported(x$financial_year, "financial_year", data.taxslabs)
  stop_unsupported(x$tax_regime, "tax_regime", data.taxslabs)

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

  ## tax rebates based on regime and financial year ====

  dd <- x |>
    plyr::join(data.taxrebate, by = key_vars, type = "inner") |>
    aggregate(rebate.limit ~ id, FUN = "sum") |>
    plyr::rename(replace = c("rebate.limit" = "limit_under_basic_exmption"))
  xx <- x |>
    plyr::join(dd, by = "id", type = "left") |>
    plyr::mutate(
      taxable_amount = pmax(0, annual_income - limit_under_basic_exmption)
    )

  ## tax rebates based on investment declaration ====
  ## these are valid only for 'old' regime

  if (length(investment_declarations) > 0) {
    # prepare declared investments to be compared
    data.roi_wide <- stats::reshape(
      data.rebate_on_investments[, c(key_vars, "rebate.code", "rebate.limit")],
      direction = "wide",
      idvar = key_vars,
      timevar = "rebate.code"
    )
    dd <- plyr::join(xx, data.roi_wide, by = key_vars, type = "inner")

    if (nrow(dd) >= 1) {
      invest_pos <- match(investment_declarations, names(dd))
      invest_pos <- invest_pos[!is.na(invest_pos)]
      limits_pos <- match(
        gsub("declared_", "", names(dd)[invest_pos]),
        gsub("rebate.limit.", "", names(dd))
      )
      dd[, invest_pos] <- pmin(dd[, invest_pos], dd[, limits_pos])

      if (length(invest_pos) == 1) {
        dd[, "rebate_under_investments"] <- dd[, invest_pos]
        dd[, "limit_under_investments"] <- dd[, limits_pos]
      } else {
        dd[, "rebate_under_investments"] <- rowSums(dd[, invest_pos])
        dd[, "limit_under_investments"] <- rowSums(dd[, limits_pos])
      }
      dd <- dd[, c("id", "rebate_under_investments", "limit_under_investments")]
      xx <- xx |>
        plyr::join(dd, by = "id", type = "left") |>
        plyr::mutate(
          rebate_under_investments = ifelse(
            is.na(rebate_under_investments),
            0,
            rebate_under_investments
          ),
          taxable_amount = pmax(0, taxable_amount - rebate_under_investments)
        )
    }
  }

  ## tax based slab adjustments ====
  # one pass per regime and year, not per row, so large inputs stay fast
  by_rule_set <- function(calculate) {
    result <- rep(NA_real_, nrow(xx))
    rule_set <- paste(xx$tax_regime, xx$financial_year)
    for (rows in split(seq_len(nrow(xx)), rule_set)) {
      rules_for <- function(d) {
        d[
          d$tax_regime == xx$tax_regime[rows[1]] &
            d$financial_year == xx$financial_year[rows[1]],
        ]
      }
      result[rows] <- calculate(rows, rules_for)
    }
    result
  }
  xx$tax_from_income_slab <- by_rule_set(function(rows, rules_for) {
    slab_tax(xx$taxable_amount[rows], rules_for(data.taxslabs))
  })
  xx$tax_value <- xx$tax_from_income_slab

  # tax adjustment with 87A ====
  # (single entry for given year & regime)

  xx <- xx |>
    plyr::join(
      data.taxrebate_under87A[
        c(key_vars, "rebate.limit", "income.limit", "marginal.relief")
      ],
      by = key_vars,
      type = "left"
    ) |>
    plyr::rename(replace = c("rebate.limit" = "limit_under_87A")) |>
    plyr::mutate(
      # above the income limit, marginal relief (where available) stops the tax
      # from exceeding the income earned over that limit
      rebate_under_87A = ifelse(
        taxable_amount <= income.limit,
        pmin(tax_value, limit_under_87A),
        ifelse(
          marginal.relief,
          pmax(0, tax_value - (taxable_amount - income.limit)),
          0
        )
      ),
      limit_under_87A = ifelse(
        rebate_under_87A == 0,
        NA_real_,
        rebate_under_87A
      ),
      tax_surcharge = 0.04,
      tax_value = pmax(0, tax_value - rebate_under_87A)
    )
  # surcharge on high incomes ====
  xx$surcharge <- by_rule_set(function(rows, rules_for) {
    make_surcharge(
      xx$taxable_amount[rows],
      xx$tax_value[rows],
      rules_for(data.taxslabs),
      rules_for(data.surcharge)
    )
  })

  # cess applies on tax plus surcharge (separate step: plyr::mutate
  # would otherwise evaluate the duplicated `tax_value` expression twice)
  xx <- xx |>
    plyr::mutate(tax_value = (tax_value + surcharge) * (1 + tax_surcharge))

  # output structure ====
  update_rows <- match(output$id, xx$id)
  update_cols <- intersect(names(output), names(xx))
  output[update_rows, update_cols] <- xx[, update_cols]

  structure(output, class = c("ITR", "data.frame"))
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
#' @import plyr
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
#' @param slabs rows of `data.taxslabs` for one regime and year
#' @param bands rows of `data.surcharge` for the same regime and year
#' @return the surcharge in rupees, `NA` where `income` is missing
#' @keywords internal
#'
make_surcharge <- function(income, tax, slabs, bands) {
  band <- findInterval(income, bands$income.min, left.open = TRUE)
  surcharge <- ifelse(is.na(income), NA_real_, 0)
  high <- which(band > 0)
  band <- band[high]

  threshold <- bands$income.min[band]
  lower_rate <- c(0, bands$surcharge.percent)[band]
  limit <- slab_tax(threshold, slabs) *
    (1 + lower_rate) +
    (income[high] - threshold)
  surcharge[high] <- pmin(
    tax[high] * bands$surcharge.percent[band],
    limit - tax[high]
  )
  surcharge
}

#' @title slab_tax
#' @name slab_tax
#' @description tax over all the slabs, for many incomes at once
#' @param income taxable amounts
#' @param slabs rows of `data.taxslabs` for one regime and year
#' @return the tax for each income, `NA` where `income` is missing
#' @keywords internal
#'
slab_tax <- function(income, slabs) {
  tax <- numeric(length(income))
  for (j in seq_len(nrow(slabs))) {
    tax <- tax +
      make_slab_adjustments(
        income,
        slabs$slab.min[j],
        slabs$slab.max[j],
        slabs$slab.percent[j]
      )
  }
  tax
}

#' Stop on values with no tax rules
#' @description an error naming the unsupported values and the supported ones
#' @param value values supplied
#' @param name name of the column holding them
#' @param rules rule table with a column of the same name
#' @return `NULL`, invisibly; called for the error
#' @keywords internal
#'
stop_unsupported <- function(value, name, rules) {
  supported <- unique(rules[[name]])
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

# ==== METHODS ====

#' print.ITR
#' @description print method for class "ITR"
#' @param x an ITR class object
#' @param partial logical, whether to print only the main columns. If any of
#'   them has been removed from `x`, every remaining column is printed.
#' @param ... additional parameters for print.data.frame
#' @return the printed data frame, invisibly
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
}

# ==== DATA =====

#' @title tax rebates
#' @name data.taxrebate
#' @rdname data.taxrebate
#' @description amounts deducted from income before tax slab adjustments (the
#' standard deduction). The basic exemption is not listed here: it is the 0%
#' band in `data.taxslabs`.
#'
#' @format data.taxrebate: A data frame (8, 6):
#' \describe{
#'   \item{rebate.id}{rebate identification number}
#'   \item{rebate.code}{rebate code/short name}
#'   \item{rebate.limit}{maximum rebate}
#'   \item{tax_regime}{old or new regime}
#'   \item{financial_year}{financial year}
#'   \item{rebate.info}{comments or additional information}
#' }
#' @keywords internal
#'
data.taxrebate <- read.table(
  text = "
  rebate.id|rebate.code|rebate.limit|tax_regime|financial_year|rebate.info
  1|SD|50000|new|2023|Standard deduction
  1|SD|75000|new|2024|Standard deduction
  1|SD|75000|new|2025|Standard deduction
  1|SD|75000|new|2026|Standard deduction
  1|SD|50000|old|2023|Standard deduction
  1|SD|50000|old|2024|Standard deduction
  1|SD|50000|old|2025|Standard deduction
  1|SD|50000|old|2026|Standard deduction",
  header = TRUE,
  sep = "|"
)

#' @title tax rebates under step 2
#' @name data.rebate_on_investments
#' @rdname data.rebate_on_investments
#' @description limits on the investment deductions taken from income before the
#' slabs are applied (old regime)
#'
#' @format data.rebate_on_investments: A data frame:
#' \describe{
#'   \item{rebate.id}{rebate identification number}
#'   \item{rebate.code}{rebate code/short name}
#'   \item{rebate.limit}{maximum rebate}
#'   \item{tax_regime}{old or new regime}
#'   \item{financial_year}{financial year}
#'   \item{rebate.info}{comments or additional information}
#' }
#' @keywords internal
#'
data.rebate_on_investments <- read.table(
  text = "
  rebate.id|rebate.code|rebate.limit|tax_regime|financial_year|rebate.info
  1|NPS|50000|old|2023|National pension scheme
  2|80C|150000|old|2023|Tax saving investments
  3|80D|150000|old|2023|Medical insurance
  4|24B|200000|old|2023|Home loan
  5|80TTA|10000|old|2023|80TTA
  1|NPS|50000|old|2024|National pension scheme
  2|80C|150000|old|2024|Tax saving investments
  3|80D|150000|old|2024|Medical insurance
  4|24B|200000|old|2024|Home loan
  5|80TTA|10000|old|2024|80TTA
  1|NPS|50000|old|2025|National pension scheme
  2|80C|150000|old|2025|Tax saving investments
  3|80D|150000|old|2025|Medical insurance
  4|24B|200000|old|2025|Home loan
  5|80TTA|10000|old|2025|80TTA
  1|NPS|50000|old|2026|National pension scheme
  2|80C|150000|old|2026|Tax saving investments
  3|80D|150000|old|2026|Medical insurance
  4|24B|200000|old|2026|Home loan
  5|80TTA|10000|old|2026|80TTA",
  header = TRUE,
  sep = "|"
)

#' @title tax rebates
#' @name data.taxrebate_under87A
#' @rdname data.taxrebate
#' `data.taxrebate_under87A` is the Section 87A rebate, taken off the slab tax.
#'
#' @format data.taxrebate_under87A: A data frame (8, 8):
#' \describe{
#'   \item{rebate.id}{rebate identification number}
#'   \item{rebate.code}{rebate code/short name}
#'   \item{rebate.limit}{maximum rebate}
#'   \item{income.limit}{highest taxable income eligible for the rebate}
#'   \item{marginal.relief}{whether relief applies just above `income.limit`}
#'   \item{tax_regime}{old or new regime}
#'   \item{financial_year}{year the financial year starts in}
#'   \item{rebate.info}{comments or additional information}
#' }
#' @keywords internal
#'
data.taxrebate_under87A <- read.table(
  text = "
  rebate.id|rebate.code|rebate.limit|income.limit|marginal.relief|tax_regime|financial_year|rebate.info
  1|87A|25000|700000|TRUE|new|2023|87A
  1|87A|25000|700000|TRUE|new|2024|87A
  1|87A|60000|1200000|TRUE|new|2025|87A
  1|87A|60000|1200000|TRUE|new|2026|87A
  2|87A|12500|500000|FALSE|old|2023|87A
  2|87A|12500|500000|FALSE|old|2024|87A
  2|87A|12500|500000|FALSE|old|2025|87A
  2|87A|12500|500000|FALSE|old|2026|87A",
  header = TRUE,
  sep = "|"
)

#' @title tax slabs for both old and new regime
#' @name data.taxslabs
#' @rdname data.taxslabs
#' @description tax slabs for both old and new regime
#'
#' @format data.taxslabs: A data frame (42, 7):
#' \describe{
#'   \item{slab.id}{slab identification number}
#'   \item{slab.min}{slab minimum amount}
#'   \item{slab.max}{slab maximum amount}
#'   \item{slab.percent}{tax percentage charged for the slab}
#'   \item{tax_regime}{old or new regime}
#'   \item{financial_year}{financial year}
#'   \item{slab.info}{comments or additional information}
#' }
#' @keywords internal
#'
data.taxslabs <- read.table(
  text = "
  slab.id|slab.min|slab.max|slab.percent|tax_regime|financial_year|slab.info
  1|0|300000|0|new|2023|no tax slab
  2|300000|600000|0.05|new|2023|NA
  3|600000|900000|0.1|new|2023|NA
  4|900000|1200000|0.15|new|2023|NA
  5|1200000|1500000|0.2|new|2023|NA
  6|1500000|NA|0.3|new|2023|fixed tax beyond
  1|0|300000|0|new|2024|no tax slab
  2|300000|700000|0.05|new|2024|NA
  3|700000|1000000|0.1|new|2024|NA
  4|1000000|1200000|0.15|new|2024|NA
  5|1200000|1500000|0.2|new|2024|NA
  6|1500000|NA|0.3|new|2024|fixed tax beyond
  1|0|400000|0|new|2025|no tax slab
  2|400000|800000|0.05|new|2025|NA
  3|800000|1200000|0.1|new|2025|NA
  4|1200000|1600000|0.15|new|2025|NA
  5|1600000|2000000|0.2|new|2025|NA
  6|2000000|2400000|0.25|new|2025|NA
  7|2400000|NA|0.3|new|2025|fixed tax beyond
  1|0|400000|0|new|2026|no tax slab
  2|400000|800000|0.05|new|2026|NA
  3|800000|1200000|0.1|new|2026|NA
  4|1200000|1600000|0.15|new|2026|NA
  5|1600000|2000000|0.2|new|2026|NA
  6|2000000|2400000|0.25|new|2026|NA
  7|2400000|NA|0.3|new|2026|fixed tax beyond
  1|0|250000|0|old|2023|no tax slab
  2|250000|500000|0.05|old|2023|NA
  3|500000|1000000|0.2|old|2023|NA
  4|1000000|NA|0.3|old|2023|fixed tax beyond
  1|0|250000|0|old|2024|no tax slab
  2|250000|500000|0.05|old|2024|NA
  3|500000|1000000|0.2|old|2024|NA
  4|1000000|NA|0.3|old|2024|fixed tax beyond
  1|0|250000|0|old|2025|no tax slab
  2|250000|500000|0.05|old|2025|NA
  3|500000|1000000|0.2|old|2025|NA
  4|1000000|NA|0.3|old|2025|fixed tax beyond
  1|0|250000|0|old|2026|no tax slab
  2|250000|500000|0.05|old|2026|NA
  3|500000|1000000|0.2|old|2026|NA
  4|1000000|NA|0.3|old|2026|fixed tax beyond",
  header = TRUE,
  sep = "|"
)

#' @title surcharge on high incomes
#' @name data.surcharge
#' @rdname data.surcharge
#' @description surcharge rates charged on tax when taxable income exceeds a
#' threshold
#'
#' @format data.surcharge: A data frame (28, 4):
#' \describe{
#'   \item{income.min}{taxable income above which the rate applies}
#'   \item{surcharge.percent}{surcharge as a share of tax}
#'   \item{tax_regime}{old or new regime}
#'   \item{financial_year}{year the financial year starts in}
#' }
#' @keywords internal
#'
data.surcharge <- read.table(
  text = "
  income.min|surcharge.percent|tax_regime|financial_year
  5000000|0.1|new|2023
  10000000|0.15|new|2023
  20000000|0.25|new|2023
  5000000|0.1|new|2024
  10000000|0.15|new|2024
  20000000|0.25|new|2024
  5000000|0.1|new|2025
  10000000|0.15|new|2025
  20000000|0.25|new|2025
  5000000|0.1|new|2026
  10000000|0.15|new|2026
  20000000|0.25|new|2026
  5000000|0.1|old|2023
  10000000|0.15|old|2023
  20000000|0.25|old|2023
  50000000|0.37|old|2023
  5000000|0.1|old|2024
  10000000|0.15|old|2024
  20000000|0.25|old|2024
  50000000|0.37|old|2024
  5000000|0.1|old|2025
  10000000|0.15|old|2025
  20000000|0.25|old|2025
  50000000|0.37|old|2025
  5000000|0.1|old|2026
  10000000|0.15|old|2026
  20000000|0.25|old|2026
  50000000|0.37|old|2026",
  header = TRUE,
  sep = "|"
)
