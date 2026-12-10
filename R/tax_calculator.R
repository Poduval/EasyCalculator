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

options(scipen = 9999)

# ==== FUNCTIONS ====

#' @rdname tax_payable
#' @name tax_payable
#' @title Method to calculate final payable tax
#' @description Income tax calculator. Returns the tax amount payable under the
#' old or new regime, for a numeric vector of incomes or a data frame.
#' @param x annual income (numeric vector), or a data frame with the columns
#'   `id` and `annual_income`
#' @param ... additional parameters
#'
#' @export
#'
tax_payable <- function(x, ...) UseMethod("tax_payable")

#' @rdname tax_payable
#' @name tax_payable
#' @title Function to calculate final payable tax
#' @description default method for numeric vector input
#' @param financial_year financial year for which tax needs to be calculated,
#' given as the year it starts in: 2026 means FY 2026-27. Available: 2023 to
#' 2026.
#' @param tax_regime new or old
#'
#' @examples
#' \dontrun{
#' library(EasyCalculator)
#' tax_payable(1150000)
#' }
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

  x <- data.frame(
    id = seq_along(x),
    annual_income = x,
    financial_year = financial_year,
    tax_regime = tax_regime
  )

  tax_payable.data.frame(x)
}

#' @rdname tax_payable
#' @name tax_payable
#' @title Function to calculate final payable tax
#' @description Function to calculate final payable tax
#' @examples
#' \dontrun{
#' library(EasyCalculator)
#' x <- cbind.data.frame(id = c(1, 2, 3), annual_income = c(1400000, 2000000, 3000000))
#' tax_payable(x)
#' }
#'
#' @import plyr
#' @importFrom stats aggregate reshape
#'
#' @export
#'
tax_payable.data.frame <- function(x, ...) {
  chkDots(...)
  if (!all(c("id", "annual_income") %in% names(x))) {
    stop("Mandatory fields are missing: id, annual_income\n")
  }

  # handle missing fields ====
  if (!"financial_year" %in% names(x)) {
    x[, "financial_year"] <- 2026
  }
  if (!"tax_regime" %in% names(x)) {
    x[, "tax_regime"] <- "new"
  }

  # validate & replacements for required fields ====
  unknown_year <- !x$financial_year %in% unique(data.taxslabs$financial_year)
  if (any(unknown_year)) {
    warning(
      "No tax rules for financial_year ",
      toString(unique(x$financial_year[unknown_year])),
      "; using 2026"
    )
    x$financial_year[unknown_year] <- 2026
  }
  x$tax_regime[!x$tax_regime %in% unique(data.taxslabs$tax_regime)] <- "new"

  # defining output structure ====
  output <- data.frame(
    id = x$id,
    financial_year = x$financial_year,
    tax_regime = x$tax_regime,
    annual_income = x$annual_income,
    taxable_amount = NA_real_,
    tax_value = NA_real_,
    limit_under_basic_exmption = NA_real_,
    investments_declared = NA_character_,
    rebate_under_investments = NA_real_,
    limit_under_investments = NA_real_,
    tax_from_income_slab = NA_real_,
    rebate_under_87A = NA_real_,
    limit_under_87A = NA_real_,
    surcharge = NA_real_,
    tax_surcharge = NA_real_
  )

  # merge investment declarations ====
  investment_declarations <- c(
    "declared_NPS",
    "declared_80C",
    "declared_80D",
    "declared_24B",
    "declared_80TTA"
  )

  if (any(investment_declarations %in% names(x))) {
    investment_declarations <- grep("^declared_", names(x), value = TRUE)
    inversment_section <- gsub("declared_", "", investment_declarations)
    output[, "investments_declared"] <-
      paste0(inversment_section[1], ":", x[, investment_declarations[1]])
    if (length(investment_declarations) > 1) {
      for (p in 2:length(investment_declarations)) {
        output[, "investments_declared"] <- paste(
          output[, "investments_declared"],
          paste0(inversment_section[p], ":", x[, investment_declarations[p]]),
          sep = ","
        )
      }
    }
  } else {
    output[, "investments_declared"] <- NA_character_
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

  if (any(investment_declarations %in% names(x))) {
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
  dd <- xx[, c("id", key_vars, "taxable_amount")] |>
    plyr::join(data.taxslabs, by = key_vars, type = "inner") |>
    plyr::mutate(
      tax_from_income_slab = make_slab_adjustments(
        taxable_amount,
        slab.min,
        slab.max,
        slab.percent
      )
    ) |>
    aggregate(tax_from_income_slab ~ id, FUN = "sum")
  xx <- xx |>
    plyr::join(dd, by = "id", type = "left") |>
    plyr::mutate(tax_value = tax_from_income_slab)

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
  xx$surcharge <- vapply(
    seq_len(nrow(xx)),
    function(i) {
      in_year <- function(d) {
        d[
          d$tax_regime == xx$tax_regime[i] &
            d$financial_year == xx$financial_year[i],
        ]
      }
      make_surcharge(
        xx$taxable_amount[i],
        xx$tax_value[i],
        in_year(data.taxslabs),
        in_year(data.surcharge)
      )
    },
    numeric(1)
  )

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
#' @description surcharge on tax for one taxpayer, with marginal relief: tax
#' plus surcharge cannot exceed what is due at the threshold crossed, plus the
#' income earned above that threshold
#' @param income taxable amount
#' @param tax slab tax after the 87A rebate
#' @param slabs rows of `data.taxslabs` for one regime and year
#' @param bands rows of `data.surcharge` for the same regime and year
#' @keywords internal
#'
make_surcharge <- function(income, tax, slabs, bands) {
  if (is.na(income)) {
    return(NA_real_)
  }
  band <- findInterval(income, bands$income.min, left.open = TRUE)
  if (band == 0) {
    return(0)
  }
  threshold <- bands$income.min[band]
  lower_rate <- c(0, bands$surcharge.percent)[band]
  tax_at_threshold <- sum(make_slab_adjustments(
    threshold,
    slabs$slab.min,
    slabs$slab.max,
    slabs$slab.percent
  ))
  limit <- tax_at_threshold * (1 + lower_rate) + (income - threshold)
  min(tax * bands$surcharge.percent[band], limit - tax)
}

# ==== METHODS ====

#' print.ITR
#' @description print method for class "ITR"
#' @param x a ITR class object
#' @param partial logical, whether to print only a subset of columns
#' @param ... additional parameters for print.data.frame
#' @keywords internal
#' @export
#'
print.ITR <- function(x, partial = TRUE, ...) {
  if (partial) {
    cols_to_print <- c("id", "taxable_amount", "tax_value", "financial_year")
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
#' @description tax rebates after tax slab adjustments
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
#' @description tax rebates before tax slab adjustments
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
