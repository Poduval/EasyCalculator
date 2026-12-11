# ==== GLOBAL VARIABLES ====
globalVariables("gratuity_limits")

# ==== FUNCTIONS ====

#' @title Gratuity and its tax exemption
#' @description Gratuity due for years of service, and the part that is exempt from income tax. Covered by the Payment of Gratuity Act: 15/26 of monthly wages for each year, a part year above six months counting as a year. Not covered: half a month's average wages for each completed year. The exemption is the least of the formula amount, the amount received and the limit; for government employees all of it is exempt. Eligibility (generally five years) is not checked, and exemption used with an earlier employer is not deducted.
#' @param x last drawn monthly basic salary plus DA; if not covered, the average of the last 10 months, as a numeric vector, or a data frame with the columns `id`, `monthly_wages`, `years` and optionally `covered`, `received`, `government`, `financial_year` (`id` has no repeats)
#' @param ... must be empty
#' @param years years of service, part years as a fraction, of length 1 or `length(x)`
#' @param covered covered by the Payment of Gratuity Act?, of length 1 or `length(x)`
#' @param received gratuity actually received, `NA` for the formula amount, of length 1 or `length(x)`
#' @param government government employee?, of length 1 or `length(x)`
#' @param financial_year year the financial year starts in, 2023 to 2026, of length 1 or `length(x)`
#' @return a data frame of class `GRATUITY` with the columns `id`, `financial_year`, `monthly_wages`, `years`, `counted_years`, `covered`, `government`, `payable`, `received`, `exempt` and `taxable`
#' @examples
#' library(EasyCalculator)
#' gratuity_payable(50000, years = 7)
#' gratuity_payable(50000, years = 7, covered = FALSE, received = 300000)
#' @export
#'
gratuity_payable <- function(x, ...) UseMethod("gratuity_payable")

#' @rdname gratuity_payable
#' @export
#'
gratuity_payable.default <- function(
  x,
  years,
  covered = TRUE,
  received = NA_real_,
  government = FALSE,
  financial_year = 2026,
  ...
) {
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    "`monthly_wages` must be numeric" = is.numeric(x)
  )
  n <- length(x)
  recycle <- function(value, name) {
    if (!length(value) %in% c(1, n)) {
      stop("`", name, "` must have length 1 or length(x)")
    }
    rep_len(value, n)
  }
  input <- data.frame(id = seq_len(n), monthly_wages = x)
  input$years <- recycle(years, "years")
  input$covered <- recycle(covered, "covered")
  input$received <- recycle(received, "received")
  input$government <- recycle(government, "government")
  input$financial_year <- recycle(financial_year, "financial_year")
  gratuity_payable.data.frame(input)
}

#' @rdname gratuity_payable
#' @export
#'
gratuity_payable.data.frame <- function(x, ...) {
  stopifnot("unused argument(s)" = ...length() == 0)
  required <- c("id", "monthly_wages", "years")
  if (!all(required %in% names(x))) {
    stop("Mandatory fields are missing: ", toString(required))
  }
  x <- as.data.frame(x)
  n <- nrow(x)
  if (anyNA(x$id) || anyDuplicated(x$id)) {
    stop("`id` must be unique and not missing")
  }
  if (!"covered" %in% names(x)) {
    x$covered <- rep(TRUE, n)
  }
  if (!"received" %in% names(x)) {
    x$received <- rep(NA_real_, n)
  }
  if (!"government" %in% names(x)) {
    x$government <- rep(FALSE, n)
  }
  if (!"financial_year" %in% names(x)) {
    x$financial_year <- rep(2026, n)
  }
  for (column in c("monthly_wages", "years")) {
    value <- x[[column]]
    if (!is.numeric(value) || !all(is.finite(value) & value >= 0)) {
      stop("`", column, "` must be zero or a positive number")
    }
  }

  stopifnot(
    "`covered` must be TRUE or FALSE" = is.logical(x$covered) &&
      !anyNA(x$covered),
    "`government` must be TRUE or FALSE" = is.logical(x$government) &&
      !anyNA(x$government),
    "`received` must be zero or a positive number" = all(is.na(x$received)) ||
      (is.numeric(x$received) && all(x$received >= 0, na.rm = TRUE))
  )
  rules <- lapply(unique(x$financial_year), gratuity_rules)
  names(rules) <- unique(x$financial_year)
  rule <- function(name) {
    unname(vapply(
      as.character(x$financial_year),
      function(year) rules[[year]][[name]],
      numeric(1)
    ))
  }
  counted <- gratuity_years(x$years, x$covered)
  formula <- ifelse(
    x$covered,
    rule("covered_days") / rule("covered_month_days"),
    rule("not_covered_share")
  ) *
    x$monthly_wages *
    counted
  limit <- rule("exemption_limit")
  payable <- ifelse(x$government, formula, pmin(formula, limit))
  received <- ifelse(is.na(x$received), payable, as.numeric(x$received))
  exempt <- ifelse(x$government, received, pmin(formula, received, limit))
  output <- data.frame(
    id = x$id,
    financial_year = x$financial_year,
    monthly_wages = x$monthly_wages,
    years = x$years,
    counted_years = counted,
    covered = x$covered,
    government = x$government,
    payable = payable,
    received = received,
    exempt = exempt,
    taxable = received - exempt
  )

  structure(output, class = c("GRATUITY", "data.frame"))
}

#' Years of service that count for gratuity
#' @param years years of service
#' @param covered covered by the Payment of Gratuity Act?
#' @return completed years; if covered, a part year above half counts as one
#' @keywords internal
#'
gratuity_years <- function(years, covered) {
  floor(years) + (covered & years - floor(years) > 0.5 + 1e-8)
}

#' Gratuity rules of one financial year
#' @param financial_year year the financial year starts in
#' @return a named numeric vector of the rules in force on 1 April
#' @keywords internal
#'
gratuity_rules <- function(financial_year) {
  d <- rule_lookup(
    gratuity_limits,
    as.Date(paste0(financial_year, "-04-01"))
  )
  if (nrow(d) == 0) {
    stop("No gratuity rules for financial_year ", financial_year)
  }
  stats::setNames(d$value, d$rule)
}

# ==== METHODS ====

#' print.GRATUITY
#' @description print method for class "GRATUITY"
#' @param x a GRATUITY class object
#' @param partial logical, whether to print only the main columns, if all of
#'   them are there
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.GRATUITY <- function(x, partial = TRUE, ...) {
  cols <- c("id", "payable", "exempt", "taxable")
  if (partial && all(cols %in% names(x))) {
    print.data.frame(x[, cols], ...)
  } else {
    print.data.frame(x, ...)
  }
  invisible(x)
}

#' summary.GRATUITY
#' @description summary method for class "GRATUITY": totals for each `financial_year`
#' @param object a GRATUITY class object. If a column needed for the totals has been
#'   removed, it is summarised as a plain data frame.
#' @param ... must be empty
#' @return a data frame of class `summary.GRATUITY` with the columns `financial_year`, `employees`, `received`, `exempt`, `taxable`
#' @keywords internal
#' @export
#'
summary.GRATUITY <- function(object, ...) {
  needed <- c("financial_year", "received", "exempt", "taxable")
  if (!all(needed %in% names(object))) {
    return(NextMethod())
  }
  chkDots(...)
  totals <- function(d) {
    data.frame(
      employees = nrow(d),
      as.list(colSums(as.matrix(d[c("received", "exempt", "taxable")])))
    )
  }
  x <- as.data.frame(object)[needed]
  output <- if (nrow(x) > 0) {
    plyr::ddply(x, "financial_year", totals)
  } else {
    cbind(x[1, "financial_year", drop = FALSE], totals(x))[0, ]
  }
  structure(output, class = c("summary.GRATUITY", "data.frame"))
}

#' print.summary.GRATUITY
#' @description print method for class "summary.GRATUITY"
#' @param x a summary.GRATUITY class object
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.summary.GRATUITY <- function(x, ...) {
  cat("Gratuity (rupees)\n")
  print.data.frame(x, row.names = FALSE, ...)
  invisible(x)
}

#' plot.GRATUITY
#' @description plot method for class "GRATUITY": one bar for each row
#' @param x a GRATUITY class object
#' @param ... passed to [graphics::barplot()], replacing the defaults
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
plot.GRATUITY <- function(x, ...) {
  needed <- c("id", "exempt", "taxable")
  if (!all(needed %in% names(x))) {
    stop("To plot, `x` needs the columns: ", toString(needed))
  }
  if (nrow(x) == 0) {
    stop("Nothing to plot: there are no rows")
  }
  settings <- list(
    height = rbind(x$exempt, x$taxable),
    names.arg = x$id,
    col = c("#9ECAE1", "#D95F02"),
    main = "Gratuity (rupees)",
    xlab = "id",
    legend.text = c("Exempt", "Taxable")
  )
  do.call(graphics::barplot, utils::modifyList(settings, list(...)))
  invisible(x)
}
