# ==== GLOBAL VARIABLES ====
globalVariables("late_filing_limits")

# ==== FUNCTIONS ====

#' @title Cost of filing a return late
#' @description The late filing fee (section 234F) and interest on unpaid tax (section 234A): simple interest for each month or part of a month after the due date. There is no fee up to an income of Rs 2,50,000, and a lower fee up to Rs 5,00,000; above Rs 2,50,000 the return is assumed to have been required. A return filed after 31 December of the year it is due is an error, as it can no longer be filed this way.
#' @param x total taxable income (rupees), as a numeric vector, or a data frame with the columns `id`, `total_income`, `tax_unpaid`, `filing_date` and optionally `due_date`, `financial_year` (`id` has no repeats)
#' @param ... must be empty
#' @param tax_unpaid tax still unpaid on the due date, of length 1 or `length(x)`
#' @param filing_date date of filing, a `Date` or `"YYYY-MM-DD"`, of length 1 or `length(x)`
#' @param due_date due date; if not given, 31 July after `financial_year`, of length 1 or `length(x)`
#' @param financial_year year the financial year starts in, needed only without `due_date`, of length 1 or `length(x)`
#' @return a data frame of class `LATEFILE` with the columns `id`, `total_income`, `tax_unpaid`, `due_date`, `filing_date`, `months_late`, `late_fee`, `interest` and `total_cost`
#' @examples
#' library(EasyCalculator)
#' late_filing_cost(1200000, tax_unpaid = 20000, filing_date = "2026-09-15",
#'   financial_year = 2025)
#' @export
#'
late_filing_cost <- function(x, ...) UseMethod("late_filing_cost")

#' @rdname late_filing_cost
#' @export
#'
late_filing_cost.default <- function(
  x,
  tax_unpaid,
  filing_date,
  due_date = NULL,
  financial_year = NULL,
  ...
) {
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    "`total_income` must be numeric" = is.numeric(x)
  )
  n <- length(x)
  recycle <- function(value, name) {
    if (!length(value) %in% c(1, n)) {
      stop("`", name, "` must have length 1 or length(x)")
    }
    rep_len(value, n)
  }
  input <- data.frame(id = seq_len(n), total_income = x)
  input$tax_unpaid <- recycle(tax_unpaid, "tax_unpaid")
  input$filing_date <- recycle(filing_date, "filing_date")
  if (!is.null(due_date)) {
    input$due_date <- recycle(due_date, "due_date")
  }
  if (!is.null(financial_year)) {
    input$financial_year <- recycle(financial_year, "financial_year")
  }
  late_filing_cost.data.frame(input)
}

#' @rdname late_filing_cost
#' @export
#'
late_filing_cost.data.frame <- function(x, ...) {
  stopifnot("unused argument(s)" = ...length() == 0)
  required <- c("id", "total_income", "tax_unpaid", "filing_date")
  if (!all(required %in% names(x))) {
    stop("Mandatory fields are missing: ", toString(required))
  }
  x <- as.data.frame(x)
  n <- nrow(x)
  if (anyNA(x$id) || anyDuplicated(x$id)) {
    stop("`id` must be unique and not missing")
  }
  for (column in c("total_income", "tax_unpaid")) {
    value <- x[[column]]
    if (!is.numeric(value) || !all(is.finite(value) & value >= 0)) {
      stop("`", column, "` must be zero or a positive number")
    }
  }

  if (!"due_date" %in% names(x)) {
    year <- x$financial_year
    if (is.null(year) || !is.numeric(year) || anyNA(year)) {
      stop("Give `due_date` or `financial_year`")
    }
    x$due_date <- as.Date(sprintf("%d-07-31", as.integer(year) + 1L))
  }
  as_day <- function(value, name) {
    day <- as.Date(as.character(value), format = "%Y-%m-%d")
    if (anyNA(day)) {
      stop("`", name, "` must be a date, as YYYY-MM-DD")
    }
    day
  }
  due <- as_day(x$due_date, "due_date")
  filed <- as_day(x$filing_date, "filing_date")
  last <- as.Date(paste0(format(due, "%Y"), "-12-31", recycle0 = TRUE))
  if (any(filed > last)) {
    stop("A return cannot be filed late after 31 December of the year due")
  }
  months <- months_late(due, filed)

  rule <- function(name) late_rule(name, due)
  fee <- late_fee(
    x$total_income,
    months > 0,
    rule("fee"),
    rule("fee_small_income"),
    rule("small_income_limit"),
    rule("no_fee_income")
  )
  interest <- x$tax_unpaid * rule("interest_per_month") * months
  output <- data.frame(
    id = x$id,
    total_income = x$total_income,
    tax_unpaid = x$tax_unpaid,
    due_date = due,
    filing_date = filed,
    months_late = months,
    late_fee = fee,
    interest = interest,
    total_cost = fee + interest
  )

  structure(output, class = c("LATEFILE", "data.frame"))
}

#' Months, or part months, after a due date
#' @param due due dates
#' @param filed filing dates
#' @return whole number of months, 0 if filed by the due date
#' @keywords internal
#'
months_late <- function(due, filed) {
  d <- as.POSIXlt(due)
  f <- as.POSIXlt(filed)
  month_end <- as.POSIXlt(due + 1)$mday == 1
  months <- (f$year - d$year) *
    12 +
    f$mon -
    d$mon +
    (!month_end & f$mday > d$mday)
  ifelse(filed > due, months, 0)
}

#' Late filing fee
#' @param total_income total incomes
#' @param late filed after the due date?
#' @param fee,small_fee the usual fee and the fee for small incomes
#' @param small_limit largest income that pays the smaller fee
#' @param free_limit largest income that pays no fee
#' @return the fee
#' @keywords internal
#'
late_fee <- function(
  total_income,
  late,
  fee,
  small_fee,
  small_limit,
  free_limit
) {
  ifelse(
    !late | total_income <= free_limit,
    0,
    ifelse(total_income <= small_limit, small_fee, fee)
  )
}

#' A late filing rule in force on each due date
#' @param name rule name
#' @param due due dates
#' @return the value for each date
#' @keywords internal
#'
late_rule <- function(name, due) {
  days <- unique(due)
  value <- vapply(
    seq_along(days),
    function(i) {
      d <- rule_lookup(late_filing_limits, days[i])
      if (nrow(d) == 0) {
        stop("No late filing rules for due date ", format(days[i]))
      }
      d$value[d$rule == name]
    },
    numeric(1)
  )
  value[match(due, days)]
}

# ==== METHODS ====

#' print.LATEFILE
#' @description print method for class "LATEFILE"
#' @param x a LATEFILE class object
#' @param partial logical, whether to print only the main columns, if all of
#'   them are there
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.LATEFILE <- function(x, partial = TRUE, ...) {
  cols <- c("id", "months_late", "late_fee", "interest", "total_cost")
  if (partial && all(cols %in% names(x))) {
    print.data.frame(x[, cols], ...)
  } else {
    print.data.frame(x, ...)
  }
  invisible(x)
}

#' summary.LATEFILE
#' @description summary method for class "LATEFILE": totals
#' @param object a LATEFILE class object. If a column needed for the totals has been
#'   removed, it is summarised as a plain data frame.
#' @param ... must be empty
#' @return a data frame of class `summary.LATEFILE` with the columns `returns`, `tax_unpaid`, `late_fee`, `interest`, `total_cost`
#' @keywords internal
#' @export
#'
summary.LATEFILE <- function(object, ...) {
  needed <- c("tax_unpaid", "late_fee", "interest", "total_cost")
  if (!all(needed %in% names(object))) {
    return(NextMethod())
  }
  chkDots(...)
  totals <- function(d) {
    data.frame(
      returns = nrow(d),
      as.list(colSums(as.matrix(d[c(
        "tax_unpaid",
        "late_fee",
        "interest",
        "total_cost"
      )])))
    )
  }
  x <- as.data.frame(object)[needed]
  output <- if (nrow(x) > 0) totals(x) else totals(x)[0, ]
  structure(output, class = c("summary.LATEFILE", "data.frame"))
}

#' print.summary.LATEFILE
#' @description print method for class "summary.LATEFILE"
#' @param x a summary.LATEFILE class object
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.summary.LATEFILE <- function(x, ...) {
  cat("Late filing cost (rupees)\n")
  print.data.frame(x, row.names = FALSE, ...)
  invisible(x)
}

#' plot.LATEFILE
#' @description plot method for class "LATEFILE": one bar for each row
#' @param x a LATEFILE class object
#' @param ... passed to [graphics::barplot()], replacing the defaults
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
plot.LATEFILE <- function(x, ...) {
  needed <- c("id", "late_fee", "interest")
  if (!all(needed %in% names(x))) {
    stop("To plot, `x` needs the columns: ", toString(needed))
  }
  if (nrow(x) == 0) {
    stop("Nothing to plot: there are no rows")
  }
  settings <- list(
    height = rbind(x$late_fee, x$interest),
    names.arg = x$id,
    col = c("#9ECAE1", "#D95F02"),
    main = "Late filing cost (rupees)",
    xlab = "id",
    legend.text = c("Fee", "Interest")
  )
  do.call(graphics::barplot, utils::modifyList(settings, list(...)))
  invisible(x)
}
