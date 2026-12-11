# ==== FUNCTIONS ====

#' @title Loan scheduler
#' @description Equal monthly instalment (EMI), interest and repayment schedule
#' of a reducing balance loan, with optional prepayments. Interest is charged
#' each month on the balance. The EMI is not rounded and the last instalment
#' clears the balance, so a lender's figures can differ slightly.
#'
#' @param x loan amounts (rupees), as a numeric vector, or a data frame with the
#'   columns `id` (no repeats), `principal`, `annual_rate`, `months` and
#'   optionally `start_date`
#' @param ... must be empty
#' @param annual_rate yearly rate in percent, of length 1 or `length(x)`
#' @param months term in months, of length 1 or `length(x)`
#' @param start_date date of the first EMI, needed for the yearly schedule
#' @param prepayments a data frame with the columns `month` (paid after that
#'   EMI) and `amount`; for several loans in a data frame also `id`. Without
#'   `id` it applies to every loan.
#' @param prepay_mode after a prepayment, `"tenure"` keeps the EMI and ends
#'   sooner; `"emi"` keeps the term and lowers the EMI
#'
#' @return a data frame of class `LOAN` with the columns `id`, `principal`,
#'   `annual_rate`, `months`, `emi` (before any prepayment), `months_paid`,
#'   `total_interest`, `total_prepaid`, `total_paid` and `interest_saved`.
#'   [schedule()] gives the month by month table.
#'
#' @examples
#' library(EasyCalculator)
#' loan <- loan_schedular(1000000, annual_rate = 9, months = 60,
#'   start_date = "2026-05-05")
#' loan
#' head(schedule(loan))
#' schedule(loan, by = "year")
#'
#' loan_schedular(1000000, 9, 60,
#'   prepayments = data.frame(month = 12, amount = 100000))
#' @export
#'
loan_schedular <- function(x, ...) UseMethod("loan_schedular")

#' @rdname loan_schedular
#' @export
#'
loan_schedular.default <- function(
  x,
  annual_rate,
  months,
  start_date = NULL,
  prepayments = NULL,
  prepay_mode = "tenure",
  ...
) {
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    "`principal` must be numeric" = is.numeric(x)
  )
  n <- length(x)
  recycle <- function(value, name) {
    if (!length(value) %in% c(1, n)) {
      stop("`", name, "` must have length 1 or length(x)")
    }
    rep_len(value, n)
  }
  input <- data.frame(
    id = seq_len(n),
    principal = x,
    annual_rate = recycle(annual_rate, "annual_rate"),
    months = recycle(months, "months")
  )
  if (!is.null(start_date)) {
    input$start_date <- recycle(start_date, "start_date")
  }
  loan_schedular.data.frame(
    input,
    prepayments = prepayments,
    prepay_mode = prepay_mode
  )
}

#' @rdname loan_schedular
#' @export
#'
loan_schedular.data.frame <- function(
  x,
  prepayments = NULL,
  prepay_mode = "tenure",
  ...
) {
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    "`prepay_mode` must be \"tenure\" or \"emi\"" = length(prepay_mode) == 1 &&
      prepay_mode %in% c("tenure", "emi")
  )
  required <- c("id", "principal", "annual_rate", "months")
  if (!all(required %in% names(x))) {
    stop("Mandatory fields are missing: ", toString(required))
  }
  x <- as.data.frame(x)
  if (anyNA(x$id) || anyDuplicated(x$id)) {
    stop("`id` must be unique and not missing")
  }
  for (column in c("principal", "annual_rate", "months")) {
    value <- x[[column]]
    if (!is.numeric(value) || !all(is.finite(value) & value >= 0)) {
      stop("`", column, "` must be zero or a positive number")
    }
  }
  if (any(x$months < 1 | x$months %% 1 != 0)) {
    stop("`months` must be a whole number, 1 or more")
  }
  start <- rep(as.Date(NA), nrow(x))
  if ("start_date" %in% names(x)) {
    start <- as.Date(as.character(x$start_date), format = "%Y-%m-%d")
    if (anyNA(start)) {
      stop("`start_date` must be a date, as YYYY-MM-DD")
    }
  }
  prepayments <- check_prepayments(prepayments, x$id)

  loans <- data.frame(
    id = x$id,
    principal = x$principal,
    annual_rate = x$annual_rate,
    months = x$months,
    start_date = start
  )
  run <- amortise(loans, prepayments, prepay_mode)
  emi <- loan_emi(loans$principal, loans$annual_rate / 1200, loans$months)
  output <- data.frame(
    id = loans$id,
    principal = loans$principal,
    annual_rate = loans$annual_rate,
    months = loans$months,
    emi = emi,
    months_paid = run$months_paid,
    total_interest = run$interest,
    total_prepaid = run$prepaid,
    total_paid = loans$principal + run$interest,
    # against the same loan with no prepayment
    interest_saved = pmax(
      0,
      emi * loans$months - loans$principal - run$interest
    )
  )
  # kept so that schedule() can be worked out only when asked for
  structure(
    output,
    class = c("LOAN", "data.frame"),
    loans = loans,
    prepayments = prepayments,
    prepay_mode = prepay_mode
  )
}

#' Equal monthly instalment
#' @param principal amount owed
#' @param monthly_rate interest rate a month, as a share
#' @param months instalments left
#' @return the instalment
#' @keywords internal
#'
loan_emi <- function(principal, monthly_rate, months) {
  growth <- (1 + monthly_rate)^months
  ifelse(
    monthly_rate == 0,
    principal / months,
    principal * monthly_rate * growth / (growth - 1)
  )
}

#' Check the prepayments of a loan
#' @param prepayments `NULL` or a data frame with `month`, `amount` and
#'   optionally `id`
#' @param ids loan ids
#' @return a data frame with `id`, `month` and `amount`, one row for each loan
#'   and month
#' @keywords internal
#'
check_prepayments <- function(prepayments, ids) {
  none <- data.frame(id = ids[0], month = numeric(), amount = numeric())
  if (is.null(prepayments) || length(ids) == 0) {
    return(none)
  }
  if (!all(c("month", "amount") %in% names(prepayments))) {
    stop("`prepayments` needs the columns month and amount")
  }
  month <- prepayments$month
  amount <- prepayments$amount
  if (
    !is.numeric(month) || !all(is.finite(month) & month >= 1 & month %% 1 == 0)
  ) {
    stop("`prepayments$month` must be a whole number, 1 or more")
  }
  if (!is.numeric(amount) || !all(is.finite(amount) & amount >= 0)) {
    stop("`prepayments$amount` must be zero or a positive number")
  }
  d <- if ("id" %in% names(prepayments)) {
    if (!all(prepayments$id %in% ids)) {
      stop("`prepayments$id` has a loan that is not there")
    }
    data.frame(id = prepayments$id, month = month, amount = amount)
  } else {
    data.frame(
      id = rep(ids, each = length(month)),
      month = rep(month, length(ids)),
      amount = rep(amount, length(ids))
    )
  }
  if (nrow(d) == 0) {
    return(none)
  }
  stats::aggregate(amount ~ id + month, data = d, FUN = sum)
}

#' Repay loans month by month
#' @description all loans move forward one month at a time
#' @param loans data frame with `id`, `principal`, `annual_rate`, `months` and
#'   `start_date`
#' @param prepayments from `check_prepayments()`
#' @param prepay_mode `"tenure"` or `"emi"`
#' @param keep also return the month by month rows?
#' @return a list of `interest`, `prepaid` and `months_paid` for each loan, and
#'   `rows` (`NULL` unless `keep`)
#' @keywords internal
#'
amortise <- function(loans, prepayments, prepay_mode, keep = FALSE) {
  n <- nrow(loans)
  rate <- loans$annual_rate / 1200
  balance <- loans$principal
  emi <- loan_emi(balance, rate, loans$months)
  interest_total <- prepaid_total <- months_paid <- numeric(n)
  last <- if (n > 0) max(loans$months) else 0
  rows <- vector("list", if (keep) last else 0)
  loan <- match(prepayments$id, loans$id)

  for (m in seq_len(last)) {
    open <- balance > 0 & m <= loans$months
    if (!any(open)) {
      break
    }
    interest <- ifelse(open, balance * rate, 0)
    principal <- ifelse(open, pmin(emi - interest, balance), 0)
    principal <- ifelse(open & m == loans$months, balance, principal)
    left <- balance - principal
    left[left < 1e-6] <- 0

    extra <- numeric(n)
    due <- prepayments$month == m
    extra[loan[due]] <- prepayments$amount[due]
    extra <- ifelse(open, pmin(extra, left), 0)
    left <- left - extra
    left[left < 1e-6] <- 0

    if (keep) {
      rows[[m]] <- data.frame(
        id = loans$id[open],
        month = rep(m, sum(open)),
        opening_balance = balance[open],
        emi = (interest + principal)[open],
        interest = interest[open],
        principal = principal[open],
        prepayment = extra[open],
        closing_balance = left[open]
      )
    }
    interest_total <- interest_total + interest
    prepaid_total <- prepaid_total + extra
    months_paid <- months_paid + open
    balance <- left

    lower <- prepay_mode == "emi" & extra > 0 & balance > 0
    emi[lower] <- loan_emi(
      balance[lower],
      rate[lower],
      loans$months[lower] - m
    )
  }
  list(
    interest = interest_total,
    prepaid = prepaid_total,
    months_paid = months_paid,
    rows = if (keep) do.call(rbind, rows)
  )
}

#' @title Repayment schedule
#' @description the month by month, or financial year by year, table behind a
#' result
#' @param x a result with periods, such as one from [loan_schedular()]
#' @param ... passed to methods
#' @return a data frame
#' @examples
#' library(EasyCalculator)
#' head(schedule(loan_schedular(100000, annual_rate = 12, months = 12)))
#' @export
#'
schedule <- function(x, ...) UseMethod("schedule")

#' @rdname schedule
#' @param by `"month"`, or `"year"` for totals by financial year (needs
#'   `start_date`)
#' @export
#'
schedule.LOAN <- function(x, by = "month", ...) {
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    "`by` must be \"month\" or \"year\"" = length(by) == 1 &&
      by %in% c("month", "year")
  )
  loans <- attr(x, "loans")
  if (is.null(loans) || !"id" %in% names(x)) {
    stop("`x` has lost what is needed for a schedule")
  }
  loans <- loans[loans$id %in% x$id, ]
  prepayments <- attr(x, "prepayments")
  prepayments <- prepayments[prepayments$id %in% loans$id, ]
  rows <- amortise(loans, prepayments, attr(x, "prepay_mode"), keep = TRUE)$rows
  if (is.null(rows)) {
    return(data.frame())
  }
  rows <- rows[order(match(rows$id, loans$id), rows$month), ]
  row.names(rows) <- NULL

  start <- as.POSIXlt(loans$start_date[match(rows$id, loans$id)])
  count <- (start$year + 1900) * 12 + start$mon + rows$month - 1
  year <- count %/% 12
  month <- count %% 12 + 1
  if (by == "month") {
    rows$date <- as.Date(ifelse(
      is.na(count),
      NA_character_,
      sprintf("%d-%02d-01", year, month)
    ))
    return(rows)
  }
  if (anyNA(count)) {
    stop("A yearly schedule needs `start_date`")
  }
  rows$financial_year <- year - (month < 4)
  plyr::ddply(rows, c("id", "financial_year"), function(d) {
    data.frame(
      interest = sum(d$interest),
      principal = sum(d$principal),
      prepayment = sum(d$prepayment)
    )
  })
}

# ==== METHODS ====

#' Subset a LOAN result and keep what its schedule needs
#' @param x a LOAN class object
#' @param ... as for `[.data.frame`
#' @return the subset
#' @keywords internal
#' @export
#'
`[.LOAN` <- function(x, ...) {
  out <- NextMethod()
  if (is.data.frame(out)) {
    for (name in c("loans", "prepayments", "prepay_mode")) {
      attr(out, name) <- attr(x, name)
    }
  }
  out
}

#' print.LOAN
#' @description print method for class "LOAN"
#' @param x a LOAN class object
#' @param partial logical, whether to print only the main columns, if all of
#'   them are there
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.LOAN <- function(x, partial = TRUE, ...) {
  cols <- c("id", "emi", "months_paid", "total_interest", "total_paid")
  shown <- as.data.frame(x)
  class(shown) <- "data.frame"
  if (partial && all(cols %in% names(x))) {
    shown <- shown[, cols]
  }
  print.data.frame(shown, ...)
  invisible(x)
}

#' summary.LOAN
#' @description summary method for class "LOAN": totals over all loans
#' @param object a LOAN class object. If a column needed for the totals has been
#'   removed, it is summarised as a plain data frame.
#' @param ... must be empty
#' @return a data frame of class `summary.LOAN` with the columns `loans`,
#'   `principal`, `total_interest`, `total_prepaid`, `total_paid` and
#'   `interest_saved`
#' @keywords internal
#' @export
#'
summary.LOAN <- function(object, ...) {
  sums <- c(
    "principal",
    "total_interest",
    "total_prepaid",
    "total_paid",
    "interest_saved"
  )
  if (!all(sums %in% names(object))) {
    return(NextMethod())
  }
  chkDots(...)
  x <- as.data.frame(object)
  output <- data.frame(
    loans = nrow(x),
    as.list(colSums(as.matrix(x[sums])))
  )
  if (nrow(x) == 0) {
    output <- output[0, ]
  }
  structure(output, class = c("summary.LOAN", "data.frame"))
}

#' print.summary.LOAN
#' @description print method for class "summary.LOAN"
#' @param x a summary.LOAN class object
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.summary.LOAN <- function(x, ...) {
  cat("Loan summary (rupees)\n")
  print.data.frame(x, row.names = FALSE, ...)
  invisible(x)
}

#' plot.LOAN
#' @description plot method for class "LOAN": principal and interest, one bar
#'   for each loan
#' @param x a LOAN class object
#' @param ... passed to [graphics::barplot()], replacing the defaults
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
plot.LOAN <- function(x, ...) {
  needed <- c("id", "principal", "total_interest")
  if (!all(needed %in% names(x))) {
    stop("To plot, `x` needs the columns: ", toString(needed))
  }
  if (nrow(x) == 0) {
    stop("Nothing to plot: there are no loans")
  }
  settings <- list(
    height = rbind(x$principal, x$total_interest),
    names.arg = x$id,
    col = c("#9ECAE1", "#D95F02"),
    main = "Principal and interest (Rs)",
    xlab = "id",
    legend.text = c("Principal", "Interest")
  )
  do.call(graphics::barplot, utils::modifyList(settings, list(...)))
  invisible(x)
}
