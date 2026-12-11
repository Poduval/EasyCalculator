# ==== FUNCTIONS ====

#' @title Value of a monthly investment (SIP)
#' @description What the same amount invested at the start of every month grows to, at a yearly return you assume (a twelfth of it each month). The result is an illustration, not a promise.
#' @param x amount invested each month (rupees), as a numeric vector, or a data frame with the columns `id`, `monthly`, `rate`, `years` (`id` has no repeats)
#' @param ... must be empty
#' @param rate assumed yearly return in percent, of length 1 or `length(x)`
#' @param years number of years, a whole number of months, of length 1 or `length(x)`
#' @return a data frame of class `SIP` with the columns `id`, `monthly`, `rate`, `years`, `invested`, `gain` and `value`
#' @examples
#' library(EasyCalculator)
#' sip_value(10000, rate = 12, years = 10)
#' @export
#'
sip_value <- function(x, ...) UseMethod("sip_value")

#' @rdname sip_value
#' @export
#'
sip_value.default <- function(x, rate, years, ...) {
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    "`monthly` must be numeric" = is.numeric(x)
  )
  n <- length(x)
  recycle <- function(value, name) {
    if (!length(value) %in% c(1, n)) {
      stop("`", name, "` must have length 1 or length(x)")
    }
    rep_len(value, n)
  }
  input <- data.frame(id = seq_len(n), monthly = x)
  input$rate <- recycle(rate, "rate")
  input$years <- recycle(years, "years")
  sip_value.data.frame(input)
}

#' @rdname sip_value
#' @export
#'
sip_value.data.frame <- function(x, ...) {
  stopifnot("unused argument(s)" = ...length() == 0)
  required <- c("id", "monthly", "rate", "years")
  if (!all(required %in% names(x))) {
    stop("Mandatory fields are missing: ", toString(required))
  }
  x <- as.data.frame(x)
  n <- nrow(x)
  if (anyNA(x$id) || anyDuplicated(x$id)) {
    stop("`id` must be unique and not missing")
  }
  for (column in c("monthly", "rate", "years")) {
    value <- x[[column]]
    if (!is.numeric(value) || !all(is.finite(value) & value >= 0)) {
      stop("`", column, "` must be zero or a positive number")
    }
  }

  months <- x$years * 12
  if (any(abs(months - round(months)) > 1e-8)) {
    stop("`years` must be a whole number of months")
  }
  invested <- x$monthly * round(months)
  value <- sip_growth(x$monthly, x$rate, round(months))
  output <- data.frame(
    id = x$id,
    monthly = x$monthly,
    rate = x$rate,
    years = x$years,
    invested = invested,
    gain = value - invested,
    value = value
  )

  structure(output, class = c("SIP", "data.frame"))
}

#' Growth of a monthly investment made at the start of each month
#' @param monthly amount each month
#' @param rate yearly return in percent
#' @param months number of months
#' @return the final value
#' @keywords internal
#'
sip_growth <- function(monthly, rate, months) {
  i <- rate / 1200
  ifelse(i == 0, monthly * months, monthly * ((1 + i)^months - 1) / i * (1 + i))
}

# ==== METHODS ====

#' print.SIP
#' @description print method for class "SIP"
#' @param x a SIP class object
#' @param partial logical, whether to print only the main columns, if all of
#'   them are there
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.SIP <- function(x, partial = TRUE, ...) {
  cols <- c("id", "invested", "gain", "value")
  if (partial && all(cols %in% names(x))) {
    print.data.frame(x[, cols], ...)
  } else {
    print.data.frame(x, ...)
  }
  invisible(x)
}

#' summary.SIP
#' @description summary method for class "SIP": totals
#' @param object a SIP class object. If a column needed for the totals has been
#'   removed, it is summarised as a plain data frame.
#' @param ... must be empty
#' @return a data frame of class `summary.SIP` with the columns `rows`, `invested`, `gain`, `value`
#' @keywords internal
#' @export
#'
summary.SIP <- function(object, ...) {
  needed <- c("invested", "gain", "value")
  if (!all(needed %in% names(object))) {
    return(NextMethod())
  }
  chkDots(...)
  totals <- function(d) {
    data.frame(
      rows = nrow(d),
      as.list(colSums(as.matrix(d[c("invested", "gain", "value")])))
    )
  }
  x <- as.data.frame(object)[needed]
  output <- if (nrow(x) > 0) totals(x) else totals(x)[0, ]
  structure(output, class = c("summary.SIP", "data.frame"))
}

#' print.summary.SIP
#' @description print method for class "summary.SIP"
#' @param x a summary.SIP class object
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.summary.SIP <- function(x, ...) {
  cat("Monthly investment (rupees)\n")
  print.data.frame(x, row.names = FALSE, ...)
  invisible(x)
}

#' plot.SIP
#' @description plot method for class "SIP": one bar for each row
#' @param x a SIP class object
#' @param ... passed to [graphics::barplot()], replacing the defaults
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
plot.SIP <- function(x, ...) {
  needed <- c("id", "invested", "gain")
  if (!all(needed %in% names(x))) {
    stop("To plot, `x` needs the columns: ", toString(needed))
  }
  if (nrow(x) == 0) {
    stop("Nothing to plot: there are no rows")
  }
  settings <- list(
    height = rbind(x$invested, x$gain),
    names.arg = x$id,
    col = c("#9ECAE1", "#D95F02"),
    main = "Monthly investment (rupees)",
    xlab = "id",
    legend.text = c("Invested", "Gain")
  )
  do.call(graphics::barplot, utils::modifyList(settings, list(...)))
  invisible(x)
}
