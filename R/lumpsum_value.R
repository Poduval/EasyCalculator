# ==== FUNCTIONS ====

#' @title Value of a one-time investment
#' @description What an amount invested once grows to, at a yearly return you assume. The result is an illustration, not a promise.
#' @param x amount invested (rupees), as a numeric vector, or a data frame with the columns `id`, `amount`, `rate`, `years` (`id` has no repeats)
#' @param ... must be empty
#' @param rate assumed yearly return in percent, of length 1 or `length(x)`
#' @param years number of years, of length 1 or `length(x)`
#' @return a data frame of class `LUMPSUM` with the columns `id`, `amount`, `rate`, `years`, `gain` and `value`
#' @examples
#' library(EasyCalculator)
#' lumpsum_value(100000, rate = 12, years = 5)
#' @export
#'
lumpsum_value <- function(x, ...) UseMethod("lumpsum_value")

#' @rdname lumpsum_value
#' @export
#'
lumpsum_value.default <- function(x, rate, years, ...) {
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    "`amount` must be numeric" = is.numeric(x)
  )
  n <- length(x)
  recycle <- function(value, name) {
    if (!length(value) %in% c(1, n)) {
      stop("`", name, "` must have length 1 or length(x)")
    }
    rep_len(value, n)
  }
  input <- data.frame(id = seq_len(n), amount = x)
  input$rate <- recycle(rate, "rate")
  input$years <- recycle(years, "years")
  lumpsum_value.data.frame(input)
}

#' @rdname lumpsum_value
#' @export
#'
lumpsum_value.data.frame <- function(x, ...) {
  stopifnot("unused argument(s)" = ...length() == 0)
  required <- c("id", "amount", "rate", "years")
  if (!all(required %in% names(x))) {
    stop("Mandatory fields are missing: ", toString(required))
  }
  x <- as.data.frame(x)
  n <- nrow(x)
  if (anyNA(x$id) || anyDuplicated(x$id)) {
    stop("`id` must be unique and not missing")
  }
  for (column in c("amount", "rate", "years")) {
    value <- x[[column]]
    if (!is.numeric(value) || !all(is.finite(value) & value >= 0)) {
      stop("`", column, "` must be zero or a positive number")
    }
  }

  value <- lumpsum_growth(x$amount, x$rate, x$years)
  output <- data.frame(
    id = x$id,
    amount = x$amount,
    rate = x$rate,
    years = x$years,
    gain = value - x$amount,
    value = value
  )

  structure(output, class = c("LUMPSUM", "data.frame"))
}

#' Growth of a one-time investment
#' @param amount amount invested
#' @param rate yearly return in percent
#' @param years number of years
#' @return the final value
#' @keywords internal
#'
lumpsum_growth <- function(amount, rate, years) {
  amount * (1 + rate / 100)^years
}

# ==== METHODS ====

#' print.LUMPSUM
#' @description print method for class "LUMPSUM"
#' @param x a LUMPSUM class object
#' @param partial logical, whether to print only the main columns, if all of
#'   them are there
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.LUMPSUM <- function(x, partial = TRUE, ...) {
  cols <- c("id", "gain", "value")
  if (partial && all(cols %in% names(x))) {
    print.data.frame(x[, cols], ...)
  } else {
    print.data.frame(x, ...)
  }
  invisible(x)
}

#' summary.LUMPSUM
#' @description summary method for class "LUMPSUM": totals
#' @param object a LUMPSUM class object. If a column needed for the totals has been
#'   removed, it is summarised as a plain data frame.
#' @param ... must be empty
#' @return a data frame of class `summary.LUMPSUM` with the columns `rows`, `amount`, `gain`, `value`
#' @keywords internal
#' @export
#'
summary.LUMPSUM <- function(object, ...) {
  needed <- c("amount", "gain", "value")
  if (!all(needed %in% names(object))) {
    return(NextMethod())
  }
  chkDots(...)
  totals <- function(d) {
    data.frame(
      rows = nrow(d),
      as.list(colSums(as.matrix(d[c("amount", "gain", "value")])))
    )
  }
  x <- as.data.frame(object)[needed]
  output <- if (nrow(x) > 0) totals(x) else totals(x)[0, ]
  structure(output, class = c("summary.LUMPSUM", "data.frame"))
}

#' print.summary.LUMPSUM
#' @description print method for class "summary.LUMPSUM"
#' @param x a summary.LUMPSUM class object
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.summary.LUMPSUM <- function(x, ...) {
  cat("One-time investment (rupees)\n")
  print.data.frame(x, row.names = FALSE, ...)
  invisible(x)
}

#' plot.LUMPSUM
#' @description plot method for class "LUMPSUM": one bar for each row
#' @param x a LUMPSUM class object
#' @param ... passed to [graphics::barplot()], replacing the defaults
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
plot.LUMPSUM <- function(x, ...) {
  needed <- c("id", "amount", "gain")
  if (!all(needed %in% names(x))) {
    stop("To plot, `x` needs the columns: ", toString(needed))
  }
  if (nrow(x) == 0) {
    stop("Nothing to plot: there are no rows")
  }
  settings <- list(
    height = rbind(x$amount, x$gain),
    names.arg = x$id,
    col = c("#9ECAE1", "#D95F02"),
    main = "One-time investment (rupees)",
    xlab = "id",
    legend.text = c("Invested", "Gain")
  )
  do.call(graphics::barplot, utils::modifyList(settings, list(...)))
  invisible(x)
}
