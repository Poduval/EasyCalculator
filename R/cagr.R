# ==== FUNCTIONS ====

#' @title Compound annual growth rate
#' @description The yearly rate that takes a starting value to an end value.
#' @param x value at the start, as a numeric vector, or a data frame with the columns `id`, `start_value`, `end_value`, `years` (`id` has no repeats)
#' @param ... must be empty
#' @param end_value value at the end, of length 1 or `length(x)`
#' @param years years between them, of length 1 or `length(x)`
#' @return a data frame of class `CAGR` with the columns `id`, `start_value`, `end_value`, `years` and `cagr` (percent a year)
#' @examples
#' library(EasyCalculator)
#' cagr(100000, end_value = 200000, years = 5)
#' @export
#'
cagr <- function(x, ...) UseMethod("cagr")

#' @rdname cagr
#' @export
#'
cagr.default <- function(x, end_value, years, ...) {
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    "`start_value` must be numeric" = is.numeric(x)
  )
  n <- length(x)
  recycle <- function(value, name) {
    if (!length(value) %in% c(1, n)) {
      stop("`", name, "` must have length 1 or length(x)")
    }
    rep_len(value, n)
  }
  input <- data.frame(id = seq_len(n), start_value = x)
  input$end_value <- recycle(end_value, "end_value")
  input$years <- recycle(years, "years")
  cagr.data.frame(input)
}

#' @rdname cagr
#' @export
#'
cagr.data.frame <- function(x, ...) {
  stopifnot("unused argument(s)" = ...length() == 0)
  required <- c("id", "start_value", "end_value", "years")
  if (!all(required %in% names(x))) {
    stop("Mandatory fields are missing: ", toString(required))
  }
  x <- as.data.frame(x)
  n <- nrow(x)
  if (anyNA(x$id) || anyDuplicated(x$id)) {
    stop("`id` must be unique and not missing")
  }
  for (column in c("start_value", "end_value", "years")) {
    value <- x[[column]]
    if (!is.numeric(value) || !all(is.finite(value) & value >= 0)) {
      stop("`", column, "` must be zero or a positive number")
    }
  }

  stopifnot(
    "`start_value` must be above zero" = all(x$start_value > 0),
    "`years` must be above zero" = all(x$years > 0)
  )
  output <- data.frame(
    id = x$id,
    start_value = x$start_value,
    end_value = x$end_value,
    years = x$years,
    cagr = growth_rate(x$start_value, x$end_value, x$years)
  )

  structure(output, class = c("CAGR", "data.frame"))
}

#' Yearly growth rate between two values
#' @param start_value value at the start
#' @param end_value value at the end
#' @param years years between them
#' @return the rate in percent a year
#' @keywords internal
#'
growth_rate <- function(start_value, end_value, years) {
  ((end_value / start_value)^(1 / years) - 1) * 100
}

# ==== METHODS ====

#' print.CAGR
#' @description print method for class "CAGR"
#' @param x a CAGR class object
#' @param partial logical, whether to print only the main columns, if all of
#'   them are there
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.CAGR <- function(x, partial = TRUE, ...) {
  cols <- c("id", "cagr")
  if (partial && all(cols %in% names(x))) {
    print.data.frame(x[, cols], ...)
  } else {
    print.data.frame(x, ...)
  }
  invisible(x)
}

#' summary.CAGR
#' @description summary method for class "CAGR": totals
#' @param object a CAGR class object. If a column needed for the totals has been
#'   removed, it is summarised as a plain data frame.
#' @param ... must be empty
#' @return a data frame of class `summary.CAGR` with the columns `rows`, `start_value`, `end_value`
#' @keywords internal
#' @export
#'
summary.CAGR <- function(object, ...) {
  needed <- c("start_value", "end_value")
  if (!all(needed %in% names(object))) {
    return(NextMethod())
  }
  chkDots(...)
  totals <- function(d) {
    data.frame(
      rows = nrow(d),
      as.list(colSums(as.matrix(d[c("start_value", "end_value")])))
    )
  }
  x <- as.data.frame(object)[needed]
  output <- if (nrow(x) > 0) totals(x) else totals(x)[0, ]
  structure(output, class = c("summary.CAGR", "data.frame"))
}

#' print.summary.CAGR
#' @description print method for class "summary.CAGR"
#' @param x a summary.CAGR class object
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.summary.CAGR <- function(x, ...) {
  cat("Growth between two values\n")
  print.data.frame(x, row.names = FALSE, ...)
  invisible(x)
}

#' plot.CAGR
#' @description plot method for class "CAGR": one bar for each row
#' @param x a CAGR class object
#' @param ... passed to [graphics::barplot()], replacing the defaults
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
plot.CAGR <- function(x, ...) {
  needed <- c("id", "cagr")
  if (!all(needed %in% names(x))) {
    stop("To plot, `x` needs the columns: ", toString(needed))
  }
  if (nrow(x) == 0) {
    stop("Nothing to plot: there are no rows")
  }
  settings <- list(
    height = rbind(x$cagr),
    names.arg = x$id,
    col = c("#9ECAE1"),
    main = "Growth between two values",
    xlab = "id",
    legend.text = c("CAGR (percent)")
  )
  do.call(graphics::barplot, utils::modifyList(settings, list(...)))
  invisible(x)
}
