# ==== FUNCTIONS ====

#' @title Simple and compound interest
#' @description Interest on an amount at a rate you supply.
#' @param x amount lent or invested (rupees), as a numeric vector, or a data frame with the columns `id`, `principal`, `rate`, `years` and optionally `type`, `per_year` (`id` has no repeats)
#' @param ... must be empty
#' @param rate yearly rate in percent, of length 1 or `length(x)`
#' @param years number of years, of length 1 or `length(x)`
#' @param type `"simple"` or `"compound"`, of length 1 or `length(x)`
#' @param per_year times a year compound interest is added, of length 1 or `length(x)`
#' @return a data frame of class `INTEREST` with the columns `id`, `principal`, `rate`, `years`, `type`, `per_year`, `interest` and `value`
#' @examples
#' library(EasyCalculator)
#' interest_value(100000, rate = 10, years = 3)
#' interest_value(100000, rate = 10, years = 3, type = "compound")
#' @export
#'
interest_value <- function(x, ...) UseMethod("interest_value")

#' @rdname interest_value
#' @export
#'
interest_value.default <- function(
  x,
  rate,
  years,
  type = "simple",
  per_year = 1,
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
  input <- data.frame(id = seq_len(n), principal = x)
  input$rate <- recycle(rate, "rate")
  input$years <- recycle(years, "years")
  input$type <- recycle(type, "type")
  input$per_year <- recycle(per_year, "per_year")
  interest_value.data.frame(input)
}

#' @rdname interest_value
#' @export
#'
interest_value.data.frame <- function(x, ...) {
  stopifnot("unused argument(s)" = ...length() == 0)
  required <- c("id", "principal", "rate", "years")
  if (!all(required %in% names(x))) {
    stop("Mandatory fields are missing: ", toString(required))
  }
  x <- as.data.frame(x)
  n <- nrow(x)
  if (anyNA(x$id) || anyDuplicated(x$id)) {
    stop("`id` must be unique and not missing")
  }
  if (!"type" %in% names(x)) {
    x$type <- rep("simple", n)
  }
  if (!"per_year" %in% names(x)) {
    x$per_year <- rep(1, n)
  }
  for (column in c("principal", "rate", "years")) {
    value <- x[[column]]
    if (!is.numeric(value) || !all(is.finite(value) & value >= 0)) {
      stop("`", column, "` must be zero or a positive number")
    }
  }

  stopifnot(
    "`type` must be \"simple\" or \"compound\"" = all(
      x$type %in% c("simple", "compound")
    ),
    "`per_year` must be a whole number, 1 or more" = is.numeric(x$per_year) &&
      all(is.finite(x$per_year) & x$per_year >= 1 & x$per_year %% 1 == 0)
  )
  interest <- ifelse(
    x$type == "simple",
    simple_interest(x$principal, x$rate, x$years),
    compound_interest(x$principal, x$rate, x$years, x$per_year)
  )
  output <- data.frame(
    id = x$id,
    principal = x$principal,
    rate = x$rate,
    years = x$years,
    type = x$type,
    per_year = x$per_year,
    interest = interest,
    value = x$principal + interest
  )

  structure(output, class = c("INTEREST", "data.frame"))
}

#' Simple interest
#' @param principal amount
#' @param rate yearly rate in percent
#' @param years number of years
#' @return the interest
#' @keywords internal
#'
simple_interest <- function(principal, rate, years) {
  principal * rate / 100 * years
}

#' Compound interest
#' @inheritParams simple_interest
#' @param per_year times a year the interest is added
#' @return the interest
#' @keywords internal
#'
compound_interest <- function(principal, rate, years, per_year = 1) {
  principal * ((1 + rate / 100 / per_year)^(per_year * years) - 1)
}

# ==== METHODS ====

#' print.INTEREST
#' @description print method for class "INTEREST"
#' @param x a INTEREST class object
#' @param partial logical, whether to print only the main columns, if all of
#'   them are there
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.INTEREST <- function(x, partial = TRUE, ...) {
  cols <- c("id", "interest", "value")
  if (partial && all(cols %in% names(x))) {
    print.data.frame(x[, cols], ...)
  } else {
    print.data.frame(x, ...)
  }
  invisible(x)
}

#' summary.INTEREST
#' @description summary method for class "INTEREST": totals for each `type`
#' @param object a INTEREST class object. If a column needed for the totals has been
#'   removed, it is summarised as a plain data frame.
#' @param ... must be empty
#' @return a data frame of class `summary.INTEREST` with the columns `type`, `rows`, `principal`, `interest`, `value`
#' @keywords internal
#' @export
#'
summary.INTEREST <- function(object, ...) {
  needed <- c("type", "principal", "interest", "value")
  if (!all(needed %in% names(object))) {
    return(NextMethod())
  }
  chkDots(...)
  totals <- function(d) {
    data.frame(
      rows = nrow(d),
      as.list(colSums(as.matrix(d[c("principal", "interest", "value")])))
    )
  }
  x <- as.data.frame(object)[needed]
  output <- if (nrow(x) > 0) {
    plyr::ddply(x, "type", totals)
  } else {
    cbind(x[1, "type", drop = FALSE], totals(x))[0, ]
  }
  structure(output, class = c("summary.INTEREST", "data.frame"))
}

#' print.summary.INTEREST
#' @description print method for class "summary.INTEREST"
#' @param x a summary.INTEREST class object
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.summary.INTEREST <- function(x, ...) {
  cat("Interest (rupees)\n")
  print.data.frame(x, row.names = FALSE, ...)
  invisible(x)
}

#' plot.INTEREST
#' @description plot method for class "INTEREST": one bar for each row
#' @param x a INTEREST class object
#' @param ... passed to [graphics::barplot()], replacing the defaults
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
plot.INTEREST <- function(x, ...) {
  needed <- c("id", "principal", "interest")
  if (!all(needed %in% names(x))) {
    stop("To plot, `x` needs the columns: ", toString(needed))
  }
  if (nrow(x) == 0) {
    stop("Nothing to plot: there are no rows")
  }
  settings <- list(
    height = rbind(x$principal, x$interest),
    names.arg = x$id,
    col = c("#9ECAE1", "#D95F02"),
    main = "Interest (rupees)",
    xlab = "id",
    legend.text = c("Principal", "Interest")
  )
  do.call(graphics::barplot, utils::modifyList(settings, list(...)))
  invisible(x)
}
