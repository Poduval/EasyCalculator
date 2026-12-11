# ==== GLOBAL VARIABLES ====
globalVariables("hra_limits")

# ==== FUNCTIONS ====

#' @title HRA exemption calculator
#' @description The part of House Rent Allowance (HRA) that is exempt from tax,
#' for a numeric vector or a data frame. It is the least of: the HRA received;
#' the rent paid above 10% of salary; and 50% of salary in a listed city, or 40%
#' elsewhere. The exemption exists in the **old** tax regime only: put the result
#' in the `exempt_HRA` column of [tax_payable()].
#'
#' All amounts are for the whole year, for one city. Salary means basic salary
#' plus dearness allowance. The 50% cities are Delhi, Mumbai, Kolkata and
#' Chennai and, from financial year 2026, also Bengaluru, Hyderabad, Pune and
#' Ahmedabad.
#'
#' @param x a numeric vector of basic salary plus DA (rupees), or a data frame
#'   with the columns `id` (no repeats), `basic_da`, `hra_received`,
#'   `rent_paid`, `city` and optionally `financial_year`
#' @param ... must be empty
#' @param hra_received HRA received, of length 1 or `length(x)`
#' @param rent_paid rent paid, of length 1 or `length(x)`
#' @param city city of the rented home, of length 1 or `length(x)`. Case and
#'   common old names (such as Bombay or Bangalore) are understood. Any name not
#'   in the 50% list gets 40%, so check the spelling.
#' @param financial_year year the financial year starts in: 2023 to 2026
#'
#' @return a data frame of class `HRA` with the columns `id`, `financial_year`,
#'   `city`, `basic_da`, `hra_received`, `rent_paid`, `salary_share` (0.5 or
#'   0.4), `rent_over_salary`, `share_of_salary`, `exempt_HRA` and `taxable_HRA`
#'
#' @examples
#' library(EasyCalculator)
#' hra_exemption(600000, 300000, 360000, "Pune")
#'
#' staff <- data.frame(
#'   id = 1:2,
#'   basic_da = c(600000, 900000),
#'   hra_received = c(300000, 400000),
#'   rent_paid = c(360000, 240000),
#'   city = c("Mumbai", "Jaipur")
#' )
#' hra_exemption(staff)
#'
#' @export
#'
hra_exemption <- function(x, ...) UseMethod("hra_exemption")

#' @rdname hra_exemption
#' @export
#'
hra_exemption.default <- function(
  x,
  hra_received,
  rent_paid,
  city,
  financial_year = 2026,
  ...
) {
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    "`basic_da` must be numeric" = is.numeric(x)
  )
  n <- length(x)
  recycle <- function(value, name) {
    if (!length(value) %in% c(1, n)) {
      stop("`", name, "` must have length 1 or length(x)")
    }
    rep_len(value, n)
  }

  hra_exemption.data.frame(data.frame(
    id = seq_len(n),
    basic_da = x,
    hra_received = recycle(hra_received, "hra_received"),
    rent_paid = recycle(rent_paid, "rent_paid"),
    city = recycle(city, "city"),
    financial_year = recycle(financial_year, "financial_year")
  ))
}

#' @rdname hra_exemption
#' @export
#'
hra_exemption.data.frame <- function(x, ...) {
  stopifnot("unused argument(s)" = ...length() == 0)
  required <- c("id", "basic_da", "hra_received", "rent_paid", "city")
  if (!all(required %in% names(x))) {
    stop("Mandatory fields are missing: ", toString(required))
  }
  x <- as.data.frame(x)
  n <- nrow(x)
  if (anyNA(x$id) || anyDuplicated(x$id)) {
    stop("`id` must be unique and not missing")
  }
  for (column in c("basic_da", "hra_received", "rent_paid")) {
    value <- x[[column]]
    if (!is.numeric(value) || !all(is.finite(value) & value >= 0)) {
      stop("`", column, "` must be zero or a positive number")
    }
  }
  city <- as.character(x$city)
  if (anyNA(city) || !all(nzchar(trimws(city)))) {
    stop("`city` must not be missing")
  }
  financial_year <- if ("financial_year" %in% names(x)) {
    x$financial_year
  } else {
    rep(2026, n)
  }
  unsupported <- setdiff(financial_year, hra_years())
  if (length(unsupported) > 0) {
    stop(
      "No HRA rules for financial_year ",
      toString(unsupported),
      "; supported: ",
      toString(hra_years())
    )
  }

  # calculation ====
  salary_share <- rent_over <- numeric(n)
  for (year in unique(financial_year)) {
    rows <- financial_year == year
    rules <- hra_rules(year)
    salary_share[rows] <- hra_salary_share(city[rows], rules)
    rent_over[rows] <- hra_rent_excess(
      x$rent_paid[rows],
      x$basic_da[rows],
      rules[["rent_over_salary"]]
    )
  }
  share_of_salary <- x$basic_da * salary_share
  exempt <- hra_least_of(x$hra_received, rent_over, share_of_salary)

  output <- data.frame(
    id = x$id,
    financial_year = financial_year,
    city = city,
    basic_da = x$basic_da,
    hra_received = x$hra_received,
    rent_paid = x$rent_paid,
    salary_share = salary_share,
    rent_over_salary = rent_over,
    share_of_salary = share_of_salary,
    exempt_HRA = exempt,
    taxable_HRA = x$hra_received - exempt
  )
  structure(output, class = c("HRA", "data.frame"))
}

#' Rent above the share of salary that does not count
#' @param rent_paid rent for the year
#' @param basic_da basic salary plus DA
#' @param threshold share of salary, such as 0.1
#' @return the rent above that share of salary, never below zero
#' @keywords internal
#'
hra_rent_excess <- function(rent_paid, basic_da, threshold) {
  pmax(0, rent_paid - threshold * basic_da)
}

#' Share of salary for a city
#' @param city city names
#' @param rules the HRA rules of one year, from `hra_rules()`
#' @return the share for each city; a city that is not listed gets the share for
#'   other places
#' @keywords internal
#'
hra_salary_share <- function(city, rules) {
  name <- tolower(trimws(city))
  other_names <- c(
    "new delhi" = "delhi",
    "bombay" = "mumbai",
    "calcutta" = "kolkata",
    "madras" = "chennai",
    "bangalore" = "bengaluru"
  )
  old <- name %in% names(other_names)
  name[old] <- other_names[name[old]]
  share <- unname(rules[paste0("salary_share_", name)])
  share[is.na(share)] <- rules[["salary_share_other"]]
  share
}

#' Least of the three HRA amounts
#' @param hra_received HRA received
#' @param rent_over_salary rent above the share of salary
#' @param share_of_salary the city's share of salary
#' @return the exempt HRA
#' @keywords internal
#'
hra_least_of <- function(hra_received, rent_over_salary, share_of_salary) {
  pmin(hra_received, rent_over_salary, share_of_salary)
}

#' HRA rules of one financial year
#' @description the rules in force on 1 April of the year
#' @param financial_year year the financial year starts in
#' @return a named numeric vector of the rules
#' @keywords internal
#'
hra_rules <- function(financial_year) {
  d <- rule_lookup(hra_limits, as.Date(paste0(financial_year, "-04-01")))
  stats::setNames(d$value, d$rule)
}

#' Financial years with HRA rules
#' @return the years, each given as the year it starts in
#' @keywords internal
#'
hra_years <- function() {
  year <- function(date) as.integer(format(date, "%Y"))
  years <- seq(
    min(year(hra_limits$effective_from)),
    max(year(hra_limits$effective_to))
  )
  years[vapply(years, function(y) length(hra_rules(y)) > 0, logical(1))]
}

# ==== ROW CHECKS AND OVERVIEW ====

#' Check HRA input row by row
#' @description finds every row that [hra_exemption()] would reject, so that the
#'   others can still be worked out. Numbers held as text, as in an uploaded
#'   file, are converted in the rows returned.
#' @param x input of `hra_exemption()` as a data frame
#' @return a list of `good`, the rows without errors, and `errors`, a data frame
#'   with the columns `row` (`NA` for a missing column), `column` and `reason`
#' @keywords internal
#'
check_hra_rows <- function(x) {
  x <- as.data.frame(x)
  n <- nrow(x)
  errors <- list(hra_flag(integer(), "", ""))
  flag <- function(bad, column, reason) {
    errors[[length(errors) + 1]] <<- hra_flag(which(bad), column, reason)
  }

  amounts <- c("basic_da", "hra_received", "rent_paid")
  absent <- setdiff(c("id", amounts, "city"), names(x))
  if (length(absent) > 0) {
    errors <- data.frame(
      row = NA_integer_,
      column = absent,
      reason = "column is missing"
    )
    return(list(good = x[0, , drop = FALSE], errors = errors))
  }

  flag(is.na(x$id), "id", "is missing")
  repeated <- duplicated(x$id) | duplicated(x$id, fromLast = TRUE)
  flag(repeated & !is.na(x$id), "id", "is repeated")

  for (column in amounts) {
    value <- x[[column]]
    if (!is.numeric(value)) {
      text <- trimws(as.character(value))
      text[!nzchar(text)] <- NA
      value <- suppressWarnings(as.numeric(text))
      flag(!is.na(text) & is.na(value), column, "is not a number")
      flag(is.na(text), column, "is missing")
    } else {
      flag(is.na(value), column, "is missing")
    }
    flag(!is.na(value) & value < 0, column, "is negative")
    flag(is.infinite(value), column, "is not finite")
    x[[column]] <- as.numeric(value)
  }

  city <- trimws(as.character(x$city))
  flag(is.na(city) | !nzchar(city), "city", "is missing")

  if ("financial_year" %in% names(x)) {
    year <- suppressWarnings(as.numeric(as.character(x$financial_year)))
    flag(
      !year %in% hra_years(),
      "financial_year",
      paste("must be one of", toString(hra_years()))
    )
    x$financial_year <- year
  }

  errors <- do.call(rbind, errors)
  errors <- errors[order(errors$row), ]
  rownames(errors) <- NULL
  list(good = x[!seq_len(n) %in% errors$row, , drop = FALSE], errors = errors)
}

#' Rows with one kind of error
#' @param rows row numbers
#' @param column column at fault
#' @param reason what is wrong with it
#' @return a data frame of `row`, `column` and `reason`
#' @keywords internal
#'
hra_flag <- function(rows, column, reason) {
  data.frame(
    row = rows,
    column = rep(column, length(rows)),
    reason = rep(reason, length(rows))
  )
}

#' HRA rules used by a result, with their sources
#' @param result a result of `hra_exemption()`, or `NULL` for every rule held
#' @return a data frame of `financial_year` (`NA` when `result` is `NULL`),
#'   `rule`, `value`, `effective_from`, `effective_to`, `source_id`, `title`,
#'   `url` and `label`
#' @keywords internal
#'
hra_rates_used <- function(result = NULL) {
  columns <- c(
    "rule",
    "value",
    "effective_from",
    "effective_to",
    "source_id"
  )
  output <- if (is.null(result)) {
    cbind(
      financial_year = rep(NA_real_, nrow(hra_limits)),
      hra_limits[columns]
    )
  } else {
    do.call(
      rbind,
      lapply(unique(result$financial_year), function(year) {
        d <- rule_lookup(hra_limits, as.Date(paste0(year, "-04-01")))
        cbind(financial_year = rep(year, nrow(d)), d[columns])
      })
    )
  }
  source <- match(output$source_id, rule_sources$source_id)
  output <- cbind(output, rule_sources[source, c("title", "url", "label")])
  rownames(output) <- NULL
  output
}

#' Headline figures of an HRA result
#' @param result a result of `hra_exemption()`
#' @return a one row data frame of `people`, `hra_received`, `rent_paid`,
#'   `exempt_HRA`, `taxable_HRA` and `share_exempt` (of the HRA received)
#' @keywords internal
#'
hra_indicators <- function(result) {
  amounts <- c("hra_received", "rent_paid", "exempt_HRA", "taxable_HRA")
  sums <- colSums(as.matrix(as.data.frame(result)[amounts]))
  data.frame(
    people = nrow(result),
    as.list(sums),
    share_exempt = if (sums[["hra_received"]] > 0) {
      sums[["exempt_HRA"]] / sums[["hra_received"]]
    } else {
      NA_real_
    }
  )
}

# ==== METHODS ====

#' print.HRA
#' @description print method for class "HRA"
#' @param x an HRA class object
#' @param partial logical, whether to print only the main columns, if all of
#'   them are there
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.HRA <- function(x, partial = TRUE, ...) {
  cols <- c("id", "city", "exempt_HRA", "taxable_HRA", "financial_year")
  if (partial && all(cols %in% names(x))) {
    print.data.frame(x[, cols], ...)
  } else {
    print.data.frame(x, ...)
  }
  invisible(x)
}

#' summary.HRA
#' @description summary method for class "HRA": totals for each financial year
#' @param object an HRA class object. If a column needed for the totals has been
#'   removed, it is summarised as a plain data frame.
#' @param ... must be empty
#' @return a data frame of class `summary.HRA` with the columns
#'   `financial_year`, `employees`, `hra_received`, `exempt_HRA` and
#'   `taxable_HRA`
#' @keywords internal
#' @export
#'
summary.HRA <- function(object, ...) {
  amounts <- c("hra_received", "exempt_HRA", "taxable_HRA")
  if (!all(c("financial_year", amounts) %in% names(object))) {
    return(NextMethod())
  }
  chkDots(...)
  totals <- function(d) {
    data.frame(
      employees = nrow(d),
      as.list(colSums(as.matrix(d[amounts])))
    )
  }
  x <- as.data.frame(object)[c("financial_year", amounts)]
  output <- if (nrow(x) > 0) {
    plyr::ddply(x, "financial_year", totals)
  } else {
    cbind(x[1, "financial_year", drop = FALSE], totals(x))[0, ]
  }
  structure(output, class = c("summary.HRA", "data.frame"))
}

#' print.summary.HRA
#' @description print method for class "summary.HRA"
#' @param x a summary.HRA class object
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.summary.HRA <- function(x, ...) {
  cat("HRA exemption summary (rupees)\n")
  print.data.frame(x, row.names = FALSE, ...)
  invisible(x)
}

#' plot.HRA
#' @description plot method for class "HRA": the HRA received, split into the
#'   exempt and taxable parts, one bar for each employee
#' @param x an HRA class object
#' @param ... passed to [graphics::barplot()], replacing the defaults
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
plot.HRA <- function(x, ...) {
  needed <- c("id", "exempt_HRA", "taxable_HRA")
  if (!all(needed %in% names(x))) {
    stop("To plot, `x` needs the columns: ", toString(needed))
  }
  if (nrow(x) == 0) {
    stop("Nothing to plot: there are no rows")
  }
  colours <- c("#9ECAE1", "#D95F02")
  settings <- list(
    height = rbind(x$exempt_HRA, x$taxable_HRA),
    names.arg = x$id,
    col = colours,
    main = "HRA: exempt and taxable (Rs)",
    xlab = "id",
    legend.text = c("Exempt", "Taxable")
  )
  do.call(graphics::barplot, utils::modifyList(settings, list(...)))
  invisible(x)
}
