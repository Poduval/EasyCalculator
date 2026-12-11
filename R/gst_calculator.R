# ==== FUNCTIONS ====

#' @title GST calculator
#' @description Adds Goods and Services Tax (GST) to a price, or extracts it
#' from a GST inclusive price, for a numeric vector of amounts or a data frame.
#' The tax is split into CGST and SGST for a supply within a state, or charged
#' as IGST for a supply between states. For a Union Territory without a
#' legislature, the `sgst` column is the UTGST.
#'
#' The rate is always supplied by you: the legal rate depends on the HSN or SAC
#' code of the item. A rate that was not in force on `invoice_date` is still
#' applied, with a warning.
#'
#' @param x a numeric vector of amounts (rupees), or a data frame with columns
#'   `id`, `amount`, `rate` and optionally `inclusive`, `supply_type` and
#'   `invoice_date`
#' @param ... must be empty
#' @param rate GST rate in percent (18 means 18%), of length 1 or `length(x)`
#' @param inclusive does the amount already include GST?
#' @param supply_type `"intra"` (within a state) or `"inter"` (between states,
#'   and imports)
#' @param invoice_date date of the invoice, a `Date` or a `"YYYY-MM-DD"` string
#' @param round_tax round each tax to the nearest rupee, 50 paise rounding up?
#'   The total is the taxable value plus the rounded tax, so for an inclusive
#'   price it can differ slightly from the amount supplied.
#'
#' @return a data frame of class `GST` with the columns `id`, `amount`, `rate`,
#'   `inclusive`, `supply_type`, `invoice_date`, `taxable_value`, `cgst`,
#'   `sgst`, `igst`, `gst_value` and `total`
#'
#' @examples
#' library(EasyCalculator)
#' gst_calculator(10000, rate = 18)
#' gst_calculator(11800, rate = 18, inclusive = TRUE, supply_type = "inter")
#'
#' bills <- data.frame(id = 1:2, amount = c(10000, 1000), rate = c(18, 5))
#' gst_calculator(bills)
#'
#' @export
#'
gst_calculator <- function(x, ...) UseMethod("gst_calculator")

#' @rdname gst_calculator
#' @export
#'
gst_calculator.default <- function(
  x,
  rate,
  inclusive = FALSE,
  supply_type = "intra",
  invoice_date = Sys.Date(),
  round_tax = FALSE,
  ...
) {
  # a misspelt argument must not be silently ignored
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    "`x` must be numeric" = is.numeric(x)
  )
  if (missing(rate)) {
    stop("`rate` is required, in percent")
  }

  n <- length(x)
  recycle <- function(value, name) {
    if (!length(value) %in% c(1, n)) {
      stop("`", name, "` must have length 1 or length(x)")
    }
    rep_len(value, n)
  }

  bills <- data.frame(
    id = seq_len(n),
    amount = x,
    rate = recycle(rate, "rate"),
    inclusive = recycle(inclusive, "inclusive"),
    supply_type = recycle(supply_type, "supply_type"),
    invoice_date = recycle(invoice_date, "invoice_date")
  )

  gst_calculator.data.frame(bills, round_tax = round_tax)
}

#' @rdname gst_calculator
#' @export
#'
gst_calculator.data.frame <- function(x, round_tax = FALSE, ...) {
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    "`round_tax` must be TRUE or FALSE" = isTRUE(round_tax) ||
      isFALSE(round_tax)
  )
  if (!all(c("id", "amount", "rate") %in% names(x))) {
    stop("Mandatory fields are missing: id, amount, rate\n")
  }

  # handle missing fields ====
  n <- nrow(x)
  inclusive <- if ("inclusive" %in% names(x)) x$inclusive else rep(FALSE, n)
  supply_type <- if ("supply_type" %in% names(x)) {
    as.character(x$supply_type)
  } else {
    rep("intra", n)
  }
  invoice_date <- if ("invoice_date" %in% names(x)) {
    x$invoice_date
  } else {
    rep(Sys.Date(), n)
  }

  # validate: no fallbacks, a guessed value would give a wrong tax ====
  stopifnot(
    "`amount` must be zero or a positive number" = is.numeric(x$amount) &&
      all(is.finite(x$amount) & x$amount >= 0),
    "`rate` must be zero or a positive number" = is.numeric(x$rate) &&
      all(is.finite(x$rate) & x$rate >= 0),
    "`inclusive` must be TRUE or FALSE" = is.logical(inclusive) &&
      !anyNA(inclusive),
    "`supply_type` must be \"intra\" or \"inter\"" = all(
      supply_type %in% c("intra", "inter")
    )
  )
  invoice_date <- as_invoice_date(invoice_date)
  warn_rate_not_in_force(x$rate, invoice_date)

  # calculation ====
  price <- gst_price(x$amount, x$rate, inclusive)
  tax <- gst_split(price$gst, supply_type, round_tax)
  gst_value <- tax$cgst + tax$sgst + tax$igst

  output <- data.frame(
    id = x$id,
    amount = x$amount,
    rate = x$rate,
    inclusive = inclusive,
    supply_type = supply_type,
    invoice_date = invoice_date,
    taxable_value = price$taxable_value,
    cgst = tax$cgst,
    sgst = tax$sgst,
    igst = tax$igst,
    gst_value = gst_value,
    total = price$taxable_value + gst_value
  )

  structure(output, class = c("GST", "data.frame"))
}

# ==== HELPERS ====

#' Convert invoice dates
#' @description accepts only a `Date` or a `"YYYY-MM-DD"` string: `as.Date()`
#' alone reads "31/12/2025" as a date in the year 31
#' @param x invoice dates
#' @return a `Date` vector; an error if any value is invalid
#' @keywords internal
#'
as_invoice_date <- function(x) {
  x <- parse_invoice_date(x)
  if (anyNA(x)) {
    stop("`invoice_date` must be a Date or a \"YYYY-MM-DD\" string")
  }
  x
}

#' Read invoice dates one by one
#' @param x invoice dates
#' @return a `Date` vector, `NA` where a value is not a `Date` or a
#'   `"YYYY-MM-DD"` string
#' @keywords internal
#'
parse_invoice_date <- function(x) {
  if (inherits(x, "Date")) {
    return(x)
  }
  x <- as.character(x)
  x[!grepl("^\\d{4}-\\d{2}-\\d{2}$", x)] <- NA
  as.Date(x, format = "%Y-%m-%d")
}

#' Is each GST rate in force on its date?
#' @param rate GST rates in percent
#' @param invoice_date `Date` vector of the same length as `rate`
#' @return `TRUE` or `FALSE` for each rate
#' @keywords internal
#'
gst_rate_in_force <- function(rate, invoice_date) {
  in_force <- logical(length(rate))
  for (rows in split(seq_along(rate), invoice_date)) {
    on_date <- rule_lookup(gst_rates, invoice_date[rows[1]])
    in_force[rows] <- rate[rows] %in% on_date$rate
  }
  in_force
}

#' Warn about unexpected GST rates
#' @description warns once about rates that are not in `gst_rates` for the
#' invoice date
#' @param rate GST rates in percent
#' @param invoice_date `Date` vector of the same length as `rate`
#' @return `NULL`, invisibly; called for the warning
#' @keywords internal
#'
warn_rate_not_in_force <- function(rate, invoice_date) {
  in_force <- gst_rate_in_force(rate, invoice_date)

  if (!all(in_force)) {
    cases <- unique(paste0(rate[!in_force], "% on ", invoice_date[!in_force]))
    warning(
      "GST rate not in force on the invoice date (applied anyway): ",
      paste(cases, collapse = ", "),
      call. = FALSE
    )
  }
}

#' Round to the nearest rupee
#' @description 50 paise goes up, unlike `round()` which rounds half to even;
#' the small tolerance absorbs floating point error
#' @param x numeric vector of rupee amounts
#' @return `x` rounded to whole rupees
#' @keywords internal
#'
round_half_up <- function(x) floor(x + 0.5 + 1e-8)

#' Taxable value and GST of a price
#' @param amount prices
#' @param rate GST rates in percent
#' @param inclusive does each `amount` already include GST?
#' @return a list of `taxable_value` and `gst`
#' @keywords internal
#'
gst_price <- function(amount, rate, inclusive) {
  taxable_value <- ifelse(inclusive, amount / (1 + rate / 100), amount)
  list(
    taxable_value = taxable_value,
    # subtract for inclusive prices so that value + tax returns the price
    gst = ifelse(inclusive, amount - taxable_value, taxable_value * rate / 100)
  )
}

#' Split GST into CGST, SGST and IGST
#' @param gst tax amounts
#' @param supply_type `"intra"` or `"inter"`, one for each `gst`
#' @param round_tax round each tax to the nearest rupee, 50 paise rounding up?
#' @return a list of `cgst`, `sgst` and `igst`
#' @keywords internal
#'
gst_split <- function(gst, supply_type, round_tax = FALSE) {
  is_intra <- supply_type == "intra"
  cgst <- ifelse(is_intra, gst / 2, 0)
  igst <- ifelse(is_intra, 0, gst)
  if (round_tax) {
    cgst <- round_half_up(cgst)
    igst <- round_half_up(igst)
  }
  list(cgst = cgst, sgst = cgst, igst = igst)
}

# ==== ROW CHECKS AND OVERVIEW ====

#' Check GST input row by row
#' @description finds every row that [gst_calculator()] would reject, so that
#'   the others can still be worked out. Numbers and `TRUE`/`FALSE` held as
#'   text, as in an uploaded file, are converted in the rows returned. A rate
#'   not in force is not an error.
#' @param x input of `gst_calculator()` as a data frame
#' @return a list of `good`, the rows without errors, and `errors`, a data frame
#'   with the columns `row` (`NA` for a missing column), `column` and `reason`
#' @keywords internal
#'
check_gst_rows <- function(x) {
  x <- as.data.frame(x)
  n <- nrow(x)
  errors <- list(gst_flag(integer(), "", ""))
  flag <- function(bad, column, reason) {
    errors[[length(errors) + 1]] <<- gst_flag(which(bad), column, reason)
  }

  absent <- setdiff(c("id", "amount", "rate"), names(x))
  if (length(absent) > 0) {
    errors <- data.frame(
      row = NA_integer_,
      column = absent,
      reason = "column is missing"
    )
    return(list(good = x[0, , drop = FALSE], errors = errors))
  }

  for (column in c("amount", "rate")) {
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

  if ("inclusive" %in% names(x)) {
    inclusive <- x$inclusive
    if (!is.logical(inclusive)) {
      text <- toupper(trimws(as.character(inclusive)))
      inclusive <- unname(c("TRUE" = TRUE, "FALSE" = FALSE)[text])
    }
    flag(is.na(inclusive), "inclusive", "must be TRUE or FALSE")
    x$inclusive <- inclusive
  }
  if ("supply_type" %in% names(x)) {
    x$supply_type <- as.character(x$supply_type)
    flag(
      !x$supply_type %in% c("intra", "inter"),
      "supply_type",
      "must be intra or inter"
    )
  }
  if ("invoice_date" %in% names(x)) {
    x$invoice_date <- parse_invoice_date(x$invoice_date)
    flag(
      is.na(x$invoice_date),
      "invoice_date",
      "must be a date written as YYYY-MM-DD"
    )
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
gst_flag <- function(rows, column, reason) {
  data.frame(
    row = rows,
    column = rep(column, length(rows)),
    reason = rep(reason, length(rows))
  )
}

#' GST rates used by a result, with their sources
#' @param result a result of `gst_calculator()`, or `NULL` for every rate held
#' @return a data frame of `rate`, `note`, `effective_from`, `effective_to`,
#'   `source_id`, `title`, `url` and `label`. With a result there is one row for
#'   each `invoice_date` and `rate`, also giving `in_force`; the other columns
#'   are `NA` for a rate that was not in force.
#' @keywords internal
#'
gst_rates_used <- function(result = NULL) {
  details <- c("note", "effective_from", "effective_to", "source_id")
  output <- if (is.null(result)) {
    gst_rates[c("rate", details)]
  } else {
    used <- unique(as.data.frame(result)[c("invoice_date", "rate")])
    held <- lapply(seq_len(nrow(used)), function(i) {
      on_date <- rule_lookup(gst_rates, used$invoice_date[i])
      on_date[match(used$rate[i], on_date$rate), details]
    })
    used$in_force <- gst_rate_in_force(used$rate, used$invoice_date)
    if (nrow(used) > 0) {
      cbind(used, do.call(rbind, held))
    } else {
      cbind(used, gst_rates[0, details])
    }
  }
  source <- match(output$source_id, rule_sources$source_id)
  output <- cbind(output, rule_sources[source, c("title", "url", "label")])
  rownames(output) <- NULL
  output
}

#' Headline figures of a GST result
#' @param result a result of `gst_calculator()`
#' @return a one row data frame of `invoices`, `taxable_value`, `cgst`, `sgst`,
#'   `igst`, `gst_value`, `total` and `average_rate` (GST as a percentage of the
#'   taxable value)
#' @keywords internal
#'
gst_indicators <- function(result) {
  amounts <- c("taxable_value", "cgst", "sgst", "igst", "gst_value", "total")
  sums <- colSums(as.matrix(as.data.frame(result)[amounts]))
  data.frame(
    invoices = nrow(result),
    as.list(sums),
    average_rate = if (sums[["taxable_value"]] > 0) {
      100 * sums[["gst_value"]] / sums[["taxable_value"]]
    } else {
      NA_real_
    }
  )
}

#' GST totals by one grouping
#' @param result a result of `gst_calculator()`
#' @param by `"rate"`, `"month"` (of the invoice, as `"YYYY-MM"`) or
#'   `"supply_type"`
#' @return a data frame with the grouping column and the columns of
#'   `gst_indicators()`, in order of the group
#' @keywords internal
#'
gst_by <- function(result, by = c("rate", "month", "supply_type")) {
  by <- match.arg(by)
  d <- as.data.frame(result)
  if (by == "month") {
    d$month <- format(d$invoice_date, "%Y-%m")
  }
  if (nrow(d) == 0) {
    return(cbind(d[by], gst_indicators(d)[0, ]))
  }
  groups <- split(d, d[[by]])
  first <- do.call(rbind, lapply(groups, function(g) g[1, by, drop = FALSE]))
  output <- cbind(first, do.call(rbind, lapply(groups, gst_indicators)))
  rownames(output) <- NULL
  output
}

#' Things worth noticing in a set of invoices
#' @param result a result of `gst_calculator()`
#' @param largest how many of the largest invoices to pick out
#' @return a data frame with one row for each insight: `insight`, `sentence`,
#'   `count`, `amount` (their total with GST, rupees) and `rows`, a list column
#'   of the row numbers of `result`
#' @keywords internal
#'
gst_insights <- function(result, largest = 10) {
  not_in_force <- which(
    !gst_rate_in_force(result$rate, result$invoice_date)
  )
  top <- utils::head(order(result$total, decreasing = TRUE), largest)
  rows <- list(not_in_force, top)
  count <- lengths(rows)
  data.frame(
    insight = c("rate_not_in_force", "largest_invoices"),
    sentence = paste(
      count,
      c(
        "invoices use a rate that was not in force on their date",
        "largest invoices by total"
      )
    ),
    count = count,
    amount = c(sum(result$total[not_in_force]), sum(result$total[top])),
    rows = I(rows)
  )
}

# ==== METHODS ====

#' print.GST
#' @description print method for class "GST"
#' @param x a GST class object
#' @param partial logical, whether to print only the main columns. If any of
#'   them has been removed from `x`, every remaining column is printed.
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.GST <- function(x, partial = TRUE, ...) {
  cols_to_print <- c(
    "id",
    "rate",
    "taxable_value",
    "cgst",
    "sgst",
    "igst",
    "total"
  )
  if (partial && all(cols_to_print %in% names(x))) {
    print.data.frame(x[, cols_to_print], ...)
  } else {
    print.data.frame(x, ...)
  }
  invisible(x)
}

#' summary.GST
#' @description summary method for class "GST": totals for each supply type and
#'   rate
#' @param object a GST class object. If a column needed for the totals has been
#'   removed, it is summarised as a plain data frame.
#' @param ... must be empty
#' @return a data frame of class `summary.GST` with the columns `supply_type`,
#'   `rate`, `bills`, `taxable_value`, `cgst`, `sgst`, `igst`, `gst_value` and
#'   `total`
#' @keywords internal
#' @export
#'
summary.GST <- function(object, ...) {
  keys <- c("supply_type", "rate")
  amounts <- c("taxable_value", "cgst", "sgst", "igst", "gst_value", "total")
  if (!all(c(keys, amounts) %in% names(object))) {
    return(NextMethod())
  }
  chkDots(...)

  totals <- function(d) {
    data.frame(
      bills = nrow(d),
      as.list(colSums(as.matrix(d[amounts])))
    )
  }

  x <- as.data.frame(object)[c(keys, amounts)]
  output <- if (nrow(x) > 0) {
    plyr::ddply(x, keys, totals)
  } else {
    cbind(x[1, keys], totals(x))[0, ]
  }
  structure(output, class = c("summary.GST", "data.frame"))
}

#' print.summary.GST
#' @description print method for class "summary.GST"
#' @param x a summary.GST class object
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.summary.GST <- function(x, ...) {
  cat("GST summary (rupees)\n")
  print.data.frame(x, row.names = FALSE, ...)
  invisible(x)
}

#' plot.GST
#' @description plot method for class "GST": bars of the taxable value with
#'   CGST, SGST and IGST on top. Up to 20 bills are drawn as one bar each; more
#'   are added up by rate.
#' @param x a GST class object
#' @param ... passed to [graphics::barplot()], replacing the defaults
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
plot.GST <- function(x, ...) {
  parts <- c("taxable_value", "cgst", "sgst", "igst")
  needed <- c("id", "rate", parts)
  if (!all(needed %in% names(x))) {
    stop("To plot, `x` needs the columns: ", toString(needed))
  }
  if (nrow(x) == 0) {
    stop("Nothing to plot: there are no bills")
  }

  height <- as.matrix(as.data.frame(x)[parts])
  if (nrow(x) <= 20) {
    labels <- x$id
    axis_name <- "id"
  } else {
    height <- rowsum(height, x$rate)
    labels <- paste0(rownames(height), "%")
    axis_name <- "GST rate"
  }

  old <- graphics::par(mar = c(5, 6, 5, 1))
  on.exit(graphics::par(old))

  colours <- c("#9ECAE1", "#D95F02", "#FDB863", "#7570B3")
  settings <- list(
    height = t(height),
    names.arg = labels,
    col = colours,
    xlim = c(0, 1.2 * max(nrow(height), 5)),
    ylim = c(0, max(pretty(c(0, rowSums(height), 1)))),
    main = "Price and GST (Rs)",
    xlab = axis_name,
    yaxt = "n"
  )
  do.call(graphics::barplot, utils::modifyList(settings, list(...)))
  ticks <- graphics::axTicks(2)
  graphics::axis(
    2,
    at = ticks,
    labels = format(ticks, big.mark = ",", scientific = FALSE, trim = TRUE),
    las = 1
  )
  graphics::legend(
    "top",
    legend = c("Taxable value", "CGST", "SGST", "IGST"),
    fill = colours,
    inset = -0.12,
    horiz = TRUE,
    bty = "n",
    xpd = TRUE
  )
  invisible(x)
}
