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
  taxable_value <- ifelse(inclusive, x$amount / (1 + x$rate / 100), x$amount)
  # subtract for inclusive prices so that value + tax returns the price
  gst <- ifelse(
    inclusive,
    x$amount - taxable_value,
    taxable_value * x$rate / 100
  )
  is_intra <- supply_type == "intra"
  cgst <- ifelse(is_intra, gst / 2, 0)
  igst <- ifelse(is_intra, 0, gst)

  if (round_tax) {
    cgst <- round_half_up(cgst)
    igst <- round_half_up(igst)
  }
  sgst <- cgst
  gst_value <- cgst + sgst + igst

  output <- data.frame(
    id = x$id,
    amount = x$amount,
    rate = x$rate,
    inclusive = inclusive,
    supply_type = supply_type,
    invoice_date = invoice_date,
    taxable_value = taxable_value,
    cgst = cgst,
    sgst = sgst,
    igst = igst,
    gst_value = gst_value,
    total = taxable_value + gst_value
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
  if (!inherits(x, "Date")) {
    x <- as.character(x)
    x[!grepl("^\\d{4}-\\d{2}-\\d{2}$", x)] <- NA
    x <- as.Date(x, format = "%Y-%m-%d")
  }
  if (anyNA(x)) {
    stop("`invoice_date` must be a Date or a \"YYYY-MM-DD\" string")
  }
  x
}

#' Warn about unexpected GST rates
#' @description warns once about rates that are not in `data.gstrates` for the
#' invoice date
#' @param rate GST rates in percent
#' @param invoice_date `Date` vector of the same length as `rate`
#' @return `NULL`, invisibly; called for the warning
#' @keywords internal
#'
warn_rate_not_in_force <- function(rate, invoice_date) {
  from <- as.Date(data.gstrates$effective_from)
  to <- as.Date(data.gstrates$effective_to)

  in_force <- vapply(
    seq_along(rate),
    function(i) {
      any(
        data.gstrates$rate == rate[i] &
          from <= invoice_date[i] &
          (is.na(to) | to >= invoice_date[i])
      )
    },
    logical(1)
  )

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

# ==== METHODS ====

#' print.GST
#' @description print method for class "GST"
#' @param x a GST class object
#' @param partial logical, whether to print only the main columns. If any of
#'   them has been removed from `x`, every remaining column is printed.
#' @param ... additional parameters for print.data.frame
#' @return the printed data frame, invisibly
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
}

# ==== DATA =====

#' @title GST rates and the period each was in force
#' @name data.gstrates
#' @rdname data.gstrates
#' @description used only to warn about an unexpected rate; the rate applied is
#' always the one supplied by the user
#'
#' @format data.gstrates: A data frame:
#' \describe{
#'   \item{rate}{GST rate in percent}
#'   \item{effective_from}{first day the rate was in force}
#'   \item{effective_to}{last day the rate was in force, `NA` if still in force}
#'   \item{rate.info}{comments or additional information}
#' }
#' @keywords internal
#'
data.gstrates <- read.table(
  text = "
  rate|effective_from|effective_to|rate.info
  0|2017-07-01|NA|nil or exempt
  0.25|2017-07-01|NA|rough diamonds
  3|2017-07-01|NA|gold and jewellery
  5|2017-07-01|NA|merit rate
  12|2017-07-01|2025-09-21|replaced by GST 2.0
  18|2017-07-01|NA|standard rate
  28|2017-07-01|2026-01-31|only tobacco and pan masala after 2025-09-21
  40|2025-09-22|NA|de-merit rate",
  header = TRUE,
  sep = "|"
)
