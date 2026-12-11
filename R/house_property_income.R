# ==== GLOBAL VARIABLES ====
globalVariables("house_property_limits")

# ==== FUNCTIONS ====

#' @title Income from house property
#' @description Taxable income, or loss, from one property. Let out: rent less municipal taxes paid, less 30% of that, less home loan interest. Self occupied: no income, and interest up to a limit in the old regime only. A loss is set off against other income up to a limit and carried forward in the old regime only. The self occupied limit is applied to each row, so give a taxpayer's self occupied homes as one row.
#' @param x rent for the year, 0 if self occupied, as a numeric vector, or a data frame with the columns `id`, `annual_rent` and optionally `municipal_tax`, `loan_interest`, `use`, `tax_regime`, `financial_year` (`id` has no repeats)
#' @param ... must be empty
#' @param municipal_tax municipal taxes paid in the year by the owner, of length 1 or `length(x)`
#' @param loan_interest home loan interest for the year, of length 1 or `length(x)`
#' @param use `"let_out"` or `"self_occupied"`, of length 1 or `length(x)`
#' @param tax_regime `"new"` or `"old"`, of length 1 or `length(x)`
#' @param financial_year year the financial year starts in, 2023 to 2026, of length 1 or `length(x)`
#' @return a data frame of class `HOUSE` with the columns `id`, `financial_year`, `tax_regime`, `use`, `annual_rent`, `municipal_tax`, `loan_interest`, `net_annual_value`, `standard_deduction`, `interest_allowed`, `income_from_property` (negative for a loss), `loss_set_off` and `loss_carried_forward`
#' @examples
#' library(EasyCalculator)
#' house_property_income(360000, municipal_tax = 20000, loan_interest = 500000, tax_regime = "old")
#' @export
#'
house_property_income <- function(x, ...) UseMethod("house_property_income")

#' @rdname house_property_income
#' @export
#'
house_property_income.default <- function(
  x,
  municipal_tax = 0,
  loan_interest = 0,
  use = "let_out",
  tax_regime = "new",
  financial_year = 2026,
  ...
) {
  stopifnot(
    "unused argument(s)" = ...length() == 0,
    "`annual_rent` must be numeric" = is.numeric(x)
  )
  n <- length(x)
  recycle <- function(value, name) {
    if (!length(value) %in% c(1, n)) {
      stop("`", name, "` must have length 1 or length(x)")
    }
    rep_len(value, n)
  }
  input <- data.frame(id = seq_len(n), annual_rent = x)
  input$municipal_tax <- recycle(municipal_tax, "municipal_tax")
  input$loan_interest <- recycle(loan_interest, "loan_interest")
  input$use <- recycle(use, "use")
  input$tax_regime <- recycle(tax_regime, "tax_regime")
  input$financial_year <- recycle(financial_year, "financial_year")
  house_property_income.data.frame(input)
}

#' @rdname house_property_income
#' @export
#'
house_property_income.data.frame <- function(x, ...) {
  stopifnot("unused argument(s)" = ...length() == 0)
  required <- c("id", "annual_rent")
  if (!all(required %in% names(x))) {
    stop("Mandatory fields are missing: ", toString(required))
  }
  x <- as.data.frame(x)
  n <- nrow(x)
  if (anyNA(x$id) || anyDuplicated(x$id)) {
    stop("`id` must be unique and not missing")
  }
  if (!"municipal_tax" %in% names(x)) {
    x$municipal_tax <- rep(0, n)
  }
  if (!"loan_interest" %in% names(x)) {
    x$loan_interest <- rep(0, n)
  }
  if (!"use" %in% names(x)) {
    x$use <- rep("let_out", n)
  }
  if (!"tax_regime" %in% names(x)) {
    x$tax_regime <- rep("new", n)
  }
  if (!"financial_year" %in% names(x)) {
    x$financial_year <- rep(2026, n)
  }
  for (column in c("annual_rent", "municipal_tax", "loan_interest")) {
    value <- x[[column]]
    if (!is.numeric(value) || !all(is.finite(value) & value >= 0)) {
      stop("`", column, "` must be zero or a positive number")
    }
  }

  stopifnot(
    "`use` must be \"let_out\" or \"self_occupied\"" = all(
      x$use %in% c("let_out", "self_occupied")
    ),
    "`tax_regime` must be \"new\" or \"old\"" = all(
      x$tax_regime %in% c("new", "old")
    )
  )
  own <- x$use == "self_occupied"
  if (any(own & x$annual_rent > 0)) {
    stop("`annual_rent` must be 0 for a self occupied property")
  }
  key <- paste(x$tax_regime, x$financial_year)
  first <- !duplicated(key)
  rules <- Map(property_rules, x$tax_regime[first], x$financial_year[first])
  names(rules) <- key[first]
  rule <- function(name) {
    unname(vapply(key, function(k) rules[[k]][[name]], numeric(1)))
  }

  nav <- net_annual_value(x$annual_rent, ifelse(own, 0, x$municipal_tax))
  deduction <- pmax(0, nav) * rule("standard_deduction_share")
  interest <- ifelse(
    own,
    pmin(x$loan_interest, rule("self_occupied_interest_limit")),
    x$loan_interest
  )
  income <- nav - deduction - interest
  loss <- pmax(0, -income)
  set_off <- pmin(loss, rule("loss_set_off_limit"))
  output <- data.frame(
    id = x$id,
    financial_year = x$financial_year,
    tax_regime = x$tax_regime,
    use = x$use,
    annual_rent = x$annual_rent,
    municipal_tax = x$municipal_tax,
    loan_interest = x$loan_interest,
    net_annual_value = nav,
    standard_deduction = deduction,
    interest_allowed = interest,
    income_from_property = income,
    loss_set_off = set_off,
    loss_carried_forward = (loss - set_off) * rule("carry_forward")
  )

  structure(output, class = c("HOUSE", "data.frame"))
}

#' Net annual value of a property
#' @param annual_rent rent for the year
#' @param municipal_tax municipal taxes paid by the owner
#' @return rent less taxes
#' @keywords internal
#'
net_annual_value <- function(annual_rent, municipal_tax) {
  annual_rent - municipal_tax
}

#' House property rules of one regime and financial year
#' @param tax_regime `"new"` or `"old"`
#' @param financial_year year the financial year starts in
#' @return a named numeric vector of the rules in force on 1 April
#' @keywords internal
#'
property_rules <- function(tax_regime, financial_year) {
  d <- rule_lookup(
    house_property_limits,
    as.Date(paste0(financial_year, "-04-01"))
  )
  if (nrow(d) == 0) {
    stop("No house property rules for financial_year ", financial_year)
  }
  d <- d[d$regime == tax_regime, ]
  stats::setNames(d$value, d$rule)
}

# ==== METHODS ====

#' print.HOUSE
#' @description print method for class "HOUSE"
#' @param x a HOUSE class object
#' @param partial logical, whether to print only the main columns, if all of
#'   them are there
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.HOUSE <- function(x, partial = TRUE, ...) {
  cols <- c(
    "id",
    "income_from_property",
    "loss_set_off",
    "loss_carried_forward"
  )
  if (partial && all(cols %in% names(x))) {
    print.data.frame(x[, cols], ...)
  } else {
    print.data.frame(x, ...)
  }
  invisible(x)
}

#' summary.HOUSE
#' @description summary method for class "HOUSE": totals for each `financial_year`
#' @param object a HOUSE class object. If a column needed for the totals has been
#'   removed, it is summarised as a plain data frame.
#' @param ... must be empty
#' @return a data frame of class `summary.HOUSE` with the columns `financial_year`, `properties`, `annual_rent`, `interest_allowed`, `income_from_property`, `loss_set_off`, `loss_carried_forward`
#' @keywords internal
#' @export
#'
summary.HOUSE <- function(object, ...) {
  needed <- c(
    "financial_year",
    "annual_rent",
    "interest_allowed",
    "income_from_property",
    "loss_set_off",
    "loss_carried_forward"
  )
  if (!all(needed %in% names(object))) {
    return(NextMethod())
  }
  chkDots(...)
  totals <- function(d) {
    data.frame(
      properties = nrow(d),
      as.list(colSums(as.matrix(d[c(
        "annual_rent",
        "interest_allowed",
        "income_from_property",
        "loss_set_off",
        "loss_carried_forward"
      )])))
    )
  }
  x <- as.data.frame(object)[needed]
  output <- if (nrow(x) > 0) {
    plyr::ddply(x, "financial_year", totals)
  } else {
    cbind(x[1, "financial_year", drop = FALSE], totals(x))[0, ]
  }
  structure(output, class = c("summary.HOUSE", "data.frame"))
}

#' print.summary.HOUSE
#' @description print method for class "summary.HOUSE"
#' @param x a summary.HOUSE class object
#' @param ... additional parameters for print.data.frame
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
print.summary.HOUSE <- function(x, ...) {
  cat("House property (rupees)\n")
  print.data.frame(x, row.names = FALSE, ...)
  invisible(x)
}

#' plot.HOUSE
#' @description plot method for class "HOUSE": one bar for each row
#' @param x a HOUSE class object
#' @param ... passed to [graphics::barplot()], replacing the defaults
#' @return `x`, invisibly
#' @keywords internal
#' @export
#'
plot.HOUSE <- function(x, ...) {
  needed <- c("id", "income_from_property")
  if (!all(needed %in% names(x))) {
    stop("To plot, `x` needs the columns: ", toString(needed))
  }
  if (nrow(x) == 0) {
    stop("Nothing to plot: there are no rows")
  }
  settings <- list(
    height = rbind(x$income_from_property),
    names.arg = x$id,
    col = c("#9ECAE1"),
    main = "House property (rupees)",
    xlab = "id",
    legend.text = c("Income or loss")
  )
  do.call(graphics::barplot, utils::modifyList(settings, list(...)))
  invisible(x)
}
