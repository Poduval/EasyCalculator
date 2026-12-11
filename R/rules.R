# Reading the rule tables (see `data.R`). The calculators get their rules from
# the functions here, so a change of storage only touches this file.

#' Rules in force on a date
#' @description rows of a rule table in force on `as_on`. Where a rule was
#' corrected, the rows with the latest `recorded_on` win: a correction to slabs
#' or surcharges restates every band of that regime.
#' @param table a rule table with `effective_from`, `effective_to` and
#'   `recorded_on` columns
#' @param as_on a single `Date`
#' @return the matching rows of `table`
#' @keywords internal
#'
rule_lookup <- function(table, as_on) {
  in_force <- table$effective_from <= as_on &
    (is.na(table$effective_to) | table$effective_to >= as_on)
  d <- table[in_force, ]
  if (nrow(d) == 0) {
    return(d)
  }
  keys <- intersect(c("rule", "regime", "rate"), names(d))
  recorded <- as.numeric(d$recorded_on)
  d[recorded == stats::ave(recorded, d[keys], FUN = max), ]
}

#' Tax rules for one regime and financial year
#' @description the rules in force on 1 April of the year
#' @param regime `"new"` or `"old"`
#' @param financial_year year the financial year starts in
#' @return a list of `slabs` and `surcharges` (sorted by `income_min`) and
#'   `limits`, a one row data frame with a column for every rule in
#'   `tax_limits` (`NA` where the rule does not apply)
#' @keywords internal
#'
tax_rules <- function(regime, financial_year) {
  as_on <- as.Date(paste0(financial_year, "-04-01"))
  in_force <- function(table) {
    d <- rule_lookup(table, as_on)
    d[d$regime == regime, ]
  }
  slabs <- in_force(tax_slabs)
  surcharges <- in_force(tax_surcharges)
  limits <- in_force(tax_limits)
  rules <- unique(tax_limits$rule)

  list(
    slabs = slabs[order(slabs$income_min), ],
    surcharges = surcharges[order(surcharges$income_min), ],
    limits = as.data.frame(
      as.list(stats::setNames(limits$value[match(rules, limits$rule)], rules)),
      check.names = FALSE
    )
  )
}

#' Financial years with tax rules
#' @return the years, each given as the year it starts in
#' @keywords internal
#'
supported_years <- function() {
  year <- function(date) as.integer(format(date, "%Y"))
  years <- seq(
    min(year(tax_slabs$effective_from)),
    max(year(tax_slabs$effective_to))
  )
  covered <- vapply(
    years,
    function(y) nrow(rule_lookup(tax_slabs, as.Date(paste0(y, "-04-01")))) > 0,
    logical(1)
  )
  years[covered]
}
