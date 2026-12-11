# Reading the rule tables (see `data.R`): only what every calculator shares.
# A calculator's own rule readers live in its `R/<name>.R`.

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
  keys <- intersect(c("rule", "regime", "age_from", "rate"), names(d))
  recorded <- as.numeric(d$recorded_on)
  d[recorded == stats::ave(recorded, d[keys], FUN = max), ]
}
