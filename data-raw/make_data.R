# Builds R/sysdata.rda from the CSV files in data-raw.
# Run from the package root: Rscript data-raw/make_data.R
# `save()` is used because usethis helpers have rewritten DESCRIPTION before.

# the columns that identify one rule in each table
rule_keys <- list(
  tax_slabs = c("regime", "income_min"),
  tax_surcharges = c("regime", "income_min"),
  tax_limits = c("rule", "regime"),
  gst_rates = "rate",
  hra_limits = "rule",
  tax_senior_slabs = c("regime", "age_from", "income_min"),
  late_filing_limits = "rule",
  house_property_limits = c("rule", "regime"),
  gratuity_limits = "rule"
)

read_rules <- function(dir) {
  read_table <- function(name) {
    d <- utils::read.csv(
      file.path(dir, paste0(name, ".csv")),
      na.strings = "",
      stringsAsFactors = FALSE
    )
    for (column in grep("^effective_|_on$", names(d), value = TRUE)) {
      d[[column]] <- as.Date(as.character(d[[column]]), format = "%Y-%m-%d")
    }
    d
  }
  names <- c(names(rule_keys), "rule_sources")
  stats::setNames(lapply(names, read_table), names)
}

check_rules <- function(tables) {
  sources <- tables$rule_sources
  stopifnot(
    !anyDuplicated(sources$source_id),
    sources$label %in% c("Official", "Secondary", "Unverified")
  )
  for (name in names(rule_keys)) {
    d <- tables[[name]]
    stopifnot(
      !anyNA(d$effective_from),
      !anyNA(d$recorded_on),
      is.na(d$effective_to) | d$effective_to >= d$effective_from,
      d$source_id %in% sources$source_id
    )
    # periods of the same rule, recorded on the same day, must not overlap
    groups <- split(d, d[c(rule_keys[[name]], "recorded_on")], drop = TRUE)
    for (g in groups) {
      g <- g[order(g$effective_from), ]
      end <- g$effective_to[-nrow(g)]
      if (anyNA(end) || any(end >= g$effective_from[-1])) {
        stop("overlapping periods in ", name)
      }
    }
  }
  invisible(tables)
}

# only when run as a script, so that the tests can source the functions
if (sys.nframe() == 0) {
  tables <- check_rules(read_rules("data-raw"))
  save(
    list = names(tables),
    envir = list2env(tables),
    file = "R/sysdata.rda",
    compress = "xz",
    version = 3
  )
}
