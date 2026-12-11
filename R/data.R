# Documentation of the rule tables stored in `sysdata.rda`. Edit the CSV files
# in `data-raw` and run `data-raw/make_data.R`; never edit the `.rda` file.

#' Tax slabs
#' @name tax_slabs
#' @description slab rates of the old and new regimes
#'
#' @format A data frame:
#' \describe{
#'   \item{regime}{`"old"` or `"new"`}
#'   \item{income_min}{taxable income where the slab starts}
#'   \item{income_max}{where the slab ends, `NA` for the top slab}
#'   \item{rate}{tax rate as a share, so 0.05 is 5%}
#'   \item{effective_from, effective_to}{first and last day in force}
#'   \item{recorded_on}{day the row was added; later rows correct earlier ones}
#'   \item{source_id}{key into [rule_sources]}
#' }
#' @keywords internal
NULL

#' Surcharge on high incomes
#' @name tax_surcharges
#' @description surcharge charged on tax when taxable income exceeds a threshold
#'
#' @format A data frame:
#' \describe{
#'   \item{regime}{`"old"` or `"new"`}
#'   \item{income_min}{taxable income above which the rate applies}
#'   \item{rate}{surcharge as a share of tax}
#'   \item{effective_from, effective_to}{first and last day in force}
#'   \item{recorded_on}{day the row was added; later rows correct earlier ones}
#'   \item{source_id}{key into [rule_sources]}
#' }
#' @keywords internal
NULL

#' Single value tax rules
#' @name tax_limits
#' @description deductions, the Section 87A rebate and the cess. The basic
#' exemption is not listed here: it is the 0% band in [tax_slabs].
#'
#' @format A data frame:
#' \describe{
#'   \item{rule}{`standard_deduction`, `rebate_87a_max`,
#'     `rebate_87a_income_limit` (highest taxable income eligible),
#'     `rebate_87a_marginal_relief` (1 or 0), `cess_rate`, or `deduction_`
#'     followed by the section, for example `deduction_80C`, or
#'     `employer_nps_rate_other` and `employer_nps_rate_government` (80CCD(2)
#'     limit as a share of basic salary plus DA)}
#'   \item{regime}{`"old"` or `"new"`}
#'   \item{value}{rupees, or a share for `cess_rate` and the employer NPS
#'     rates}
#'   \item{effective_from, effective_to}{first and last day in force}
#'   \item{recorded_on}{day the row was added; later rows correct earlier ones}
#'   \item{source_id}{key into [rule_sources]}
#' }
#' @keywords internal
NULL

#' GST rates and the period each was in force
#' @name gst_rates
#' @description used only to warn about an unexpected rate; the rate applied is
#' always the one supplied by the user
#'
#' @format A data frame:
#' \describe{
#'   \item{rate}{GST rate in percent}
#'   \item{note}{comments}
#'   \item{effective_from, effective_to}{first and last day in force, the last
#'     `NA` if still in force}
#'   \item{recorded_on}{day the row was added; later rows correct earlier ones}
#'   \item{source_id}{key into [rule_sources]}
#' }
#' @keywords internal
NULL

#' HRA exemption rules
#' @name hra_limits
#' @description the shares of salary used by [hra_exemption()]
#'
#' @format A data frame:
#' \describe{
#'   \item{rule}{`rent_over_salary` (rent counts above this share of salary), or
#'     `salary_share_` followed by a city in lower case, or `other`}
#'   \item{value}{a share, so 0.5 is 50%}
#'   \item{effective_from, effective_to}{first and last day in force}
#'   \item{recorded_on}{day the row was added; later rows correct earlier ones}
#'   \item{source_id}{key into [rule_sources]}
#' }
#' @keywords internal
NULL

#' Old regime slabs for senior citizens
#' @name tax_senior_slabs
#' @description slabs for residents aged 60 to 79 (`age_from` 60) and 80 or over (80)
#'
#' @format A data frame:
#' \describe{
#'   \item{regime, age_from, income_min, income_max, rate}{as in [tax_slabs], with the age the slabs start at}
#'   \item{effective_from, effective_to}{first and last day in force}
#'   \item{recorded_on}{day the row was added; later rows correct earlier ones}
#'   \item{source_id}{key into [rule_sources]}
#' }
#' @keywords internal
NULL

#' Late filing fee and interest
#' @name late_filing_limits
#' @description used by [late_filing_cost()]
#'
#' @format A data frame:
#' \describe{
#'   \item{rule, value}{the fee in rupees, income limits in rupees and the monthly interest share}
#'   \item{effective_from, effective_to}{first and last day in force}
#'   \item{recorded_on}{day the row was added; later rows correct earlier ones}
#'   \item{source_id}{key into [rule_sources]}
#' }
#' @keywords internal
NULL

#' House property rules
#' @name house_property_limits
#' @description used by [house_property_income()]
#'
#' @format A data frame:
#' \describe{
#'   \item{rule, regime, value}{shares, rupee limits, and `carry_forward` as 1 or 0}
#'   \item{effective_from, effective_to}{first and last day in force}
#'   \item{recorded_on}{day the row was added; later rows correct earlier ones}
#'   \item{source_id}{key into [rule_sources]}
#' }
#' @keywords internal
NULL

#' Gratuity rules
#' @name gratuity_limits
#' @description used by [gratuity_payable()]
#'
#' @format A data frame:
#' \describe{
#'   \item{rule, value}{the exemption limit in rupees and the formula constants}
#'   \item{effective_from, effective_to}{first and last day in force}
#'   \item{recorded_on}{day the row was added; later rows correct earlier ones}
#'   \item{source_id}{key into [rule_sources]}
#' }
#' @keywords internal
NULL

#' Sources of the rules
#' @name rule_sources
#' @description where each figure in the rule tables comes from
#'
#' @format A data frame:
#' \describe{
#'   \item{source_id}{key used by the rule tables}
#'   \item{title, url}{the source}
#'   \item{label}{`"Official"`, `"Secondary"` or `"Unverified"`}
#'   \item{checked_on}{day the source was last checked, `NA` if not recorded}
#' }
#' @keywords internal
NULL
