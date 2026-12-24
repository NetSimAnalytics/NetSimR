#' A simulated book of renewals
#'
#' @description 600 simulated commercial policies of a year of renewals, with the premium,
#'   exposure, limit and deductible of last year and this year: the example of
#'   \code{\link{rate_change}} and of the rate change tool. The rates fall a little in Property and
#'   more in Cyber, and rise in Liability. Nothing in it comes from a real book. The script that
#'   made it is in the package's source, under data-raw.
#' @format A data frame with 600 rows, one per policy, and 15 columns:
#'   \describe{
#'     \item{policy}{the policy's identifier;}
#'     \item{renewal_date}{its renewal date, in 2026;}
#'     \item{class}{Property, Liability or Cyber;}
#'     \item{underwriter}{Underwriter A to D;}
#'     \item{region}{UK, Europe, North America or Rest of world;}
#'     \item{expiring_premium, renewing_premium}{the premium of last year (empty for a new policy)
#'       and this year (empty for one that lapsed);}
#'     \item{expiring_exposure, renewing_exposure}{the sum insured for Property, the turnover for
#'       Liability and Cyber;}
#'     \item{expiring_limit, renewing_limit}{the limit in excess of the deductible, empty for a
#'       Property policy without one;}
#'     \item{expiring_deductible, renewing_deductible}{the deductible;}
#'     \item{other_change}{what other changes of the cover are worth, as a share of the premium,
#'       empty for none;}
#'     \item{technical_premium}{this year's premium by a pricing model.}
#'   }
#' @seealso \code{\link{run_shiny_rate_change_tool}}.
#' @examples
#' table(renewal_book$class, is.na(renewal_book$expiring_premium))
"renewal_book"

#' Planned and actual loss ratios of three classes
#'
#' @description The planned and actual loss ratios and rate changes of nine underwriting years of
#'   three classes, made up for the example of \code{\link{plan_against_actual}} and of the rate
#'   change tool. The script that made it is in the package's source, under data-raw.
#' @format A data frame with 27 rows, one per class and year, and 7 columns:
#'   \describe{
#'     \item{year}{the underwriting year, 2017 to 2025;}
#'     \item{class}{Property, Liability or Cyber;}
#'     \item{premium}{the premium of the year;}
#'     \item{plan_loss_ratio, actual_loss_ratio}{the loss ratio planned and the current ultimate
#'       one;}
#'     \item{plan_rate_change, actual_rate_change}{the rate change planned and achieved, against
#'       the year before.}
#'   }
#' @examples
#' head(plan_history)
"plan_history"
