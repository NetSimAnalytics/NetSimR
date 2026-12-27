#' Nine years of simulated motor claims
#'
#' @description 5,490 simulated claims of a book of cars, 2017 to 2025: the example of
#'   \code{\link{claims_inflation}} and of the claims inflation tool. The prices rise by 4\% to 7\% a
#'   year, by type; windscreen claims become fewer, and there are fewer claims of every type in 2020.
#'   Nothing in it comes from a real book. The script that made it is in the package's source, under
#'   data-raw.
#' @format A data frame with a row per claim and 5 columns:
#'   \describe{
#'     \item{claim}{the claim's identifier;}
#'     \item{accident_date}{when it happened;}
#'     \item{type}{Accidental damage, Windscreen, Third party damage, Injury or Theft;}
#'     \item{region}{North, South, East or West;}
#'     \item{incurred}{its cost so far, paid and reserved.}
#'   }
#' @seealso \code{\link{motor_exposure_history}} for the exposure of the years, and
#'   \code{\link{run_shiny_claims_inflation_tool}}.
#' @examples
#' table(motor_claims_history$type)
"motor_claims_history"

#' The exposure and the development of nine years of motor claims
#'
#' @description The vehicle years of the book of \code{\link{motor_claims_history}}, and what is still to
#'   come of its latest years, as \code{\link{claims_inflation}} takes them.
#' @format A data frame with a row per year and 4 columns:
#'   \describe{
#'     \item{period}{the year, 2017 to 2025;}
#'     \item{exposure}{the vehicle years;}
#'     \item{count_factor}{the ultimate number of claims over the number reported so far;}
#'     \item{amount_factor}{the ultimate average cost over that so far.}
#'   }
#' @examples
#' motor_exposure_history
"motor_exposure_history"

#' A listing of motor claims with errors in it
#'
#' @description 1,200 simulated motor claims of 2021 to 2025 as a claims system may export them, all text, with errors put in
#'   on purpose: the example of \code{\link{check_claims}} and of the data check tool. A few claims are there twice, some
#'   dates cannot be right, amounts do not add up, and the causes are written in several ways. Nothing in it comes from a real
#'   book. The script that made it is in the package's source, under data-raw.
#' @format A data frame with 1,225 rows, the last one of totals, and 13 columns of text:
#'   \describe{
#'     \item{ClaimNo, PolicyNo}{the numbers of the claim and of its policy;}
#'     \item{LossDate, Reported, Closed}{when it happened, was reported and was closed;}
#'     \item{PolicyStart, PolicyEnd}{the policy's period;}
#'     \item{Cause, Region}{the type of claim, and where it happened;}
#'     \item{Status}{Open or Closed;}
#'     \item{Paid, Outstanding, Incurred}{what is paid, what is reserved and the two together.}
#'   }
#' @seealso \code{\link{run_shiny_data_check_tool}}
#' @examples
#' head(messy_claims)
#' table(messy_claims$Cause)
"messy_claims"
