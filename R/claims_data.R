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
