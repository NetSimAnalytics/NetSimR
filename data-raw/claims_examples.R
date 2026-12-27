# The example of the claims inflation tool: motor_claims_history and motor_exposure_history, simulated.
# Run from the package's folder: Rscript data-raw/claims_examples.R

out <- "data"
set.seed(20261225, "Mersenne-Twister", "Inversion", "Rejection")
years <- 2017:2025
vehicles <- c(5200, 5400, 5700, 5900, 6000, 6300, 6700, 7000, 7200)
# what is still to come of the latest years: claims reported late, and costs that grow
count_factor <- c(1, 1, 1, 1, 1, 1, 1, 1.01, 1.06)
amount_factor <- c(1, 1, 1, 1, 1, 1, 1.01, 1.03, 1.09)
types <- data.frame(
  type = c("Accidental damage", "Windscreen", "Third party damage", "Injury", "Theft"),
  frequency = c(0.042, 0.030, 0.026, 0.0075, 0.004),
  trend = c(-0.005, -0.06, 0, -0.03, 0.05),
  cost = c(1500, 230, 1900, 7500, 5200),
  sdlog = c(0.75, 0.35, 0.8, 1.35, 0.6),
  inflation = c(0.065, 0.045, 0.07, 0.04, 0.06)
)
# how the prices of the years differ from an even rise, and how often there were claims
prices <- c(0.01, 0, -0.01, 0, -0.02, 0.01, 0.03, 0.01, 0)
driving <- c(1.02, 0.99, 1.01, 0.72, 0.93, 1.01, 0.98, 1.02, 1)

rows <- list()
for (i in seq_along(years)) for (k in seq_len(nrow(types))) {
  t <- i - 1
  n <- rpois(1, vehicles[i] * types$frequency[k] * (1 + types$trend[k])^t * driving[i] / count_factor[i])
  mean <- types$cost[k] * (1 + types$inflation[k])^t * exp(prices[i]) / amount_factor[i]
  rows[[length(rows) + 1]] <- data.frame(
    accident_date = as.Date(paste0(years[i], "-01-01")) + sample(0:364, n, replace = TRUE),
    type = rep(types$type[k], n), region = sample(c("North", "South", "East", "West"), n, replace = TRUE, prob = c(0.3, 0.35, 0.15, 0.2)),
    incurred = round(rlnorm(n, log(mean) - types$sdlog[k]^2 / 2, types$sdlog[k])), stringsAsFactors = FALSE)
}
motor_claims_history <- do.call(rbind, rows)
motor_claims_history <- motor_claims_history[order(motor_claims_history$accident_date, motor_claims_history$type), ]
motor_claims_history <- data.frame(claim = sprintf("C%05d", seq_len(nrow(motor_claims_history))), motor_claims_history, stringsAsFactors = FALSE)
rownames(motor_claims_history) <- NULL
motor_exposure_history <- data.frame(period = years, exposure = vehicles, count_factor = count_factor, amount_factor = amount_factor)

save(motor_claims_history, file = file.path(out, "motor_claims_history.rda"), compress = "xz")
save(motor_exposure_history, file = file.path(out, "motor_exposure_history.rda"), compress = "xz")
cat(nrow(motor_claims_history), "claims\n")

# The example of the data check tool: messy_claims, 1,200 simulated motor claims as a claims system may export them, all text,
# with errors put in on purpose. Which rows have which error is the list at the end, which the tests hold the checks to.
set.seed(20261227, "Mersenne-Twister", "Inversion", "Rejection")
n <- 1200
from <- motor_claims_history[sort(sample(which(motor_claims_history$accident_date >= as.Date("2021-01-01")), n)), ]
loss <- from$accident_date
start <- loss - sample(0:364, n, replace = TRUE)
end <- start + 364
reported <- pmin(loss + round(rexp(n, 1 / 12)), as.Date("2025-12-31"))
closed <- reported + 20 + round(rexp(n, 1 / 150))
open <- closed > as.Date("2025-12-31")
incurred <- from$incurred
paid <- ifelse(open, round(incurred * runif(n, 0, 0.8)), incurred)
day <- function(d) format(d, "%d/%m/%Y")
messy <- data.frame(
  ClaimNo = sprintf("CL%06d", 100000 + seq_len(n)), PolicyNo = sprintf("P%05d", 20000 + sample(9000, n)), LossDate = day(loss), Reported = day(reported),
  Closed = ifelse(open, "", day(closed)), PolicyStart = day(start), PolicyEnd = day(end), Cause = from$type, Region = from$region,
  Status = ifelse(open, "Open", "Closed"), Paid = as.character(paid), Outstanding = as.character(incurred - paid), Incurred = as.character(incurred), stringsAsFactors = FALSE)

# (each error in rows of its own, so that the number of each is known)
free <- sample(which(!open & incurred > 500))
take <- function(k) {
  rows <- free[seq_len(k)]
  free <<- free[-seq_len(k)]
  rows
}
errors <- list()
errors$spelling <- take(60)
messy$Cause[errors$spelling] <- ifelse(rep(c(TRUE, FALSE), 30), toupper(messy$Cause[errors$spelling]), paste0(tolower(messy$Cause[errors$spelling]), " "))
errors$typo <- which(messy$Cause == "Windscreen")[c(5, 60, 150)]
messy$Cause[errors$typo] <- "Windscren"
errors$missing_type <- take(14)
messy$Cause[errors$missing_type] <- ""
errors$report_first <- take(9)
messy$Reported[errors$report_first] <- day(loss[errors$report_first] - sample(3:40, 9))
errors$strange <- take(6)
messy$Closed[errors$strange] <- "01/01/1900"
errors$order <- take(5)
messy$LossDate[errors$order] <- format(as.Date(paste0(format(start[errors$order] + 60, "%Y-%m"), "-", 20 + 1:5)), "%m/%d/%Y")
messy$Reported[errors$order] <- day(as.Date(messy$LossDate[errors$order], "%m/%d/%Y") + 7)
messy$Closed[errors$order] <- day(as.Date(messy$LossDate[errors$order], "%m/%d/%Y") + 100)
errors$unread_date <- take(4)
messy$LossDate[errors$unread_date] <- c("31/02/2023", "unknown", "2023", "TBC")
errors$future <- take(3)
messy$Closed[errors$future] <- day(as.Date("2025-12-31") + c(40, 90, 200))
errors$outside_policy <- take(8)
messy$PolicyStart[errors$outside_policy] <- day(loss[errors$outside_policy] + 30)
messy$PolicyEnd[errors$outside_policy] <- day(loss[errors$outside_policy] + 394)
errors$not_adding <- take(12)
messy$Incurred[errors$not_adding] <- as.character(incurred[errors$not_adding] + 100 * sample(-4:9, 12, replace = TRUE) + 50)
errors$negative <- take(5)
messy$Paid[errors$negative] <- messy$Incurred[errors$negative] <- as.character(-paid[errors$negative])
errors$closed_reserve <- take(16)
extra <- 50 * sample(2:20, 16, replace = TRUE)
messy$Outstanding[errors$closed_reserve] <- as.character(extra)
messy$Incurred[errors$closed_reserve] <- as.character(incurred[errors$closed_reserve] + extra)
errors$unread_number <- take(3)
messy$Paid[errors$unread_number] <- c("see notes", "pending", "1.200.50")
errors$missing_paid <- take(7)
messy$Paid[errors$missing_paid] <- ""
errors$large <- take(2)
messy$Paid[errors$large] <- messy$Incurred[errors$large] <- as.character(incurred[errors$large] * 1000)
# amounts as a spreadsheet writes them, which is no error
comma <- setdiff(which(incurred >= 1000), unlist(errors))
comma <- comma[seq(1, length(comma), 3)]
for (field in c("Paid", "Outstanding", "Incurred")) messy[[field]][comma] <- format(as.numeric(messy[[field]][comma]), big.mark = ",", trim = TRUE)
# claims exported twice, claims with a second row that says something else, and the total under the listing
copies <- take(18)
repeated <- take(6)
second <- messy[repeated, ]
second$Paid <- second$Incurred <- as.character(round(incurred[repeated] * 1.2))
total <- messy[1, ]
total[] <- ""
total$ClaimNo <- "Total"
for (field in c("Paid", "Outstanding", "Incurred")) total[[field]] <- format(sum(suppressWarnings(as.numeric(gsub(",", "", messy[[field]]))), na.rm = TRUE), big.mark = ",")
messy_claims <- rbind(messy, messy[copies, ], second, total)
rownames(messy_claims) <- NULL
errors$copy <- n + 1:18
errors$repeated <- c(repeated, n + 18 + 1:6)
errors$total_row <- n + 25
save(messy_claims, file = file.path(out, "messy_claims.rda"), compress = "xz")
# the errors, for tests/testthat/test-claims-check.R
dput(lapply(errors, function(i) sort(as.integer(i))), file = file.path("tests", "testthat", "messy_claims_errors.txt"))
cat(nrow(messy_claims), "rows of messy claims\n")
