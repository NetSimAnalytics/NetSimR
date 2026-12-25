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
