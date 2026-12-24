# The example data sets of the rate change tool: a simulated book of renewals of three classes,
# and the planned and actual loss ratios of nine underwriting years. Nothing in them comes from
# a real book. Run from the package root: Rscript data-raw/rate_examples.R
out <- if (length(commandArgs(TRUE)) > 0) commandArgs(TRUE)[1] else "data"

set.seed(20261224)
n <- 600
class <- sample(c("Property", "Liability", "Cyber"), n, replace = TRUE, prob = c(0.45, 0.35, 0.2))
underwriter <- paste("Underwriter", sample(c("A", "B", "C", "D"), n, replace = TRUE, prob = c(0.35, 0.3, 0.2, 0.15)))
region <- sample(c("UK", "Europe", "North America", "Rest of world"), n, replace = TRUE, prob = c(0.4, 0.25, 0.25, 0.1))
date <- as.Date("2026-01-01") + sample(0:364, n, replace = TRUE, prob = ifelse(0:364 %in% c(0, 90, 181, 273), 12, 1))

# the exposure: a sum insured for property, a turnover for the others
exposure <- signif(ifelse(class == "Property", rlnorm(n, log(2e7), 0.9), rlnorm(n, log(4e7), 1)), 3)
growth <- rnorm(n, 0.04, 0.07)
new_exposure <- signif(exposure * (1 + growth), 3)
steps <- c(1e6, 2e6, 5e6, 1e7, 2e7)
limit <- ifelse(class == "Property", NA, sample(steps, n, replace = TRUE, prob = c(0.25, 0.3, 0.25, 0.15, 0.05)))
# (a third of the property policies have a loss limit, below their sum insured)
capped <- class == "Property" & runif(n) < 0.33
limit[capped] <- signif(exposure[capped] * 0.4, 2)
move <- sample(c(-1, 0, 1), n, replace = TRUE, prob = c(0.05, 0.83, 0.12))
new_limit <- limit
other_classes <- which(class != "Property")
new_limit[other_classes] <- steps[pmin(pmax(match(limit[other_classes], steps) + move[other_classes], 1), 5)]
new_limit[capped] <- signif(limit[capped] * ifelse(move[capped] == 0, 1, 1 + 0.25 * move[capped]), 2)
deductibles <- c(5000, 10000, 25000, 50000, 100000)
deductible <- sample(deductibles, n, replace = TRUE, prob = c(0.2, 0.3, 0.25, 0.15, 0.1))
up <- sample(c(0, 1), n, replace = TRUE, prob = c(0.85, 0.15))
new_deductible <- deductibles[pmin(match(deductible, deductibles) + up, 5)]
other_change <- ifelse(runif(n) < 0.08, sample(c(-0.05, -0.03, 0.02, 0.05), n, replace = TRUE), NA)

# a technical premium that grows with the exposure and the cover
a <- log2(1.2)
cover <- function(l, d) ifelse(is.na(l), 1, ((l + d)^a - d^a) / 5e6^a)
base <- ifelse(class == "Property", exposure * 0.0022, ifelse(class == "Liability", 900 * (exposure / 1e4)^0.6, 1300 * (exposure / 1e4)^0.55))
base <- base * cover(ifelse(class == "Property", NA, limit), deductible) * exp(rnorm(n, 0, 0.12))
expiring <- base * exp(rnorm(n, -0.04, 0.12))
# the rate change achieved: a softening property market, a harder one for liability, cyber
# falling fast, less of it for Underwriter C, and falling over the year
target <- c(Property = -0.02, Liability = 0.055, Cyber = -0.09)[class] + ifelse(underwriter == "Underwriter C", -0.03, 0) -
  0.03 * as.numeric(date - as.Date("2026-07-01")) / 365
rate <- target + rnorm(n, 0, 0.05)
risk <- (new_exposure / exposure)^ifelse(class == "Property", 1, 1) *
  ifelse(class == "Property", ifelse(capped, (new_limit / limit)^0.3, 1), cover(new_limit, new_deductible) / cover(limit, deductible)) *
  (1 + ifelse(is.na(other_change), 0, other_change))
renewing <- expiring * risk * (1 + rate)
technical <- base * risk * 1.05

status <- sample(c("renewed", "new", "lapsed"), n, replace = TRUE, prob = c(0.8, 0.11, 0.09))
is_new <- status == "new"
is_lapsed <- status == "lapsed"
blank <- function(x, which) {
  x[which] <- NA
  x
}
renewal_book <- data.frame(
  policy = sprintf("R%04d", seq_len(n)), renewal_date = date, class = class, underwriter = underwriter, region = region,
  expiring_premium = blank(round(expiring, -1), is_new), renewing_premium = blank(round(renewing, -1), is_lapsed),
  expiring_exposure = blank(exposure, is_new), renewing_exposure = blank(new_exposure, is_lapsed),
  expiring_limit = blank(limit, is_new), renewing_limit = blank(new_limit, is_lapsed),
  expiring_deductible = blank(deductible, is_new), renewing_deductible = blank(new_deductible, is_lapsed),
  other_change = blank(other_change, is_new | is_lapsed), technical_premium = blank(round(technical, -1), is_lapsed),
  stringsAsFactors = FALSE
)
renewal_book <- renewal_book[order(renewal_book$renewal_date, renewal_book$policy), ]
rownames(renewal_book) <- NULL

plan_history <- data.frame(
  year = rep(2017:2025, 3), class = rep(c("Property", "Liability", "Cyber"), each = 9),
  premium = 1e6 * c(38, 39, 41, 45, 50, 54, 58, 60, 61, 21, 22, 23, 25, 27, 29, 31, 32, 34, 3, 4, 6, 8, 12, 16, 18, 19, 18),
  plan_loss_ratio = c(0.56, 0.56, 0.57, 0.56, 0.54, 0.53, 0.52, 0.52, 0.53, 0.62, 0.62, 0.63, 0.63, 0.62, 0.61, 0.61, 0.60, 0.60,
                      0.45, 0.45, 0.46, 0.48, 0.52, 0.50, 0.48, 0.48, 0.50),
  actual_loss_ratio = c(0.71, 0.63, 0.58, 0.62, 0.55, 0.57, 0.49, 0.50, 0.55, 0.69, 0.68, 0.70, 0.64, 0.60, 0.63, 0.65, 0.64, 0.61,
                        0.38, 0.41, 0.52, 0.71, 0.66, 0.47, 0.42, 0.46, 0.53),
  plan_rate_change = c(0, 0.02, 0.04, 0.08, 0.08, 0.06, 0.06, 0.02, 0, 0, 0.01, 0.03, 0.06, 0.07, 0.06, 0.05, 0.04, 0.04,
                       0, 0, 0.02, 0.10, 0.25, 0.20, 0.05, 0, -0.03),
  actual_rate_change = c(-0.03, 0.01, 0.05, 0.09, 0.09, 0.05, 0.07, 0.01, -0.02, -0.02, 0, 0.02, 0.07, 0.08, 0.05, 0.03, 0.03, 0.04,
                         -0.04, -0.03, 0.01, 0.12, 0.35, 0.22, 0.01, -0.05, -0.07),
  stringsAsFactors = FALSE
)

save(renewal_book, file = file.path(out, "renewal_book.rda"), compress = "xz")
save(plan_history, file = file.path(out, "plan_history.rda"), compress = "xz")
cat("renewals:", nrow(renewal_book), "of which", paste(names(table(status)), table(status), collapse = ", "), "\n")
