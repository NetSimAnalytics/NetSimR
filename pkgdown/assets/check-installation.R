# Checks that NetSimR, as installed on this computer, gives known results, and writes a record of it.
#
#   source("https://netsimr.netsimanalytics.com/check-installation.R")
#
# or download the file, read it and source it. It needs only NetSimR (0.4.0 or later), sends nothing
# anywhere, and writes one text file, netsimr-check-<version>-<date>.txt, in the working directory.
# The expected values are those printed in the papers named, or are worked out here from the
# formulas with base R alone, without NetSimR.

netsimr_check <- local({
  results <- NULL
  check <- function(what, against, value, expected, tolerance) {
    gap <- if (tolerance == 0) max(abs(value - expected)) else max(abs(value - expected) / abs(expected))
    results <<- rbind(results, data.frame(check = what, against = against, difference = formatC(gap, format = "g", digits = 2),
                                          allowed = formatC(tolerance, format = "g", digits = 1), passed = isTRUE(gap <= tolerance)))
  }

  # reserving: the figures printed by Mack (1994, 1993) and Merz and Wuthrich's method on the same triangle
  raa <- NetSimR::chain_ladder(NetSimR::raa_triangle, sigma = "Mack")
  check("RAA reserve and standard error", "Mack (1994)", round(raa$total[c("ibnr", "se")]), c(52135, 26909), 0)
  taylor <- NetSimR::chain_ladder(NetSimR::taylor_ashe_triangle, sigma = "Mack")$by_origin$ibnr[-1]
  check("Taylor and Ashe reserves by year, thousands", "Mack (1993)", round(taylor / 1000),
        c(95, 470, 710, 985, 1419, 2178, 3920, 4279, 4626), 0)

  # claim sizes: the capped mean is the integral of the survival function
  capped <- function(survival, cap) stats::integrate(survival, 0, cap, rel.tol = 1e-10, subdivisions = 1000L)$value
  check("LogNormal capped mean", "Numerical integration", NetSimR::lnorm_capped_mean(20000, 8, 1.2),
        capped(function(x) stats::plnorm(x, 8, 1.2, lower.tail = FALSE), 20000), 1e-6)
  check("Gamma capped mean", "Numerical integration", NetSimR::gamma_capped_mean(20000, 0.8, 1 / 5000),
        capped(function(x) stats::pgamma(x, 0.8, 1 / 5000, lower.tail = FALSE), 20000), 1e-6)
  check("Pareto capped mean", "Numerical integration", NetSimR::pareto_capped_mean(20000, 1000, 1.5),
        1000 + stats::integrate(function(x) (1000 / x)^1.5, 1000, 20000, rel.tol = 1e-10)$value, 1e-6)

  # reinsurance: Bernegger's formula of the Swiss Re curve c = 3
  b <- exp(3.1 - 0.15 * 3 * (1 + 3))
  g <- exp((0.78 + 0.12 * 3) * 3)
  x <- c(0.05, 0.25, 0.5, 0.9)
  check("Swiss Re exposure curve, c = 3", "Bernegger (1997)", NetSimR::swiss_re_curve(x, 3),
        log(((g - 1) * b + (1 - g * b) * b^x) / (1 - b)) / log(g * b), 1e-10)

  # simulation: the mean and standard deviation of a Poisson-Gamma total, within simulation error
  years <- 100000
  total <- NetSimR::simulate_claims(years, "Poisson", 5, "Gamma", c(2, 1000), seed = 1)$total_claims
  mean_total <- 5 * 2 * 1000
  sd_total <- sqrt(5 * (2 + 2^2) * 1000^2)
  check("Mean of 100,000 simulated years", "Closed formula", mean(total), mean_total, 4 * sd_total / sqrt(years) / mean_total)
  check("Their standard deviation", "Closed formula", stats::sd(total), sd_total, 0.02)

  # Solvency II: one segment, by the formula of Article 117 (motor liability's 10% and 9%)
  capital <- NetSimR::sii_premium_reserve_risk(data.frame(segment = 1, premium = 100, reserve = 80))$total[["capital"]]
  check("Premium and reserve risk of one segment", "Regulation 2015/35", capital, 3 * sqrt(10^2 + 10 * 7.2 + 7.2^2), 1e-10)

  # pricing: a Tweedie model of one factor gives each level its own average loss cost
  policies <- NetSimR::motor_policies
  model <- stats::glm(claim_cost / exposure ~ region, family = NetSimR::tweedie_family(1.5), data = policies,
                      weights = exposure, control = stats::glm.control(epsilon = 1e-10, maxit = 100))
  average <- tapply(policies$claim_cost, policies$region, sum) / tapply(policies$exposure, policies$region, sum)
  check("Tweedie model of one factor", "The averages by level",
        stats::predict(model, data.frame(region = names(average)), type = "response"), average, 1e-6)

  version <- as.character(utils::packageVersion("NetSimR"))
  passed <- all(results$passed)
  verdict <- if (passed) paste("All", nrow(results), "checks passed.") else
    paste(sum(!results$passed), "of", nrow(results), "checks FAILED. Please report it: https://github.com/NetSimAnalytics/NetSimR/issues")
  wide <- options(width = 140)
  on.exit(options(wide))
  table <- utils::capture.output(print(results, row.names = FALSE, right = FALSE))
  record <- c(paste("Installation check of NetSimR", version), format(Sys.time(), "%Y-%m-%d %H:%M %Z"), "",
              table, "", verdict, "",
              utils::capture.output(utils::sessionInfo()))
  file <- paste0("netsimr-check-", version, "-", Sys.Date(), ".txt")
  writeLines(record, file)
  cat(table, "", sep = "\n")
  cat(verdict, "\nRecord written to ", file.path(getwd(), file), "\n", sep = "")
  invisible(list(passed = passed, results = results, file = file))
})
