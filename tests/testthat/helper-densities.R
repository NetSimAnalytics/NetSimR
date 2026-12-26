#Densities the tests check the fits against: the log densities of the Burr and the generalised
#Pareto, and the density of a zero-inflated count (`base_d` is the base distribution's)

# log f(x), for x > 0
burr_log_density <- function(x, alpha, gamma, scale) {
  z <- gamma * (log(x) - log(scale))
  log(alpha) + log(gamma) - log(x) + z - (alpha + 1) * log1pexp(z)
}

# log f(x), for x above the location (and below the end of the tail for a negative shape)
gpd_log_density <- function(x, location, scale, shape) {
  z <- (x - location) / scale
  if (abs(shape) < 1e-9) return(-log(scale) - z)
  inside <- shape * z > -1
  out <- rep(-Inf, length(z))
  out[inside] <- -log(scale) - (1 / shape + 1) * log1p(shape * z[inside])
  out
}

dft_zero_inflated_d <- function(x, zero, base_d) (x == 0) * zero + (1 - zero) * base_d(x)
