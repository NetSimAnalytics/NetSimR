##############
#Checks of the arguments of the package's functions
##############

# Shared by the methods: that arguments are numbers, positive where they must be, recycled to
# a common length, and the result given back the shape of its arguments.

# Stops with a clear error when an argument is not numeric. Arguments that are all NA (of
# any type) pass, so that they give NA results like the base R distribution functions. The
# error names the calling function.
check_numeric <- function(...) {
  args <- list(...)
  for (name in names(args)) {
    value <- args[[name]]
    if (!is.numeric(value) && !all(is.na(value))) {
      stop(simpleError(paste(name, "must be numeric"), sys.call(-1)))
    }
  }
  invisible(NULL)
}

# Stops with a clear error when an argument is not numeric, or has a value that is not NA
# and not positive (negative, with allow_zero = TRUE). NA values pass, so that they give NA
# results like the base R distribution functions. The error names the calling function.
check_positive <- function(..., allow_zero = FALSE) {
  args <- list(...)
  for (name in names(args)) {
    value <- args[[name]]
    # without this, text reaches arithmetic ("non-numeric argument to binary operator") or
    # is compared as text
    if (!is.numeric(value) && !all(is.na(value))) {
      stop(simpleError(paste(name, "must be numeric"), sys.call(-1)))
    }
    invalid <- if (allow_zero) value < 0 else value <= 0
    if (any(invalid, na.rm = TRUE)) {
      stop(simpleError(paste(name, if (allow_zero) "must be non-negative" else "must be positive"), sys.call(-1)))
    }
  }
  invisible(NULL)
}

# Recycles every argument to a common length, like the base R distribution functions: the
# longest length, or 0 when any argument has length 0. Lengths that do not recycle are an
# error, which names the calling function (or .call, when given). The first argument of the
# common length is kept, so that restore_shape() can give the result its names or dimensions.
recycle_arguments <- function(..., .call = sys.call(-1)) {
  args <- list(...)
  argLengths <- lengths(args)
  n <- if (any(argLengths == 0)) 0L else max(argLengths)
  if (n > 0 && any(n %% argLengths != 0)) {
    stop(simpleError("the arguments' lengths are not multiples of each other, so they cannot be recycled", .call))
  }
  # the input checks let non-numeric arguments through only when they are all NA (e.g.
  # NA_character_); as numbers they give NA rather than an error in the arithmetic
  recycled <- lapply(args, function(arg) rep_len(if (is.numeric(arg)) as.vector(arg) else as.numeric(as.vector(arg)), n))
  attr(recycled, "template") <- args[[which(argLengths == n)[1]]]
  recycled
}

# Returns a numeric result (numeric(0) rather than ifelse()'s logical(0) for zero-length
# arguments) with the names or dimensions of the argument kept by recycle_arguments().
# A missing value in any argument gives NA, as in the base R distribution functions, also
# where a branch for an infinite amount or a heavy tail would give 0, 1 or Inf.
restore_shape <- function(result, args) {
  template <- attr(args, "template")
  result <- as.numeric(result)
  if (length(result) && length(args)) result[Reduce(`|`, lapply(args, is.na))] <- NA
  if (is.null(dim(template))) {
    names(result) <- names(template)
  } else {
    dim(result) <- dim(template)
    dimnames(result) <- dimnames(template)
  }
  result
}

# The distribution functions of a sliced severity: a body distribution below the slice point
# and a Pareto tail above it that holds the body's probability of exceeding the slice point.
# pbody(x, lower.tail, log.p), qbody(p, lower.tail, log.p) and dbody(x, log) are the body's
# functions with its parameters filled in, so they take vectors of the full recycled length.
sliced_p <- function(x, SlicePoint, shape, pbody, lower.tail, log.p) {
  out <- pbody(x, lower.tail, log.p)
  tail <- which(x > SlicePoint)
  if (length(tail)) {
    # the survival up * (SlicePoint / x)^shape, on the log scale so that it keeps its relative
    # precision far into the tail, also where up itself is too small or too near 1 for a double
    log_s <- pbody(SlicePoint, FALSE, TRUE)[tail] + shape[tail] * log(SlicePoint[tail] / x[tail])
    out[tail] <- if (lower.tail) {
      if (log.p) ifelse(log_s > -log(2), log(-expm1(log_s)), log1p(-exp(log_s))) else -expm1(log_s)
    } else if (log.p) log_s else exp(log_s)
  }
  out
}

sliced_q <- function(p, SlicePoint, shape, pbody, qbody, lower.tail, log.p) {
  out <- qbody(p, lower.tail, log.p)
  # the log of the probability of a larger claim, 1 - q for a lower-tail probability, computed
  # without losing the precision of a q close to 1 or of a very small upper tail. Probabilities
  # outside [0, 1] are left to the body's quantile function, which gives NaN with a warning
  log_upper <- suppressWarnings(if (lower.tail) {if (log.p) log(-expm1(p)) else log1p(-p)} else if (log.p) p else log(p))
  log_up <- pbody(SlicePoint, FALSE, TRUE)
  tail <- which(log_upper < log_up)
  out[tail] <- SlicePoint[tail] * exp((log_up[tail] - log_upper[tail]) / shape[tail])
  out
}

sliced_d <- function(x, SlicePoint, shape, pbody, dbody, log) {
  out <- dbody(x, log)
  tail <- which(x > SlicePoint)
  if (length(tail)) {
    # the Pareto density shape * SlicePoint^shape / x^(shape + 1), written with the ratio
    # SlicePoint / x so that the powers do not overflow for large slice points or shapes
    log_d <- pbody(SlicePoint, FALSE, TRUE)[tail] + log(shape[tail]) - log(x[tail]) +
      shape[tail] * log(SlicePoint[tail] / x[tail])
    out[tail] <- if (log) log_d else exp(log_d)
  }
  out
}

# n as in the base random number functions: a vector longer than 1 gives that many values
sliced_n <- function(n) {
  if (length(n) > 1) return(length(n))
  if (length(n) != 1 || !is.numeric(n) || is.na(n) || n < 0 || !is.finite(n)) stop("invalid arguments: n must be a non-negative number", call. = FALSE)
  floor(n)
}

# A probability strictly between 0 and 1, such as the level of a VaR.
check_probability <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x <= 0 || x >= 1) stop(name, " must be a probability between 0 and 1.", call. = FALSE)
  invisible(x)
}

# The seed of a simulation: a whole number that set.seed() takes, or NULL for none.
check_seed <- function(seed) {
  if (is.null(seed)) return(invisible(NULL))
  if (!is.numeric(seed) || length(seed) != 1 || !is.finite(seed) || seed != round(seed) || abs(seed) > .Machine$integer.max) {
    largest <- format(.Machine$integer.max, big.mark = ",", scientific = FALSE)
    stop("seed must be a whole number from -", largest, " to ", largest, ", or NULL.", call. = FALSE)
  }
  invisible(seed)
}

# A whole number of at least `least`.
check_whole <- function(x, name, least = 1) {
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < least || x != round(x)) {
    stop(name, " must be a whole number of at least ", least, ".", call. = FALSE)
  }
  invisible(x)
}

# The number of reinstatements of a layer: Inf for no limit.
check_reinstatements <- function(x) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x < 0 || (is.finite(x) && x != round(x))) {
    stop("reinstatements must be a whole number of at least 0, or Inf.", call. = FALSE)
  }
  invisible(x)
}

# The number of latest calendar periods an average of a triangle uses, NULL for all.
check_periods <- function(periods) {
  if (!is.null(periods) && (!is.numeric(periods) || length(periods) != 1 || !is.finite(periods) || periods < 1 || periods != round(periods))) {
    stop("periods must be a whole number of at least 1, or NULL for all.", call. = FALSE)
  }
  invisible(periods)
}

# Each argument must be TRUE or FALSE, as lower.tail, log.p and log are in base R.
check_flag <- function(..., .call = sys.call(-1)) {
  args <- list(...)
  for (name in names(args)) {
    x <- args[[name]]
    if (!is.logical(x) || length(x) != 1 || is.na(x)) stop(simpleError(paste0("'", name, "' must be TRUE or FALSE"), .call))
  }
  invisible(TRUE)
}
