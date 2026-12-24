# Rating tables and scoring of the GLM fitting tool: the fitted model as a base rate and a
# table of relativities for each rating factor, which pricing systems load, and the model's
# predictions for a new file of policies.

# The values a rating table shows for a variable of the data: each level of a factor (or
# text, or TRUE/FALSE), and for a number each of its values when it has at most `max_values`
# of them (100 by default), otherwise `max_values` quantiles from the smallest to the largest, rounded to
# three significant digits. `exact` says whether the values are all the data's.
glm_rating_values <- function(x, max_values = 100, levels = NULL) {
  if (!is.null(levels)) return(list(values = levels, exact = TRUE))
  if (is.logical(x)) return(list(values = c(FALSE, TRUE), exact = TRUE))
  if (is.character(x) || is.factor(x)) {
    return(list(values = if (is.factor(x)) levels(droplevels(x)) else sort(unique(x[!is.na(x)])), exact = TRUE))
  }
  present <- sort(unique(x[is.finite(x)]))
  if (length(present) <= max_values) return(list(values = present, exact = TRUE))
  grid <- unique(signif(stats::quantile(x, seq(0, 1, length.out = max_values), na.rm = TRUE, names = FALSE), 3))
  # rounding can step past the range of the data, where a spline is extrapolated
  grid <- pmin(pmax(grid, present[1]), present[length(present)])
  list(values = unique(grid), exact = FALSE)
}

# The base value of a variable, at which its relativity is 1: the most common level of a
# factor, and the value closest to the median of a number, among the values shown.
glm_rating_base <- function(x, values) {
  if (is.numeric(x) && is.numeric(values)) {
    return(values[which.min(abs(values - stats::median(x, na.rm = TRUE)))])
  }
  counts <- table(factor(as.character(x), levels = as.character(values)))
  values[which.max(counts)]
}

# The rating table of a fitted GLM: its terms grouped by the columns of the data they use
# (age and I(age^2), or ns(age, 4), make one factor; age:region another), the effect of each
# group on the linear predictor at each value of its columns, and the base rate. The
# effects come from predict(type = "terms"), so any term the formula allows is covered:
# splines, polynomials, bands and interactions. With the log link the relativities
# multiply: the prediction of a policy is the base rate times its relativity in every
# rating factor (times its exposure, with an offset), exactly so for values the table
# shows. With the logit link exp(effect) is an odds ratio; with other links the effects
# add up on the scale of the link and there is no relativity.
#
# model is a fit of the tool, data the rows it was fitted to. Returns a list: `factors`,
# one data frame per rating factor (a column per variable, then effect, relativity, base and
# rows, the number of rows of the data at that value, NA for a number shown at quantiles);
# `base`, the base value of each variable; `base_rate`, the prediction at the base values
# per unit of exposure (or the base linear predictor's inverse with another link);
# `base_odds`, exp(constant) with the logit link (the odds ratios multiply it);
# `constant`, the base linear predictor; `link` and `relativity`, the name of exp(effect)
# ("relativity", "odds ratio" or NA); and `exact`, whether every number's values are all the
# data's (then the table reproduces every prediction).
glm_rate_table <- function(model, data, max_values = 100) {
  tt <- stats::terms(model)
  labels <- attr(tt, "term.labels")
  offsets <- attr(tt, "offset")
  offset_vars <- if (length(offsets)) {
    unique(unlist(lapply(as.list(attr(tt, "variables"))[-1][offsets], all.vars)))
  } else character(0)
  link <- model$family$link
  relativity_name <- switch(link, log = "relativity", logit = "odds ratio", NA_character_)
  columns <- names(data)
  # the columns of the data each term uses
  term_vars <- lapply(labels, function(label) intersect(all.vars(str2lang(label)), columns))
  keys <- vapply(term_vars, function(v) paste(sort(v), collapse = "\r"), character(1))
  groups <- unique(keys[nzchar(keys)])
  # every set of variables within an interaction is a rating factor of its own (region and
  # vehicle for region:vehicle, even without their main effects), so the tables multiply
  # back to every prediction
  subsets_of <- function(vars) {
    unlist(lapply(seq_along(vars), function(k) {
      utils::combn(vars, k, function(s) paste(sort(s), collapse = "\r"), simplify = TRUE)
    }), use.names = FALSE)
  }
  closure <- as.character(unique(unlist(lapply(groups, function(key) subsets_of(strsplit(key, "\r", fixed = TRUE)[[1]])))))
  # in the order of the formula: a group in the place of its first term, and a set that is
  # no group's own just before the first group that contains it
  position <- vapply(closure, function(key) {
    own <- match(key, keys)
    if (!is.na(own)) return(own)
    vars <- strsplit(key, "\r", fixed = TRUE)[[1]]
    min(which(vapply(term_vars, function(v) all(vars %in% v), logical(1)))) - 0.5
  }, numeric(1))
  groups <- closure[order(position, lengths(strsplit(closure, "\r", fixed = TRUE)))]
  variables <- unique(unlist(term_vars))
  used <- intersect(c(variables, offset_vars), columns)
  complete <- data[stats::complete.cases(data[used]), , drop = FALSE]
  if (nrow(complete) == 0) stop("no row has every column the model uses")
  # the values and base of each variable; the factors' levels are those the model knows
  # (a number made a factor in the formula, such as factor(age), has the levels of that call)
  levels_of <- function(v) {
    known <- model$xlevels[[v]]
    if (is.null(known)) {
      # (only factor() and its kind: the levels of cut() are bands, not values)
      made <- names(model$xlevels)[vapply(names(model$xlevels), function(name) {
        # (a column name that is not syntactic, such as "vehicle type", does not parse)
        call <- tryCatch(str2lang(name), error = function(e) NULL)
        is.call(call) && deparse(call[[1]]) %in% c("factor", "as.factor", "ordered", "as.ordered") &&
          identical(all.vars(call), v)
      }, logical(1))]
      if (length(made) == 0) return(NULL)
      known <- model$xlevels[[made[1]]]
      if (is.numeric(complete[[v]])) {
        numbers <- suppressWarnings(as.numeric(known))
        return(if (all(is.finite(numbers))) numbers)
      }
    }
    if (is.logical(complete[[v]])) as.logical(known) else known
  }
  by_level <- vapply(stats::setNames(variables, variables), function(v) !is.null(levels_of(v)), logical(1))
  shown <- lapply(stats::setNames(variables, variables), function(v) glm_rating_values(complete[[v]], max_values, levels_of(v)))
  base <- lapply(stats::setNames(variables, variables), function(v) glm_rating_base(complete[[v]], shown[[v]]$values))
  # a row of the data at the base values, whose other columns (the offset) do not matter:
  # the effects of the terms leave out the offset
  reference <- complete[1, , drop = FALSE]
  for (v in variables) reference[[v]] <- base[[v]]
  at <- function(grid) {
    rows <- reference[rep(1, nrow(grid)), , drop = FALSE]
    for (v in names(grid)) {
      value <- grid[[v]]
      rows[[v]] <- if (is.factor(complete[[v]])) factor(value, levels = levels(complete[[v]])) else value
    }
    rownames(rows) <- NULL
    rows
  }
  term_effects <- function(rows) {
    p <- suppressWarnings(stats::predict(model, newdata = rows, type = "terms"))
    list(effects = p, constant = attr(p, "constant"))
  }
  base_terms <- term_effects(at(data.frame(row.names = 1)[1, , drop = FALSE]))
  constant <- unname(base_terms$constant) + sum(base_terms$effects)
  # The effect of a rating factor is anchored at the base: the change in the linear
  # predictor when its variables move from their base values, every other variable at its
  # base, less the effects of the smaller factors within it. So a one-way table is measured
  # at the base of the others (not at the first level of a factor, or at 0 for a number,
  # that the coefficients take), an interaction's table is 0 along its base row and column,
  # and the effects add up to the linear predictor.
  anchored <- function(vars, grid) {
    change <- unname(rowSums(term_effects(at(grid[vars]))$effects)) - sum(base_terms$effects)
    if (length(vars) > 1) {
      for (key in subsets_of(vars)) {
        inner <- strsplit(key, "\r", fixed = TRUE)[[1]]
        if (length(inner) < length(vars)) change <- change - anchored(inner, grid)
      }
    }
    change
  }
  factors <- lapply(groups, function(key) {
    vars <- strsplit(key, "\r", fixed = TRUE)[[1]]
    in_group <- labels[keys == key]
    # a number in an interaction shows fewer values, so the table stays readable (not a
    # number made a factor, whose every level has its own coefficient)
    values <- lapply(stats::setNames(vars, vars), function(v) {
      s <- shown[[v]]
      if (length(vars) > 1 && !by_level[[v]] && is.numeric(s$values) && length(s$values) > 12) {
        s <- glm_rating_values(complete[[v]], 12)
      }
      s$values
    })
    grid <- expand.grid(values, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    effect <- anchored(vars, grid)
    is_base <- Reduce(`&`, lapply(vars, function(v) {
      if (is.numeric(grid[[v]])) grid[[v]] == base[[v]] else as.character(grid[[v]]) == as.character(base[[v]])
    }))
    effect[abs(effect) < 1e-12] <- 0
    exact <- all(vapply(vars, function(v) !is.numeric(grid[[v]]) || length(values[[v]]) == length(unique(complete[[v]])),
                        logical(1)))
    rows <- if (exact) {
      key_of <- function(d) do.call(paste, c(lapply(vars, function(v) as.character(d[[v]])), sep = "\r"))
      as.numeric(table(factor(key_of(complete), levels = key_of(grid))))
    } else NA_real_
    out <- grid
    out$effect <- effect
    out$relativity <- if (is.na(relativity_name)) NA_real_ else exp(effect)
    out$base <- is_base
    out$rows <- rows
    # (the terms whose variables are all the factor's; none for a set that is only part of an
    # interaction)
    attr(out, "terms") <- if (length(in_group)) in_group else {
      labels[vapply(term_vars, function(v) all(vars %in% v), logical(1))]
    }
    attr(out, "exact") <- exact
    out
  })
  names(factors) <- vapply(groups, function(key) paste(strsplit(key, "\r", fixed = TRUE)[[1]], collapse = " \u00d7 "), character(1))
  list(factors = factors, base = base, constant = constant, base_rate = model$family$linkinv(constant),
       base_odds = if (link == "logit") exp(constant),
       link = link, relativity = relativity_name, offset = offset_vars,
       exact = all(vapply(factors, function(f) isTRUE(attr(f, "exact")), logical(1))))
}

# The variables of a rating factor's table: its columns but the effects and what goes with them.
glm_factor_variables <- function(f) setdiff(names(f), c("effect", "relativity", "base", "rows"))

# The values of a rating factor as text, a number written out in full (100000, never 1e+05),
# each on its own so that a rating engine can join on them
glm_level_text <- function(x) {
  if (!is.numeric(x)) return(as.character(x))
  vapply(x, function(v) if (is.na(v)) NA_character_ else format(v, scientific = FALSE, digits = 15, trim = TRUE), character(1))
}

# A rating table as one data frame for a CSV file: the base rate first, then a row per value
# of each rating factor (its variables' values joined with "; " for an interaction).
glm_rate_table_long <- function(rates) {
  base_text <- paste(vapply(names(rates$base), function(v) paste0(v, " = ", glm_level_text(rates$base[[v]])), character(1)),
                     collapse = "; ")
  # (with the logit link the odds ratios multiply the base odds, not the base probability)
  logit <- identical(rates$link, "logit")
  head <- data.frame(rating_factor = if (logit) "Base odds" else if (is.na(rates$relativity)) "Base prediction" else "Base rate",
                     level = base_text, effect = rates$constant,
                     relativity = if (logit) exp(rates$constant) else rates$base_rate, base = TRUE, rows = NA_real_,
                     stringsAsFactors = FALSE)
  rows <- lapply(names(rates$factors), function(name) {
    f <- rates$factors[[name]]
    vars <- glm_factor_variables(f)
    level <- if (length(vars) == 1) glm_level_text(f[[vars]]) else {
      do.call(paste, c(lapply(vars, function(v) paste0(v, " = ", glm_level_text(f[[v]]))), sep = "; "))
    }
    data.frame(rating_factor = name, level = level, effect = f$effect, relativity = f$relativity, base = f$base,
               rows = f$rows, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, c(list(head), rows))
  names(out)[names(out) == "relativity"] <- if (is.na(rates$relativity)) "relativity" else gsub(" ", "_", rates$relativity)
  rownames(out) <- NULL
  out
}

# The predictions of a model for a new file of policies: the columns the model needs are
# checked first (the offset's included), text that is mostly numbers is read as numbers as
# on import, and a row with a level the model has not seen, or a missing value, gets NA.
# Returns the data with the prediction column added, the number of rows predicted and the
# reasons for those that are not.
glm_score <- function(model, data, response = NULL, column = "prediction") {
  tt <- stats::delete.response(stats::terms(if (inherits(model, "netsimr_tariff")) model$original else model))
  needed <- setdiff(all.vars(tt), response)
  missing <- setdiff(needed, names(data))
  if (length(missing) > 0) {
    stop("the file has no column ", paste0("'", missing, "'", collapse = ", "), ", which the model needs", call. = FALSE)
  }
  predicted <- glm_predict_all(model, data)
  out <- data
  name <- if (column %in% names(out)) make.unique(c(names(out), paste0("model_", column)))[ncol(out) + 1] else column
  out[[name]] <- predicted$predicted
  incomplete <- !stats::complete.cases(data[needed])
  list(data = out, column = name, predicted = sum(is.finite(predicted$predicted)), unseen = predicted$unseen,
       incomplete = sum(incomplete), total = nrow(data))
}
