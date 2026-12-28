# Rating tables and scoring of the GLM fitting tool: the fitted model as a base rate and a
# table of relativities for each rating factor, which pricing systems load, and the model's
# predictions for a new file of policies.

# The values a rating table shows for a variable of the data: each level of a factor (or
# text, or TRUE/FALSE), and for a number each of its values when it has at most `max_values`
# of them (100 by default), otherwise `max_values` quantiles from the smallest to the largest, rounded to
# three significant digits, or to as many as keep them apart (a latitude, or a date as a number, has
# its range within its fourth digit). `exact` says whether the values are all the data's.
glm_rating_values <- function(x, max_values = 100, levels = NULL) {
  if (!is.null(levels)) return(list(values = levels, exact = TRUE))
  if (is.logical(x)) return(list(values = c(FALSE, TRUE), exact = TRUE))
  if (is.character(x) || is.factor(x)) {
    return(list(values = if (is.factor(x)) levels(droplevels(x)) else sort(unique(x[!is.na(x)])), exact = TRUE))
  }
  present <- sort(unique(x[is.finite(x)]))
  if (length(present) <= max_values) return(list(values = present, exact = TRUE))
  quantiles <- unique(stats::quantile(x, seq(0, 1, length.out = max_values), na.rm = TRUE, names = FALSE))
  digits <- 3
  while (digits < 15 && anyDuplicated(signif(quantiles, digits))) digits <- digits + 1
  grid <- unique(signif(quantiles, digits))
  # rounding can step past the range of the data, where a spline is extrapolated
  grid <- pmin(pmax(grid, present[1]), present[length(present)])
  list(values = unique(grid), exact = FALSE)
}

# The values of a number shown at quantiles, with more of them where the straight line between two would
# misread the curve by over 0.5%: past the last quantile but one, where a few policies are far apart, and at
# the jump of a band. `x` are the data's values and `effect` gives the effect at given values, a column
# for each combination of the other variables, a relativity's logarithm when `relative`.
glm_filled_values <- function(values, x, effect, relative = TRUE, most = 100) {
  known <- sort(unique(x))
  ends <- range(known)
  if (length(values) < 2 || length(values) >= length(known)) return(values)
  if (length(known) > 1000) {
    digits <- -floor(log10(diff(ends) / 500))
    known <- c(stats::quantile(known, seq(0, 1, length.out = 500), names = FALSE, type = 1), seq(ends[1], ends[2], length.out = 500))
    known <- sort(unique(pmin(pmax(round(known, digits), ends[1]), ends[2])))
  }
  at_known <- as.matrix(effect(known))
  at_values <- as.matrix(effect(values))
  # (0.5% of a relativity, or of the range of the effects with a link that has none)
  tolerance <- 0.005 * if (relative) 1 else diff(range(at_known, finite = TRUE))
  for (round in seq_len(20)) {
    off <- vapply(seq_len(ncol(at_known)), function(k) abs(stats::approx(values, at_values[, k], xout = known, rule = 2)$y - at_known[, k]), numeric(length(known)))
    off <- apply(matrix(off, nrow = length(known)), 1, max)
    off[!is.finite(off)] <- 0
    if (most < 1 || max(off) <= tolerance) break
    # the value furthest off between each two shown
    furthest <- vapply(split(seq_along(known), findInterval(known, values)), function(i) i[which.max(off[i])], integer(1))
    furthest <- furthest[off[furthest] > tolerance]
    furthest <- utils::head(furthest[order(-off[furthest])], most)
    most <- most - length(furthest)
    o <- order(c(values, known[furthest]))
    values <- c(values, known[furthest])[o]
    at_values <- rbind(at_values, at_known[furthest, , drop = FALSE])[o, , drop = FALSE]
  }
  values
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

# The bands of a number that a model uses only through cut() with the breaks given: the breaks, which end of
# a band is in it, `typical`, a middle value of the data in each band, named by the band's text, and
# `base`, that of the median's band. NULL for a number used in any other way, whose effect is a curve or a line.
glm_bands_of <- function(model, variable, x) {
  if (!is.numeric(x)) return(NULL)
  env <- environment(stats::formula(model))
  cuts <- list()
  only <- TRUE
  walk <- function(e) {
    if (is.name(e)) {
      if (identical(as.character(e), variable)) only <<- FALSE
    } else if (is.call(e) && identical(e[[1]], quote(cut)) && variable %in% all.vars(e)) {
      cuts[[length(cuts) + 1]] <<- as.list(match.call(cut.default, e))[-1]
    } else if (is.call(e)) {
      for (part in as.list(e)[-1]) walk(part)
    }
  }
  for (label in attr(stats::terms(model), "term.labels")) walk(str2lang(label))
  if (!only || !length(cuts)) return(NULL)
  read <- function(cut) {
    if (!identical(cut$x, as.name(variable))) return(NULL)
    value <- function(name, empty) if (is.null(cut[[name]])) empty else eval(cut[[name]], env)
    list(breaks = sort(as.numeric(value("breaks", NULL))), right = isTRUE(value("right", TRUE)), lowest = isTRUE(value("include.lowest", FALSE)))
  }
  cuts <- lapply(cuts, function(cut) tryCatch(read(cut), error = function(e) NULL))
  first <- cuts[[1]]
  # (cuts of the same range, which take the same end of a band, are bands between the breaks of them all)
  alike <- vapply(cuts, function(b) length(b$breaks) > 1 && identical(b[c("right", "lowest")], first[c("right", "lowest")]) &&
                    identical(range(b$breaks), range(first$breaks)), logical(1))
  if (!all(alike)) return(NULL)
  bands <- list(breaks = sort(unique(unlist(lapply(cuts, `[[`, "breaks")))), right = first$right, lowest = first$lowest)
  at <- factor(glm_band_text(bands, x), levels = glm_bands_text(bands$breaks, bands$right, bands$lowest, ""))
  typical <- vapply(split(x, droplevels(at)), function(v) as.numeric(sort(v)[ceiling(length(v) / 2)]), numeric(1))
  # (a band whose only rows were left out of the fit has no rate)
  known <- !glm_known_levels(model, stats::setNames(data.frame(unname(typical)), variable))$unseen
  bands$typical <- typical[known]
  if (!any(known)) return(NULL)
  within <- x[as.character(at) %in% names(bands$typical)]
  bands$base <- bands$typical[[glm_band_text(bands, within[which.min(abs(within - stats::median(within)))])]]
  bands
}

# The band each number is in, as text: NA for one in none
glm_band_text <- function(bands, x) {
  at <- as.integer(cut(x, bands$breaks, right = bands$right, include.lowest = bands$lowest))
  glm_bands_text(bands$breaks, bands$right, bands$lowest, "")[at]
}

# The bands between breaks in words: "Up to 15,200", "Over 15,200 to 23,500", "Over 30,700" (each takes its
# upper limit, or its lower one when `right` is FALSE: "15,200 to under 23,500"; with `lowest` the band at the
# end takes both)
glm_bands_text <- function(breaks, right = TRUE, lowest = FALSE, big.mark = ",") {
  text <- vapply(breaks, function(b) format(b, digits = 15, big.mark = big.mark, scientific = FALSE, trim = TRUE), character(1))
  n <- length(breaks)
  from <- text[-n]
  to <- text[-1]
  out <- if (right) paste("Over", from, "to", to) else paste(from, "to under", to)
  if (lowest) out[if (right) 1 else n - 1] <- if (right) paste(from[1], "to", to[1]) else paste(from[n - 1], "to", to[n - 1])
  if (breaks[n] == Inf) out[n - 1] <- if (right) paste("Over", from[n - 1]) else paste(from[n - 1], "or over")
  if (breaks[1] == -Inf) out[1] <- if (right) paste("Up to", to[1]) else paste("Under", to[1])
  out
}

# The limits of bands written by glm_bands_text() without thousands separators, a row per text, or NULL
# when a text is not a band's
glm_band_limits <- function(text) {
  number <- "(-?[0-9.]+)"
  shapes <- c(paste0("Over ", number, " to ", number), paste0(number, " to under ", number), paste0(number, " to ", number),
              paste0("Up to ", number), paste0("Under ", number), paste0("Over ", number), paste0(number, " or over"))
  kind <- vapply(text, function(x) match(TRUE, vapply(paste0("^", shapes, "$"), grepl, logical(1), x = x)), integer(1), USE.NAMES = FALSE)
  if (!length(kind) || anyNA(kind)) return(NULL)
  found <- regmatches(text, gregexpr("-?[0-9.]+", text))
  first <- as.numeric(vapply(found, `[`, character(1), 1))
  second <- as.numeric(vapply(found, function(x) x[length(x)], character(1)))
  data.frame(band = text, from = ifelse(kind %in% 4:5, -Inf, first), to = ifelse(kind %in% 6:7, Inf, second),
             from_included = kind %in% c(2, 3, 7), to_included = kind %in% c(1, 3, 4), stringsAsFactors = FALSE)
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
# A number the model uses only in bands (cut() with its breaks) has a row per band, not per value: `bands`
# has the bands of each such number (glm_bands_of()). `points` names those to show at their values
# all the same, as a curve through the bands needs them. `codes` names the numbers made levels by factor().
# `shown_at` are the values each factor is shown at, those of another table (its "values" attributes).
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
glm_rate_table <- function(model, data, max_values = 100, points = character(0), shown_at = NULL) {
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
  taken <- intersect(variables, glm_table_columns)
  if (length(taken)) {
    stop("the column '", taken[1], "' has the name of a column of the table itself: rename it in the file (", taken[1], "_1, say) and fit the model again",
         call. = FALSE)
  }
  # (a workbook's dates are numbers to glm(), with nothing to show a rate at)
  dates <- variables[vapply(data[variables], inherits, logical(1), what = c("Date", "POSIXct"))]
  if (length(dates)) {
    stop("the column '", dates[1], "' has dates, which have no rate table: put a number made of them in the file, such as the year or the age in years, ",
         "and fit the model with it", call. = FALSE)
  }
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
        # (whole numbers stay so: as a level 200000 is "200000" of a whole number and "2e+05" of another)
        return(if (all(is.finite(numbers))) if (is.integer(complete[[v]])) as.integer(numbers) else numbers)
      }
    }
    if (is.logical(complete[[v]])) as.logical(known) else known
  }
  bands <- lapply(stats::setNames(nm = setdiff(variables, points)), function(v) glm_bands_of(model, v, complete[[v]]))
  bands <- Filter(Negate(is.null), bands)
  by_level <- vapply(stats::setNames(variables, variables), function(v) !is.null(levels_of(v)), logical(1))
  # (a band is at its typical value until the effects are found, and then has its text)
  shown <- lapply(stats::setNames(variables, variables), function(v) {
    glm_rating_values(complete[[v]], max_values, if (is.null(bands[[v]])) levels_of(v) else unname(bands[[v]]$typical))
  })
  base <- lapply(stats::setNames(variables, variables), function(v) {
    if (is.null(bands[[v]])) glm_rating_base(complete[[v]], shown[[v]]$values) else bands[[v]]$base
  })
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
    p <- tryCatch(suppressWarnings(stats::predict(model, newdata = rows, type = "terms")), error = function(e) {
      new <- regmatches(conditionMessage(e), regexec("^factor (.*) has new levels? (.*)$", conditionMessage(e)))[[1]]
      if (!length(new)) stop(e)
      stop("no row the model was fitted to is at ", new[3], " of ", new[2], ", so it has no rate there. Group its levels or bands",
           if (grepl("^interaction\\(", new[2])) ", or write the interaction with *", call. = FALSE)
    })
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
  name_of <- function(key) paste(strsplit(key, "\r", fixed = TRUE)[[1]], collapse = " \u00d7 ")
  factors <- lapply(groups, function(key) {
    vars <- strsplit(key, "\r", fixed = TRUE)[[1]]
    in_group <- labels[keys == key]
    # a number in an interaction shows fewer values, so the table stays readable (not a
    # number made a factor, whose every level has its own coefficient)
    values <- lapply(stats::setNames(vars, vars), function(v) {
      s <- shown[[v]]
      if (length(vars) > 1 && !by_level[[v]] && is.null(bands[[v]]) && is.numeric(s$values) && length(s$values) > 12) {
        # (with the base, where the table is 1)
        s$values <- sort(union(glm_rating_values(complete[[v]], 12)$values, base[[v]]))
      }
      s$values
    })
    curve <- vars[vapply(vars, function(v) is.numeric(values[[v]]) && !by_level[[v]] && is.null(bands[[v]]), logical(1))]
    if (!is.null(shown_at)) {
      values <- shown_at[[name_of(key)]]
    } else {
      # each number at the values of the others, and two curves twice, as each then has new values. The table has a
      # row for every combination, so two curves get fewer values and three none
      most <- c(max_values, min(max_values, 25))[length(curve)]
      if (length(curve) %in% 1:2) for (number in rep(curve, length(curve))) {
        # (none past the ends of the number's own table, which an interaction is read beside)
        x <- complete[[number]]
        within <- x >= min(shown[[number]]$values) & x <= max(shown[[number]]$values)
        values[[number]] <- glm_filled_values(values[[number]], x[within], function(x) {
          # (the number's values are the rows of each column)
          grid <- expand.grid(c(stats::setNames(list(x), number), values[setdiff(vars, number)]), KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
          matrix(anchored(vars, grid[vars]), nrow = length(x))
        }, relative = !is.na(relativity_name), most = most)
      }
    }
    grid <- expand.grid(values, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    effect <- anchored(vars, grid)
    is_base <- Reduce(`&`, lapply(vars, function(v) {
      if (is.numeric(grid[[v]])) grid[[v]] == base[[v]] else as.character(grid[[v]]) == as.character(base[[v]])
    }))
    effect[abs(effect) < 1e-12] <- 0
    exact <- all(vapply(vars, function(v) !is.numeric(grid[[v]]) || !is.null(bands[[v]]) || all(complete[[v]] %in% values[[v]]), logical(1)))
    for (v in intersect(vars, names(bands))) grid[[v]] <- glm_band_text(bands[[v]], grid[[v]])
    rows <- if (exact) {
      as_shown <- function(v, x) if (is.numeric(x) && !is.null(bands[[v]])) glm_band_text(bands[[v]], x) else as.character(x)
      key_of <- function(d) do.call(paste, c(lapply(vars, function(v) as_shown(v, d[[v]])), sep = "\r"))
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
    attr(out, "values") <- values
    out
  })
  names(factors) <- vapply(groups, name_of, character(1))
  for (v in names(bands)) base[[v]] <- glm_band_text(bands[[v]], base[[v]])
  list(factors = factors, base = base, bands = bands, codes = variables[by_level & vapply(variables, function(v) is.numeric(complete[[v]]), logical(1))],
       constant = constant, base_rate = model$family$linkinv(constant),
       base_odds = if (link == "logit") exp(constant),
       link = link, relativity = relativity_name, offset = offset_vars,
       exact = all(vapply(factors, function(f) isTRUE(attr(f, "exact")), logical(1))))
}

# The variables of a rating factor's table: its columns but the effects and what goes with them.
glm_table_columns <- c("effect", "relativity", "base", "rows")
glm_factor_variables <- function(f) setdiff(names(f), glm_table_columns)

# What to say of the values that a table rates at next to nothing, as the model has no claims for them: NULL without any.
glm_rates_of_nothing <- function(rates) {
  if (is.na(rates$relativity)) return(NULL)
  found <- unlist(lapply(names(rates$factors), function(name) {
    f <- rates$factors[[name]]
    # (against the largest: when it is the base level that has no claims, all the others are millions of times it)
    i <- which(f$relativity < 1e-4 * max(1, f$relativity[is.finite(f$relativity)]))
    if (!length(i)) return(NULL)
    values <- do.call(paste, c(lapply(glm_factor_variables(f), function(v) glm_shown_values(f[[v]])[i]), sep = ", "))
    rows <- ifelse(is.na(f$rows[i]), "", paste0(" (", netsimr_count(f$rows[i]), ifelse(f$rows[i] == 1, " row)", " rows)")))
    paste0(name, " = ", paste(utils::head(paste0(values, rows), 5), collapse = "; "), if (length(i) > 5) paste(" and", length(i) - 5, "more"))
  }))
  if (is.null(found)) return(NULL)
  paste0("Rated at next to nothing, as the model has no claims for them: ", paste(found, collapse = "; "),
         ". Group them with other values, or give them a relativity of your own in the refinements, before you price with these rates.")
}

# The values of a rating factor as text, a number written out in full (100000, never 1e+05),
# each on its own so that a rating engine can join on them
glm_level_text <- function(x) {
  if (!is.numeric(x)) return(as.character(x))
  vapply(x, function(v) if (is.na(v)) NA_character_ else format(v, scientific = FALSE, digits = 15, trim = TRUE), character(1))
}

# How far a rate table is from the model, or the tariff, that it is of, at the rows it was fitted to (`data`,
# glm_rows_used()): the largest and the average difference of the prediction without its offset, as a share of
# it (of the odds with the logit link), or as it is with a link that has no relativity (`relative` FALSE).
# A table with every value of the data (`exact`) has none but rounding.
glm_table_error <- function(rates, model, data) {
  fitted <- if (inherits(model, "netsimr_tariff")) model$model else model
  offset <- if (inherits(model, "netsimr_tariff")) model$original$offset else model$offset
  effect <- fitted$linear.predictors - if (is.null(offset)) 0 else offset
  table <- rates$constant + Reduce(`+`, lapply(names(rates$factors), function(name) glm_effect_at(rates, name, data)), 0)
  relative <- !is.na(rates$relativity)
  off <- abs(if (relative) expm1(table - effect) else fitted$family$linkinv(table) - fitted$family$linkinv(effect))
  off <- off[is.finite(off)]
  if (!length(off)) return(NULL)
  list(largest = max(off), average = mean(off), rows = length(off), relative = relative, exact = isTRUE(rates$exact),
       of = if (identical(rates$link, "logit")) "odds" else "prediction")
}

# One of its two figures as text, for within a sentence
glm_table_error_value <- function(off, which = "largest") {
  x <- off[[which]]
  if (off$exact) return("None")
  if (!off$relative) return(netsimr_fmt(x, 3))
  if (x < 1e-4) "under 0.01%" else paste0(netsimr_fmt(100 * x, 2), "%")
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
  # a column of text where the model has numbers (a file with "n/a" for a missing age)
  fitted <- glm_match_types(if (inherits(model, "netsimr_tariff")) model$original else model, data[needed])
  classes <- attr(tt, "dataClasses")
  columns <- glm_class_columns(classes, needed)
  for (v in needed[vapply(fitted, is.character, logical(1))]) {
    uses <- vapply(columns, function(x) v %in% x, logical(1))
    kind <- classes[uses]
    has <- if (any(!kind %in% c("character", "factor", "logical") | grepl("^cut\\(", names(kind)))) "numbers" else if ("logical" %in% kind) "TRUE and FALSE"
    if (!is.null(has)) stop("the file's column '", v, "' has text, such as '", stats::na.omit(fitted[[v]])[1], "', where the model has ", has, call. = FALSE)
  }
  predicted <- glm_predict_all(model, data)
  out <- data
  name <- if (column %in% names(out)) make.unique(c(names(out), paste0("model_", column)))[ncol(out) + 1] else column
  out[[name]] <- predicted$predicted
  incomplete <- !stats::complete.cases(data[needed])
  # (the rest: a number outside the breaks of cut(), or the logarithm of one that is not positive)
  outside <- !is.finite(predicted$predicted) & !incomplete & !glm_known_levels(if (inherits(model, "netsimr_tariff")) model$original else model, data)$unseen
  list(data = out, column = name, predicted = sum(is.finite(predicted$predicted)), unseen = predicted$unseen,
       incomplete = sum(incomplete), outside = sum(outside), total = nrow(data))
}
