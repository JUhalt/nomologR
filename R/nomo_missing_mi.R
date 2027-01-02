# Multiple imputation as a strategy of nomo_missing() (#195) -------------------
#
# mice imputes the items, lavaan.mi fits the model to each imputed data set and
# pools the test statistic, and the functions here set the two up, choose the
# number of imputations, and turn the result into the tables every other
# strategy has. Nothing in this file runs unless `strategies` names "mi".
#
# These values are not taken from lavaan.mi's own summaries:
#
# * Standard errors. lavaan.mi's default multiplies the whole within-imputation
#   covariance matrix by one average relative increase in variance. Rubin's
#   rule for a single parameter adds that parameter's own between-imputation
#   variance, so an item with no missing values is not given the average item's
#   uncertainty. The standardized solution of each imputed data set is pooled by
#   that rule here.
# * SRMR. lavaan.mi (0.1-1) compares the pooled moments with the model as fitted
#   to the first imputed data set, so its SRMR changes with the order of the
#   imputed data sets. The mean over them does not.
# * The p value of D2. lavaan.mi's fit measures take it from the chi-square
#   distribution, which treats the denominator degrees of freedom of D2's F test
#   as infinite. With few imputations or much missing information they are few,
#   and the chi-square p value is then too small.
# * The scaled RMSEA with ordered items. lavaan can take its correction from the
#   first imputed data set (with WLSM), so it is computed from the pooled scaled
#   statistic.
# * Reliability, which lavaan.mi does not compute: the mean over the imputed
#   data sets.
#
# The values are collected while lavaan.mi fits, through its `fun` argument,
# because it does not keep the fitted models.


# The pilot's size and the smallest final number. von Hippel (2020) recommends a
# pilot of 20, and Grund et al. (2023) at least 20 imputations for the test.
nomo_missing_mi_pilot <- 20L

# The target coefficient of variation of a standard error across repeated
# imputations. It is the value von Hippel (2020, Section 3) checks the rule with.
nomo_missing_mi_cv <- 0.05

# The share of imputed data sets that must give a usable solution before the
# pooled results count as converged. A convention of nomologR: the bootstrap of
# nomo_reliability() asks the same share of its resamples.
nomo_missing_mi_usable <- 0.8


# The iterations mice runs for each imputed data set. Its default of 5 is too few
# when the items of a scale are missing for the same cases: the chains start from
# random draws that are unrelated to each other, and the relations among those
# items build up slowly. In simulated continuous data that fitted the model (four
# conditions, five data sets each), the mean factor correlation came out up to
# 2.1 standard errors below FIML's after 5 iterations, 0.4 after 20, and 0.2
# after 50 (#195). Grund et al. (2023) ran 50 for their factor model and 20 for
# their regression models, and Jia (2024) ran mice with 20. Categories take many
# times longer to impute, so ordered items have 20.
nomo_missing_mi_iterations <- c(continuous = 50L, ordered = 20L)


# What can cause a difference between multiple imputation and FIML, given the
# settings of the run (`i`, the imputation table). In the log, print(), and the
# report. FIML does not use auxiliary variables, so with them the two
# strategies assume different things of the missing data, and that is named
# before misfit.
nomo_missing_mi_cause <- function(i) {
  through <- paste(
    "FIML handles the missing values through the fitted model, and multiple",
    "imputation fills them in from a model without its factor structure"
  )
  paste(c(
    if (is.na(i$auxiliary)) {
      paste0(through, ", so the cause may be misfit of the fitted model rather than the missing data.")
    } else {
      paste0(
        "FIML does not use the auxiliary variables, so the cause may be what they tell about ",
        "the missing values, which only the imputations had. It may also be misfit of the ",
        "fitted model: ", through, "."
      )
    },
    if (i$imputations < nomo_missing_mi_pilot) {
      sprintf("With only %d imputed data sets, random variation between them may contribute too.",
              i$imputations)
    }
  ), collapse = " ")
}


# The request --------------------------------------------------------------------

nomo_missing_asks_mi <- function(strategies) {
  "mi" %in% tolower(trimws(as.character(strategies)))
}


# The checks that need no fitted model: TRUE when "mi" was asked for with
# settings it can use, FALSE when it was not asked for. nomo_run() makes them
# before its first stage, naming each setting after `prefix`, since a mistake
# would otherwise show only after every stage had run. Without `data`, the
# auxiliary variables are checked only for their form.
nomo_missing_mi_asked <- function(strategies, imputations, auxiliary, seed, data,
                                  prefix = "") {
  quoted <- function(name) paste0("`", prefix, name, "`")
  if (!nomo_missing_asks_mi(strategies)) {
    given <- c(imputations = !is.null(imputations), auxiliary = !is.null(auxiliary),
               seed = !is.null(seed))
    if (any(given)) {
      stop(
        sprintf(
          "%s %s only for multiple imputation. Add \"mi\" to %s, or leave %s out.",
          nomo_present_or(quoted(names(given)[given]), "and"),
          nomo_present_noun(sum(given), "is", "are"), quoted("strategies"),
          nomo_present_noun(sum(given), "it", "them")
        ),
        call. = FALSE
      )
    }
    return(FALSE)
  }

  if (!is.null(imputations) && (!nomo_is_whole_number(imputations) || imputations < 2)) {
    stop(
      quoted("imputations"), " must be NULL, for the two-stage rule, or one whole number ",
      "of at least 2.", call. = FALSE
    )
  }
  nomo_missing_mi_columns(auxiliary, data, quoted("auxiliary"))
  if (!is.null(seed) && !nomo_is_whole_number(seed)) {
    stop(quoted("seed"), " must be NULL or one whole number within R's integer range.", call. = FALSE)
  }
  TRUE
}


nomo_missing_mi_columns <- function(auxiliary, data, name) {
  if (is.null(auxiliary)) return(invisible(NULL))
  if (!is.character(auxiliary) || !length(auxiliary) || anyNA(auxiliary)) {
    stop(name, " must be NULL or the names of columns in `data`.", call. = FALSE)
  }
  if (is.null(data)) return(invisible(NULL))
  absent <- setdiff(auxiliary, names(data))
  if (length(absent)) {
    stop(name, " names column(s) `data` does not have: ", paste(absent, collapse = ", "), ".",
         call. = FALSE)
  }
  usable <- vapply(data[auxiliary], function(v) is.numeric(v) || is.logical(v) || is.factor(v),
                   logical(1))
  if (!all(usable)) {
    stop(name, " columns must be numeric, logical, or factors. Convert or leave out: ",
         paste(auxiliary[!usable], collapse = ", "), ".", call. = FALSE)
  }
  invisible(NULL)
}


# Checks everything `strategies = "mi"` needs before any model is refitted, and
# returns the settings of the run, or NULL when "mi" was not asked for.
nomo_missing_mi_request <- function(fit, data, strategies, imputations, auxiliary,
                                    seed, reliability) {
  if (!nomo_missing_mi_asked(strategies, imputations, auxiliary, seed, data)) return(NULL)

  variables <- as.character(lavaan::lavNames(fit$fit, type = "ov"))
  ordered <- length(fit$ordered) > 0L
  estimator <- nomo_missing_mi_estimator(fit$estimator, ordered)
  auxiliary <- unique(as.character(auxiliary))
  modeled <- intersect(auxiliary, variables)
  if (length(modeled)) {
    stop(
      sprintf(
        paste(
          "`auxiliary` names variable(s) of the model: %s. They are in the imputation",
          "model already; `auxiliary` is for columns that are not in the model."
        ),
        paste(modeled, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  nomo_missing_mi_engine()

  list(
    model = fit$model,
    std.lv = fit$std.lv,
    control = fit$control,
    ordered = fit$ordered,
    variables = variables,
    latent = as.character(lavaan::lavNames(fit$fit, type = "lv")),
    estimator = estimator,
    fitted_estimator = fit$estimator,
    imputations = if (is.null(imputations)) NULL else as.integer(imputations),
    pilot = nomo_missing_mi_pilot,
    iterations = nomo_missing_mi_iterations[[if (ordered) "ordered" else "continuous"]],
    auxiliary = auxiliary,
    # Without a seed one is drawn from the session's random numbers, which are
    # then put back, as they are after the run.
    seed = if (is.null(seed)) {
      withr::with_preserve_seed(sample.int(.Machine$integer.max, 1L))
    } else {
      as.integer(seed)
    },
    reliability = reliability,
    guidance = fit$guidance
  )
}


# Each imputed data set is complete, so MLR's handling of missing values brings
# nothing to it, and MLM takes its place. lavaan.mi pools the other estimators
# for continuous indicators in ways the sources on multiple imputation do not
# evaluate, so they are refused rather than fitted as if they were.
nomo_missing_mi_estimator <- function(estimator, ordered) {
  if (ordered) return(estimator)
  if (!estimator %in% c("ML", "MLR", "MLM", "MLMV")) {
    stop(
      sprintf(
        paste(
          "With continuous indicators, multiple imputation is available for models",
          "fitted with ML, MLR, MLM, or MLMV, not %s."
        ),
        estimator
      ),
      call. = FALSE
    )
  }
  if (identical(estimator, "MLR")) "MLM" else estimator
}


# lavaan.mi 0.1-1 is the version that follows lavaan 0.7's argument names, and
# the only one the pooling was checked with, so an earlier one counts as not
# installed.
nomo_missing_mi_least <- c(lavaan.mi = "0.1-1")

# The oldest lavaan the strategy is known to work with. With 0.6-21, the
# package's own minimum, every run stopped with "subscript out of bounds". The
# versions between the two have not been tried.
nomo_missing_mi_lavaan <- "0.7-4"

nomo_missing_mi_installed <- function(package) {
  least <- nomo_missing_mi_least[package]
  requireNamespace(package, quietly = TRUE,
                   versionCheck = if (!is.na(least)) list(op = ">=", version = unname(least)))
}

# lavaan.mi looks for itself on the search path and warns, at every call, when
# it is not there. Its author asks for it to be attached, and a package cannot
# attach another one for the user.
nomo_missing_mi_attached <- function() {
  "package:lavaan.mi" %in% search()
}

nomo_missing_mi_engine <- function(lavaan = utils::packageVersion("lavaan")) {
  needed <- c("mice", "lavaan.mi")
  missing <- needed[!vapply(needed, nomo_missing_mi_installed, logical(1))]
  if (length(missing)) {
    stop(
      sprintf(
        "Multiple imputation in `nomo_missing()` needs %s. Install with install.packages(%s).",
        nomo_present_or(
          paste0("`", missing, "`",
                 ifelse(missing %in% names(nomo_missing_mi_least),
                        paste0(" (", nomo_missing_mi_least[missing], " or later)"), "")),
          "and"
        ),
        if (length(missing) == 1L) {
          paste0("\"", missing, "\"")
        } else {
          sprintf("c(%s)", paste0("\"", missing, "\"", collapse = ", "))
        }
      ),
      call. = FALSE
    )
  }
  if (lavaan < nomo_missing_mi_lavaan) {
    stop(
      sprintf(
        paste(
          "Multiple imputation in `nomo_missing()` needs lavaan %s or later; this is %s.",
          "Update it with install.packages(\"lavaan\"), then restart R."
        ),
        nomo_missing_mi_lavaan, format(lavaan)
      ),
      call. = FALSE
    )
  }
  if (!nomo_missing_mi_attached()) {
    stop(
      paste(
        "Multiple imputation in `nomo_missing()` needs `lavaan.mi` attached, as its",
        "author asks. Run library(lavaan.mi) first, then repeat this call."
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}


# The imputation model -----------------------------------------------------------

# The model's items and the auxiliary variables, and no other column. Ordered
# items become ordered factors, which mice imputes as categories and lavaan
# reads as it reads the codes. A case with no observed value in any of these
# columns tells the imputation nothing and is left out, as FIML leaves it out.
nomo_missing_mi_data <- function(data, spec) {
  d <- as.data.frame(data)[, c(spec$variables, spec$auxiliary), drop = FALSE]
  d[] <- lapply(names(d), function(name) {
    v <- d[[name]]
    if (name %in% spec$ordered) {
      factor(v, ordered = TRUE)
    } else if (is.numeric(v)) {
      as.numeric(v)
    } else {
      factor(v)
    }
  })
  d[rowSums(!is.na(d)) > 0L, , drop = FALSE]
}


# mice's method for each column with missing values. Normal-theory imputation
# ("norm") for numbers: in Jia's (2024) simulations the pooled test often
# rejected a correct model too rarely after predictive mean matching, mice's
# default. mice's defaults for categories.
nomo_missing_mi_methods <- function(d) {
  vapply(d, function(v) {
    if (!anyNA(v)) {
      ""
    } else if (is.numeric(v)) {
      "norm"
    } else if (nlevels(v) == 2L) {
      "logreg"
    } else if (is.ordered(v)) {
      "polr"
    } else {
      "polyreg"
    }
  }, character(1))
}


# Runs code, keeping its warnings for the decision log instead of printing one
# for every imputed data set.
nomo_missing_mi_listen <- function(code) {
  heard <- character()
  value <- withCallingHandlers(code, warning = function(w) {
    heard <<- c(heard, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, heard = unique(gsub("\\s+", " ", trimws(heard))))
}


# Imputes one data set at a time, so that the bar can count them, and adds each
# to those before it. Every call of mice() continues the stream of random
# numbers the run was seeded with. It must not be given a seed of its own: two
# calls with the same seed impute the same values, and mice::ibind() would join
# copies.
nomo_missing_mi_impute <- function(d, spec, m, earlier = NULL, bar = NULL) {
  methods <- nomo_missing_mi_methods(d)
  sets <- earlier$sets
  heard <- earlier$heard
  # mice's own record of what it changed. ibind() keeps only the first object's,
  # so it is read from each call, and each event is kept once.
  events <- earlier$events
  for (i in seq_len(m)) {
    one <- nomo_missing_mi_listen(
      mice::mice(d, m = 1L, maxit = spec$iterations, method = methods, printFlag = FALSE)
    )
    if (is.null(sets)) nomo_missing_mi_complete(one$value, spec$variables)
    # mice also warns of the number of its events, which are reported themselves.
    heard <- unique(c(heard, one$heard[!grepl("^Number of logged events", one$heard)]))
    events <- unique(rbind(events, one$value$loggedEvents[, c("dep", "meth", "out")]))
    sets <- if (is.null(sets)) one$value else mice::ibind(sets, one$value)
    nomo_progress_tick(bar)
  }
  list(sets = sets, heard = heard, events = events)
}


# Stops when an item still has missing values after imputation. mice does not
# impute a variable that correlates .999 or more with one that has fewer missing
# values, such as an item beside a fuller copy of it in `auxiliary`, and says so
# only in its record of events. lavaan would then delete those cases.
nomo_missing_mi_complete <- function(one, items) {
  left <- colSums(is.na(mice::complete(one, 1L)[items]))
  if (!any(left > 0L)) return(invisible(NULL))
  item <- names(which.max(left))
  r <- suppressWarnings(
    abs(stats::cor(data.matrix(one$data), use = "pairwise.complete.obs"))[item, ]
  )
  close <- setdiff(names(r)[r >= .999 & !is.na(r)], item)
  auxiliary <- setdiff(close, items)
  stop(
    sprintf(
      paste(
        "mice did not impute %s, because it correlates .999 or more with %s, and the",
        "model would have lost %s. Leave %s."
      ),
      item, nomo_present_or(close, "and"), nomo_present_count(max(left), "case"),
      if (length(auxiliary)) {
        paste(nomo_present_or(auxiliary, "and"), "out of `auxiliary`")
      } else {
        "one of them out of the model"
      }
    ),
    call. = FALSE
  )
}


# The variables mice left out of the imputation model before it began, by name,
# each with mice's word for the reason: "constant" or "collinear".
nomo_missing_mi_dropped <- function(events) {
  setup <- events$meth %in% c("constant", "collinear")
  stats::setNames(events$meth[setup], events$out[setup])
}


# The items for which mice had too many predictors: it then estimates the
# regression with a single degree of freedom.
nomo_missing_mi_crowded <- function(events) {
  unique(events$dep[grepl("^df set to", events$out)])
}


# The other events, one sentence for each item: the predictors mice left out in
# some steps, which it gives as a list of names, and anything else in its words.
nomo_missing_mi_steps <- function(events) {
  events <- events[!events$meth %in% c("constant", "collinear") &
                     !grepl("^df set to", events$out), ]
  sentence <- "^(ridge penalty|All predictors are|no predictors)"
  unlist(lapply(unique(events$dep), function(item) {
    out <- unique(events$out[events$dep == item])
    said <- grepl(sentence, out)
    left <- unique(unlist(strsplit(out[!said], ", ", fixed = TRUE)))
    c(
      if (length(left)) {
        sprintf("mice left these predictors out of some steps when imputing %s: %s", item,
                nomo_missing_mi_some(left))
      },
      if (any(said)) sprintf("mice reported, when imputing %s, \"%s\"", item, out[said])
    )
  }))
}


# At most five of several names or notes, and how many more there are.
nomo_missing_mi_some <- function(x, separator = ", ") {
  shown <- paste(utils::head(x, 5L), collapse = separator)
  if (length(x) > 5L) sprintf("%s%sand %d more", shown, separator, length(x) - 5L) else shown
}


# The fits -----------------------------------------------------------------------

# What is kept of the fit to one imputed data set, or NULL when lavaan.mi leaves
# the data set out of its pooled results: it did not converge, or its standard
# errors could not be computed.
nomo_missing_mi_values <- function(obj, spec) {
  se <- lavaan::parTable(obj)$se
  usable <- isTRUE(lavaan::lavInspect(obj, "converged")) &&
    all(is.finite(se) & se >= 0) && any(se != 0)
  if (!usable) return(NULL)
  list(
    standardized = as.data.frame(lavaan::standardizedSolution(obj)),
    srmr = as.numeric(lavaan::fitMeasures(obj, "srmr")),
    # With ordered items the indices of the pooled statistic can mislead, so the
    # mean of each imputed data set's own is reported beside them.
    indices = if (length(spec$ordered)) nomo_missing_mi_indices(obj, spec$guidance),
    admissible = isTRUE(suppressWarnings(lavaan::lavInspect(obj, "post.check"))),
    # A note semTools prints would be printed once for each imputed data set.
    reliability = if (spec$reliability) {
      suppressMessages(nomo_missing_reliability(obj, spec$guidance))
    }
  )
}


# The CFI, TLI, and RMSEA of one fitted model, in the version the pooled results
# have.
nomo_missing_mi_indices <- function(obj, guidance) {
  measures <- nomo_missing_mi_unrobust(nomo_fit_measures_read(obj))
  evidence <- nomo_cfa_fit_evidence(measures, guidance)
  evidence$value[match(c("CFI", "TLI", "RMSEA"), evidence$metric)]
}

nomo_missing_mi_unrobust <- function(measures) {
  measures[!endsWith(names(measures), ".robust")]
}


nomo_missing_mi_fit <- function(sets, spec, bar = NULL) {
  values <- list()
  args <- list(model = spec$model, data = sets, std.lv = spec$std.lv,
               estimator = spec$estimator)
  if (length(spec$ordered)) args$ordered <- spec$ordered
  if (!is.null(spec$control)) args$control <- spec$control
  # lavaan.mi needs a named list back. The values are collected here instead of
  # read from its result, which drops them all when the first fit fails.
  args$fun <- function(obj) {
    kept <- nomo_missing_mi_values(obj, spec)
    if (!is.null(kept)) values[[length(values) + 1L]] <<- kept
    nomo_progress_tick(bar)
    list(nomologR = TRUE)
  }
  fit <- nomo_missing_mi_listen(do.call(lavaan.mi::cfa.mi, args))
  list(fit = fit$value, values = values, notes = fit$heard)
}


# One stage: the imputed data sets still needed are added to those the pilot
# made, and the model is fitted to all of them, because lavaan.mi cannot join
# two of its results.
nomo_missing_mi_stage <- function(d, spec, m, earlier = NULL, name = "") {
  add <- if (is.null(earlier)) m else m - earlier$sets$m
  bar <- nomo_progress_start(
    add + m, paste0("Multiple imputation", name, ": imputations and fits"), show_now = TRUE
  )
  imputed <- nomo_missing_mi_impute(d, spec, add, earlier, bar)
  fitted <- nomo_missing_mi_fit(imputed$sets, spec, bar)
  nomo_progress_done(bar)
  if (length(fitted$values) < 2L) {
    stop(
      sprintf(
        paste(
          "%d of %d imputed data sets gave a converged solution with standard",
          "errors, and pooling needs at least 2."
        ),
        length(fitted$values), m
      ),
      call. = FALSE
    )
  }
  list(sets = imputed$sets, events = imputed$events,
       heard = unique(c(imputed$heard, fitted$notes)), fit = fitted$fit, values = fitted$values)
}


# The largest fraction of missing information among the free parameters, as
# lavaan.mi estimates it: (1 + 1/M) B / T (von Hippel, 2020, Equation 7).
nomo_missing_mi_fmi <- function(fit) {
  p <- as.data.frame(lavaan.mi::parameterEstimates.mi(fit, fmi = TRUE))
  p <- p[is.finite(p$fmi) & p$op != ":=", , drop = FALSE]
  worst <- p[which.max(p$fmi), , drop = FALSE]
  list(fmi = worst$fmi, parameter = trimws(paste(worst$lhs, worst$op, worst$rhs)))
}


# von Hippel's (2020) second stage. The fraction of missing information is
# taken at the upper end of its 95% interval, logit(fmi) + z sqrt(2 / M), so that
# a pilot that happened to estimate it low does not leave too few imputations.
nomo_missing_mi_number <- function(fmi, pooled, least = nomo_missing_mi_pilot,
                                   cv = nomo_missing_mi_cv) {
  upper <- stats::plogis(stats::qlogis(fmi) + stats::qnorm(.975) * sqrt(2 / pooled))
  list(upper = upper, imputations = as.integer(max(least, ceiling(1 + (upper / cv)^2 / 2))))
}


# Runs the strategy. Any failure, as of a refit, is a strategy that could not be
# fitted, with the reason. Every random number comes from `seed`, and the
# session's own state is put back afterwards.
nomo_missing_mi_run <- function(data, spec) {
  tryCatch(
    withr::with_seed(spec$seed, nomo_missing_mi_stages(nomo_missing_mi_data(data, spec), spec)),
    error = function(e) nomo_missing_failure(e)
  )
}

nomo_missing_mi_stages <- function(d, spec) {
  if (!is.null(spec$imputations)) {
    return(nomo_missing_mi_pool(nomo_missing_mi_stage(d, spec, spec$imputations), d, spec))
  }
  stage <- nomo_missing_mi_stage(d, spec, spec$pilot, name = ", pilot")
  pilot <- nomo_missing_mi_fmi(stage$fit)
  pilot <- c(pilot, nomo_missing_mi_number(pilot$fmi, length(stage$values), spec$pilot))
  if (pilot$imputations > spec$pilot) {
    stage <- nomo_missing_mi_stage(d, spec, pilot$imputations, earlier = stage)
  }
  nomo_missing_mi_pool(stage, d, spec, pilot)
}


# Pooling ------------------------------------------------------------------------

# Rubin's (1987) rules for each row of `estimates`, which has a column for each
# imputed data set, as `variances` has.
nomo_missing_mi_rubin <- function(estimates, variances) {
  m <- ncol(estimates)
  estimate <- rowMeans(estimates)
  between <- rowSums((estimates - estimate)^2) / (m - 1)
  list(estimate = estimate, se = sqrt(rowMeans(variances) + (1 + 1 / m) * between))
}


nomo_missing_mi_standardized <- function(solutions) {
  column <- function(name) do.call(cbind, lapply(solutions, `[[`, name))
  pooled <- nomo_missing_mi_rubin(column("est.std"), column("se")^2)
  out <- solutions[[1L]][, c("lhs", "op", "rhs")]
  out$est.std <- pooled$estimate
  out$se <- pooled$se
  out
}


nomo_missing_mi_reliability <- function(tables) {
  long <- dplyr::bind_rows(tables)
  if (!nrow(long)) return(tibble::tibble())
  key <- paste(long$construct, long$block, long$metric)
  out <- long[!duplicated(key), , drop = FALSE]
  out$estimate <- as.numeric(tapply(long$estimate, factor(key, unique(key)), mean, na.rm = TRUE))
  out
}


# The pooled test and fit indices. With ordered items lavaan cannot compute a
# robust CFI or TLI from pooled statistics and returns NA with a warning, but it
# does return a robust RMSEA. The three would then rest on different
# corrections, so the scaled version of each is used, here and for the other
# strategies (nomo_missing_mi_evidence()).
nomo_missing_mi_fit_measures <- function(fit, spec, srmr) {
  ordered <- length(spec$ordered) > 0L
  heard <- nomo_missing_mi_listen(
    lavaan::fitMeasures(fit, pool.method = if (ordered) "D2" else "D4", pool.robust = ordered)
  )
  measures <- heard$value
  header <- attr(measures, "header")
  measures <- stats::setNames(as.numeric(measures), names(measures))
  measures[["srmr"]] <- srmr
  df2 <- NA_real_
  if (ordered) {
    measures <- nomo_missing_mi_unrobust(measures)
    test <- nomo_missing_mi_f_test(fit)
    measures[[if (test$scaled) "pvalue.scaled" else "pvalue"]] <- test$p
    df2 <- test$df2
    if (test$scaled) {
      measures[["rmsea.scaled"]] <- nomo_missing_mi_rmsea(
        measures[["chisq.scaled"]], measures[["df.scaled"]], test$n
      )
    }
  }
  # A model with no degrees of freedom has no test: lavaan gives no p value, and
  # lavaan.mi gives 1.
  if (measures[["df"]] == 0) {
    measures[grepl("^pvalue", names(measures))] <- NA
    df2 <- NA_real_
  }
  evidence <- nomo_cfa_fit_evidence(measures, spec$guidance)
  version <- sub("^cfi\\.?", "", evidence$variant[evidence$metric == "CFI"])
  list(
    evidence = evidence,
    method = attr(header, "pool.method"),
    robust = attr(header, "pool.robust"),
    df2 = df2,
    version = if (version %in% "") "standard" else version,
    notes = heard$heard[!(ordered & grepl("robust fit indices", heard$heard, ignore.case = TRUE))]
  )
}


# D2 as the F test it is. lavaan.mi's fit measures have the same statistic, times
# its first degrees of freedom, with the p value of a chi-square.
nomo_missing_mi_f_test <- function(fit) {
  test <- lavaan.mi::lavTestLRT.mi(fit, asANOVA = FALSE, asymptotic = FALSE,
                                   pool.method = "D2", pool.robust = TRUE)
  scaled <- "pvalue.scaled" %in% names(test)
  value <- function(name) as.numeric(test[[if (scaled) paste0(name, ".scaled") else name]])
  list(p = value("pvalue"), df2 = value("df2"), n = as.numeric(test[["ntotal"]]), scaled = scaled)
}


# lavaan's RMSEA of a scaled statistic, with the N - 1 it uses for least-squares
# estimators, so that the other strategies' RMSEA has the same scale.
nomo_missing_mi_rmsea <- function(chisq, df, n) {
  if (df == 0) return(0)
  sqrt(max(0, (chisq / df - 1) / (n - 1)))
}


nomo_missing_mi_pool <- function(stage, d, spec, pilot = NULL) {
  values <- stage$values
  part <- function(name) lapply(values, `[[`, name)
  standardized <- nomo_missing_mi_standardized(part("standardized"))
  measures <- nomo_missing_mi_fit_measures(stage$fit, spec, mean(unlist(part("srmr"))))
  admissible <- unlist(part("admissible"))
  # As mice ran it, not as it was asked to: it drops some variables itself.
  methods <- stage$sets$method[names(d)]
  dropped <- nomo_missing_mi_dropped(stage$events)
  used <- setdiff(spec$auxiliary, names(dropped))
  indices <- if (length(spec$ordered)) rowMeans(do.call(cbind, part("indices"))) else rep(NA_real_, 3L)
  listed <- function(x) if (length(x)) paste(x, collapse = ", ") else NA_character_
  m <- as.integer(stage$sets$m)

  structure(
    list(
      estimates = nomo_missing_cfa_estimates(list(
        standardized_loadings = nomo_cfa_loadings(standardized, spec$guidance),
        factor_correlations = nomo_cfa_factor_correlations(standardized, spec$latent)
      )),
      fit_evidence = measures$evidence,
      reliability = nomo_missing_mi_reliability(part("reliability")),
      converged = length(values) >= nomo_missing_mi_usable * m,
      admissible = all(admissible),
      n_used = nrow(d),
      imputation = tibble::tibble(
        imputations = m,
        set_by = if (is.null(pilot)) "researcher" else "two-stage rule",
        pilot_imputations = if (is.null(pilot)) NA_integer_ else spec$pilot,
        pilot_fmi = if (is.null(pilot)) NA_real_ else pilot$fmi,
        pilot_fmi_upper = if (is.null(pilot)) NA_real_ else pilot$upper,
        pilot_parameter = if (is.null(pilot)) NA_character_ else pilot$parameter,
        iterations = spec$iterations,
        n_pooled = length(values),
        n_left_out = m - length(values),
        n_inadmissible = sum(!admissible),
        estimator = spec$estimator,
        pool_method = measures$method,
        pool_robust = measures$robust,
        pool_df2 = measures$df2,
        fit_indices = measures$version,
        mean_cfi = indices[[1L]],
        mean_tli = indices[[2L]],
        mean_rmsea = indices[[3L]],
        auxiliary = listed(used),
        auxiliary_unused = listed(setdiff(spec$auxiliary, used)),
        seed = spec$seed,
        mice_version = utils::packageDescription("mice", fields = "Version"),
        lavaan_mi_version = utils::packageDescription("lavaan.mi", fields = "Version")
      ),
      imputation_variables = tibble::tibble(
        variable = names(d),
        role = ifelse(names(d) %in% spec$auxiliary, "auxiliary", "item"),
        n_missing = as.integer(colSums(is.na(d))),
        method = unname(ifelse(nzchar(methods), methods, NA_character_)),
        used = !names(d) %in% names(dropped)
      ),
      fitted_estimator = spec$fitted_estimator,
      dropped = dropped,
      crowded = nomo_missing_mi_crowded(stage$events),
      notes = unique(c(nomo_missing_mi_steps(stage$events), stage$heard, measures$notes)),
      fit = stage$fit,
      imputed = stage$sets
    ),
    class = c("nomo_missing_mi", "list")
  )
}


# In the comparison --------------------------------------------------------------

# Every other strategy's results are read from a fitted model. These are ready.
nomo_missing_mi_reader <- function(fun, part) {
  force(fun)
  function(obj) if (inherits(obj, "nomo_missing_mi")) obj[[part]] else fun(obj)
}


# The fit indices of every strategy. When multiple imputation has the scaled
# versions, so do the others: robust indices beside scaled ones would show a
# difference in fit where there is none.
nomo_missing_mi_evidence <- function(fun, mi) {
  force(fun)
  if (!identical(mi[["imputation"]]$fit_indices, "scaled")) {
    return(nomo_missing_mi_reader(fun, "fit_evidence"))
  }
  nomo_missing_mi_reader(
    function(obj) {
      nomo_cfa_fit_evidence(nomo_missing_mi_unrobust(obj$fit_measures_all), obj$guidance)
    },
    "fit_evidence"
  )
}


nomo_missing_mi_row <- function(mi, plan, n_cases) {
  tibble::tibble(
    strategy = "mi",
    label = nomo_missing_label("mi"),
    lavaan_missing = "mi",
    requires = nomo_missing_requires("mi"),
    role = if (identical(plan$reference, "mi")) "reference" else "comparison",
    as_fitted = FALSE,
    available = TRUE,
    converged = mi$converged,
    admissible = mi$admissible,
    n_used = as.numeric(mi$n_used),
    n_discarded = as.numeric(n_cases - mi$n_used),
    note = ""
  )
}


# Decision log -------------------------------------------------------------------

# What the strategy did, one decision to an entry. Each says what was chosen in
# the observation and why, with its source, in the recommendation.
nomo_missing_mi_log <- function(log, mi, n_cases) {
  i <- mi$imputation
  v <- mi$imputation_variables
  add <- function(log, metric, observation, recommendation, value = NA_real_,
                  reference = "", severity = "info") {
    nomo_log_add(
      log, stage = "missing_data", object = "cfa", metric = metric, value = value,
      reference = reference, severity = severity, observation = observation,
      recommendation = recommendation
    )
  }

  auxiliary <- v$variable[v$role == "auxiliary" & v$used]
  log <- add(
    log, "imputation_model",
    paste(c(
      sprintf(
        "The imputation model contained the %s of the model and %s; no other column of the data was used.",
        nomo_present_count(sum(v$role == "item"), "item"),
        if (length(auxiliary)) {
          sprintf("the auxiliary %s %s", nomo_present_noun(length(auxiliary), "variable"),
                  nomo_present_or(auxiliary, "and"))
        } else {
          "no auxiliary variable"
        }
      ),
      if (length(mi$dropped)) {
        sprintf(
          "mice did not use %s.",
          nomo_present_or(sprintf(
            "%s (%s)", names(mi$dropped),
            ifelse(mi$dropped == "constant", "constant", "nearly a copy of another variable")
          ), "or")
        )
      }
    ), collapse = " "),
    paste(
      "A column that predicts an item or its missingness, or that marks groups,",
      "informs the imputations only when `auxiliary` names it. Auxiliary variables",
      "make it more plausible that the data are missing at random (Collins et al.,",
      "2001, as Sriutaisuk et al., 2025, report). The imputation model has one level,",
      "so it does not represent cases nested in clusters."
    ),
    value = nrow(v), reference = "Sriutaisuk et al. (2025)"
  )
  if (mi$n_used < n_cases) {
    log <- add(
      log, "imputation_cases",
      sprintf("%s no observed value in the imputation model and %s left out.",
              nomo_present_count(n_cases - mi$n_used, "case had", "cases had"),
              nomo_present_noun(n_cases - mi$n_used, "was", "were")),
      "Such a case tells the imputation nothing. FIML leaves it out too.",
      value = n_cases - mi$n_used
    )
  }

  log <- nomo_missing_mi_log_number(log, i, add)
  log <- nomo_missing_mi_log_methods(log, mi, i, v, add)

  if (length(mi$crowded)) {
    log <- add(
      log, "imputation_predictors",
      sprintf(
        "mice had too many predictors for the cases observed when imputing %s, so these imputations are unreliable.",
        nomo_present_or(mi$crowded, "and")
      ),
      paste(
        "Leave out of `auxiliary` any column with many categories, such as a case",
        "identifier: each category counts as a predictor."
      ),
      value = length(mi$crowded), severity = "review"
    )
  }
  if (length(mi$notes)) {
    log <- add(
      log, "imputation_notes",
      sprintf("While imputing and fitting, the engines reported: %s.",
              nomo_missing_mi_some(sub("\\.$", "", mi$notes), "; ")),
      "Each is given once, however many imputed data sets it came from.",
      value = length(mi$notes)
    )
  }

  nomo_missing_mi_log_solutions(log, mi, i, add)
}


nomo_missing_mi_log_number <- function(log, i, add) {
  if (is.na(i$pilot_imputations)) {
    few <- i$imputations < nomo_missing_mi_pilot
    return(add(
      log, "imputation_number",
      sprintf("%d imputed data sets were requested%s.", i$imputations,
              if (few) sprintf(", fewer than %d", nomo_missing_mi_pilot) else ""),
      if (few) {
        paste(
          "Grund et al. (2023) recommend at least 20 imputations for a stable pooled",
          "test. With `imputations = NULL`, von Hippel's (2020) two-stage rule sets the",
          "number."
        )
      } else {
        "With `imputations = NULL`, von Hippel's (2020) two-stage rule sets the number."
      },
      value = i$imputations, reference = "Grund et al. (2023)"
    ))
  }
  add(
    log, "imputation_number",
    sprintf(
      paste(
        "A pilot of %d imputed data sets gave a largest fraction of missing",
        "information of %s (%s), with an upper 95%% limit of %s, so %d imputed data",
        "sets were used."
      ),
      i$pilot_imputations, nomo_present_stat(i$pilot_fmi, "proportion"), i$pilot_parameter,
      nomo_present_stat(i$pilot_fmi_upper, "proportion"), i$imputations
    ),
    paste(
      "von Hippel's (2020) two-stage rule, 1 + (limit / CV)^2 / 2 with a coefficient",
      "of variation of .05, sets how many imputations make a parameter's standard",
      "error repeatable. It is applied to the free parameter with the largest",
      "fraction, and the result is never below 20, the least Grund et al. (2023)",
      "recommend. The pilot's imputed data sets are among those used."
    ),
    value = i$imputations, reference = "von Hippel (2020); Grund et al. (2023)"
  )
}


nomo_missing_mi_log_methods <- function(log, mi, i, v, add) {
  used <- unique(v$method[!is.na(v$method)])
  log <- add(
    log, "imputation_methods",
    sprintf("mice %s imputed the missing values: %s.", i$mice_version,
            paste(vapply(used, function(method) {
              sprintf("\"%s\" for %s", method,
                      paste(v$variable[v$method %in% method], collapse = ", "))
            }, character(1)), collapse = "; ")),
    paste(c(
      if ("norm" %in% used) {
        paste(
          "\"norm\" is normal-theory imputation. With predictive mean matching, mice's",
          "default for numbers, Jia (2024) found that the pooled test often rejected a",
          "correct model too rarely, depending on the estimator and on why values were",
          "missing; with MLMV its error rate was near zero, which suggests little power",
          "to detect misfit. \"norm\" can impute values outside an item's response range,",
          "and the model is fitted to them as they are."
        )
      },
      if (any(used %in% c("polr", "logreg", "polyreg"))) {
        "Categories are imputed with mice's defaults, so an imputed value is one that was observed."
      }
    ), collapse = " "),
    reference = if ("norm" %in% used) "Jia (2024)" else ""
  )

  ordered <- identical(i$pool_method, "D2")
  log <- add(
    log, "imputation_iterations",
    sprintf("mice ran %d iterations for each imputed data set.", i$iterations),
    paste(
      "mice's default of 5 is too few when the items of a scale are missing for the",
      "same cases: the correlations with that scale can then come out too low.",
      if (ordered) {
        paste(
          "Jia (2024) and, for regression models, Grund et al. (2023) ran mice with 20.",
          "Ordered items have fewer than the 50 for continuous ones because categories take",
          "much longer to impute. With a long scale missing as a whole, a correlation can",
          "still be somewhat low."
        )
      } else {
        "Grund et al. (2023) ran 50 for their factor model."
      }
    ),
    value = i$iterations,
    reference = if (ordered) "Jia (2024); Grund et al. (2023)" else "Grund et al. (2023)"
  )

  if (!identical(mi$fitted_estimator, i$estimator)) {
    log <- add(
      log, "imputation_estimator",
      sprintf("The model was fitted with %s, and %s was used for the imputed data sets.",
              mi$fitted_estimator, i$estimator),
      paste(
        "Each imputed data set is complete, so MLR's handling of missing values brings",
        "nothing to it. Jia (2024) found that with nonnormal items MLR's test rejected",
        "a correct model too often in almost every condition, even with complete data.",
        "MLM did better, though somewhat liberal in small samples. Jia et al. (2026)",
        "recommend MLM or MLMV, and not MLR, after imputation."
      ),
      reference = "Jia (2024); Jia et al. (2026)"
    )
  }

  # MLM and MLMV: the scaling is for nonnormal items, which Jia et al. studied.
  scaled <- !identical(i$estimator, "ML")
  items <- v$n_missing[v$role == "item"]
  log <- add(
    log, "imputation_pooling",
    sprintf(
      "The test statistic was pooled with %s%s%s.", i$pool_method,
      if (isTRUE(i$pool_robust)) ", from the scaled statistic of each imputed data set" else "",
      if (is.finite(i$pool_df2)) {
        sprintf(", and its p value is from an F distribution with %.1f denominator degrees of freedom",
                i$pool_df2)
      } else {
        ""
      }
    ),
    if (identical(i$pool_method, "D4")) {
      paste(c(
        paste(
          "D4 (Chan & Meng, 2022) pools likelihood-ratio tests. Grund et al. (2023)",
          "found it at least as reliable as D3, and D2 usually the least reliable in",
          "small samples, with much missing data, and with many parameters tested."
        ),
        if (scaled) {
          paste(
            "The unscaled statistic is pooled and then given the average scaling. With",
            "nonnormal continuous items, Jia et al. (2026) found that D4 used this way kept",
            "its error rate about as well as D3, and better than D2. All three rejected a",
            "correct model too often when the values most likely to be missing were those in",
            "the long tail of a skewed item."
          )
        }
      ), collapse = " ")
    } else {
      paste(
        nomo_missing_mi_caution,
        "D2 is the only method available without maximum likelihood. With ordinal items,",
        "Liu and Sriutaisuk (2020) found that it often rejected a correct model too often",
        "when every item of the model had missing values, and that it was near the",
        "nominal error rate or conservative in most conditions with complete items in the",
        "model.",
        sprintf("Here %d of the model's %d items had missing values.", sum(items > 0L),
                length(items)),
        "Sriutaisuk et al. (2025) found it conservative, with low power at 40% missing",
        "data. Do not rest a conclusion about fit on these values alone. lavaan.mi's fit",
        "measures take the p value from the chi-square distribution instead, which makes",
        "it too small with few imputations or much missing information."
      )
    },
    reference = if (identical(i$pool_method, "D4")) {
      paste0("Chan & Meng (2022); Grund et al. (2023)", if (scaled) "; Jia et al. (2026)")
    } else {
      "Liu & Sriutaisuk (2020); Sriutaisuk et al. (2025)"
    }
  )

  add(
    log, "imputation_fit_indices",
    paste0(
      paste(c(if (identical(i$pool_method, "D2")) nomo_missing_mi_fit_note(i), ""), collapse = " "),
      "SRMR is the mean over the imputed data sets",
      if (nrow(mi$reliability)) {
        ", and so is each reliability coefficient, which has no interval"
      } else {
        ""
      },
      "."
    ),
    paste(c(
      if (identical(i$pool_method, "D2")) {
        paste(
          "D2 lowers the statistic when much information is missing, while RMSEA still",
          "counts every case, so RMSEA in particular can look too good. When every item has",
          "missing values, D2 can be too high for a correct model instead (Liu &",
          "Sriutaisuk, 2020), and the indices can then look too bad. With ordinal items,",
          "Shi, Lee, et al. (2020, as Shi et al., 2024, report) found the means of CFI and",
          "TLI over the imputed data sets generally close to the complete-data values, and",
          "the mean RMSEA generally too high."
        )
      } else {
        paste(
          "RMSEA can look too good. With nonnormal continuous items, Jia et al. (2026)",
          "found it too low on average for a misspecified model, whichever method pooled",
          "the test, and most with few cases and many missing values. CFI was closer to its",
          "population value in most conditions."
        )
      },
      paste(
        "SRMR is averaged because lavaan.mi compares the pooled moments with the model",
        "as fitted to the first imputed data set, which makes its SRMR depend on their",
        "order."
      )
    ), collapse = " "),
    reference = if (identical(i$pool_method, "D2")) {
      "Liu & Sriutaisuk (2020); Shi et al. (2024)"
    } else {
      "Jia et al. (2026)"
    }
  )
}


# In the log and print() for ordered items.
nomo_missing_mi_caution <- paste(
  "With ordered items the pooled test, and the CFI, TLI, and RMSEA computed from",
  "it, may make fit look better or worse than it is."
)


# What a reader of the fit table needs to know when a model was fitted to imputed
# data, or NULL: under the table in summary() and the report. The log has it for
# D2, and the evidence behind it for both.
nomo_missing_mi_fit_note <- function(i) {
  if (identical(i$pool_method, "D4")) {
    return(paste(
      "Under multiple imputation, RMSEA can look too good for a model that does not",
      "fit well."
    ))
  }
  if (!identical(i$pool_method, "D2")) return(NULL)
  formats <- nomo_cfa_fit_formats()
  paste(c(
    if (identical(i$fit_indices, "scaled")) {
      paste(
        "CFI, TLI, and RMSEA are the scaled versions under every strategy, so that they",
        "can be compared: lavaan does not compute robust CFI and TLI from pooled",
        "statistics with ordered items. nomo_cfa() reports the robust versions."
      )
    },
    sprintf(
      paste(
        "Under multiple imputation they come from the pooled test and share its error;",
        "their means over the imputed data sets are %s for CFI, %s for TLI, and %s for",
        "RMSEA."
      ),
      formats$cfi(i$mean_cfi), formats$tli(i$mean_tli), formats$rmsea(i$mean_rmsea)
    )
  ), collapse = " ")
}


nomo_missing_mi_log_solutions <- function(log, mi, i, add) {
  if (i$n_left_out > 0L) {
    log <- add(
      log, if (mi$converged) "imputations_left_out" else "nonconvergence",
      sprintf(
        "%d of %d imputed data sets %s left out: the model did not converge on %s or had no standard errors.",
        i$n_left_out, i$imputations, nomo_present_noun(i$n_left_out, "was", "were"),
        nomo_present_noun(i$n_left_out, "it", "them")
      ),
      if (mi$converged) {
        paste(
          "The results are pooled over the rest. No others were imputed in their",
          "place, because that would select imputed data sets the model fits easily."
        )
      } else {
        paste(
          "Fewer than 80% of the imputed data sets gave a usable solution, so the",
          "pooled results describe a selected part of them. Simplify the model, or",
          "look for items with few observed values, before relying on them."
        )
      },
      value = i$n_left_out, severity = if (mi$converged) "info" else "review"
    )
  }
  if (i$n_inadmissible > 0L) {
    log <- add(
      log, "inadmissible_solution",
      sprintf(
        paste(
          "Under multiple imputation the model has an inadmissible solution (a",
          "negative variance or a covariance matrix that is not positive definite) in",
          "%d of the %d imputed data sets pooled."
        ),
        i$n_inadmissible, i$n_pooled
      ),
      paste(
        "The pooled estimates include these solutions. The more of them there are,",
        "the less the estimates are a sound basis for comparison."
      ),
      value = i$n_inadmissible, severity = "review"
    )
  }
  log
}


# Why a difference between two strategies arises when one of them is multiple
# imputation, or NULL when neither is.
nomo_missing_mi_attribution <- function(inline, engine, reference, mi = NULL) {
  if (identical(engine, "mi") && reference %in% c("ml", "ml.x")) {
    i <- mi$imputation
    return(paste(
      "FIML and multiple imputation both suit data missing at random.",
      nomo_missing_mi_cause(i),
      if (is.na(i$auxiliary)) {
        "Check where the model misfits before preferring either."
      } else {
        paste(
          "If the auxiliary variables predict the missing values, data missing at random",
          "is the more plausible assumption under multiple imputation. Check too where the",
          "model misfits."
        )
      }
    ))
  }
  if (!identical(reference, "mi")) return(NULL)
  paste(
    "If the data are MAR and both the imputation model and the fitted model are",
    "correct, this difference estimates the bias", inline, "introduces, together with",
    "sampling variability. It may also show misfit of the fitted model, because the",
    "imputations do not assume its factor structure. Half a standard error is the",
    "size of bias Schafer and Graham (2002) treat as practically important; applied",
    "to a difference within one sample it is a reference for review."
  )
}


# Whether the two strategies analyze the same cases when one is multiple
# imputation, or NULL when neither is. It keeps a case with no item observed
# when an auxiliary variable is, which FIML leaves out, and pairwise deletion
# uses for each pair of items only the cases with both.
nomo_missing_mi_cases <- function(engines, n, labels) {
  if (!"mi" %in% engines || "pairwise" %in% engines) return(NULL)
  if (n[[1L]] == n[[2L]]) {
    return(paste(
      "Both strategies analyze the same cases. The random draws of the imputations",
      "add some variation, which more imputations reduce."
    ))
  }
  sprintf(
    paste(
      "Multiple imputation also uses %s with no item observed, which %s leaves out,",
      "because an auxiliary variable was observed, so part of any difference is",
      "sampling variability."
    ),
    nomo_present_count(abs(n[[1L]] - n[[2L]]), "case"), labels[engines != "mi"]
  )
}


# TRUE when an estimate under multiple imputation is flagged against FIML.
nomo_missing_mi_disagrees <- function(x) {
  engine <- x$strategies$lavaan_missing[x$strategies$strategy == x$reference]
  isTRUE(engine %in% c("ml", "ml.x")) &&
    any(nomo_missing_true(x$estimates$beyond_half_se[x$estimates$strategy == "mi"]))
}


# Presentation -------------------------------------------------------------------

# Terms of this section's own, for the key.
nomo_missing_mi_glossary <- c(
  FMI = paste(
    "Fraction of missing information, the share of an estimate's variance that is",
    "due to the missing values; the largest among the free parameters in the pilot"
  ),
  D4 = "Chan and Meng's (2022) method of pooling likelihood-ratio tests",
  D2 = "A method of pooling test statistics that needs only their values"
)

nomo_missing_mi_key <- function(x) {
  if (!is.data.frame(x$imputation)) return(NULL)
  nomo_missing_mi_glossary[c(
    if (!is.na(x$imputation$pilot_imputations)) "FMI",
    intersect(x$imputation$pool_method, names(nomo_missing_mi_glossary))
  )]
}


nomo_missing_present_mi <- function(x) {
  i <- x$imputation
  if (!is.data.frame(i)) return(invisible(NULL))
  nomo_present_section("Multiple imputation")
  nomo_present_facts(c(
    sprintf("Imputed data sets: %d (%s)", i$imputations,
            if (is.na(i$pilot_imputations)) "as requested" else "two-stage rule"),
    sprintf("Pooled: %d", i$n_pooled),
    if (!is.na(i$pilot_imputations)) {
      sprintf("Largest FMI: %s, upper limit %s (%s)",
              nomo_present_stat(i$pilot_fmi, "proportion"),
              nomo_present_stat(i$pilot_fmi_upper, "proportion"), i$pilot_parameter)
    }
  ), indent = 2L)
  nomo_present_facts(c(
    sprintf("Estimator: %s", i$estimator),
    sprintf("Pooled test: %s", i$pool_method),
    sprintf("Auxiliary variables: %s", if (is.na(i$auxiliary)) "none" else i$auxiliary),
    if (!is.na(i$auxiliary_unused)) sprintf("Left out by mice: %s", i$auxiliary_unused),
    sprintf("Seed: %d", i$seed)
  ), indent = 2L)
  if (isTRUE(x$ordered)) nomo_present_text(nomo_missing_mi_caution, indent = 2L)
  if (nomo_missing_mi_disagrees(x)) {
    nomo_present_text(
      "An estimate under multiple imputation is more than half a standard error from ",
      "FIML's. ",
      nomo_missing_mi_cause(i), indent = 2L
    )
  }
  invisible(NULL)
}


nomo_missing_present_mi_variables <- function(x) {
  if (!is.data.frame(x$imputation_variables)) return(invisible(NULL))
  nomo_present_section("Imputation model")
  nomo_present_table(
    x$imputation_variables,
    nomo_present_drop_constant(
      c("Variable" = "variable", "Role" = "role", "Missing" = "n_missing",
        "mice method" = "method", "Used" = "used"),
      "Used", x$imputation_variables$used
    ),
    more = "nomo_table(x, \"imputation_variables\")"
  )
}


# The `imputation` table for the report, one setting to a row, since the row it
# comes from is wider than a page. NULL when there is none.
nomo_missing_mi_settings <- function(i) {
  if (is.null(i)) return(NULL)
  rows <- c(
    "Imputed data sets" = sprintf(
      "%d (%s)", i$imputations,
      if (is.na(i$pilot_imputations)) "as requested" else "two-stage rule"
    ),
    "Largest fraction of missing information in the pilot" = if (!is.na(i$pilot_imputations)) {
      sprintf("%s, upper limit %s (%s)", nomo_present_stat(i$pilot_fmi, "proportion"),
              nomo_present_stat(i$pilot_fmi_upper, "proportion"), i$pilot_parameter)
    },
    "Iterations for each imputed data set" = as.character(i$iterations),
    "Imputed data sets pooled" = as.character(i$n_pooled),
    "Imputed data sets left out" = as.character(i$n_left_out),
    "Inadmissible solutions pooled" = as.character(i$n_inadmissible),
    "Estimator" = i$estimator,
    "Pooled test" = sprintf("%s, from the %s statistics", i$pool_method,
                            if (i$pool_robust) "scaled" else "unscaled"),
    "Denominator degrees of freedom of the pooled test" = if (is.finite(i$pool_df2)) {
      sprintf("%.1f", i$pool_df2)
    },
    "Auxiliary variables" = if (is.na(i$auxiliary)) "none" else i$auxiliary,
    "Auxiliary variables mice left out" = if (!is.na(i$auxiliary_unused)) i$auxiliary_unused,
    "Seed" = as.character(i$seed),
    "Software" = sprintf("mice %s, lavaan.mi %s", i$mice_version, i$lavaan_mi_version)
  )
  tibble::tibble(setting = names(rows), value = unname(rows))
}
