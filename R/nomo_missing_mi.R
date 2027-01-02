# Multiple imputation as a strategy of nomo_missing() (#195) -------------------
#
# mice imputes the items, lavaan.mi fits the model to each imputed data set and
# pools the test statistic, and the functions here set the two up, choose the
# number of imputations, and turn the result into the tables every other
# strategy has. Nothing in this file runs unless `strategies` names "mi".
#
# Three values are not taken from lavaan.mi's own summaries:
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


# What the results rest on when multiple imputation and FIML disagree. In the
# log and in print().
nomo_missing_mi_misfit <- paste(
  "FIML handles the missing values through the fitted model, and multiple",
  "imputation fills them in from a model without its factor structure, so the",
  "cause may be misfit of the fitted model rather than the missing data."
)


# The request --------------------------------------------------------------------

nomo_missing_asks_mi <- function(strategies) {
  "mi" %in% tolower(trimws(as.character(strategies)))
}


# Checks everything `strategies = "mi"` needs before any model is refitted, and
# returns the settings of the run, or NULL when "mi" was not asked for.
nomo_missing_mi_request <- function(fit, data, strategies, imputations, auxiliary,
                                    seed, reliability) {
  if (!nomo_missing_asks_mi(strategies)) {
    given <- c(imputations = !is.null(imputations), auxiliary = !is.null(auxiliary),
               seed = !is.null(seed))
    if (any(given)) {
      stop(
        sprintf(
          "%s %s only for multiple imputation. Add \"mi\" to `strategies`, or leave %s out.",
          nomo_present_or(paste0("`", names(given)[given], "`"), "and"),
          nomo_present_noun(sum(given), "is", "are"), nomo_present_noun(sum(given), "it", "them")
        ),
        call. = FALSE
      )
    }
    return(NULL)
  }

  variables <- as.character(lavaan::lavNames(fit$fit, type = "ov"))
  ordered <- length(fit$ordered) > 0L
  estimator <- nomo_missing_mi_estimator(fit$estimator, ordered)
  if (!is.null(imputations) && (!nomo_is_whole_number(imputations) || imputations < 2)) {
    stop(
      paste(
        "`imputations` must be NULL, for the two-stage rule, or one whole number",
        "of at least 2."
      ),
      call. = FALSE
    )
  }
  auxiliary <- nomo_missing_mi_auxiliary(auxiliary, data, variables)
  if (!is.null(seed) && !nomo_is_whole_number(seed)) {
    stop("`seed` must be NULL or one whole number within R's integer range.", call. = FALSE)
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


nomo_missing_mi_auxiliary <- function(auxiliary, data, variables) {
  if (is.null(auxiliary)) return(character())
  if (!is.character(auxiliary) || !length(auxiliary) || anyNA(auxiliary)) {
    stop("`auxiliary` must be NULL or the names of columns in `data`.", call. = FALSE)
  }
  auxiliary <- unique(auxiliary)
  refuse <- function(names, text) {
    if (length(names)) stop(sprintf(text, paste(names, collapse = ", ")), call. = FALSE)
  }
  refuse(setdiff(auxiliary, names(data)), "`auxiliary` names column(s) `data` does not have: %s.")
  refuse(
    intersect(auxiliary, variables),
    paste(
      "`auxiliary` names variable(s) of the model: %s. They are in the imputation",
      "model already; `auxiliary` is for columns that are not in the model."
    )
  )
  usable <- vapply(data[auxiliary], function(v) is.numeric(v) || is.logical(v) || is.factor(v),
                   logical(1))
  refuse(
    auxiliary[!usable],
    "`auxiliary` columns must be numeric, logical, or factors. Convert or leave out: %s."
  )
  auxiliary
}


# lavaan.mi 0.1-1 is the version that follows lavaan 0.7's argument names, and
# the only one the pooling was checked with, so an earlier one counts as not
# installed.
nomo_missing_mi_least <- c(lavaan.mi = "0.1-1")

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

nomo_missing_mi_engine <- function() {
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
# ("norm") for numbers: Jia (2024) found that predictive mean matching, mice's
# default, left the pooled test little power to detect misfit. mice's defaults
# for categories.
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
nomo_missing_mi_impute <- function(d, m, earlier = NULL, bar = NULL) {
  methods <- nomo_missing_mi_methods(d)
  sets <- earlier$sets
  notes <- earlier$notes
  for (i in seq_len(m)) {
    one <- nomo_missing_mi_listen(
      mice::mice(d, m = 1L, method = methods, printFlag = FALSE)
    )
    # mice also warns of the number of its events, which are listed themselves.
    heard <- one$heard[!grepl("^Number of logged events", one$heard)]
    notes <- unique(c(notes, heard, nomo_missing_mi_events(one$value$loggedEvents)))
    sets <- if (is.null(sets)) one$value else mice::ibind(sets, one$value)
    nomo_progress_tick(bar)
  }
  list(sets = sets, notes = notes)
}


# mice's own record of what it changed, such as a predictor it left out because
# it is constant or collinear. ibind() keeps only the first object's events, so
# they are read from each call.
nomo_missing_mi_events <- function(events) {
  if (is.null(events)) return(character())
  unique(sprintf("mice event \"%s\" for %s", events$meth, events$out))
}


# The fits -----------------------------------------------------------------------

# lavaan 0.7-1 renamed the argument that takes the function to run on each fit.
nomo_missing_mi_fun <- function(lavaan = utils::packageVersion("lavaan")) {
  if (lavaan >= "0.7-1") "fun" else "FUN"
}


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
    admissible = isTRUE(suppressWarnings(lavaan::lavInspect(obj, "post.check"))),
    # A note semTools prints would be printed once for each imputed data set.
    reliability = if (spec$reliability) {
      suppressMessages(nomo_missing_reliability(obj, spec$guidance))
    }
  )
}


nomo_missing_mi_fit <- function(sets, spec, bar = NULL) {
  values <- list()
  args <- list(model = spec$model, data = sets, std.lv = spec$std.lv,
               estimator = spec$estimator)
  if (length(spec$ordered)) args$ordered <- spec$ordered
  if (!is.null(spec$control)) args$control <- spec$control
  # lavaan.mi needs a named list back. The values are collected here instead of
  # read from its result, which drops them all when the first fit fails.
  args[[nomo_missing_mi_fun()]] <- function(obj) {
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
  imputed <- nomo_missing_mi_impute(d, add, earlier, bar)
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
  list(sets = imputed$sets, notes = unique(c(imputed$notes, fitted$notes)),
       fit = fitted$fit, values = fitted$values)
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
# corrections, so the scaled version of each is used.
nomo_missing_mi_fit_measures <- function(fit, spec, srmr) {
  ordered <- length(spec$ordered) > 0L
  heard <- nomo_missing_mi_listen(
    lavaan::fitMeasures(fit, pool.method = if (ordered) "D2" else "D4", pool.robust = ordered)
  )
  measures <- heard$value
  header <- attr(measures, "header")
  measures <- stats::setNames(as.numeric(measures), names(measures))
  measures[["srmr"]] <- srmr
  # A model with no degrees of freedom has no test: lavaan gives no p value, and
  # lavaan.mi gives 1.
  if (measures[["df"]] == 0) measures[grepl("^pvalue", names(measures))] <- NA
  scaled <- ordered && "cfi.robust" %in% names(measures) && is.na(measures[["cfi.robust"]])
  if (scaled) measures <- measures[!grepl("\\.robust$", names(measures))]
  list(
    evidence = nomo_cfa_fit_evidence(measures, spec$guidance),
    method = attr(header, "pool.method"),
    robust = attr(header, "pool.robust"),
    scaled = scaled,
    notes = heard$heard[!(scaled & grepl("robust fit indices", heard$heard, ignore.case = TRUE))]
  )
}


nomo_missing_mi_pool <- function(stage, d, spec, pilot = NULL) {
  values <- stage$values
  part <- function(name) lapply(values, `[[`, name)
  standardized <- nomo_missing_mi_standardized(part("standardized"))
  measures <- nomo_missing_mi_fit_measures(stage$fit, spec, mean(unlist(part("srmr"))))
  admissible <- unlist(part("admissible"))
  methods <- nomo_missing_mi_methods(d)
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
        n_pooled = length(values),
        n_left_out = m - length(values),
        n_inadmissible = sum(!admissible),
        estimator = spec$estimator,
        pool_method = measures$method,
        pool_robust = measures$robust,
        auxiliary = if (length(spec$auxiliary)) {
          paste(spec$auxiliary, collapse = ", ")
        } else {
          NA_character_
        },
        seed = spec$seed,
        mice_version = utils::packageDescription("mice", fields = "Version"),
        lavaan_mi_version = utils::packageDescription("lavaan.mi", fields = "Version")
      ),
      imputation_variables = tibble::tibble(
        variable = names(d),
        role = ifelse(names(d) %in% spec$auxiliary, "auxiliary", "item"),
        n_missing = as.integer(colSums(is.na(d))),
        method = ifelse(nzchar(methods), methods, NA_character_)
      ),
      fitted_estimator = spec$fitted_estimator,
      scaled_indices = measures$scaled,
      notes = unique(c(stage$notes, measures$notes)),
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

  auxiliary <- v$variable[v$role == "auxiliary"]
  log <- add(
    log, "imputation_model",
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

  if (length(mi$notes)) {
    shown <- utils::head(mi$notes, 5L)
    log <- add(
      log, "imputation_notes",
      sprintf(
        "While imputing and fitting, the engines reported: %s%s.",
        paste(sub("\\.$", "", shown), collapse = "; "),
        if (length(mi$notes) > 5L) sprintf("; and %d more", length(mi$notes) - 5L) else ""
      ),
      paste(
        "Each is given once, however many imputed data sets it came from. A mice",
        "event \"constant\" or \"collinear\" names a variable mice did not use as a",
        "predictor."
      ),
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
          "\"norm\" is normal-theory imputation. Jia (2024) found that predictive mean",
          "matching, mice's default for numbers, left the pooled test with an error",
          "rate near zero and so likely little power to detect misfit. \"norm\" can",
          "impute values outside an item's response range, and the model is fitted to",
          "them as they are."
        )
      },
      if (any(used %in% c("polr", "logreg", "polyreg"))) {
        "Categories are imputed with mice's defaults, so an imputed value is one that was observed."
      }
    ), collapse = " "),
    reference = if ("norm" %in% used) "Jia (2024)" else ""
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
        "MLM did better, though somewhat liberal in small samples."
      ),
      reference = "Jia (2024)"
    )
  }

  log <- add(
    log, "imputation_pooling",
    sprintf("The test statistic was pooled with %s%s.", i$pool_method,
            if (isTRUE(i$pool_robust)) ", from the scaled statistic of each imputed data set" else ""),
    if (identical(i$pool_method, "D4")) {
      paste(c(
        paste(
          "D4 (Chan & Meng, 2022) pools likelihood-ratio tests. Grund et al. (2023)",
          "found it at least as reliable as D3, and D2 usually the least reliable."
        ),
        if (!identical(i$estimator, "ML")) {
          paste(
            "The unscaled statistic is pooled and then given the average scaling, the",
            "order of Jia's (2024) two best strategies for nonnormal items, which used D3."
          )
        }
      ), collapse = " ")
    } else {
      paste(
        "With ordered items the pooled test may be too liberal or too conservative.",
        "D2 is the only method available without maximum likelihood. Grund et al.",
        "(2023) found it sometimes too liberal in other models, and Sriutaisuk et al.",
        "(2025) found it conservative with ordinal items, with low power at 40% missing",
        "data. Do not rest a conclusion about fit on this test alone."
      )
    },
    reference = if (identical(i$pool_method, "D4")) {
      "Chan & Meng (2022); Grund et al. (2023)"
    } else {
      "Grund et al. (2023); Sriutaisuk et al. (2025)"
    }
  )

  add(
    log, "imputation_fit_indices",
    paste0(
      if (isTRUE(mi$scaled_indices)) {
        "CFI, TLI, and RMSEA are the scaled versions, because lavaan does not compute the robust ones from pooled statistics with ordered items. "
      } else {
        ""
      },
      "SRMR is the mean over the imputed data sets",
      if (nrow(mi$reliability)) {
        ", and so is each reliability coefficient, which has no interval"
      } else {
        ""
      },
      "."
    ),
    paste(
      "SRMR is averaged because lavaan.mi compares the pooled moments with the model",
      "as fitted to the first imputed data set, which makes its SRMR depend on their",
      "order."
    )
  )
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
nomo_missing_mi_attribution <- function(inline, engine, reference) {
  if (identical(engine, "mi") && reference %in% c("ml", "ml.x")) {
    return(paste(
      "FIML and multiple imputation both suit data missing at random.",
      nomo_missing_mi_misfit,
      "Check where the model misfits before preferring either."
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
    sprintf("Seed: %d", i$seed)
  ), indent = 2L)
  if (isTRUE(x$ordered)) {
    nomo_present_text(
      "With ordered items the pooled test may be too liberal or too conservative.", indent = 2L
    )
  }
  if (nomo_missing_mi_disagrees(x)) {
    nomo_present_text(
      "An estimate under multiple imputation is more than half a standard error from ",
      "FIML's. ",
      nomo_missing_mi_misfit, indent = 2L
    )
  }
  invisible(NULL)
}


nomo_missing_present_mi_variables <- function(x) {
  if (!is.data.frame(x$imputation_variables)) return(invisible(NULL))
  nomo_present_section("Imputation model")
  nomo_present_table(
    x$imputation_variables,
    c("Variable" = "variable", "Role" = "role", "Missing" = "n_missing",
      "mice method" = "method"),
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
    "Imputed data sets pooled" = as.character(i$n_pooled),
    "Imputed data sets left out" = as.character(i$n_left_out),
    "Inadmissible solutions pooled" = as.character(i$n_inadmissible),
    "Estimator" = i$estimator,
    "Pooled test" = sprintf("%s, from the %s statistics", i$pool_method,
                            if (i$pool_robust) "scaled" else "unscaled"),
    "Auxiliary variables" = if (is.na(i$auxiliary)) "none" else i$auxiliary,
    "Seed" = as.character(i$seed),
    "Software" = sprintf("mice %s, lavaan.mi %s", i$mice_version, i$lavaan_mi_version)
  )
  tibble::tibble(setting = names(rows), value = unname(rows))
}
