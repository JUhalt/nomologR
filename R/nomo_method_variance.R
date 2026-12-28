# Marker-based method variance -----------------------------------------------------

#' Method variance from a marker variable: the comprehensive CFA marker technique
#'
#' `nomo_method_variance()` tests whether a marker variable carries method
#' variance into a measurement model's indicators, whether that variance biases
#' the correlations among the substantive factors, and how much of each factor's
#' reliability it accounts for. It follows the comprehensive CFA marker
#' technique of Williams, Hartman, and Cavazotte (2010).
#'
#' @details
#' **Experimental.** This function is experimental and remains so after
#' nomologR 1.0.0. Its output may be reorganized during 1.x, without a
#' deprecation period, as the marker technique is extended beyond continuous
#' indicators. Any change will be described in NEWS; see the package help page,
#' `?nomologR`, for the stability policy.
#'
#' **The marker.** A marker variable is theoretically unrelated to the
#' substantive variables, so what it shares with them is taken to be method
#' variance (Lindell & Whitney, 2001). Williams et al. (2010) expand the
#' definition: a marker should also tap one or more of the biases present in the
#' measurement context, such as social desirability, transient mood, or common
#' scale anchors (Podsakoff et al., 2003). A marker chosen only because it is
#' unrelated, such as a demographic, may capture no method variance at all. The
#' marker is measured by two or more indicators, three or more by the authors'
#' recommendation.
#'
#' **Phase I: model comparisons.** Five models are fitted with
#' `lavaan::cfa(std.lv = TRUE)`:
#'
#' 1. *CFA*: the substantive factors and the marker factor, all correlated, with
#'    no method loadings. It supplies the marker indicators' loadings and error
#'    variances.
#' 2. *Baseline*: those loadings and error variances fixed at their CFA values,
#'    so the marker factor keeps its meaning, and the marker made orthogonal to
#'    the substantive factors.
#' 3. *Method-C*: Baseline plus a loading from the marker on every substantive
#'    indicator, constrained equal.
#' 4. *Method-U*: the same loadings, free to differ.
#' 5. *Method-R*: the retained method model with the substantive factor
#'    correlations fixed at their Baseline values.
#'
#' Baseline versus Method-C tests whether marker-based method variance is
#' present. Method-C versus Method-U tests whether its effects are equal, and
#' decides which method model is retained. The retained model versus Method-R
#' tests whether the method variance biases the substantive correlations. Each
#' comparison is a likelihood-ratio test at `alpha`.
#'
#' **Phase II: reliability decomposition.** From the completely standardized
#' estimates, each substantive factor's reliability in the Baseline model is
#' decomposed, using the retained method model, into a substantive part and a
#' method part (Williams et al., 2010, equations 1-3). `method_share` is the
#' method part as a proportion of the Baseline reliability.
#'
#' **Phase III: sensitivity.** Because the method loadings are estimates, the
#' retained model is refitted with them fixed at the ends of their 95% and 99%
#' confidence intervals farther from zero (Method-S(.05) and Method-S(.01)), so
#' a negative loading, as from a marker keyed opposite to the substantive
#' items, becomes more negative. The substantive correlations are then compared
#' across the models.
#'
#' **Checks.** lavaan's warnings are kept for each model and comparison, in
#' `engine_warnings` and as review rows of the decision log, and a model with
#' an improper solution, such as a negative variance, is a concern. The marker's
#' loadings and error variances from the CFA anchor every later model, so a CFA
#' that does not converge, or gives the marker a negative error variance or no
#' standard errors, stops the analysis, as does any model that does not
#' converge. With two marker indicators, the marker's loadings are identified
#' only through its correlations with the substantive factors, which the
#' technique assumes are zero, so the decision log asks for review.
#'
#' **What the technique cannot do.** It requires the marker to be orthogonal to
#' the substantive factors. In simulations, with an ideal marker it did not
#' find method variance that was absent. With a nonideal marker it sometimes
#' did, and with either kind it did not recover the substantive correlations
#' accurately (Richardson, Simmering, & Sturman, 2009). The results are evidence
#' about the method variance the chosen marker captures, not corrected
#' estimates, and other sources of method variance may remain (Podsakoff,
#' MacKenzie, & Podsakoff, 2012).
#'
#' **Progress.** A long run shows a progress bar counting the models fitted.
#' `options(nomologR.progress = FALSE)` turns bars off; **Progress bars** in
#' [nomologR-package] says when a bar is shown.
#'
#' @param model A lavaan measurement model for the substantive factors, as a
#'   string or a [nomo_model()] object. Indicators load on one factor each.
#' @param data A data frame holding the substantive and marker indicators.
#' @param marker The marker variable's indicators: two or more numeric column
#'   names that `model` does not use.
#' @param alpha Significance level for the model comparisons, one number
#'   strictly between 0 and .5. Default `.05`.
#' @param estimator,missing Optional lavaan `estimator` and `missing` options.
#'   With a robust estimator, the comparisons use lavaan's scaled difference
#'   tests.
#' @param marker_name Name given to the marker factor. Default `"Marker"`. It
#'   names a factor in lavaan syntax, so it must be a syntactic name, such as
#'   `"SocialDesirability"`, without spaces.
#'
#' @return A `nomo_method_variance` object. The fields to read are:
#'
#'   * `models`: each model's chi-square, degrees of freedom, p value
#'     (`pvalue`), CFI, TLI, RMSEA, and SRMR. With a robust estimator, the
#'     chi-square is scaled and the indices are robust, as in [nomo_cfa()].
#'   * `comparisons`: the three model comparisons, with their chi-square
#'     differences (`chisq_diff`), degrees of freedom (`df_diff`), and
#'     `p_value`.
#'   * `retained`: `"Method-C"` or `"Method-U"`.
#'   * `method_loadings`: each substantive indicator's standardized substantive
#'     and method loadings in the retained model, the share of its variance the
#'     marker accounts for, and the method loading's `p_value`.
#'   * `reliability`: each substantive factor's Baseline reliability, its
#'     substantive and method parts, and `method_share`.
#'   * `correlations`: each pair of substantive factors (`factor1`, `factor2`)
#'     and their correlation in the CFA, Baseline, retained, Method-S(.05), and
#'     Method-S(.01) models, with p values in the retained and sensitivity
#'     models (`retained_p_value`, `method_s_05_p_value`,
#'     `method_s_01_p_value`).
#'   * `marker_correlations`: the marker's correlation with each substantive
#'     factor in the CFA model; `factor1` is the substantive factor and
#'     `factor2` the marker.
#'   * `engine_warnings`: the warnings lavaan raised, by model and for the
#'     comparisons.
#'   * `fits` and `decision_log`.
#'
#'   A table with one p value for a test or an estimate names it `p_value`, as
#'   the rest of the package does. `correlations` has one for each model, so
#'   each is named `<model>_p_value`. In `models`, `pvalue` is the p value of
#'   each model's chi-square test, named as in the fit tables of [nomo_esem()]
#'   and [nomo_invariance()].
#'
#'   Other fields record the call, the settings used, and the syntax fitted.
#'   They may change between releases and are not part of the stable interface
#'   (see `?nomologR`).
#'
#'   `print()` shows the model comparisons, the reliability decomposition, the
#'   substantive correlations across the models, and any flag. `summary()` adds
#'   each model's fit, the loadings in the retained model, and each flag's
#'   recommendation.
#'
#' @references
#' Lindell, M. K., & Whitney, D. J. (2001). Accounting for common method
#' variance in cross-sectional research designs. *Journal of Applied
#' Psychology, 86*(1), 114-121. \doi{10.1037/0021-9010.86.1.114}
#'
#' Podsakoff, P. M., MacKenzie, S. B., Lee, J.-Y., & Podsakoff, N. P. (2003).
#' Common method biases in behavioral research: A critical review of the
#' literature and recommended remedies. *Journal of Applied Psychology, 88*(5),
#' 879-903. \doi{10.1037/0021-9010.88.5.879}
#'
#' Podsakoff, P. M., MacKenzie, S. B., & Podsakoff, N. P. (2012). Sources of
#' method bias in social science research and recommendations on how to
#' control it. *Annual Review of Psychology, 63*, 539-569.
#' \doi{10.1146/annurev-psych-120710-100452}
#'
#' Richardson, H. A., Simmering, M. J., & Sturman, M. C. (2009). A tale of
#' three perspectives: Examining post hoc statistical techniques for detection
#' and correction of common method variance. *Organizational Research Methods,
#' 12*(4), 762-800. \doi{10.1177/1094428109332834}
#'
#' Williams, L. J., Hartman, N., & Cavazotte, F. (2010). Method variance and
#' marker variables: A review and comprehensive CFA marker technique.
#' *Organizational Research Methods, 13*(3), 477-514.
#' \doi{10.1177/1094428110366036}
#'
#' @examples
#' # Social desirability as the marker for the Agency and Persistence items of
#' # the simulated validation study. In its population the marker shares
#' # nothing with those items, so no method variance should be detected.
#' model <- nomo_model(list(
#'   Agency = paste0("ag", 1:4),
#'   Persistence = paste0("pe", 1:4)
#' ))
#' mv <- nomo_method_variance(model, data = nomo_demo_network,
#'                            marker = c("sd1", "sd2", "sd3"))
#' mv
#' nomo_table(mv, "reliability")
#' @family confirmatory measurement model
#' @export
nomo_method_variance <- function(model,
                                 data,
                                 marker,
                                 alpha = 0.05,
                                 estimator = NULL,
                                 missing = NULL,
                                 marker_name = "Marker") {
  if (inherits(model, "nomo_model")) model <- as.character(model)
  if (!is.character(model) || length(model) != 1L || is.na(model) ||
        !nzchar(trimws(model))) {
    stop("`model` must be one non-empty lavaan model string.", call. = FALSE)
  }
  if (!is.data.frame(data) || !nrow(data)) {
    stop("`data` must be a non-empty data frame.", call. = FALSE)
  }
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) ||
        alpha <= 0 || alpha >= 0.5) {
    stop("`alpha` must be one number strictly between 0 and .5.", call. = FALSE)
  }
  if (!is.character(marker_name) || length(marker_name) != 1L ||
        is.na(marker_name) || !nzchar(marker_name)) {
    stop("`marker_name` must be one non-empty name.", call. = FALSE)
  }
  # The name is written into lavaan syntax, where a space or a symbol breaks
  # the model with a parser error about syntax the user never wrote (#145).
  if (!identical(make.names(marker_name), marker_name)) {
    stop(
      sprintf(
        paste0(
          "`marker_name` must be a syntactic name, such as \"%s\", because it ",
          "names the marker factor in lavaan syntax; \"%s\" is not."
        ),
        make.names(gsub("[^A-Za-z0-9_.]+", "", marker_name)), marker_name
      ),
      call. = FALSE
    )
  }

  structure <- nomo_method_variance_structure(model)
  nomo_method_variance_check(structure, data, marker, marker_name)

  # Each model's lavaan warnings are kept, by model (#145).
  engine_warnings <- list()
  # Seven models are fitted, or six with one substantive factor, which leaves
  # no correlation for Method-R to fix. The bar is drawn before the first ends.
  bar <- nomo_progress_start(6L + (length(structure$factors) > 1L),
                             "Marker-based method variance: models", show_now = TRUE)
  fit <- function(lines, label) {
    out <- withCallingHandlers(
      nomo_method_variance_fit(lines, data, estimator, missing, label),
      message = function(m) nomo_progress_clear(bar, m)
    )
    engine_warnings[[label]] <<- out$warnings
    nomo_progress_tick(bar)
    out$fit
  }

  # Phase I ----------------------------------------------------------------------
  marker_line <- paste0(marker_name, " =~ ", paste(marker, collapse = " + "))
  cfa <- fit(c(model, marker_line), "CFA")
  pe_cfa <- lavaan::parameterEstimates(cfa)
  nomo_method_variance_check_cfa(pe_cfa, marker, marker_name)
  loadings <- pe_cfa$est[pe_cfa$op == "=~" & pe_cfa$lhs == marker_name]
  errors <- vapply(marker, function(m) {
    pe_cfa$est[pe_cfa$op == "~~" & pe_cfa$lhs == m & pe_cfa$rhs == m]
  }, numeric(1))

  number <- function(x) sprintf("%.10g", x)
  baseline_lines <- c(
    model,
    paste0(marker_name, " =~ ", paste0(number(loadings), "*", marker, collapse = " + ")),
    paste0(marker, " ~~ ", number(errors), "*", marker),
    paste0(marker_name, " ~~ ", paste0("0*", structure$factors, collapse = " + "))
  )
  baseline <- fit(baseline_lines, "Baseline")

  items <- structure$items$item
  method_c_lines <- c(
    baseline_lines,
    paste0(marker_name, " =~ ", paste0("method*", items, collapse = " + "))
  )
  method_u_lines <- c(
    baseline_lines,
    paste0(marker_name, " =~ ", paste(items, collapse = " + "))
  )
  method_c <- fit(method_c_lines, "Method-C")
  method_u <- fit(method_u_lines, "Method-U")

  compare <- function(restricted, free, label, question) {
    out <- nomo_method_variance_capture(lavaan::lavTestLRT(free, restricted))
    engine_warnings[[label]] <<- out$warnings
    test <- out$value
    tibble::tibble(
      comparison = label,
      question = question,
      chisq_diff = test[["Chisq diff"]][[2L]],
      df_diff = as.integer(test[["Df diff"]][[2L]]),
      p_value = test[["Pr(>Chisq)"]][[2L]]
    )
  }
  questions <- nomo_method_variance_questions
  presence <- compare(baseline, method_c, "Baseline vs. Method-C",
                      questions[["presence", "question"]])
  equality <- compare(method_c, method_u, "Method-C vs. Method-U",
                      questions[["equality", "question"]])
  unequal <- isTRUE(equality$p_value < alpha)
  retained_label <- if (unequal) "Method-U" else "Method-C"
  retained <- if (unequal) method_u else method_c
  retained_lines <- if (unequal) method_u_lines else method_c_lines
  # With unequal effects, method loadings of opposite signs can cancel under
  # Method-C's equality constraint, so the presence test is repeated against
  # Method-U for the log (#145). `comparisons` keeps the published sequence.
  presence_unequal <- if (unequal) {
    compare(baseline, method_u, "Baseline vs. Method-U", questions[["presence", "question"]])
  }

  pe_base <- lavaan::parameterEstimates(baseline, standardized = TRUE)
  pairs <- nomo_method_variance_pairs(structure$factors)
  fixed_r <- vapply(seq_len(nrow(pairs)), function(i) {
    nomo_method_variance_value(pe_base, pairs$factor1[[i]], "~~", pairs$factor2[[i]], "est")
  }, numeric(1))
  method_r_lines <- c(
    retained_lines,
    if (nrow(pairs)) {
      paste0(pairs$factor1, " ~~ ", number(fixed_r), "*", pairs$factor2)
    }
  )
  bias <- if (nrow(pairs)) {
    method_r <- fit(method_r_lines, "Method-R")
    compare(method_r, retained, paste(retained_label, "vs. Method-R"),
            questions[["bias", "question"]])
  } else {
    method_r <- NULL
    tibble::tibble(
      comparison = paste(retained_label, "vs. Method-R"),
      question = questions[["bias", "question"]],
      chisq_diff = NA_real_, df_diff = NA_integer_, p_value = NA_real_
    )
  }
  comparisons <- dplyr::bind_rows(presence, equality, bias)

  # Phase III ----------------------------------------------------------------------
  # Each method loading moves away from zero, to the end of its interval
  # farther from zero: est + z * se had weakened a negative loading, so the
  # sensitivity models tested less method variance than the retained one (#145).
  pe_ret <- lavaan::parameterEstimates(retained, standardized = TRUE)
  method_rows <- pe_ret[pe_ret$op == "=~" & pe_ret$lhs == marker_name &
                          pe_ret$rhs %in% items, , drop = FALSE]
  sensitivity <- lapply(c(`Method-S(.05)` = 0.05, `Method-S(.01)` = 0.01), function(level) {
    farther <- method_rows$est + sign(method_rows$est) * stats::qnorm(1 - level / 2) * method_rows$se
    fit(c(
      baseline_lines,
      paste0(marker_name, " =~ ", paste0(number(farther), "*", method_rows$rhs, collapse = " + "))
    ), sprintf("Method-S(%s)", nomo_present_level(level)))
  })

  fits <- c(
    list(CFA = cfa, Baseline = baseline, `Method-C` = method_c, `Method-U` = method_u),
    if (!is.null(method_r)) list(`Method-R` = method_r),
    sensitivity
  )
  # Scaled or robust fit where the estimator provides it, as nomo_cfa() and
  # nomo_esem() report it.
  variants <- NULL
  models <- dplyr::bind_rows(lapply(names(fits), function(label) {
    m <- suppressWarnings(nomo_fit_measures_read(fits[[label]]))
    picked <- list()
    get <- function(name, ...) {
      found <- nomo_cfa_first_measure(m, c(...))
      picked[[name]] <<- found$variant
      found$value
    }
    row <- tibble::tibble(
      model = label,
      chisq = get("chisq", "chisq.scaled", "chisq"),
      df = as.integer(get("df", "df.scaled", "df")),
      pvalue = get("pvalue", "pvalue.scaled", "pvalue"),
      cfi = get("cfi", "cfi.robust", "cfi.scaled", "cfi"),
      tli = get("tli", "tli.robust", "tli.scaled", "tli"),
      rmsea = get("rmsea", "rmsea.robust", "rmsea.scaled", "rmsea"),
      srmr = get("srmr", "srmr")
    )
    if (is.null(variants)) variants <<- unlist(picked)
    row
  }))

  # Loadings and Phase II -----------------------------------------------------------
  method_loadings <- tibble::tibble(
    factor = structure$items$factor,
    item = items,
    substantive_loading = vapply(seq_along(items), function(i) {
      nomo_method_variance_value(pe_ret, structure$items$factor[[i]], "=~", items[[i]], "std.all")
    }, numeric(1)),
    method_loading = vapply(items, function(item) {
      nomo_method_variance_value(pe_ret, marker_name, "=~", item, "std.all")
    }, numeric(1), USE.NAMES = FALSE),
    p_value = vapply(items, function(item) {
      nomo_method_variance_value(pe_ret, marker_name, "=~", item, "pvalue")
    }, numeric(1), USE.NAMES = FALSE)
  )
  method_loadings$method_variance <- method_loadings$method_loading^2

  reliability <- nomo_method_variance_reliability(
    structure, pe_base, pe_ret, marker_name
  )

  correlations <- nomo_method_variance_correlations(
    pairs, fits, retained_label, sensitivity
  )
  pe_cfa_std <- lavaan::parameterEstimates(cfa, standardized = TRUE)
  marker_correlations <- tibble::tibble(
    factor1 = structure$factors,
    factor2 = marker_name,
    correlation = vapply(structure$factors, function(f) {
      nomo_method_variance_value(pe_cfa_std, f, "~~", marker_name, "std.all")
    }, numeric(1), USE.NAMES = FALSE)
  )
  admissible <- vapply(fits, function(f) {
    isTRUE(suppressWarnings(lavaan::lavInspect(f, "post.check")))
  }, logical(1))
  n_used <- lavaan::lavInspect(cfa, "nobs")

  log <- nomo_method_variance_log(
    marker, comparisons, retained_label, reliability, correlations, alpha,
    presence_unequal = presence_unequal
  )
  log <- dplyr::bind_rows(
    log[1L, , drop = FALSE],
    nomo_invariance_cases_log(
      nomo_log_new(), list(data_n = nrow(data), n_used = n_used, group_n = NULL),
      missing, ordered = character(), stage = "method_variance"
    ),
    log[-1L, , drop = FALSE],
    nomo_method_variance_engine_log(engine_warnings, admissible)
  )

  out <- list(
    call = match.call(),
    model = model,
    marker = marker,
    marker_name = marker_name,
    alpha = alpha,
    estimator = if (is.null(estimator)) NA_character_ else estimator,
    missing = if (is.null(missing)) NA_character_ else missing,
    data_n = nrow(data),
    n = n_used,
    models = models,
    fit_variants = variants,
    comparisons = comparisons,
    retained = retained_label,
    method_loadings = method_loadings,
    reliability = reliability,
    correlations = correlations,
    marker_correlations = marker_correlations,
    engine_warnings = engine_warnings,
    fits = fits,
    decision_log = log
  )
  class(out) <- c("nomo_method_variance", "list")
  out
}


# The substantive factors and their indicators, one factor per indicator.
nomo_method_variance_structure <- function(model) {
  partable <- nomo_network_model_table(model)
  measurement <- partable[partable$op == "=~", , drop = FALSE]
  if (!nrow(measurement)) {
    stop("`model` must define at least one factor with `=~`.", call. = FALSE)
  }
  if (anyDuplicated(measurement$rhs)) {
    stop(
      paste(
        "Each indicator must load on one factor. The reliability",
        "decomposition assumes simple structure."
      ),
      call. = FALSE
    )
  }
  list(
    factors = unique(measurement$lhs),
    items = tibble::tibble(factor = measurement$lhs, item = measurement$rhs)
  )
}


nomo_method_variance_check <- function(structure, data, marker, marker_name) {
  if (!is.character(marker) || length(marker) < 2L || anyNA(marker) ||
        anyDuplicated(marker)) {
    stop(
      "`marker` must name two or more distinct columns: the marker's indicators.",
      call. = FALSE
    )
  }
  overlap <- intersect(marker, structure$items$item)
  if (length(overlap)) {
    stop(
      sprintf(
        "Marker indicators cannot also be substantive indicators: %s.",
        paste(overlap, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  columns <- c(structure$items$item, marker)
  absent <- setdiff(columns, names(data))
  if (length(absent)) {
    stop(
      sprintf("Columns not in `data`: %s.", paste(absent, collapse = ", ")),
      call. = FALSE
    )
  }
  numeric <- vapply(data[columns], is.numeric, logical(1))
  if (!all(numeric)) {
    stop(
      sprintf(
        "Indicators must be numeric. Not numeric: %s.",
        paste(columns[!numeric], collapse = ", ")
      ),
      call. = FALSE
    )
  }
  if (marker_name %in% c(structure$factors, names(data))) {
    stop(
      sprintf(
        "`marker_name` \"%s\" is already a factor or column; choose another.",
        marker_name
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}


# A model fitted with its warnings kept rather than suppressed (#145). A model
# that does not converge stops the analysis: the later models and comparisons
# build on each one.
nomo_method_variance_fit <- function(lines, data, estimator, missing, label) {
  args <- list(model = paste(lines, collapse = "\n"), data = data, std.lv = TRUE)
  if (!is.null(estimator)) args$estimator <- estimator
  if (!is.null(missing)) args$missing <- missing
  out <- tryCatch(
    nomo_method_variance_capture(do.call(lavaan::cfa, args)),
    error = function(e) {
      stop(
        sprintf("The %s model could not be fitted: %s", label, conditionMessage(e)),
        call. = FALSE
      )
    }
  )
  fit <- out$value
  if (!isTRUE(lavaan::lavInspect(fit, "converged"))) {
    stop(
      sprintf(
        paste(
          "The %s model did not converge, so the marker technique cannot be",
          "completed. Check the marker's indicators and the sample size."
        ),
        label
      ),
      call. = FALSE
    )
  }
  list(fit = fit, warnings = out$warnings)
}


# An engine call's value with the warnings it raised, kept rather than shown or
# suppressed.
nomo_method_variance_capture <- function(expr) {
  warnings <- character()
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      warnings <<- unique(c(warnings, conditionMessage(w)))
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = warnings)
}


# The CFA's marker loadings and error variances are fixed into every later
# model, so they must be proper estimates (#145): a negative error variance or
# a loading without a standard error had been carried into the Baseline model
# unflagged, or had stopped a later model with an unrelated error.
nomo_method_variance_check_cfa <- function(pe, marker, marker_name) {
  loadings <- pe[pe$op == "=~" & pe$lhs == marker_name, , drop = FALSE]
  errors <- pe[pe$op == "~~" & pe$lhs %in% marker & pe$lhs == pe$rhs, , drop = FALSE]
  negative <- errors$lhs[!is.finite(errors$est) | errors$est <= 0]
  problems <- c(
    if (length(negative)) {
      sprintf("a negative error variance for %s", nomo_present_or(negative, "and"))
    },
    if (!all(is.finite(c(loadings$se, errors$se)))) "no standard errors for its parameters"
  )
  if (!length(problems)) return(invisible(TRUE))
  stop(
    sprintf(
      paste(
        "The CFA model gives the marker %s, so its loadings and error variances",
        "cannot anchor the later models. %s"
      ),
      nomo_present_or(problems, "and"),
      if (length(marker) < 3L) {
        paste(
          "With two indicators, the marker's loadings are identified only",
          "through its correlations with the substantive factors, which the",
          "technique assumes are zero; measure it with three or more."
        )
      } else {
        "Check the marker's indicators and the sample size."
      }
    ),
    call. = FALSE
  )
}


# The question each comparison answers: in full, as `comparisons` stores it,
# and in short, as print() and summary() show it within 80 columns. The two
# are written here only, and the display finds the short form by the stored
# question rather than by the row's position.
nomo_method_variance_questions <- data.frame(
  question = c(
    "Is marker-based method variance present?",
    "Are the method effects equal?",
    "Does the method variance bias the substantive correlations?"
  ),
  short = c("Method variance present?", "Method effects equal?", "Correlations biased?"),
  row.names = c("presence", "equality", "bias"),
  stringsAsFactors = FALSE
)


nomo_method_variance_value <- function(pe, lhs, op, rhs, column) {
  hit <- pe$op == op & ((pe$lhs == lhs & pe$rhs == rhs) | (pe$lhs == rhs & pe$rhs == lhs))
  if (any(hit)) pe[[column]][hit][[1L]] else NA_real_
}


nomo_method_variance_pairs <- function(factors) {
  if (length(factors) < 2L) {
    return(tibble::tibble(factor1 = character(), factor2 = character()))
  }
  combos <- utils::combn(factors, 2L)
  tibble::tibble(factor1 = combos[1L, ], factor2 = combos[2L, ])
}


# Williams et al. (2010), equations 1-3, from completely standardized estimates:
# the Baseline reliability, and its substantive and method parts in the
# retained method model.
nomo_method_variance_reliability <- function(structure, pe_base, pe_ret, marker_name) {
  dplyr::bind_rows(lapply(structure$factors, function(f) {
    items <- structure$items$item[structure$items$factor == f]
    std <- function(pe, lhs, op, rhs) {
      vapply(rhs, function(r) {
        nomo_method_variance_value(pe, if (op == "~~") r else lhs, op, r, "std.all")
      }, numeric(1))
    }
    base_loadings <- std(pe_base, f, "=~", items)
    base_errors <- std(pe_base, NA, "~~", items)
    total <- sum(base_loadings)^2 / (sum(base_loadings)^2 + sum(base_errors))

    substantive <- std(pe_ret, f, "=~", items)
    method <- std(pe_ret, marker_name, "=~", items)
    errors <- std(pe_ret, NA, "~~", items)
    denominator <- sum(substantive)^2 + sum(method)^2 + sum(errors)
    tibble::tibble(
      factor = f,
      reliability_total = total,
      reliability_substantive = sum(substantive)^2 / denominator,
      reliability_method = sum(method)^2 / denominator,
      method_share = (sum(method)^2 / denominator) / total
    )
  }))
}


# A table with one p value calls it `p_value`, as the rest of the package does;
# this one has a p value for each model, so each is `<model>_p_value`.
nomo_method_variance_correlations <- function(pairs, fits, retained_label, sensitivity) {
  if (!nrow(pairs)) {
    return(tibble::tibble(
      factor1 = character(), factor2 = character(), cfa = numeric(),
      baseline = numeric(), retained = numeric(), retained_p_value = numeric(),
      method_s_05 = numeric(), method_s_05_p_value = numeric(),
      method_s_01 = numeric(), method_s_01_p_value = numeric()
    ))
  }
  estimates <- lapply(fits, lavaan::parameterEstimates, standardized = TRUE)
  get <- function(label, column) {
    vapply(seq_len(nrow(pairs)), function(i) {
      nomo_method_variance_value(
        estimates[[label]], pairs$factor1[[i]], "~~", pairs$factor2[[i]], column
      )
    }, numeric(1))
  }
  tibble::tibble(
    factor1 = pairs$factor1,
    factor2 = pairs$factor2,
    cfa = get("CFA", "std.all"),
    baseline = get("Baseline", "std.all"),
    retained = get(retained_label, "std.all"),
    retained_p_value = get(retained_label, "pvalue"),
    method_s_05 = get("Method-S(.05)", "std.all"),
    method_s_05_p_value = get("Method-S(.05)", "pvalue"),
    method_s_01 = get("Method-S(.01)", "std.all"),
    method_s_01_p_value = get("Method-S(.01)", "pvalue")
  )
}


nomo_method_variance_log <- function(marker, comparisons, retained, reliability,
                                     correlations, alpha, presence_unequal = NULL) {
  log <- nomo_log_new()
  test_text <- function(row) {
    nomo_present_chisq(row$chisq_diff, row$df_diff, row$p_value, delta = TRUE)
  }
  alpha_text <- nomo_present_level(alpha)
  two <- length(marker) < 3L

  # With two indicators the marker's loadings are identified only through its
  # correlations with the substantive factors, which the technique assumes are
  # zero, so they rest on little information (#145).
  log <- nomo_log_add(
    log, stage = "method_variance", object = "marker",
    metric = "marker_assumption",
    value = length(marker),
    reference = "Williams, Hartman, & Cavazotte (2010)",
    severity = if (two) "review" else "info",
    observation = paste0(
      sprintf(
        "The marker is measured by %s and is assumed orthogonal to the substantive factors.",
        paste(marker, collapse = ", ")
      ),
      if (two) {
        paste(
          " With two indicators, its loadings are identified only through its",
          "correlations with the substantive factors, which the technique assumes",
          "are zero, so they may be unstable."
        )
      } else {
        ""
      }
    ),
    recommendation = paste(
      "State why the marker is theoretically unrelated to the substantive",
      "variables and which biases in this measurement context it taps. With a",
      "nonideal marker the technique can find method variance that is not",
      "there, and it does not recover substantive correlations accurately",
      "(Richardson, Simmering, & Sturman, 2009).",
      if (two) {
        "Williams et al. recommend three or more marker indicators."
      } else {
        ""
      }
    )
  )

  presence <- comparisons[1L, , drop = FALSE]
  present <- isTRUE(presence$p_value < alpha)
  # Method-C's equal loadings can hide unequal ones of opposite signs, which
  # cancel; with Method-U retained, "not detected" had contradicted the rest of
  # the log (#145).
  hidden <- !present && !is.null(presence_unequal)
  log <- nomo_log_add(
    log, stage = "method_variance", object = "Baseline vs. Method-C",
    metric = "method_variance_presence",
    value = presence$p_value,
    reference = sprintf("Likelihood-ratio test at alpha = %s", alpha_text),
    severity = if (present || hidden) "review" else "info",
    observation = if (hidden) {
      sprintf(
        paste(
          "Marker-based method variance is not detected under equal effects (%s),",
          "but the effects are unequal and Method-U is retained; against",
          "Baseline, Method-U's method loadings give %s."
        ),
        test_text(presence), test_text(presence_unequal)
      )
    } else {
      sprintf(
        "Marker-based method variance is %s (%s).",
        if (present) "present" else "not detected", test_text(presence)
      )
    },
    recommendation = if (hidden) {
      paste(
        "Method loadings of opposite signs cancel under Method-C's equality",
        "constraint. Read the Method-U loadings and the reliability",
        "decomposition rather than the equal-effects test."
      )
    } else if (present) {
      paste(
        "Report the method loadings and the reliability decomposition, and",
        "whether the method variance biases the substantive correlations."
      )
    } else {
      "Absence of evidence for this marker is not evidence against other sources of method variance."
    }
  )

  equality <- comparisons[2L, , drop = FALSE]
  log <- nomo_log_add(
    log, stage = "method_variance", object = "Method-C vs. Method-U",
    metric = "method_variance_equality",
    value = equality$p_value,
    reference = "Method-C is the equal-effects model Lindell and Whitney (2001) assume",
    severity = "info",
    observation = sprintf(
      "The method effects are %s (%s), so %s is retained.",
      if (identical(retained, "Method-U")) "unequal" else "consistent with equality",
      test_text(equality), retained
    ),
    recommendation = if (identical(retained, "Method-U")) {
      "Unequal effects contradict the correlational marker technique's assumption of equal method effects."
    } else {
      "Equal effects are consistent with the correlational marker technique's assumption."
    }
  )

  bias <- comparisons[3L, , drop = FALSE]
  if (is.finite(bias$p_value)) {
    biased <- bias$p_value < alpha
    log <- nomo_log_add(
      log, stage = "method_variance", object = bias$comparison,
      metric = "method_variance_bias",
      value = bias$p_value,
      reference = "Substantive correlations fixed at their Baseline values",
      severity = if (biased) "review" else "info",
      observation = sprintf(
        "The method variance %s the substantive correlations (%s).",
        if (biased) "biases" else "does not detectably bias", test_text(bias)
      ),
      recommendation = if (biased) {
        paste(
          "Compare the Baseline and", retained, "correlations, and report",
          "both; neither is a corrected estimate of the true correlation."
        )
      } else {
        "The Baseline and method-model correlations can be read as equivalent here."
      }
    )

    significant <- correlations$retained_p_value < alpha
    changed <- (significant != (correlations$method_s_05_p_value < alpha) |
                  significant != (correlations$method_s_01_p_value < alpha)) %in% TRUE
    log <- nomo_log_add(
      log, stage = "method_variance", object = "sensitivity",
      metric = "method_variance_sensitivity",
      value = sum(changed),
      reference = "Method loadings at the ends of their 95% and 99% intervals farther from zero",
      severity = if (any(changed)) "review" else "info",
      observation = if (any(changed)) {
        sprintf(
          "With the method loadings farther from zero, the significance of %s changes.",
          paste(correlations$factor1[changed], correlations$factor2[changed],
                sep = " with ", collapse = "; ")
        )
      } else {
        paste(
          "With the method loadings at the ends of their intervals farther from",
          "zero, no substantive correlation changes its significance."
        )
      },
      recommendation = "Report the sensitivity models beside the retained model."
    )
  }

  log <- nomo_log_add(
    log, stage = "method_variance", object = "reliability",
    metric = "method_variance_reliability",
    value = max(reliability$method_share),
    reference = "Williams et al. (2010), reliability decomposition",
    severity = "info",
    observation = sprintf(
      "Share of each factor's reliability due to the marker: %s.",
      paste0(reliability$factor, " ", nomo_present_percent(reliability$method_share),
             collapse = "; ")
    ),
    recommendation = "The rest is substantive; neither part corrects the other."
  )
  log
}


# lavaan's warnings as review rows, and a model whose solution fails lavaan's
# admissibility check (a negative variance, a covariance matrix that is not
# positive definite) as a concern (#145): both had been suppressed. The
# check's own warning is reported in the concern. Each message is a sentence
# in plain words, as nomo_invariance_warning_text() gives it, so the
# recommendation that follows it in summary() is a sentence of its own.
nomo_method_variance_engine_log <- function(engine_warnings, admissible) {
  log <- nomo_log_new()
  for (label in names(engine_warnings)) {
    found <- engine_warnings[[label]]
    checked <- grepl("post_check", found, fixed = TRUE)
    if (label %in% names(admissible) && !admissible[[label]]) {
      log <- nomo_log_add(
        log, stage = "method_variance", object = label,
        metric = "improper_solution",
        reference = "lavaan's admissibility check of the solution",
        severity = "concern",
        observation = sprintf(
          "The %s solution is improper: %s.", label,
          if (any(checked)) {
            paste(nomo_invariance_warning_text(found[checked], period = FALSE),
                  collapse = "; ")
          } else {
            "lavaan's admissibility check failed"
          }
        ),
        recommendation = paste(
          "Do not interpret this model's estimates. Check the marker's",
          "indicators and the sample size."
        )
      )
      found <- found[!checked]
    }
    for (message in found) {
      log <- nomo_log_add(
        log, stage = "method_variance", object = label,
        metric = "engine_warning",
        reference = "Engine warnings must remain visible",
        severity = "review",
        observation = sprintf(
          "lavaan warned when fitting %s: %s",
          if (grepl(" vs. ", label, fixed = TRUE)) {
            paste("the comparison", label)
          } else {
            paste("the", label, "model")
          },
          nomo_invariance_warning_text(message)
        ),
        recommendation = "Inspect the warning before interpreting this model."
      )
    }
  }
  log
}


nomo_present_p_text <- function(p) {
  shown <- nomo_present_p(p)
  ifelse(grepl("^[<>]", shown), shown, paste("=", shown))
}


# Presentation ----------------------------------------------------------------------
#
# print() gives the comparisons, the reliability decomposition, the
# substantive correlations across the models, and the flags; summary() adds
# each model's fit, the loadings in the retained model, and each flag's
# recommendation. Both define the models they name (#144).

nomo_method_variance_present_facts <- function(x) {
  nomo_present_header(
    "nomo_method_variance", "Marker-based method variance",
    summary = inherits(x, "summary_nomo_method_variance"),
    source = "Williams, Hartman, & Cavazotte (2010)"
  )
  count <- function(v) nomo_present_stat(v, "count")
  data_n <- x[["data_n"]]
  cases <- if (length(data_n) && isTRUE(x$n < data_n)) {
    sprintf("Cases: %s of %s used", count(x$n), count(data_n))
  } else {
    sprintf("Cases: %s", count(x$n))
  }
  estimator <- x$estimator_shown
  nomo_present_facts(c(
    sprintf("Marker: %s", paste(x$marker, collapse = ", ")),
    cases,
    if (!is.na(estimator)) paste("Estimator:", estimator) else ""
  ))
  nomo_present_facts(c(
    sprintf("Retained: %s", x$retained),
    sprintf("Comparisons at alpha = %s", nomo_present_level(x$alpha))
  ))
}


# The flags, each under the unit it concerns: the marker, the cases, a
# comparison, a model, or the sensitivity check.
nomo_method_variance_present_flagged <- function(log, recommendation = FALSE) {
  if (!is.data.frame(log) || !nrow(log)) return(invisible(NULL))
  unit <- ifelse(log$metric == "cases_used", "Cases", log$object)
  unit <- paste0(toupper(substr(unit, 1L, 1L)), substring(unit, 2L))
  nomo_present_flagged(log, recommendation = recommendation, unit = unit)
}


# The models every table names, defined as a key (guide point 23).
nomo_method_variance_present_models <- function(method_r = TRUE) {
  nomo_present_key(c(
    CFA = paste(
      "Confirmatory factor analysis of the substantive factors and the marker,",
      "all correlated, with no method loadings; it gives the marker's loadings",
      "and error variances."
    ),
    Baseline = paste(
      "The marker uncorrelated with the substantive factors, its loadings and",
      "error variances fixed at their CFA values."
    ),
    "Method-C" = "Baseline plus equal marker loadings on every substantive item.",
    "Method-U" = "Baseline plus marker loadings free to differ.",
    "Method-R" = if (isTRUE(method_r)) {
      "The retained model with the substantive correlations fixed at their Baseline values."
    } else {
      ""
    },
    "Method-S(.05), Method-S(.01)" = paste(
      "The retained method loadings fixed at the ends of their 95% and 99%",
      "intervals farther from zero."
    )
  ), title = "Models")
}


nomo_method_variance_present_closing <- function() {
  cat("\n")
  nomo_present_text(
    "The results describe the method variance this marker captures; they are ",
    "not corrected estimates, and other sources of method variance may remain."
  )
}


# What print() and summary() need beyond the stored fields.
nomo_method_variance_display_fields <- function(x) {
  x$estimator_shown <- nomo_invariance_estimator(x)
  x$test_label <- nomo_invariance_test_label(x)
  x
}


#' @rdname printing
#' @export
print.nomo_method_variance <- function(x, digits = NULL, ...) {
  nomo_present_local_digits(digits)
  shown <- nomo_method_variance_display_fields(x)
  nomo_method_variance_present_facts(shown)
  nomo_method_variance_present_comparisons(x$comparisons, single_factor = !nrow(x$correlations))
  nomo_method_variance_present_reliability(x$reliability)
  nomo_method_variance_present_correlations(x$correlations, x$retained)
  nomo_method_variance_present_flagged(x$decision_log)
  nomo_method_variance_present_models("Method-R" %in% names(x$fits))
  nomo_invariance_key_note(c("df", shown$estimator_shown))
  nomo_method_variance_present_closing()
  nomo_present_pointer(
    c("summary(x)", "nomo_table(x, \"decision_log\")"),
    c("each model's fit and the method loadings", "every recorded decision")
  )
  invisible(x)
}


#' @export
summary.nomo_method_variance <- function(object, ...) {
  out <- object[c("marker", "data_n", "n", "alpha", "retained", "models", "comparisons",
                  "method_loadings", "reliability", "correlations",
                  "marker_correlations", "fit_variants", "decision_log")]
  shown <- nomo_method_variance_display_fields(object)
  out$estimator_shown <- shown$estimator_shown
  out$test_label <- shown$test_label
  out$method_r <- "Method-R" %in% names(object$fits)
  class(out) <- c("summary_nomo_method_variance", "list")
  out
}


#' @rdname printing
#' @export
print.summary_nomo_method_variance <- function(x, digits = NULL, ...) {
  nomo_present_local_digits(digits)
  nomo_method_variance_present_facts(x)
  fit <- function(kind) function(v) nomo_present_stat(v, kind)
  nomo_present_section("Models")
  nomo_present_table(
    x$models,
    c("Model" = "model", "Chi-square" = "chisq", "df" = "df", "p" = "pvalue",
      "CFI" = "cfi", "TLI" = "tli", "RMSEA" = "rmsea", "SRMR" = "srmr"),
    formats = list(chisq = fit("stat"), df = fit("df"), pvalue = nomo_present_p,
                   cfi = fit("fit_bounded"), tli = fit("fit"), rmsea = fit("fit"),
                   srmr = fit("fit")),
    more = "nomo_table(x, \"models\")"
  )
  note <- nomo_invariance_versions_note(
    x$fit_variants, x$test_label, tests = "the model comparisons",
    indices = c(CFI = "cfi", TLI = "tli", RMSEA = "rmsea")
  )
  if (nzchar(note)) nomo_present_text(note, indent = 2L)
  nomo_method_variance_present_comparisons(x$comparisons, single_factor = !nrow(x$correlations))

  nomo_present_section(sprintf("Loadings in %s (completely standardized)", x$retained))
  loading <- fit("loading")
  nomo_present_table(
    x$method_loadings,
    c("Factor" = "factor", "Item" = "item", "Substantive" = "substantive_loading",
      "Method" = "method_loading", "Method p" = "p_value",
      "Method variance" = "method_variance"),
    formats = list(substantive_loading = loading, method_loading = loading,
                   p_value = nomo_present_p, method_variance = nomo_present_percent),
    more = "nomo_table(x, \"loadings\")",
    keep = c(nomo_present_keep, "Item", "Method")
  )
  nomo_method_variance_present_reliability(x$reliability)
  nomo_method_variance_present_correlations(x$correlations, x$retained)
  nomo_method_variance_present_flagged(x$decision_log, recommendation = TRUE)
  nomo_method_variance_present_models(x$method_r)
  nomo_present_key(nomo_invariance_key_entries(c(
    "CFI", "TLI", "RMSEA", "SRMR", "df", x$estimator_shown
  )))
  nomo_method_variance_present_closing()
  nomo_present_pointer(
    c("nomo_table(x, \"decision_log\")", "x$fits"),
    c("every recorded decision", "each model's lavaan fit")
  )
  invisible(x)
}


# The comparisons in the order they are made, each with the question it
# answers, so the table can be read without the documentation. A question
# without a short form is shown as stored. With one substantive factor there
# is no correlation to bias, so the Method-R comparison, which was not run, is
# left out and said to be (#145).
nomo_method_variance_present_comparisons <- function(comparisons, single_factor = FALSE) {
  shown <- comparisons
  questions <- nomo_method_variance_questions
  short <- questions$short[match(shown$question, questions$question)]
  shown$question_shown <- ifelse(is.na(short), shown$question, short)
  if (isTRUE(single_factor)) {
    shown <- shown[shown$question != questions[["bias", "question"]], , drop = FALSE]
  }
  nomo_present_section("Model comparisons")
  nomo_present_table(
    shown,
    c("Comparison" = "comparison", "Question" = "question_shown",
      "Delta chi-square" = "chisq_diff", "df" = "df_diff", "p" = "p_value"),
    formats = list(chisq_diff = function(v) nomo_present_stat(v, "stat"),
                   df_diff = function(v) nomo_present_stat(v, "df"),
                   p_value = nomo_present_p),
    more = "nomo_table(x, \"comparisons\")"
  )
  if (isTRUE(single_factor)) {
    nomo_present_text(
      "With one substantive factor there are no correlations to bias, so ",
      "Method-R is not fitted.", indent = 2L
    )
  }
}


nomo_method_variance_present_reliability <- function(reliability) {
  nomo_present_section("Reliability decomposition")
  part <- function(v) nomo_present_stat(v, "reliability")
  nomo_present_table(
    reliability,
    c("Factor" = "factor", "Total" = "reliability_total",
      "Substantive" = "reliability_substantive", "Method" = "reliability_method",
      "Method share" = "method_share"),
    formats = list(reliability_total = part, reliability_substantive = part,
                   reliability_method = part, method_share = nomo_present_percent),
    more = "nomo_table(x, \"reliability\")",
    keep = c(nomo_present_keep, "Method share")
  )
}


# The models are named as in the models table, the retained one by its name.
# The correlations take three decimals, one precision for all of them here,
# since the sensitivity models move them in the third (guide point 9).
nomo_method_variance_present_correlations <- function(correlations, retained) {
  if (!nrow(correlations)) return(invisible(NULL))
  shown <- correlations
  shown$pair <- paste(shown$factor1, "with", shown$factor2)
  r <- function(v) nomo_present_stat(v, "r", digits = 3L)
  nomo_present_section("Substantive correlations")
  nomo_present_table(
    shown,
    stats::setNames(
      c("pair", "cfa", "baseline", "retained", "method_s_05", "method_s_01"),
      c("Factors", "CFA", "Baseline", retained, "Method-S(.05)", "Method-S(.01)")
    ),
    formats = list(cfa = r, baseline = r, retained = r, method_s_05 = r, method_s_01 = r),
    more = "nomo_table(x, \"correlations\")"
  )
}
