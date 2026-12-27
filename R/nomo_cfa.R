# Confirmatory factor analysis ------------------------------------------------

#' Guided confirmatory factor analysis
#'
#' `nomo_cfa()` fits a researcher-specified confirmatory factor model with
#' `lavaan::cfa()` and adds a transparent guidance layer around estimator
#' choice, convergence, standardized loadings, global fit, local residuals,
#' Heywood diagnostics, and modification indices.
#'
#' The fitted `lavaan` object is retained unchanged in `$fit`. `nomologR` does
#' not free parameters, add residual covariances, delete indicators, or refit a
#' different model in response to fit statistics or modification indices.
#'
#' @param model A researcher-specified `lavaan` measurement-model syntax string
#'   or an object created by [nomo_model()].
#' @param data A data frame containing the model indicators.
#' @param ordered Optional character vector naming binary/ordinal indicators.
#'   Model indicators stored as ordered factors are treated as declared whether
#'   or not they are named here, because `lavaan` fits them as categorical; the
#'   decision log flags them for review. Names that are not variables in the
#'   model are not used, and the decision log lists them. When any indicator is
#'   ordered and `estimator = NULL`, `nomo_cfa()` explicitly requests `WLSMV`.
#'   When none is ordered and the estimator is ML or a robust ML, numeric
#'   indicators with 4 or fewer observed categories are flagged for review,
#'   and `print()` names this argument as the remedy (Rhemtulla et al., 2012).
#'   An indicator's categories are those its factor's indicators use between
#'   them, so a five-point item whose answers fall in three categories is not
#'   flagged; [nomo_screen()] reports its distribution.
#' @param estimator Optional `lavaan` estimator. For continuous indicators,
#'   leaving this as `NULL` preserves `lavaan::cfa()`'s default. Robust ML
#'   variants such as `"MLR"` remain explicit researcher choices; with 5 to 7
#'   observed categories under ML, the decision log notes that `"MLR"` suits
#'   non-normal responses.
#' @param missing Optional `lavaan` missing-data option such as `"fiml"` for
#'   continuous ML models or `"pairwise"` where supported.
#' @param std.lv Logical. Passed directly to `lavaan::cfa()`.
#' @param control Optional named list passed to lavaan's optimizer through
#'   `lavaan::cfa(control = ...)`. This is an advanced troubleshooting/reproducibility
#'   option; non-default optimizer controls are recorded in the decision log.
#' @param modification_indices Logical; if `TRUE`, compute modification indices
#'   as quarantined diagnostics. They never trigger automatic respecification.
#' @param mi_top Number of largest modification indices to retain in the compact
#'   `$top_modification_indices` view. The full table remains available in
#'   `$modification_indices`.
#' @param guidance Guidance settings from [nomo_defaults()].
#'   A list holding only the settings to change is completed from the defaults;
#'   a name that is not a setting is an error.
#'
#' @return A `nomo_cfa` object. The fields to read are:
#'
#'   * `fit`: the unchanged `lavaan` fit, for anything else `lavaan` reports.
#'   * `model`: the model syntax fitted.
#'   * `converged`, `estimator`, `data_n`, `n_used`, and `sample_summary`.
#'     `estimator` is stored in upper case, so `"mlr"` is stored as `"MLR"` and
#'     a requested `"default"` as `"DEFAULT"`.
#'   * `fit_evidence`: global fit indices with their review references;
#'     `variant` names the `lavaan` measure each value comes from. Robust
#'     values are preferred, then scaled ones, then standard ones. When
#'     `lavaan` was asked for a scaled test statistic but could not compute it,
#'     every value is the standard one, and the decision log says so.
#'   * `standardized_loadings`: one row per loading, with its interval, flag,
#'     and explanation. A loading whose sign is opposite to most loadings on
#'     its factor, as a reverse-keyed item's is until it is recoded, is
#'     flagged for review; cross-loadings are not compared.
#'   * `factor_correlations`: latent correlations with intervals. A
#'     correlation the model fixes, such as the zero correlations of a
#'     bifactor model, is listed at its fixed value; `summary()` shows it as
#'     fixed rather than estimated.
#'   * `heywood`: improper-solution signals, if any: a negative variance, a
#'     standardized loading or latent correlation beyond 1, or a latent or
#'     residual covariance matrix that is not positive definite, whose `value`
#'     is the smallest eigenvalue of the matrix as correlations. The decision
#'     log also flags for review a model fitted to fewer cases than it has
#'     free parameters.
#'   * `parameter_estimates` and `standardized_solution`: `lavaan`'s parameter
#'     tables, as tibbles.
#'   * `residual_matrix` and `residual_pairs`: residual correlations, the pairs
#'     largest first.
#'   * `modification_indices` and `top_modification_indices`: diagnostics
#'     only; nothing is freed.
#'   * `engine_warnings`: warnings `lavaan` raised.
#'   * `decision_log`.
#'
#'   In `sample_summary`, `pct_dropped` is a proportion between 0 and 1. The
#'   tables flag in different vocabularies: `attention` is `"info"`,
#'   `"review"`, or `"unavailable"` in `fit_evidence`, and `"KEEP"`,
#'   `"REVIEW"`, or `"STRONG REVIEW"` in `standardized_loadings`; `severity` in
#'   `heywood` and `decision_log` is `"info"`, `"review"`, or `"concern"`. See
#'   **Conventions in returned tables** in `?nomologR`.
#'
#'   In `standardized_loadings`, a loading is `"REVIEW"` when its absolute
#'   value is below `guidance$cfa_loading_reference` (.50 by default) or when
#'   no finite standardized loading is available, and `"STRONG REVIEW"` when
#'   its absolute value exceeds 1, a sign of an improper solution; otherwise
#'   it is `"KEEP"`. The same words mean something different in [nomo_efa()],
#'   where `"STRONG REVIEW"` means two or more of a weak primary loading, a
#'   cross-loading, and a low communality. `explanation` gives the reason.
#'
#'   In `fit_evidence`, an index beyond its reference in
#'   `guidance$fit_reference` is `"review"`: by default, CFI or TLI below .95,
#'   RMSEA above .06, or SRMR above .08. An index that could not be computed
#'   is `"unavailable"`.
#'
#'   Other fields record the call, the settings used, and intermediate engine
#'   results. They may change between releases and are not part of the stable
#'   interface (see `?nomologR`).
#'
#'   `print()` shows the cases used, the estimator, convergence, the fit
#'   indices, and how many flags were raised. `summary()` adds the chi-square
#'   test, the fit indices with their references, the standardized loadings,
#'   the factor correlations, any improper solution, the largest residual
#'   correlations and modification indices, and each flag with its
#'   explanation; for a model that did not converge it shows only the flags.
#'
#' @references
#' Historical foundations:
#'
#' Bentler, P. M., & Bonett, D. G. (1980). Significance tests and goodness of
#' fit in the analysis of covariance structures. *Psychological Bulletin,
#' 88*(3), 588-606. \doi{10.1037/0033-2909.88.3.588}
#'
#' Jöreskog, K. G. (1969). A general approach to confirmatory maximum
#' likelihood factor analysis. *Psychometrika, 34*(2), 183-202.
#' \doi{10.1007/BF02289343}
#'
#' Fit evaluation:
#'
#' Bentler, P. M. (1990). Comparative fit indexes in structural models.
#' *Psychological Bulletin, 107*(2), 238-246.
#' \doi{10.1037/0033-2909.107.2.238}
#'
#' Browne, M. W., & Cudeck, R. (1992). Alternative ways of assessing model fit.
#' *Sociological Methods & Research, 21*(2), 230-258.
#' \doi{10.1177/0049124192021002005}
#'
#' Hu, L.-T., & Bentler, P. M. (1999). Cutoff criteria for fit indexes in
#' covariance structure analysis: Conventional criteria versus new
#' alternatives. *Structural Equation Modeling, 6*(1), 1-55.
#' \doi{10.1080/10705519909540118}
#'
#' Marsh, H. W., Hau, K.-T., & Wen, Z. (2004). In search of golden rules:
#' Comment on hypothesis-testing approaches to setting cutoff values for fit
#' indexes and dangers in overgeneralizing Hu and Bentler's (1999) findings.
#' *Structural Equation Modeling, 11*(3), 320-341.
#' \doi{10.1207/s15328007sem1103_2}
#'
#' Estimation, respecification, and improper solutions:
#'
#' Bollen, K. A. (1989). *Structural equations with latent variables*. Wiley.
#' \doi{10.1002/9781118619179}
#'
#' Enders, C. K., & Bandalos, D. L. (2001). The relative performance of full
#' information maximum likelihood estimation for missing data in structural
#' equation models. *Structural Equation Modeling, 8*(3), 430-457.
#' \doi{10.1207/S15328007SEM0803_5}
#'
#' Flora, D. B., & Curran, P. J. (2004). An empirical evaluation of alternative
#' methods of estimation for confirmatory factor analysis with ordinal data.
#' *Psychological Methods, 9*(4), 466-491. \doi{10.1037/1082-989X.9.4.466}
#'
#' Kolenikov, S., & Bollen, K. A. (2012). Testing negative error variances: Is
#' a Heywood case a symptom of misspecification? *Sociological Methods &
#' Research, 41*(1), 124-167. \doi{10.1177/0049124112442138}
#'
#' MacCallum, R. C., Roznowski, M., & Necowitz, L. B. (1992). Model
#' modifications in covariance structure analysis: The problem of
#' capitalization on chance. *Psychological Bulletin, 111*(3), 490-504.
#' \doi{10.1037/0033-2909.111.3.490}
#'
#' Rhemtulla, M., Brosseau-Liard, P. É., & Savalei, V. (2012). When can
#' categorical variables be treated as continuous? A comparison of robust
#' continuous and categorical SEM estimation methods under suboptimal
#' conditions. *Psychological Methods, 17*(3), 354-373.
#' \doi{10.1037/a0029315}
#'
#' Rosseel, Y. (2012). lavaan: An R package for structural equation modeling.
#' *Journal of Statistical Software, 48*(2), 1-36. \doi{10.18637/jss.v048.i02}
#'
#' Schafer, J. L., & Graham, J. W. (2002). Missing data: Our view of the state
#' of the art. *Psychological Methods, 7*(2), 147-177.
#' \doi{10.1037/1082-989X.7.2.147}
#'
#' @family confirmatory measurement model
#' @export
#'
#' @examples
#' model <- '
#'   visual  =~ x1 + x2 + x3
#'   textual =~ x4 + x5 + x6
#'   speed   =~ x7 + x8 + x9
#' '
#' out <- nomo_cfa(model, data = lavaan::HolzingerSwineford1939)
#' summary(out)
#'
#' \donttest{
#' # Declared ordered indicators request WLSMV rather than ML
#' ordinal_model <- nomo_model(list(
#'   A = c("a1", "a2", "a3", "a4", "a5"),
#'   B = c("b1", "b2", "b3", "b4", "b5")
#' ))
#' out_ord <- nomo_cfa(
#'   ordinal_model,
#'   data = nomo_demo_ordinal,
#'   ordered = names(nomo_demo_ordinal)
#' )
#' out_ord$fit_evidence
#' }
nomo_cfa <- function(model,
                     data,
                     ordered = NULL,
                     estimator = NULL,
                     missing = NULL,
                     std.lv = FALSE,
                     control = NULL,
                     modification_indices = TRUE,
                     mi_top = 10L,
                     guidance = nomo_defaults()) {
  if (inherits(model, "nomo_model")) model <- as.character(model)

  if (!is.character(model) || length(model) != 1L || is.na(model) ||
      !nzchar(trimws(model))) {
    stop("`model` must be one non-empty lavaan model-syntax string.", call. = FALSE)
  }
  if (!is.data.frame(data) || nrow(data) < 1L) {
    stop("`data` must be a non-empty data frame.", call. = FALSE)
  }

  if (is.null(ordered)) {
    ordered <- character()
  } else {
    if (!is.character(ordered) || anyNA(ordered) ||
        any(!nzchar(trimws(ordered)))) {
      stop("`ordered` must be NULL or a character vector of indicator names.", call. = FALSE)
    }
    ordered <- unique(trimws(ordered))
    missing_ordered <- setdiff(ordered, names(data))
    if (length(missing_ordered)) {
      stop(
        sprintf(
          "Ordered indicator(s) not found in `data`: %s.",
          paste(missing_ordered, collapse = ", ")
        ),
        call. = FALSE
      )
    }
  }

  if (!is.null(estimator)) {
    if (!is.character(estimator) || length(estimator) != 1L || is.na(estimator) ||
        !nzchar(trimws(estimator))) {
      stop("`estimator` must be NULL or one non-empty character value.", call. = FALSE)
    }
    estimator <- toupper(trimws(estimator))
  }

  if (!is.null(missing)) {
    if (!is.character(missing) || length(missing) != 1L || is.na(missing) ||
        !nzchar(trimws(missing))) {
      stop("`missing` must be NULL or one non-empty character value.", call. = FALSE)
    }
    missing <- trimws(missing)
  }

  if (!is.logical(std.lv) || length(std.lv) != 1L || is.na(std.lv)) {
    stop("`std.lv` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(control)) {
    if (!is.list(control) || is.null(names(control)) ||
        anyNA(names(control)) || any(!nzchar(trimws(names(control))))) {
      stop("`control` must be NULL or a named list of lavaan optimizer controls.", call. = FALSE)
    }
  }
  if (!is.logical(modification_indices) || length(modification_indices) != 1L ||
      is.na(modification_indices)) {
    stop("`modification_indices` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!nomo_is_whole_number(mi_top) || mi_top < 0) {
    stop("`mi_top` must be a non-negative integer.", call. = FALSE)
  }
  mi_top <- as.integer(mi_top)
  guidance <- nomo_guidance_complete(guidance)
  nomo_cfa_validate_guidance(guidance)

  # Only the model's indicators count as ordered (#145). Declared names outside
  # the model are noted in the log, and indicators stored as ordered factors are
  # treated as declared, because lavaan fits them as categorical either way.
  model_observed <- tryCatch(
    as.character(lavaan::lavNames(lavaan::lavaanify(model), type = "ov")),
    error = function(e) character()
  )
  ordered_unused <- setdiff(ordered, model_observed)
  ordered_found <- nomo_ordered_indicators(model, data, intersect(ordered, model_observed))
  ordered <- ordered_found$ordered
  ordered_detected <- ordered_found$detected
  detected_note <- if (length(ordered_detected)) {
    sprintf(
      " %s and %s as declared: %s.",
      nomo_present_noun(
        length(ordered_detected),
        "This indicator is stored as an ordered factor",
        "These indicators are stored as ordered factors"
      ),
      nomo_present_noun(length(ordered_detected), "counts", "count"),
      paste(ordered_detected, collapse = ", ")
    )
  } else {
    ""
  }

  if (length(ordered) && !is.null(estimator) && grepl("^ML", estimator)) {
    stop(
      paste0(
        "ML-family estimators are not supported here with declared ordered ",
        "indicators.", detected_note, " Leave `estimator = NULL` for WLSMV or choose a ",
        "categorical-data estimator supported by lavaan."
      ),
      call. = FALSE
    )
  }

  if (length(ordered) && !is.null(missing) &&
      tolower(missing) %in% c("ml", "fiml", "ml.x", "fiml.x")) {
    stop(
      paste0(
        "FIML is not supported by lavaan for declared ordered indicators.",
        detected_note, " Use an ordered-data missingness option supported by your estimator ",
        "or address missingness before this model."
      ),
      call. = FALSE
    )
  }
  # After the argument checks, so their more specific messages come first.
  nomo_check_model_variables(model, data)

  estimator_source <- if (length(ordered) && is.null(estimator)) {
    "ordered_default"
  } else if (is.null(estimator)) {
    "lavaan_default"
  } else {
    "researcher"
  }

  estimator_requested <- estimator
  if (length(ordered) && is.null(estimator_requested)) estimator_requested <- "WLSMV"

  fit_args <- list(model = model, data = data, std.lv = std.lv)
  if (length(ordered)) fit_args$ordered <- ordered
  if (!is.null(estimator_requested)) fit_args$estimator <- estimator_requested
  if (!is.null(missing)) fit_args$missing <- missing
  if (!is.null(control)) fit_args$control <- control

  engine_warnings <- character()
  fit <- tryCatch(
    withCallingHandlers(
      do.call(lavaan::cfa, fit_args),
      warning = function(w) {
        engine_warnings <<- unique(c(engine_warnings, conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      stop(paste0("CFA estimation failed: ", conditionMessage(e)), call. = FALSE)
    }
  )

  options <- tryCatch(lavaan::lavInspect(fit, "options"), error = function(e) list())
  engine_estimator <- if (!is.null(options$estimator)) {
    toupper(as.character(options$estimator)[1L])
  } else if (!is.null(estimator_requested)) {
    toupper(estimator_requested)
  } else {
    NA_character_
  }

  estimator_label <- if (!is.null(estimator_requested)) {
    toupper(estimator_requested)
  } else {
    engine_estimator
  }

  converged <- isTRUE(tryCatch(
    lavaan::lavInspect(fit, "converged"),
    error = function(e) FALSE
  ))

  n_used_raw <- tryCatch(lavaan::lavInspect(fit, "nobs"), error = function(e) NA_real_)
  n_used <- suppressWarnings(sum(as.numeric(unlist(n_used_raw)), na.rm = TRUE))
  if (!length(n_used) || !is.finite(n_used) || n_used <= 0) n_used <- NA_real_

  n_parameters <- as.numeric(lavaan::lavInspect(fit, "npar"))
  # Numeric indicators with few categories, fitted as continuous because none
  # was declared ordered and the estimator is ML or a robust ML (usefulness-04).
  categories <- if (!length(ordered) && grepl("^ML", estimator_label)) {
    nomo_cfa_category_counts(fit, data)
  } else {
    integer()
  }

  n_dropped <- if (is.finite(n_used)) max(0, nrow(data) - n_used) else NA_real_
  pct_dropped <- if (is.finite(n_dropped) && nrow(data) > 0L) {
    n_dropped / nrow(data)
  } else {
    NA_real_
  }
  sample_summary <- tibble::tibble(
    n_input = nrow(data),
    n_used = n_used,
    n_dropped = n_dropped,
    pct_dropped = pct_dropped
  )

  # Warnings raised while reading results from the fit join the engine
  # warnings, so they are reported with the model rather than printed loose at
  # the console. fitMeasures() warns "NaNs produced" when the model has
  # negative degrees of freedom, which the degrees-of-freedom entry reports.
  collect_warnings <- function(expr) {
    withCallingHandlers(expr, warning = function(w) {
      if (!identical(conditionMessage(w), "NaNs produced")) {
        engine_warnings <<- unique(c(engine_warnings, conditionMessage(w)))
      }
      invokeRestart("muffleWarning")
    })
  }

  fit_measures_all <- tryCatch(collect_warnings(lavaan::fitMeasures(fit)),
                               error = function(e) numeric())
  fit_evidence <- nomo_cfa_fit_evidence(fit_measures_all, guidance = guidance)

  parameter_estimates <- tryCatch(
    tibble::as_tibble(collect_warnings(
      lavaan::parameterEstimates(fit, standardized = TRUE, ci = TRUE)
    )),
    error = function(e) tibble::tibble()
  )

  standardized_solution <- tryCatch(
    tibble::as_tibble(collect_warnings(lavaan::standardizedSolution(fit, type = "std.all"))),
    error = function(e) tibble::tibble()
  )

  standardized_loadings <- nomo_cfa_loadings(standardized_solution, guidance = guidance)
  latent_names <- if (nrow(standardized_loadings)) {
    unique(standardized_loadings$factor)
  } else {
    tryCatch(as.character(lavaan::lavNames(fit, type = "lv")), error = function(e) character())
  }
  # Observed names come from the fit rather than from the loadings: in a
  # higher-order model a first-order factor is the indicator of a second-order
  # loading, and its disturbance is a latent variance, not an observed residual.
  observed_names <- tryCatch(as.character(lavaan::lavNames(fit, type = "ov")), error = function(e) character())

  factor_correlations <- nomo_cfa_factor_correlations(standardized_solution, latent_names)
  heywood <- nomo_cfa_heywood(
    parameter_estimates = parameter_estimates,
    standardized_solution = standardized_solution,
    latent_names = latent_names,
    observed_names = observed_names,
    # lavaan checks the matrices only after convergence, and so does this.
    fit = if (converged) fit
  )

  residual_warnings <- character()
  residual_object <- tryCatch(
    withCallingHandlers(
      lavaan::lavResiduals(fit, type = "cor.bentler", summary = TRUE),
      warning = function(w) {
        residual_warnings <<- unique(c(residual_warnings, conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) NULL
  )

  residual_matrix <- nomo_cfa_residual_matrix(residual_object, "cov")
  residual_z_matrix <- nomo_cfa_residual_matrix(residual_object, "cov.z")
  residual_pairs <- nomo_cfa_residual_pairs(residual_matrix)
  residual_z_pairs <- nomo_cfa_residual_pairs(residual_z_matrix)

  mi_warnings <- character()
  mi_error <- NULL
  if (modification_indices && converged) {
    modification_table <- tryCatch(
      withCallingHandlers(
        tibble::as_tibble(
          lavaan::modificationIndices(fit, standardized = TRUE, sort. = TRUE)
        ),
        warning = function(w) {
          mi_warnings <<- unique(c(mi_warnings, conditionMessage(w)))
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) {
        mi_error <<- conditionMessage(e)
        tibble::tibble()
      }
    )
  } else {
    modification_table <- tibble::tibble()
  }

  top_modification_indices <- if (nrow(modification_table) && mi_top > 0L) {
    utils::head(modification_table, mi_top)
  } else {
    modification_table[0, , drop = FALSE]
  }

  all_warnings <- unique(c(engine_warnings, residual_warnings, mi_warnings))

  decision_log <- nomo_cfa_decision_log(
    estimator_label = estimator_label,
    engine_estimator = engine_estimator,
    estimator_source = estimator_source,
    ordered = ordered,
    ordered_detected = ordered_detected,
    ordered_unused = ordered_unused,
    missing = missing,
    control = control,
    data_n = nrow(data),
    n_used = n_used,
    converged = converged,
    warnings = all_warnings,
    fit_evidence = fit_evidence,
    scaled_unavailable = nomo_cfa_scaled_unavailable(fit_measures_all),
    loadings = standardized_loadings,
    heywood = heywood,
    residual_pairs = residual_pairs,
    modification_indices = modification_table,
    modification_indices_requested = modification_indices,
    mi_error = mi_error,
    categories = categories,
    n_parameters = n_parameters
  )

  out <- list(
    call = match.call(),
    model = model,
    data_n = nrow(data),
    n_used = n_used,
    n_dropped = n_dropped,
    pct_dropped = pct_dropped,
    sample_summary = sample_summary,
    ordered = ordered,
    estimator = estimator_label,
    estimator_engine = engine_estimator,
    estimator_source = estimator_source,
    missing = if (is.null(missing)) {
      if (!is.null(options$missing)) as.character(options$missing)[1L] else NA_character_
    } else missing,
    std.lv = std.lv,
    control = control,
    converged = converged,
    engine_warnings = all_warnings,
    fit = fit,
    fit_measures_all = fit_measures_all,
    fit_evidence = fit_evidence,
    parameter_estimates = parameter_estimates,
    standardized_solution = standardized_solution,
    standardized_loadings = standardized_loadings,
    factor_correlations = factor_correlations,
    heywood = heywood,
    heywood_detected = nrow(heywood) > 0L,
    residuals = residual_object,
    residual_matrix = residual_matrix,
    residual_z_matrix = residual_z_matrix,
    residual_pairs = residual_pairs,
    residual_z_pairs = residual_z_pairs,
    modification_indices = modification_table,
    top_modification_indices = top_modification_indices,
    modification_indices_requested = modification_indices,
    decision_log = decision_log,
    guidance = guidance
  )
  class(out) <- c("nomo_cfa", "list")
  out
}


nomo_cfa_validate_guidance <- function(guidance) {
  if (!is.list(guidance)) {
    stop("`guidance` must be a list returned by `nomo_defaults()`.", call. = FALSE)
  }
  needed <- c("cfa_loading_reference", "fit_reference")
  missing_needed <- setdiff(needed, names(guidance))
  if (length(missing_needed)) {
    stop(
      sprintf(
        "`guidance` is missing required setting(s): %s.",
        paste(missing_needed, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  fit_needed <- c("cfi", "tli", "rmsea", "srmr")
  if (!is.list(guidance$fit_reference) ||
      any(!fit_needed %in% names(guidance$fit_reference))) {
    stop("`guidance$fit_reference` must contain cfi, tli, rmsea, and srmr.", call. = FALSE)
  }
  nomo_defaults_check_safeguards(guidance)
  invisible(TRUE)
}


nomo_cfa_first_measure <- function(measures, candidates) {
  if (!length(measures)) return(list(value = NA_real_, variant = NA_character_))
  for (candidate in candidates) {
    if (candidate %in% names(measures)) {
      value <- suppressWarnings(as.numeric(measures[[candidate]])[1L])
      if (length(value) && is.finite(value)) {
        return(list(value = value, variant = candidate))
      }
    }
  }
  list(value = NA_real_, variant = NA_character_)
}


# TRUE when lavaan was asked for a scaled test statistic but could not compute
# it, for example because the scaling factor is unavailable.
nomo_cfa_scaled_unavailable <- function(measures) {
  "chisq.scaled" %in% names(measures) &&
    !is.finite(suppressWarnings(as.numeric(measures[["chisq.scaled"]])[1L]))
}


nomo_cfa_fit_evidence <- function(measures, guidance) {
  refs <- guidance$fit_reference
  # Robust, then scaled, then standard values (#145). When lavaan was asked for
  # a scaled test statistic but could not compute it, every value is the
  # standard one: without a scaling factor lavaan can still report a scaled
  # RMSEA, such as 0 for a model whose standard RMSEA is 0.22. A fit with no
  # scaled test at all, such as ML with FIML, keeps lavaan's robust
  # (missing-data corrected) indices beside the standard chi-square.
  unscaled <- nomo_cfa_scaled_unavailable(measures)
  test <- if (unscaled) "" else c(".scaled", "")
  index <- if (unscaled) "" else c(".robust", ".scaled", "")
  chi <- nomo_cfa_first_measure(measures, paste0("chisq", test))
  df <- nomo_cfa_first_measure(measures, paste0("df", test))
  p <- nomo_cfa_first_measure(measures, paste0("pvalue", test))
  cfi <- nomo_cfa_first_measure(measures, paste0("cfi", index))
  tli <- nomo_cfa_first_measure(measures, paste0("tli", index))
  rmsea <- nomo_cfa_first_measure(measures, paste0("rmsea", index))
  # The interval is the one around the RMSEA reported; with no RMSEA the
  # candidate names match nothing, so there is no interval either.
  interval <- sub("^rmsea", "", rmsea$variant)
  rmsea_lo <- nomo_cfa_first_measure(measures, paste0("rmsea.ci.lower", interval))
  rmsea_hi <- nomo_cfa_first_measure(measures, paste0("rmsea.ci.upper", interval))
  srmr <- nomo_cfa_first_measure(measures, c("srmr"))

  values <- c(
    chi_square = chi$value,
    df = df$value,
    p_value = p$value,
    CFI = cfi$value,
    TLI = tli$value,
    RMSEA = rmsea$value,
    RMSEA_CI_lower = rmsea_lo$value,
    RMSEA_CI_upper = rmsea_hi$value,
    SRMR = srmr$value
  )
  variants <- c(
    chi$variant, df$variant, p$variant, cfi$variant, tli$variant,
    rmsea$variant, rmsea_lo$variant, rmsea_hi$variant, srmr$variant
  )
  reference <- c(
    NA_real_, NA_real_, NA_real_, refs$cfi, refs$tli, refs$rmsea,
    NA_real_, NA_real_, refs$srmr
  )
  direction <- c(
    "information", "information", "information", "higher", "higher",
    "lower", "information", "information", "lower"
  )
  attention <- rep("info", length(values))
  attention[!is.finite(values)] <- "unavailable"
  review_higher <- names(values) %in% c("CFI", "TLI") &
    is.finite(values) & values < reference
  review_lower <- names(values) %in% c("RMSEA", "SRMR") &
    is.finite(values) & values > reference
  attention[review_higher | review_lower] <- "review"

  explanation <- rep(
    "Descriptive model-fit information; interpret with estimator, sample, local fit, and theory.",
    length(values)
  )
  # Each index names itself, its value, and its reference, so the sentence
  # still says which index it is when a guided run lists it away from the fit
  # table (usefulness-15).
  for (metric in c("CFI", "TLI", "RMSEA", "SRMR")) {
    idx <- which(names(values) == metric)
    higher <- direction[[idx]] == "higher"
    explanation[[idx]] <- if (!is.finite(values[[idx]])) {
      paste(metric, "is unavailable.")
    } else {
      paste0(
        metric, " ", nomo_cfa_fit_number(metric, values[[idx]], reference[[idx]]),
        if (attention[[idx]] == "review") {
          paste0(" is ", if (higher) "below" else "above", " the review reference ")
        } else {
          paste0(" is at or ", if (higher) "above" else "below", " the review reference ")
        },
        nomo_cfa_fit_number(metric, reference[[idx]], given = TRUE),
        if (attention[[idx]] == "review") {
          "; inspect global and localized model strain."
        } else {
          "; this does not establish model correctness."
        }
      )
    }
  }

  tibble::tibble(
    metric = names(values),
    value = as.numeric(values),
    variant = variants,
    reference = as.numeric(reference),
    direction = direction,
    attention = attention,
    explanation = explanation
  )
}


nomo_cfa_loadings <- function(standardized_solution, guidance) {
  empty <- tibble::tibble(
    factor = character(), item = character(), loading = numeric(), se = numeric(),
    z = numeric(), p_value = numeric(), ci_lower = numeric(), ci_upper = numeric(),
    attention = character(), explanation = character()
  )
  if (!inherits(standardized_solution, "data.frame") || !nrow(standardized_solution) ||
      !all(c("lhs", "op", "rhs", "est.std") %in% names(standardized_solution))) {
    return(empty)
  }
  rows <- standardized_solution[standardized_solution$op == "=~", , drop = FALSE]
  if (!nrow(rows)) return(empty)

  get_col <- function(name) {
    if (name %in% names(rows)) suppressWarnings(as.numeric(rows[[name]])) else rep(NA_real_, nrow(rows))
  }
  loading <- get_col("est.std")
  attention <- rep("KEEP", length(loading))
  explanation <- rep("No configured standardized-loading review flag was triggered.", length(loading))
  weak <- is.finite(loading) & abs(loading) < guidance$cfa_loading_reference
  extreme <- is.finite(loading) & abs(loading) > 1 + 1e-6
  unavailable <- !is.finite(loading)
  # In a higher-order model a first-order factor is the indicator of a
  # second-order loading, so its content is the factor's definition.
  content <- ifelse(rows$rhs %in% rows$lhs, "the first-order factor's definition", "item content")
  attention[weak] <- "REVIEW"
  # The loading and its reference are written as loadings, "0.34" and "0.50"
  # (#144), in the sentence nomo_validity() uses, so a guided run groups the
  # two flags (#145).
  explanation[weak] <- paste0(
    "Standardized loading ",
    nomo_present_stat(loading[weak], "loading",
                      reference = sign(loading[weak]) * guidance$cfa_loading_reference),
    " is below the review reference ",
    nomo_present_stat(guidance$cfa_loading_reference, "loading"),
    " in absolute value; inspect ", content[weak], ", precision, and model specification."
  )
  # A loading whose sign is opposite to most of its factor's loadings, as an
  # unrecoded reverse-keyed item's is, counts against the factor in a summed
  # score and in omega (usefulness-02).
  signs <- nomo_cfa_sign_split(rows$lhs, rows$rhs, loading, nomo_cfa_loading_block(rows),
                               observed = !rows$rhs %in% rows$lhs)
  against <- signs$against & !extreme
  attention[against] <- "REVIEW"
  explanation[against] <- paste0(
    ifelse(weak[against], paste0(explanation[against], " It is also"),
           paste0("Standardized loading ", nomo_present_stat(loading[against], "loading"), " is")),
    " opposite in sign to the loadings of ", signs$others[against], " on ", rows$lhs[against],
    ". If ", rows$rhs[against], " is reverse-keyed, recode it and refit: as it stands, ",
    "a summed score and omega count it against the factor."
  )
  attention[extreme] <- "STRONG REVIEW"
  explanation[extreme] <- paste(
    "Absolute standardized loading exceeds 1; inspect for a Heywood/improper",
    "solution, model misspecification, sampling instability, or identification issues."
  )
  attention[unavailable] <- "REVIEW"
  explanation[unavailable] <- paste(
    "A finite standardized loading was not available; inspect convergence,",
    "identification, and the underlying lavaan output."
  )

  tibble::tibble(
    factor = as.character(rows$lhs),
    item = as.character(rows$rhs),
    loading = loading,
    se = get_col("se"),
    z = get_col("z"),
    p_value = get_col("pvalue"),
    ci_lower = get_col("ci.lower"),
    ci_upper = get_col("ci.upper"),
    attention = attention,
    explanation = explanation
  )
}


# The group and level of each row of a lavaan parameter table, as one key; ""
# for a single-group, single-level model.
nomo_cfa_loading_block <- function(rows) {
  columns <- intersect(c("group", "level"), names(rows))
  do.call(paste, c(list(rep("", nrow(rows))), as.list(rows[columns]), sep = "\r"))
}


# Which loadings run against their factor (usefulness-02): those whose sign is
# opposite to most of the factor's loadings, or, when the signs split evenly,
# to its largest loading. An unrecoded reverse-keyed item is the usual cause.
# The majority sets the direction rather than the largest loading, because a
# reverse-keyed item can have the largest loading: on raw psych::bfi data, C4
# does. Only indicators that load on one factor are compared, since a
# cross-loading or a bifactor model's specific loading can be negative by
# design, and so are only observed indicators, since a higher-order factor's
# loadings are on factors. `reference` marks the rows that set the direction,
# by default all of them: nomo_run() passes the items not declared
# reverse-keyed, so declared items are judged against the others even when
# they are half or more of a factor's items, and a factor with none of those
# is not compared. `others` names, for each row against its factor, the
# indicators that set the direction, and `lead` is that direction (0 for a
# row not compared).
nomo_cfa_sign_split <- function(factor, item, loading, block = "", observed = TRUE,
                                reference = TRUE) {
  n <- length(item)
  block <- rep_len(as.character(block), n)
  key <- paste(block, item, sep = "\r")
  compared <- !(duplicated(key) | duplicated(key, fromLast = TRUE)) &
    rep_len(observed, n) & is.finite(loading) & loading != 0
  reference <- compared & rep_len(reference, n)
  against <- logical(n)
  others <- character(n)
  lead_sign <- numeric(n)
  group <- paste(block, factor, sep = "\r")
  for (g in unique(group[reference])) {
    idx <- which(compared & group == g)
    ref <- idx[reference[idx]]
    s <- sign(loading[ref])
    lead <- sign(sum(s))
    if (lead == 0) lead <- s[[which.max(abs(loading[ref]))]]
    against[idx] <- sign(loading[idx]) != lead
    others[idx] <- nomo_present_or(item[ref][s == lead], "and")
    lead_sign[idx] <- lead
  }
  list(against = against, others = others, lead = lead_sign)
}


# The indicators of each factor of a fitted lavaan model that load against it,
# as a list named by factor; empty when none does. Its attribute `reversed`
# names the factors among them whose loadings are mostly negative, which run
# opposite to most of their items. Items in `keyed`, declared reverse-keyed,
# do not set a factor's direction. Only the estimates are needed, so no
# standard errors are computed.
nomo_cfa_against_items <- function(fit, keyed = character()) {
  std <- lavaan::standardizedSolution(fit, type = "std.all", se = FALSE, zstat = FALSE,
                                      pvalue = FALSE, ci = FALSE)
  rows <- std[std$op == "=~", , drop = FALSE]
  signs <- nomo_cfa_sign_split(rows$lhs, rows$rhs, rows$est.std, nomo_cfa_loading_block(rows),
                               observed = !rows$rhs %in% rows$lhs,
                               reference = !rows$rhs %in% keyed)
  hit <- rows[signs$against, , drop = FALSE]
  out <- lapply(split(as.character(hit$rhs), factor(hit$lhs, levels = unique(hit$lhs))), unique)
  attr(out, "reversed") <- unique(as.character(hit$lhs[signs$lead[signs$against] < 0]))
  out
}


nomo_cfa_factor_correlations <- function(standardized_solution, latent_names) {
  empty <- tibble::tibble(
    factor1 = character(), factor2 = character(), correlation = numeric(),
    se = numeric(), z = numeric(), p_value = numeric(),
    ci_lower = numeric(), ci_upper = numeric()
  )
  if (!inherits(standardized_solution, "data.frame") || !nrow(standardized_solution) ||
      !length(latent_names) ||
      !all(c("lhs", "op", "rhs", "est.std") %in% names(standardized_solution))) {
    return(empty)
  }
  keep <- standardized_solution$op == "~~" &
    standardized_solution$lhs != standardized_solution$rhs &
    standardized_solution$lhs %in% latent_names &
    standardized_solution$rhs %in% latent_names
  rows <- standardized_solution[keep, , drop = FALSE]
  if (!nrow(rows)) return(empty)
  get_col <- function(name) {
    if (name %in% names(rows)) suppressWarnings(as.numeric(rows[[name]])) else rep(NA_real_, nrow(rows))
  }
  tibble::tibble(
    factor1 = as.character(rows$lhs),
    factor2 = as.character(rows$rhs),
    correlation = get_col("est.std"),
    se = get_col("se"),
    z = get_col("z"),
    p_value = get_col("pvalue"),
    ci_lower = get_col("ci.lower"),
    ci_upper = get_col("ci.upper")
  )
}


nomo_cfa_heywood <- function(parameter_estimates, standardized_solution,
                             latent_names, observed_names, fit = NULL) {
  out <- tibble::tibble(
    object = character(), issue = character(), value = numeric(),
    severity = character(), explanation = character()
  )

  if (inherits(parameter_estimates, "data.frame") && nrow(parameter_estimates) &&
      all(c("lhs", "op", "rhs", "est") %in% names(parameter_estimates))) {
    variance_rows <- parameter_estimates$op == "~~" &
      parameter_estimates$lhs == parameter_estimates$rhs
    observed_negative <- variance_rows &
      parameter_estimates$lhs %in% observed_names &
      is.finite(parameter_estimates$est) & parameter_estimates$est < -1e-8
    latent_negative <- variance_rows &
      parameter_estimates$lhs %in% latent_names &
      is.finite(parameter_estimates$est) & parameter_estimates$est < -1e-8

    if (any(observed_negative)) {
      idx <- which(observed_negative)
      out <- dplyr::bind_rows(
        out,
        tibble::tibble(
          object = as.character(parameter_estimates$lhs[idx]),
          issue = "negative_observed_residual_variance",
          value = as.numeric(parameter_estimates$est[idx]),
          severity = "concern",
          explanation = paste(
            "Negative observed residual variance is an improper-solution",
            "signal; inspect identification, sampling instability, and model specification."
          )
        )
      )
    }
    if (any(latent_negative)) {
      idx <- which(latent_negative)
      out <- dplyr::bind_rows(
        out,
        tibble::tibble(
          object = as.character(parameter_estimates$lhs[idx]),
          issue = "negative_latent_variance",
          value = as.numeric(parameter_estimates$est[idx]),
          severity = "concern",
          explanation = paste(
            "Negative latent variance is an improper-solution signal;",
            "inspect identification, sampling instability, and model specification."
          )
        )
      )
    }
  }

  if (inherits(standardized_solution, "data.frame") && nrow(standardized_solution) &&
      all(c("lhs", "op", "rhs", "est.std") %in% names(standardized_solution))) {
    extreme <- standardized_solution$op == "=~" &
      is.finite(standardized_solution$est.std) &
      abs(standardized_solution$est.std) > 1 + 1e-6
    if (any(extreme)) {
      idx <- which(extreme)
      out <- dplyr::bind_rows(
        out,
        tibble::tibble(
          object = paste0(standardized_solution$lhs[idx], " =~ ", standardized_solution$rhs[idx]),
          issue = "standardized_loading_beyond_one",
          value = as.numeric(standardized_solution$est.std[idx]),
          severity = "concern",
          explanation = paste(
            "Absolute standardized loading greater than one can signal an",
            "improper/Heywood solution or severe model strain."
          )
        )
      )
    }

    impossible_latent_correlation <- standardized_solution$op == "~~" &
      standardized_solution$lhs != standardized_solution$rhs &
      standardized_solution$lhs %in% latent_names &
      standardized_solution$rhs %in% latent_names &
      is.finite(standardized_solution$est.std) &
      abs(standardized_solution$est.std) > 1 + 1e-6

    if (any(impossible_latent_correlation)) {
      idx <- which(impossible_latent_correlation)
      out <- dplyr::bind_rows(
        out,
        tibble::tibble(
          object = paste0(
            standardized_solution$lhs[idx],
            " ~~ ",
            standardized_solution$rhs[idx]
          ),
          issue = "latent_correlation_beyond_one",
          value = as.numeric(standardized_solution$est.std[idx]),
          severity = "concern",
          explanation = paste(
            "Absolute standardized latent correlation greater than one is",
            "inadmissible and signals an improper solution or severe model strain."
          )
        )
      )
    }
  }
  if (!is.null(fit)) {
    out <- dplyr::bind_rows(out, nomo_cfa_not_positive_definite(fit, out$issue))
  }
  out
}


# The improper-solution signals that are about a whole matrix rather than one
# parameter.
nomo_cfa_matrix_issues <- c(
  "latent_covariance_not_positive_definite", "residual_covariance_not_positive_definite"
)


# A latent or residual covariance matrix with a negative eigenvalue is
# improper even when every variance is positive and every correlation is
# within 1 (usefulness-03): no real variables could have those covariances.
# The test is lavaan's own post-estimation check, with its tolerance. As
# there, a matrix is not checked when a variance in it is already negative,
# and the residuals of ordered indicators are left out; nor is the latent
# matrix checked when a latent correlation beyond 1 already shows it is
# improper. The rows above report those. `value` is the smallest
# eigenvalue of the matrix as correlations, which does not depend on how the
# factors are scaled.
nomo_cfa_not_positive_definite <- function(fit, found = character()) {
  ordered <- as.character(lavaan::lavNames(fit, type = "ov.ord"))
  checks <- list(
    list(what = "cov.lv", skip = c("negative_latent_variance", "latent_correlation_beyond_one"),
         issue = "latent_covariance_not_positive_definite", object = "Latent covariances",
         of = "factors", near = "factor"),
    list(what = "theta", skip = "negative_observed_residual_variance",
         issue = "residual_covariance_not_positive_definite", object = "Residual covariances",
         of = "residuals", near = "residual")
  )
  rows <- list()
  for (check in checks) {
    if (any(check$skip %in% found)) next
    for (m in lavaan::lavInspect(fit, check$what, drop.list.single.group = FALSE)) {
      keep <- !rownames(m) %in% ordered
      m <- unclass(m)[keep, keep, drop = FALSE]
      if (!nrow(m) || anyNA(m)) next
      values <- eigen(m, symmetric = TRUE, only.values = TRUE)$values
      if (!any(values < -.Machine$double.eps^(3 / 4) * max(1, abs(values[[1L]])))) next
      positive <- diag(m) > 0
      smallest <- min(eigen(stats::cov2cor(m[positive, positive, drop = FALSE]),
                            symmetric = TRUE, only.values = TRUE)$values)
      # The factors are named; a residual matrix would list every indicator.
      described <- if (check$what == "cov.lv") {
        paste("latent covariance matrix of", nomo_present_or(rownames(m), "and"))
      } else {
        "residual covariance matrix (theta)"
      }
      rows[[length(rows) + 1L]] <- tibble::tibble(
        object = check$object,
        issue = check$issue,
        value = smallest,
        severity = "concern",
        explanation = sprintf(
          paste(
            "The %s is not positive definite (smallest eigenvalue %s), so no",
            "real %s could have these correlations: the solution is improper.",
            "Inspect %s correlations near 1, identification, and the sample size."
          ),
          described, nomo_present_stat(smallest, "estimate", reference = 0),
          check$of, check$near
        )
      )
    }
  }
  dplyr::bind_rows(rows)
}


# The observed categories of each numeric indicator of a fitted model
# (usefulness-04), named by indicator. An indicator takes the number of
# distinct values the numeric indicators of its factor use between them, the
# largest over its factors, so a five-point item whose answers pile up in
# three categories counts five: its distribution is the screen's to report,
# not a coarse response scale.
nomo_cfa_category_counts <- function(fit, data) {
  pt <- lavaan::parTable(fit)
  loads <- unique(pt[pt$op == "=~" & pt$rhs %in% names(data), c("lhs", "rhs")])
  loads <- loads[vapply(data[loads$rhs], is.numeric, logical(1)), , drop = FALSE]
  if (!nrow(loads)) return(integer())
  per_factor <- vapply(split(loads$rhs, loads$lhs), function(items) {
    length(unique(stats::na.omit(unlist(data[items], use.names = FALSE))))
  }, integer(1))
  counts <- tapply(per_factor[loads$lhs], loads$rhs, max)
  stats::setNames(as.integer(counts[unique(loads$rhs)]), unique(loads$rhs))
}


# A review row when the CFA used fewer cases than it has free parameters
# (usefulness-03).
nomo_cfa_parameters_log <- function(log, n_used, n_parameters) {
  if (!is.finite(n_used) || !is.finite(n_parameters) || n_used >= n_parameters) return(log)
  nomo_log_add(
    log, stage = "cfa", object = "model", metric = "cases_below_parameters",
    value = n_parameters,
    reference = "Stable estimates need more cases than free parameters",
    severity = "review",
    observation = sprintf(
      paste(
        "The model has %s and %s used. With fewer cases than free parameters",
        "the estimates are unstable, and an improper solution is more likely."
      ),
      nomo_present_count(as.integer(n_parameters), "free parameter"),
      nomo_present_count(as.integer(n_used), "case was", "cases were")
    ),
    recommendation = paste(
      "Fit the model to more cases, or fit a model with fewer parameters, before",
      "interpreting its estimates."
    )
  )
}


# Rows for numeric indicators fitted as continuous (usefulness-04): a review
# for those with 4 or fewer observed categories, for which categorical
# estimation recovers the loadings better, and information for those with 5
# to 7 under plain ML, for which robust ML suits non-normal responses
# (Rhemtulla et al., 2012). `categories` is from nomo_cfa_category_counts().
nomo_cfa_categories_log <- function(log, categories, estimator_label) {
  few <- names(categories)[categories <= 4L]
  if (length(few)) {
    log <- nomo_log_add(
      log, stage = "cfa", object = paste(few, collapse = ", "),
      metric = "few_categories", value = length(few),
      reference = "Rhemtulla et al. (2012)",
      severity = "review",
      observation = sprintf(
        "%s %s 4 or fewer observed categories and %s fitted as continuous with %s: %s.",
        nomo_present_count(length(few), "indicator"),
        nomo_present_noun(length(few), "has", "have"),
        nomo_present_noun(length(few), "was", "were"), estimator_label,
        paste(few, collapse = ", ")
      ),
      recommendation = paste(
        "With 4 or fewer categories, categorical estimation recovers the loadings",
        "better than continuous estimation (Rhemtulla et al., 2012). Name these",
        "indicators in `ordered` to fit them as ordered categories with WLSMV,",
        "and compare the loadings."
      )
    )
  }
  moderate <- names(categories)[categories >= 5L & categories <= 7L]
  if (length(moderate) && identical(estimator_label, "ML")) {
    log <- nomo_log_add(
      log, stage = "cfa", object = paste(moderate, collapse = ", "),
      metric = "moderate_categories", value = length(moderate),
      reference = "Rhemtulla et al. (2012)",
      severity = "info",
      # Counted over a factor's indicators, so a ceiling item among them may
      # use fewer categories itself.
      observation = sprintf(
        "%s %s fitted as continuous with ML; %s indicators use 5 to 7 observed categories between them.",
        nomo_present_count(length(moderate), "indicator"),
        nomo_present_noun(length(moderate), "was", "were"),
        nomo_present_noun(length(moderate), "its factor's", "their factors'")
      ),
      recommendation = paste(
        "With 5 or more categories, continuous estimation is reasonable, and",
        "robust ML (`estimator = \"MLR\"`) guards against non-normal responses",
        "(Rhemtulla et al., 2012)."
      )
    )
  }
  log
}


nomo_cfa_residual_matrix <- function(residual_object, component = "cov") {
  if (is.null(residual_object)) return(matrix(numeric(), nrow = 0L, ncol = 0L))
  if (is.list(residual_object) && component %in% names(residual_object) &&
      is.matrix(residual_object[[component]])) {
    return(as.matrix(residual_object[[component]]))
  }
  if (is.list(residual_object) && length(residual_object) == 1L &&
      is.list(residual_object[[1L]]) && component %in% names(residual_object[[1L]]) &&
      is.matrix(residual_object[[1L]][[component]])) {
    return(as.matrix(residual_object[[1L]][[component]]))
  }
  matrix(numeric(), nrow = 0L, ncol = 0L)
}


nomo_cfa_residual_pairs <- function(residual_matrix) {
  if (!is.matrix(residual_matrix) || nrow(residual_matrix) < 2L || ncol(residual_matrix) < 2L) {
    return(tibble::tibble(
      item1 = character(), item2 = character(),
      residual = numeric(), abs_residual = numeric()
    ))
  }
  idx <- which(lower.tri(residual_matrix), arr.ind = TRUE)
  values <- residual_matrix[idx]
  item1 <- if (!is.null(rownames(residual_matrix))) rownames(residual_matrix)[idx[, 1L]] else paste0("V", idx[, 1L])
  item2 <- if (!is.null(colnames(residual_matrix))) colnames(residual_matrix)[idx[, 2L]] else paste0("V", idx[, 2L])
  out <- tibble::tibble(
    item1 = item1,
    item2 = item2,
    residual = as.numeric(values),
    abs_residual = abs(as.numeric(values))
  )
  out <- out[is.finite(out$abs_residual), , drop = FALSE]
  out[order(out$abs_residual, decreasing = TRUE), , drop = FALSE]
}


nomo_cfa_decision_log <- function(estimator_label, engine_estimator,
                                  estimator_source, ordered, missing, control = NULL,
                                  data_n, n_used, converged, warnings, fit_evidence,
                                  loadings, heywood, residual_pairs,
                                  modification_indices,
                                  modification_indices_requested,
                                  mi_error, ordered_detected = character(),
                                  ordered_unused = character(),
                                  scaled_unavailable = FALSE,
                                  categories = integer(),
                                  n_parameters = NA_real_) {
  log <- nomo_log_new()
  estimator_observation <- switch(
    estimator_source,
    ordered_default = paste0(
      if (length(ordered_detected)) {
        "Ordered indicators were declared or stored as ordered factors"
      } else {
        "Ordered indicators were declared"
      },
      ", so WLSMV was requested explicitly. ",
      "lavaan may report DWLS as the parameter-estimation engine because ",
      "WLSMV uses diagonal weighting for estimation with robust test/SE corrections."
    ),
    lavaan_default = "No estimator was forced by nomologR; lavaan's continuous-data default was retained.",
    researcher = "The researcher supplied the estimator explicitly."
  )

  log <- nomo_log_add(
    log, stage = "cfa", object = "model", metric = "estimator",
    value = NA_real_,
    reference = "Estimator choice should match indicator type and inferential goals",
    severity = "info",
    observation = paste0(
      "Reported estimator: ", ifelse(is.na(estimator_label), "unavailable", estimator_label),
      "; engine estimator: ", ifelse(is.na(engine_estimator), "unavailable", engine_estimator),
      ". ", estimator_observation
    ),
    recommendation = paste(
      "Confirm that estimator assumptions match the indicators, missingness,",
      "and intended inference."
    )
  )

  ordered_observation <- if (!length(ordered)) {
    "No indicators were explicitly declared ordered."
  } else if (length(ordered_detected)) {
    sprintf(
      "%s modeled as ordered: %d named in `ordered` and %d stored as ordered factors.",
      nomo_present_count(length(ordered), "indicator is", "indicators are"),
      length(ordered) - length(ordered_detected), length(ordered_detected)
    )
  } else {
    sprintf("%s %s declared ordered.", nomo_present_count(length(ordered), "indicator"),
            nomo_present_noun(length(ordered), "was", "were"))
  }
  if (length(ordered_unused)) {
    ordered_observation <- paste0(ordered_observation, sprintf(
      " `ordered` named %s not in the model, which %s not used: %s.",
      nomo_present_count(length(ordered_unused), "variable"),
      nomo_present_noun(length(ordered_unused), "was", "were"),
      paste(ordered_unused, collapse = ", ")
    ))
  }
  log <- nomo_log_add(
    log, stage = "cfa",
    object = if (length(ordered)) paste(ordered, collapse = ", ") else "model",
    metric = "ordered_indicators", value = length(ordered),
    reference = "Binary/ordinal outcomes should be declared rather than inferred solely from integer storage",
    severity = "info",
    observation = ordered_observation,
    recommendation = "Confirm the measurement level of all indicators before interpreting the model."
  )
  log <- nomo_ordered_detected_log(log, ordered_detected, stage = "cfa")
  log <- nomo_cfa_categories_log(log, categories, estimator_label)

  if (!is.null(missing)) {
    log <- nomo_log_add(
      log, stage = "cfa", object = "sample", metric = "missing_data_option",
      value = NA_real_, reference = "Missing-data handling is part of the model specification",
      severity = "info", observation = paste("lavaan missing-data option:", missing),
      recommendation = "Document the missingness assumptions and estimator compatibility."
    )
  }

  if (!is.null(control)) {
    control_text <- paste(
      paste0(names(control), "=", vapply(control, function(x) {
        paste(as.character(x), collapse = ",")
      }, character(1))),
      collapse = "; "
    )
    log <- nomo_log_add(
      log, stage = "cfa", object = "optimizer", metric = "optimizer_control",
      value = length(control),
      reference = "Non-default optimizer controls should be explicit and reproducible",
      severity = "review",
      observation = paste("Researcher-supplied lavaan optimizer control:", control_text),
      recommendation = paste(
        "Use optimizer controls for transparent troubleshooting, not to force",
        "a substantively questionable model to appear acceptable."
      )
    )
  }

  if (is.finite(n_used)) {
    n_dropped <- max(0, data_n - n_used)
    log <- nomo_log_add(
      log, stage = "cfa", object = "sample", metric = "cases_used",
      value = n_used,
      reference = "Case retention should remain visible because missing-data handling can change the analyzed sample",
      severity = if (n_dropped > 0) "review" else "info",
      observation = if (n_dropped > 0) {
        sprintf(
          "%d of %d input cases were used; %s %s not used by the fitted model.",
          as.integer(n_used), as.integer(data_n), nomo_present_count(as.integer(n_dropped), "case"),
          nomo_present_noun(n_dropped, "was", "were")
        )
      } else {
        sprintf("All %d input cases were used by the fitted model.", as.integer(data_n))
      },
      recommendation = if (n_dropped > 0) {
        paste(
          "Confirm that case loss follows the intended missing-data strategy",
          "and assess whether the analyzed sample differs meaningfully from the input sample."
        )
      } else {
        "Document the fitted model's sample and missing-data strategy."
      }
    )
  }
  log <- nomo_cfa_parameters_log(log, n_used, n_parameters)

  log <- nomo_log_add(
    log, stage = "cfa", object = "model", metric = "convergence",
    value = as.numeric(converged),
    reference = "A converged admissible solution is required before substantive interpretation",
    severity = if (converged) "info" else "concern",
    observation = if (converged) "lavaan reported convergence." else "lavaan did not report convergence; fit and parameter summaries are not trustworthy.",
    recommendation = if (converged) {
      "Continue to global/local fit and parameter diagnostics."
    } else {
      "Inspect model identification, starting values, data quality, and the underlying lavaan fit before interpreting results."
    }
  )

  if (length(warnings)) {
    for (warning_text in warnings) {
      log <- nomo_log_add(
        log, stage = "cfa", object = "engine", metric = "engine_warning",
        value = NA_real_, reference = "Engine warnings must remain visible",
        severity = "review", observation = warning_text,
        recommendation = "Inspect the warning in context before interpreting model fit."
      )
    }
  }

  if (isTRUE(scaled_unavailable)) {
    log <- nomo_log_add(
      log, stage = "cfa", object = "model", metric = "scaled_test_unavailable",
      value = NA_real_,
      reference = "Robust and scaled fit indices follow from the scaled test statistic",
      severity = "review",
      observation = paste(
        "lavaan could not compute the scaled test statistic for this estimator,",
        "so the chi-square and every fit index reported are the standard,",
        "unscaled versions; lavaan's scaled and robust indices were not used."
      ),
      recommendation = paste(
        "Report that the fit indices are unscaled, and inspect the underlying",
        "lavaan fit to see why the scaling factor could not be computed."
      )
    )
  }

  if (inherits(fit_evidence, "data.frame") && nrow(fit_evidence)) {
    reviews <- fit_evidence$attention == "review"
    if (any(reviews)) {
      for (i in which(reviews)) {
        row <- fit_evidence[i, , drop = FALSE]
        log <- nomo_log_add(
          log, stage = "cfa", object = "model",
          metric = paste0("fit_", tolower(row$metric)), value = row$value,
          reference = paste("Configured review reference:",
                            nomo_present_stat(row$reference, nomo_cfa_fit_kind(row$metric))),
          severity = "review", observation = row$explanation,
          recommendation = paste(
            "Inspect estimator, sample size, localized residuals, parameter",
            "estimates, and theoretical coherence rather than using a single cutoff."
          )
        )
      }
    }

    df_rows <- fit_evidence[
      fit_evidence$metric == "df" & is.finite(fit_evidence$value),
      , drop = FALSE
    ]
    if (nrow(df_rows) && df_rows$value[[1L]] <= 0) {
      log <- nomo_log_add(
        log, stage = "cfa", object = "model", metric = "degrees_of_freedom",
        value = df_rows$value[[1L]],
        reference = "Global fit evidence requires an overidentified model with positive degrees of freedom",
        severity = if (df_rows$value[[1L]] < 0) "concern" else "review",
        observation = nomo_cfa_df_problem(fit_evidence)$explanation,
        recommendation = paste(
          "Inspect model identification and whether the specified measurement",
          "model is empirically testable before interpreting global fit."
        )
      )
    }
  }

  if (inherits(loadings, "data.frame") && nrow(loadings)) {
    flagged <- loadings$attention != "KEEP"
    if (any(flagged)) {
      for (i in which(flagged)) {
        row <- loadings[i, , drop = FALSE]
        log <- nomo_log_add(
          log, stage = "cfa", object = row$item, metric = "standardized_loading",
          value = row$loading,
          reference = "Configured loading reference is a review prompt, not a deletion rule",
          severity = if (row$attention == "STRONG REVIEW") "concern" else "review",
          observation = row$explanation,
          recommendation = paste(
            "Interpret the loading with item content, uncertainty, residuals,",
            "factor definition, and independent validation."
          )
        )
      }
    }
  }

  if (inherits(heywood, "data.frame") && nrow(heywood)) {
    for (i in seq_len(nrow(heywood))) {
      row <- heywood[i, , drop = FALSE]
      log <- nomo_log_add(
        log, stage = "cfa", object = row$object, metric = row$issue,
        value = row$value,
        reference = "Proper CFA solutions should not contain inadmissible variances, loadings, or latent correlations",
        severity = "concern", observation = row$explanation,
        recommendation = paste(
          "Do not repair the model mechanically; inspect identification,",
          "sampling instability, data quality, and substantive misspecification."
        )
      )
    }
  }

  if (inherits(residual_pairs, "data.frame") && nrow(residual_pairs)) {
    log <- nomo_log_add(
      log, stage = "cfa",
      object = paste0(residual_pairs$item1[[1L]], " ~ ", residual_pairs$item2[[1L]]),
      metric = "largest_residual_correlation",
      value = residual_pairs$residual[[1L]],
      reference = "Localized residuals identify where model-implied relationships miss observed relationships",
      severity = "info",
      observation = paste0("Largest absolute residual correlation: ",
                           nomo_present_stat(residual_pairs$abs_residual[[1L]], "estimate"), "."),
      recommendation = paste(
        "Inspect localized strain substantively; a residual does not by itself",
        "authorize a correlated error or cross-loading."
      )
    )
  }

  if (modification_indices_requested) {
    log <- nomo_log_add(
      log, stage = "cfa", object = "model", metric = "modification_indices",
      value = nrow(modification_indices),
      reference = "Modification indices are post hoc diagnostics, not respecification instructions",
      severity = "info",
      observation = if (is.null(mi_error)) {
        sprintf("%s %s retained for inspection.",
                nomo_present_count(nrow(modification_indices), "modification-index candidate"),
                nomo_present_noun(nrow(modification_indices), "was", "were"))
      } else paste("Modification indices were unavailable:", mi_error),
      recommendation = paste(
        "Treat large indices as hypotheses about localized strain; require",
        "substantive justification and ideally independent confirmation before changing the model."
      )
    )
  }

  log <- nomo_log_add(
    log, stage = "cfa", object = "model", metric = "automatic_respecification",
    value = 0,
    reference = "nomologR does not alter researcher-specified CFA models automatically",
    severity = "info",
    observation = "No parameters were freed and no alternative model was fit automatically.",
    recommendation = paste(
      "Any model change should be researcher-specified, documented, and",
      "distinguished as confirmatory or post hoc."
    )
  )
  log
}
