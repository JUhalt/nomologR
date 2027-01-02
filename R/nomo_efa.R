#' Guided exploratory factor analysis
#'
#' `nomo_efa()` estimates a common-factor exploratory factor analysis while
#' keeping the consequential analytical choices visible. Oblique rotation is
#' the default, item-level diagnostics are framed as prompts for inspection,
#' and no item is automatically deleted or model silently refit.
#'
#' The factor count may be supplied directly as a positive integer or by passing
#' a `nomo_factors` object. When a `nomo_factors` object is supplied, its primary
#' parallel-analysis suggestion is used as the requested EFA factor count and,
#' unless overridden, its item set, modeling types, correlation model, and
#' missing-data strategy are carried forward.
#'
#' @param data A data frame containing candidate items.
#' @param items Optional character vector identifying item columns. If `factors`
#'   is a `nomo_factors` object and `items = NULL`, its item set is inherited.
#'   Otherwise all columns are used when `items = NULL`.
#' @param factors A positive integer number of factors to extract, or a
#'   `nomo_factors` object. For a `nomo_factors` object, the selected
#'   parallel-analysis factor count is used unless `factor_count` is supplied.
#' @param factor_count Optional positive integer. This may be supplied only when
#'   `factors` is a `nomo_factors` object. It keeps that result's items,
#'   modeling types, correlations, and missing-data handling while recording a
#'   researcher-selected factor count, rather than implying that the
#'   parallel-analysis suggestion was adopted. It is required when parallel
#'   analysis suggested 0 factors, since there is then no count to adopt.
#' @param rotation Rotation passed to [psych::fa()]. The default is `"oblimin"`.
#'   The oblique rotations are `"oblimin"`, `"quartimin"`, `"simplimax"`,
#'   `"geominQ"`, `"bentlerQ"`, `"promax"`, `"Promax"`, and `"cluster"`; the
#'   orthogonal ones are `"varimax"`, `"Varimax"`, `"quartimax"`,
#'   `"equamax"`, `"varimin"`, `"geominT"`, and `"bentlerT"`; `"none"` keeps
#'   the extracted solution without rotation. Orthogonal rotations and
#'   `"none"` are allowed but are recorded as a researcher choice for review.
#'   Target rotations are not available, because `nomo_efa()` does not pass a
#'   target matrix. `"bifactor"` and `"biquartimin"` are not available either,
#'   because [psych::fa()] runs them through `GPArotation` only when `psych` is
#'   attached and only for three or more factors; a general factor is tested
#'   with `nomo_model(structure = "bifactor")` and [nomo_hierarchical()]. A
#'   one-factor solution is not rotated.
#' @param fm Common-factor extraction method passed to [psych::fa()]. The
#'   default is `"minres"`. Supported values are `"minres"`, `"uls"`, `"ols"`,
#'   `"wls"`, `"gls"`, `"pa"`, `"ml"`, `"minchi"`, `"alpha"`, and
#'   `"old.min"`. `"alpha"` needs at least two factors, because
#'   [psych::fa()] cannot fit a one-factor alpha solution. For `"minchi"`,
#'   the number of cases observed for each item pair is passed to
#'   [psych::fa()], which weights the residuals by it. `"minrank"` is not
#'   supported, because [psych::fa()] needs the `Rcsdp` package for it.
#' @param correlation Optional correlation strategy: `"auto"`, `"pearson"`,
#'   `"polychoric"`, `"tetrachoric"`, or `"mixed"`. If `NULL`, the value is
#'   inherited from a supplied `nomo_factors` object when possible; otherwise
#'   `"auto"` is used.
#' @param types Optional named character vector declaring selected items as
#'   `"continuous"`, `"ordinal"`, or `"binary"`. If `NULL`, modeling types are
#'   inherited from a supplied `nomo_factors` object when possible; otherwise
#'   they are inferred using the same conservative rules as [nomo_factors()].
#' @param missing Optional missing-data strategy: `"pairwise"` or `"complete"`.
#'   If `NULL`, the value is inherited from a supplied `nomo_factors` object
#'   when possible; otherwise `"pairwise"` is used.
#' @param smooth Optional logical. If `NULL` (default), smoothing is inherited
#'   from a supplied `nomo_factors` object whose matrix needed
#'   `smooth = TRUE`; otherwise `FALSE`. If `FALSE`, a non-positive-definite
#'   correlation matrix stops the analysis, and the error names the item pairs
#'   that correlate above .99 in absolute value, or else the items that carry
#'   the smallest eigenvalue. If `TRUE`, [psych::cor.smooth()] is used
#'   explicitly and the intervention is recorded. A nearly singular matrix, whose
#'   smallest eigenvalue is from 1e-10 to 1e-08, is then used as it is, because
#'   smoothing would bring it closer to singular; that is recorded too.
#' @param guidance Guidance settings from [nomo_defaults()].
#'   A list holding only the settings to change is completed from the defaults;
#'   a name that is not a setting is an error.
#'
#' @details
#' The decision log also records what can make a solution improper or hard to
#' interpret, as concerns or prompts for review: a communality of .995 or more,
#' which leaves a unique variance at or near 0 (a Heywood case; psych's
#' extractions often stop just short of 1), a model with more parameters than
#' the correlations can identify (negative degrees of freedom) or exactly as
#' many (zero), an extraction that did not converge, and any warning or message
#' from [psych::fa()]. Numeric items modeled as continuous, with Pearson
#' correlations, are flagged for review when they use 4 or fewer observed
#' categories between them. Marking them as ordinal in `types` uses polychoric
#' correlations, the EFA counterpart of the categorical estimation that
#' recovers CFA loadings better with so few categories (Rhemtulla et al.,
#' 2012).
#'
#' `print()` shows the settings, the residual misfit, the item flags, and any
#' problem with the solution; `summary()` adds the item loadings and
#' communalities with an explanation of every flag, the factor correlations,
#' and the largest residual correlations.
#'
#' @return An object of class `nomo_efa`. The fields to read are:
#'
#'   * `items`, `n_factors`, and `factor_source`, which records whether the
#'     count was the researcher's or taken from a `nomo_factors` result.
#'   * `n_cases`: the number of rows analyzed (every row under
#'     `missing = "pairwise"`, including rows with no item data; the complete
#'     rows under `missing = "complete"`).
#'   * `min_pairwise_n`: the smallest number of cases observed jointly on any
#'     item pair, the effective sample size under pairwise deletion. It equals
#'     `n_cases` when no item value is missing or `missing = "complete"`.
#'   * `correlation_method` and `correlation_matrix`: the correlations analyzed.
#'   * `pattern_matrix`, `structure_matrix`, and `factor_correlations`.
#'   * `fit`: the unchanged `psych::fa()` result, for anything else `psych`
#'     reports. Its factors are the columns of `pattern_matrix`, in the same
#'     order, under the labels `psych` gives them, so `F1` may be `MR2`.
#'   * `communalities`, `uniquenesses`, and `complexity`.
#'   * `item_summary`: one row per item, with its primary and secondary
#'     loadings, communality, flags, and the explanation of any flag.
#'   * `reproduced_correlations`: the correlations the solution implies, the
#'     pattern matrix times the factor correlations times the transposed
#'     pattern matrix. Its diagonal holds the communalities.
#'   * `residual_matrix`, `residual_pairs`, and `rmsr`: local misfit.
#'     `residual_matrix` is `correlation_matrix` minus
#'     `reproduced_correlations`, with zeros on the diagonal.
#'   * `sample_adequacy`: `n_cases`, `min_pairwise_n`, `n_items`,
#'     `cases_per_item` (`min_pairwise_n` divided by `n_items`), `kmo`, and
#'     `bartlett`.
#'   * `decision_log`.
#'
#'   The flag in `item_summary`, `attention`, is `"KEEP"`, `"REVIEW"`, or
#'   `"STRONG REVIEW"`; `severity` in `decision_log` is `"info"`, `"review"`,
#'   or `"concern"`. See **Conventions in returned tables** in `?nomologR`.
#'
#'   `attention` counts three marks, each a column of `item_summary`:
#'   `weak_primary`, an absolute primary loading below
#'   `guidance$efa_loading_reference` (.40 by default); `cross_loading`, an
#'   absolute secondary loading at or above
#'   `guidance$efa_crossloading_reference` (.30); and `low_communality`, a
#'   communality below `guidance$efa_communality_reference` (.40). An item
#'   with none of them is `"KEEP"`, with one `"REVIEW"`, and with two or three
#'   `"STRONG REVIEW"`, which the decision log records as a concern.
#'   `explanation` names the marks an item has. A flag asks for the item to be
#'   read again; it never removes it.
#'
#'   Other fields record the call, the settings used, and intermediate engine
#'   results. They may change between releases and are not part of the stable
#'   interface (see `?nomologR`).
#'
#' @references
#' Browne, M. W. (2001). An overview of analytic rotation in exploratory factor
#' analysis. *Multivariate Behavioral Research, 36*(1), 111-150.
#' \doi{10.1207/S15327906MBR3601_05}
#'
#' Conway, J. M., & Huffcutt, A. I. (2003). A review and evaluation of
#' exploratory factor analysis practices in organizational research.
#' *Organizational Research Methods, 6*(2), 147-168.
#' \doi{10.1177/1094428103251541}
#'
#' Costello, A. B., & Osborne, J. W. (2005). Best practices in exploratory
#' factor analysis: Four recommendations for getting the most from your
#' analysis. *Practical Assessment, Research, and Evaluation, 10*, Article 7.
#' \doi{10.7275/jyj1-4868}
#'
#' Fabrigar, L. R., Wegener, D. T., MacCallum, R. C., & Strahan, E. J. (1999).
#' Evaluating the use of exploratory factor analysis in psychological research.
#' *Psychological Methods, 4*(3), 272-299. \doi{10.1037/1082-989X.4.3.272}
#'
#' Kaiser, H. F. (1958). The varimax criterion for analytic rotation in factor
#' analysis. *Psychometrika, 23*(3), 187-200. \doi{10.1007/BF02289233}
#'
#' Rhemtulla, M., Brosseau-Liard, P. É., & Savalei, V. (2012). When can
#' categorical variables be treated as continuous? A comparison of robust
#' continuous and categorical SEM estimation methods under suboptimal
#' conditions. *Psychological Methods, 17*(3), 354-373.
#' \doi{10.1037/a0029315}
#'
#' Watkins, M. W. (2018). Exploratory factor analysis: A guide to best
#' practice. *Journal of Black Psychology, 44*(3), 219-246.
#' \doi{10.1177/0095798418771807}
#'
#' @examples
#' efa <- nomo_efa(nomo_demo_continuous, factors = 2)
#' efa
#' efa$item_summary[, c("item", "primary_loading", "secondary_loading", "attention")]
#'
#' # Carry retention evidence and its modeling decisions into the EFA
#' fac <- nomo_factors(nomo_demo_continuous, n_iter = 20, seed = 2026)
#' efa_from_evidence <- nomo_efa(nomo_demo_continuous, factors = fac)
#' summary(efa_from_evidence)
#'
#' @family item audit and exploratory structure
#' @export
nomo_efa <- function(data,
                     items = NULL,
                     factors,
                     factor_count = NULL,
                     rotation = "oblimin",
                     fm = "minres",
                     correlation = NULL,
                     types = NULL,
                     missing = NULL,
                     smooth = NULL,
                     guidance = nomo_defaults()) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }
  if (nrow(data) == 0L || ncol(data) == 0L) {
    stop("`data` must contain at least one row and one column.", call. = FALSE)
  }
  if (!is.list(guidance)) {
    stop(
      "`guidance` must be a list, typically returned by `nomo_defaults()`.",
      call. = FALSE
    )
  }
  nomo_defaults_check_safeguards(guidance)
  # A list holding only the settings to change is completed from the defaults
  # (#145, efa-6), as nomo_factors() reads a missing setting as its default.
  guidance <- nomo_guidance_complete(guidance)
  if (!is.character(rotation) || length(rotation) != 1L ||
      is.na(rotation) || rotation == "") {
    stop("`rotation` must be a single non-empty character value.", call. = FALSE)
  }
  nomo_efa_check_rotation(rotation)
  if (!is.character(fm) || length(fm) != 1L || is.na(fm) || fm == "") {
    stop("`fm` must be a single non-empty character value.", call. = FALSE)
  }
  supported_fm <- nomo_factors_supported_fm()
  if (!fm %in% supported_fm) {
    stop(
      sprintf(
        paste0(
          "Unsupported extraction method `fm = \"%s\"`. ",
          "Use one of: %s."
        ),
        fm,
        paste(supported_fm, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  if (!is.null(smooth) &&
      (!is.logical(smooth) || length(smooth) != 1L || is.na(smooth))) {
    stop("`smooth` must be `NULL`, `TRUE`, or `FALSE`.", call. = FALSE)
  }

  types_supplied_by_user <- !is.null(types)
  types_inherited_from_factors <- FALSE

  inherited <- inherits(factors, "nomo_factors")
  factor_context <- NULL

  if (inherited) {
    factor_object <- factors
    primary_k <- factor_object$parallel$n_factors

    if (is.null(primary_k) ||
        length(primary_k) != 1L ||
        is.na(primary_k) ||
        !is.numeric(primary_k) ||
        primary_k < 0) {
      stop(
        paste(
          "The supplied `nomo_factors` object does not contain a positive",
          "parallel-analysis factor suggestion."
        ),
        call. = FALSE
      )
    }
    primary_k <- as.integer(primary_k)
    # A count of 0 leaves nothing to adopt, but a researcher's own count can
    # still be fitted with the retention context (#145, efa-2).
    if (primary_k < 1L && is.null(factor_count)) {
      stop(
        paste(
          "The supplied `nomo_factors` object does not contain a positive",
          "parallel-analysis factor suggestion: parallel analysis suggested 0",
          "factors. To fit an EFA anyway, give the count with `factor_count`,",
          "for example `factor_count = 1`."
        ),
        call. = FALSE
      )
    }

    if (!is.null(factor_count)) {
      if (!is.numeric(factor_count) ||
          length(factor_count) != 1L ||
          is.na(factor_count) ||
          !is.finite(factor_count) ||
          factor_count < 1 ||
          abs(factor_count - round(factor_count)) > sqrt(.Machine$double.eps)) {
        stop("`factor_count` must be one positive integer.", call. = FALSE)
      }
      k <- as.integer(round(factor_count))
      factor_source <- "researcher_with_nomo_factors_context"
    } else {
      k <- primary_k
      factor_source <- "nomo_factors"
    }

    if (is.null(items)) {
      items <- factor_object$items
    }
    if (is.null(correlation)) {
      correlation <- factor_object$correlation
    }
    if (is.null(missing)) {
      missing <- factor_object$missing
    }
    if (is.null(types) && !is.null(factor_object$modeling_types)) {
      inherited_types <- stats::setNames(
        factor_object$modeling_types$model_type,
        factor_object$modeling_types$item
      )
      types <- inherited_types[names(inherited_types) %in% items]
      types_inherited_from_factors <- TRUE
    }
    if (is.null(smooth)) {
      smooth <- isTRUE(factor_object$smoothed) ||
        isTRUE(factor_object$original_min_eigen <= 1e-08)
    }

    plausible <- suppressWarnings(
      as.integer(unlist(factor_object$plausible_factors, use.names = FALSE))
    )
    plausible <- sort(unique(plausible[is.finite(plausible) & plausible >= 1L]))

    factor_context <- list(
      primary_parallel = primary_k,
      selected_factor_count = as.integer(k),
      selection_source = factor_source,
      plausible_factors = plausible,
      recommendation = if (is.null(factor_object$recommendation)) {
        ""
      } else {
        as.character(factor_object$recommendation)
      }
    )
  } else {
    if (!is.null(factor_count)) {
      stop(
        "`factor_count` can be used only when `factors` is a `nomo_factors` object.",
        call. = FALSE
      )
    }
    k <- factors
    factor_source <- "researcher"
  }

  if (is.null(smooth)) {
    smooth <- FALSE
  }

  if (length(k) != 1L || is.na(k) || !is.numeric(k) ||
      k < 1 || abs(k - round(k)) > sqrt(.Machine$double.eps)) {
    stop("`factors` must be a positive integer or a `nomo_factors` object.", call. = FALSE)
  }
  k <- as.integer(k)
  if (fm == "alpha" && k < 2L) {
    stop(
      paste(
        "`fm = \"alpha\"` needs at least two factors; psych::fa() cannot fit",
        "a one-factor alpha solution. Choose another extraction method."
      ),
      call. = FALSE
    )
  }

  if (is.null(items)) {
    items <- names(data)
  }
  if (!is.character(items) || length(items) < 3L ||
      anyNA(items) || any(items == "") || anyDuplicated(items)) {
    stop(
      "`items` must identify at least three unique, non-missing item columns.",
      call. = FALSE
    )
  }
  missing_items <- setdiff(items, names(data))
  if (length(missing_items)) {
    stop(
      sprintf("Unknown item column%s: %s.",
              if (length(missing_items) == 1L) "" else "s",
              paste(missing_items, collapse = ", ")),
      call. = FALSE
    )
  }
  if (k >= length(items)) {
    stop("`factors` must be smaller than the number of analyzed items.", call. = FALSE)
  }

  correlation <- if (is.null(correlation)) "auto" else correlation
  correlation <- nomo_match_arg(
    correlation,
    choices = c("auto", "pearson", "polychoric", "tetrachoric", "mixed")
  )
  missing <- if (is.null(missing)) "pairwise" else missing
  missing <- nomo_match_arg(missing, choices = c("pairwise", "complete"))

  selected <- data[items]

  hard_bad <- vapply(
    selected,
    function(x) {
      observed <- x[!is.na(x)]
      length(observed) == 0L || length(unique(observed)) < 2L
    },
    logical(1)
  )
  if (any(hard_bad)) {
    stop(
      sprintf(
        "EFA requires nonconstant observed data. Inspect: %s.",
        paste(items[hard_bad], collapse = ", ")
      ),
      call. = FALSE
    )
  }

  screen_types <- vapply(selected, nomo_screen_item_type, character(1))
  item_types <- nomo_factors_model_types(
    selected = selected,
    items = items,
    screen_types = screen_types,
    types = types
  )

  if (types_inherited_from_factors && !types_supplied_by_user) {
    inherited_rows <- item_types$source == "user_override"
    item_types$source[inherited_rows] <- "inherited_from_nomo_factors"
  }

  analysis_data <- nomo_factors_numeric_data(selected, item_types)

  if (missing == "complete") {
    complete <- stats::complete.cases(analysis_data)
    analysis_data <- analysis_data[complete, , drop = FALSE]
    if (nrow(analysis_data) < max(3L, k + 1L)) {
      stop(
        "Too few complete cases remain for the requested EFA.",
        call. = FALSE
      )
    }
  }

  pairwise_n <- nomo_factors_pairwise_n(analysis_data)
  # At least three items were required above, so there are off-diagonal pairs.
  off_diag_n <- pairwise_n[row(pairwise_n) != col(pairwise_n)]
  min_pairwise_n <- min(off_diag_n)
  if (min_pairwise_n < 3L) {
    stop(
      "At least one item pair has fewer than three jointly observed cases.",
      call. = FALSE
    )
  }

  correlation_method <- nomo_factors_choose_correlation(
    requested = correlation,
    model_types = item_types$model_type
  )
  corr <- suppressWarnings(
    nomo_factors_correlation(
      x = analysis_data,
      model_types = item_types$model_type,
      method = correlation_method,
      use = if (missing == "pairwise") "pairwise" else "complete"
    )
  )

  if (any(!is.finite(corr))) {
    stop(
      paste(
        "The estimated correlation matrix contains non-finite values.",
        "Inspect sparse categories, missingness, or coding before EFA."
      ),
      call. = FALSE
    )
  }

  original_min_eigen <- min(
    eigen(corr, symmetric = TRUE, only.values = TRUE)$values
  )
  smoothed <- FALSE
  if (original_min_eigen <= 1e-08) {
    if (!smooth) {
      stop(
        nomo_factors_npd_message(
          corr, "If smoothing is substantively justified, rerun with `smooth = TRUE`."
        ),
        call. = FALSE
      )
    }
    smoothed <- original_min_eigen < nomo_factors_smooth_to
    if (smoothed) corr <- nomo_factors_smooth(corr)
  }

  common_n_available <- missing == "complete" || !anyNA(analysis_data)
  estimated <- nomo_efa_fit(
    corr = corr,
    k = k,
    rotation = rotation,
    fm = fm,
    n_obs = if (common_n_available) nrow(analysis_data),
    np_obs = pairwise_n
  )
  fit <- estimated$fit
  engine_messages <- estimated$messages

  solution <- nomo_efa_solution(fit, items)
  pattern <- solution$pattern
  phi <- solution$phi
  oblique <- solution$oblique
  h2 <- solution$communality
  uniqueness <- solution$uniqueness

  structure <- if (!is.null(fit$Structure)) {
    as.matrix(unclass(fit$Structure))
  } else {
    pattern %*% phi
  }
  rownames(structure) <- items
  colnames(structure) <- colnames(pattern)

  complexity <- if (!is.null(fit$complexity)) {
    as.numeric(fit$complexity)
  } else {
    nomo_efa_complexity(pattern)
  }

  heywood <- items[nomo_efa_improper(h2, uniqueness)]
  # The degrees of freedom of a k-factor model of p items (#145, efa-3).
  # Below zero the model has more parameters than correlations; at zero it
  # reproduces them exactly, so a small RMSR says nothing about fit.
  dof <- ((length(items) - k)^2 - (length(items) + k)) / 2

  item_summary <- nomo_efa_item_summary(
    pattern = pattern,
    communality = h2,
    uniqueness = uniqueness,
    complexity = complexity,
    guidance = guidance
  )

  reproduced <- pattern %*% phi %*% t(pattern)
  dimnames(reproduced) <- dimnames(corr)
  residual <- corr - reproduced
  diag(residual) <- 0
  off_diag <- residual[row(residual) != col(residual)]
  rmsr <- sqrt(mean(off_diag^2))

  residual_pairs <- nomo_efa_residual_pairs(residual)

  kmo <- nomo_factors_kmo(corr, items)
  bartlett <- nomo_factors_bartlett(
    corr = corr,
    n = nrow(analysis_data),
    available = common_n_available
  )

  extraction_note <- nomo_efa_extraction_note(
    fm = fm,
    correlation_method = correlation_method
  )
  sample_adequacy <- list(
    n_cases = nrow(analysis_data),
    n_items = length(items),
    cases_per_item = min_pairwise_n / length(items),
    min_pairwise_n = min_pairwise_n,
    kmo = kmo,
    bartlett = bartlett
  )

  decision_log <- nomo_efa_log(
    k = k,
    factor_source = factor_source,
    factor_context = factor_context,
    rotation = rotation,
    fm = fm,
    extraction_note = extraction_note,
    correlation_method = correlation_method,
    item_types = item_types,
    missing = missing,
    min_pairwise_n = min_pairwise_n,
    smoothed = smoothed,
    original_min_eigen = original_min_eigen,
    item_summary = item_summary,
    rmsr = rmsr,
    kmo = kmo,
    n_cases = nrow(analysis_data),
    n_items = length(items),
    guidance = guidance,
    oblique = oblique,
    heywood = heywood,
    dof = dof,
    engine_messages = engine_messages,
    few_categories = nomo_efa_few_categories(selected, item_types)
  )

  out <- list(
    call = match.call(),
    n_cases = nrow(analysis_data),
    n_items = length(items),
    items = items,
    n_factors = k,
    factor_source = factor_source,
    factor_context = factor_context,
    rotation = rotation,
    oblique = oblique,
    fm = fm,
    extraction_note = extraction_note,
    item_types = item_types,
    modeling_types = item_types,
    correlation_requested = correlation,
    correlation_method = correlation_method,
    correlation = correlation_method,
    correlation_matrix = corr,
    pairwise_n = pairwise_n,
    min_pairwise_n = min_pairwise_n,
    missing = missing,
    smooth_requested = smooth,
    smoothed = smoothed,
    original_min_eigen = original_min_eigen,
    fit = fit,
    dof = dof,
    heywood = heywood,
    engine_warnings = engine_messages,
    pattern_matrix = pattern,
    structure_matrix = structure,
    factor_correlations = phi,
    communalities = stats::setNames(h2, items),
    uniquenesses = stats::setNames(uniqueness, items),
    complexity = stats::setNames(complexity, items),
    item_summary = item_summary,
    reproduced_correlations = reproduced,
    residual_matrix = residual,
    residual_pairs = residual_pairs,
    rmsr = rmsr,
    kmo = kmo,
    bartlett = bartlett,
    sample_adequacy = sample_adequacy,
    decision_log = decision_log,
    guidance = guidance
  )
  class(out) <- c("nomo_efa", "list")
  out
}


# Estimation ---------------------------------------------------------------------
#
# The pieces of one EFA that nomo_stability() repeats on every resample (#196).

# psych::fa() with the arguments nomo_efa() gives it, and what it reported.
# psych reports non-convergence and improper solutions only through its
# warnings and messages, so they are collected and recorded rather than
# suppressed (#145, efa-1). `n_obs` is NULL without one sample size for the
# whole matrix.
nomo_efa_fit <- function(corr, k, rotation, fm, n_obs, np_obs) {
  fa_args <- list(
    r = corr,
    nfactors = k,
    rotate = rotation,
    fm = fm,
    residuals = TRUE,
    warnings = TRUE
  )
  fa_args$n.obs <- n_obs
  if (fm == "minchi") {
    # Given a correlation matrix without the pairwise Ns, psych::fa() quietly
    # replaces minchi with minres.
    fa_args$np.obs <- np_obs
  }

  engine_messages <- character()
  fit <- tryCatch(
    withCallingHandlers(
      do.call(psych::fa, fa_args),
      warning = function(w) {
        engine_messages <<- c(engine_messages, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        engine_messages <<- c(engine_messages, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    ),
    error = function(e) {
      stop(
        sprintf("EFA estimation failed (fm = \"%s\", rotation = \"%s\"): %s", fm, rotation,
                conditionMessage(e)),
        call. = FALSE
      )
    }
  )
  list(fit = fit, messages = nomo_efa_engine_messages(engine_messages))
}


# The pattern matrix, factor correlations, communalities, and unique variances
# of a psych::fa() fit. Engine-specific factor labels (for example, MR1/MR2)
# stay inside `fit`. Public nomologR outputs use neutral F1...Fk labels without
# reordering or flipping the solution, so presentation does not leak
# extraction-engine names.
nomo_efa_solution <- function(fit, items) {
  pattern <- as.matrix(unclass(fit$loadings))
  factor_names <- paste0("F", seq_len(ncol(pattern)))
  dimnames(pattern) <- list(items, factor_names)

  oblique <- !is.null(fit$Phi)
  phi <- if (oblique) as.matrix(fit$Phi) else diag(ncol(pattern))
  dimnames(phi) <- list(factor_names, factor_names)

  h2 <- if (!is.null(fit$communality)) {
    as.numeric(fit$communality)
  } else if (!is.null(fit$communalities)) {
    as.numeric(fit$communalities)
  } else {
    rowSums((pattern %*% phi) * pattern)
  }
  uniqueness <- if (!is.null(fit$uniquenesses)) {
    as.numeric(fit$uniquenesses)
  } else {
    1 - h2
  }
  list(pattern = pattern, phi = phi, oblique = oblique, communality = h2,
       uniqueness = uniqueness)
}


# Which items have an improper (Heywood) communality. A communality of 1 or
# more leaves a unique variance of 0 or less, which psych only warns about
# (#145, efa-1). psych's minres, uls, ols, and ml extractions keep the unique
# variances they optimize at .005 or above, but the communalities they report
# come from the final loadings, so a Heywood case often shows as a communality
# between .995 and 1 rather than at or above 1. A communality of .995 or more
# (a unique variance of .005 or less) is treated as a Heywood case for every
# extraction, pa included.
nomo_efa_improper <- function(h2, uniqueness) {
  is.finite(h2) & (h2 >= 0.995 - 1e-4 | uniqueness <= 0.005 + 1e-4)
}


# Which of psych's messages say that the extraction or the rotation stopped
# before it converged.
nomo_efa_nonconverged <- function(messages) {
  grepl("iteration|converge", messages, ignore.case = TRUE)
}


nomo_efa_extraction_note <- function(fm, correlation_method) {
  fm_lower <- tolower(fm)

  if (fm_lower %in% c("minres", "uls", "minchi")) {
    if (correlation_method %in% c("polychoric", "tetrachoric", "mixed")) {
      return(paste(
        sprintf("Extraction `%s` is applied to a %s correlation matrix.", fm, correlation_method),
        "This is a common-factor solution and avoids treating numeric category codes as",
        "continuous Pearson indicators, but the extraction label itself should not be",
        "described as an ordinal-data estimator."
      ))
    }
    return(paste(
      sprintf("Extraction `%s` is a common-factor method suitable for exploratory structure.", fm),
      "Estimator choice remains a researcher decision rather than an automatic normality rule."
    ))
  }

  if (fm_lower == "ml") {
    return(paste(
      "Maximum-likelihood extraction was researcher-selected.",
      "Likelihood-based interpretation should be considered alongside distributional",
      "assumptions and the correlation model."
    ))
  }

  paste(
    sprintf("Extraction `%s` was researcher-selected.", fm),
    "Document why this common-factor extraction method is appropriate for the indicators."
  )
}


nomo_efa_complexity <- function(pattern) {
  sq <- pattern^2
  numerator <- rowSums(sq)^2
  denominator <- rowSums(sq^2)
  out <- numerator / denominator
  out[!is.finite(out)] <- NA_real_
  out
}


# The review references of an EFA: those in `guidance`, or the package's.
nomo_efa_references <- function(guidance) {
  list(
    loading = nomo_null_default(guidance$efa_loading_reference, 0.40),
    crossloading = nomo_null_default(guidance$efa_crossloading_reference, 0.30),
    communality = nomo_null_default(guidance$efa_communality_reference, 0.40)
  )
}


# One item's primary and secondary factor (its largest and next largest
# absolute loading) and the three marks its attention flag counts.
nomo_efa_item_marks <- function(vals, communality, references) {
  ord <- order(abs(vals), decreasing = TRUE)
  secondary_idx <- if (length(ord) >= 2L) ord[[2L]] else NA_integer_
  secondary <- if (is.na(secondary_idx)) NA_real_ else vals[[secondary_idx]]
  list(
    primary = ord[[1L]],
    secondary = secondary_idx,
    weak_primary = abs(vals[[ord[[1L]]]]) < references$loading,
    cross_loading = !is.na(secondary) && abs(secondary) >= references$crossloading,
    low_communality = communality < references$communality
  )
}


nomo_efa_item_summary <- function(pattern,
                                  communality,
                                  uniqueness,
                                  complexity,
                                  guidance) {
  references <- nomo_efa_references(guidance)
  load_ref <- references$loading
  cross_ref <- references$crossloading
  communality_ref <- references$communality

  rows <- lapply(seq_len(nrow(pattern)), function(i) {
    vals <- pattern[i, ]
    marks <- nomo_efa_item_marks(vals, communality[[i]], references)
    primary_idx <- marks$primary
    secondary_idx <- marks$secondary
    primary <- vals[[primary_idx]]
    secondary <- if (is.na(secondary_idx)) NA_real_ else vals[[secondary_idx]]

    weak_primary <- marks$weak_primary
    cross_loading <- marks$cross_loading
    low_communality <- marks$low_communality
    flags <- c(weak_primary, cross_loading, low_communality)
    n_flags <- sum(flags, na.rm = TRUE)

    attention <- if (n_flags >= 2L) {
      "STRONG REVIEW"
    } else if (n_flags == 1L) {
      "REVIEW"
    } else {
      "KEEP"
    }

    # Each value has the decimals it needs to differ from its reference, so a
    # flag never reads "0.40 is below the 0.40 reference" (#145, efa-5), and
    # a loading is compared in absolute value.
    reasons <- character()
    if (weak_primary) {
      reasons <- c(
        reasons,
        sprintf(
          "The primary loading, %s in absolute value, is below the review reference %s.",
          nomo_present_stat(abs(primary), "loading", reference = load_ref),
          nomo_present_stat(load_ref, "loading")
        )
      )
    }
    if (cross_loading) {
      reasons <- c(
        reasons,
        sprintf(
          "The secondary loading, %s in absolute value, is at or above the cross-loading review reference %s.",
          nomo_present_stat(abs(secondary), "loading", reference = cross_ref),
          nomo_present_stat(cross_ref, "loading")
        )
      )
    }
    if (low_communality) {
      reasons <- c(
        reasons,
        sprintf(
          "The communality, %s, is below the review reference %s.",
          nomo_present_stat(communality[[i]], "proportion", reference = communality_ref),
          nomo_present_stat(communality_ref, "proportion")
        )
      )
    }
    if (!length(reasons)) {
      reasons <- "No loading or communality reaches a review reference; examine the content as usual."
    }

    tibble::tibble(
      item = rownames(pattern)[[i]],
      primary_factor = colnames(pattern)[[primary_idx]],
      primary_loading = as.numeric(primary),
      secondary_factor = if (is.na(secondary_idx)) NA_character_ else colnames(pattern)[[secondary_idx]],
      secondary_loading = as.numeric(secondary),
      loading_gap = if (is.na(secondary)) NA_real_ else abs(primary) - abs(secondary),
      communality = as.numeric(communality[[i]]),
      uniqueness = as.numeric(uniqueness[[i]]),
      complexity = as.numeric(complexity[[i]]),
      weak_primary = weak_primary,
      cross_loading = cross_loading,
      low_communality = low_communality,
      attention = attention,
      explanation = paste(reasons, collapse = " ")
    )
  })

  dplyr::bind_rows(rows)
}


nomo_efa_residual_pairs <- function(residual) {
  p <- ncol(residual)
  if (p < 2L) {
    return(
      tibble::tibble(
        item1 = character(),
        item2 = character(),
        residual = numeric(),
        abs_residual = numeric()
      )
    )
  }

  idx <- which(upper.tri(residual), arr.ind = TRUE)
  residual_values <- residual[idx]

  out <- tibble::tibble(
    item1 = rownames(residual)[idx[, 1]],
    item2 = colnames(residual)[idx[, 2]],
    residual = as.numeric(residual_values),
    abs_residual = abs(as.numeric(residual_values))
  )
  out[order(out$abs_residual, decreasing = TRUE), , drop = FALSE]
}


nomo_efa_log <- function(k,
                         factor_source,
                         factor_context,
                         rotation,
                         fm,
                         extraction_note,
                         correlation_method,
                         item_types,
                         missing,
                         min_pairwise_n,
                         smoothed,
                         original_min_eigen,
                         item_summary,
                         rmsr,
                         kmo,
                         n_cases,
                         n_items,
                         guidance,
                         oblique = rotation %in% nomo_efa_rotations$oblique,
                         heywood = character(),
                         dof = NA_real_,
                         engine_messages = character(),
                         few_categories = character()) {
  log <- nomo_log_new()

  log <- nomo_log_add(
    log,
    stage = "efa",
    object = "model",
    metric = "n_factors",
    value = k,
    reference = "Factor count is researcher controlled",
    severity = "info",
    observation = sprintf(
      "%d-factor EFA requested via %s.",
      k,
      switch(
        factor_source,
        nomo_factors = "the parallel-analysis count from nomo_factors()",
        researcher_with_nomo_factors_context =
          "a researcher factor-count decision after reviewing nomo_factors()",
        "direct specification"
      )
    ),
    recommendation = "Compare neighboring plausible solutions when retention evidence is ambiguous."
  )

  # A count parallel analysis did not support (0 factors), or a plausible set
  # with other counts, is a prompt to compare solutions (#145, efa-2).
  primary_zero <- identical(factor_context$primary_parallel, 0L)
  plausible <- factor_context$plausible_factors
  if (!is.null(factor_context) && (primary_zero || any(plausible != k))) {
    plausible_text <- if (length(plausible)) {
      sprintf("; the broader plausible set includes: %s", paste(plausible, collapse = ", "))
    } else {
      ""
    }
    retention_observation <- if (
      identical(
        factor_source,
        "researcher_with_nomo_factors_context"
      )
    ) {
      sprintf(
        paste0(
          "The researcher selected %s after reviewing the nomo_factors() evidence. ",
          "Primary parallel analysis suggested %d%s.%s"
        ),
        nomo_present_count(k, "factor"),
        factor_context$primary_parallel,
        plausible_text,
        if (primary_zero) " Parallel analysis found no factor above the null reference." else ""
      )
    } else {
      sprintf(
        "The parallel-analysis count from nomo_factors() selected %s for this EFA%s.",
        nomo_present_count(k, "factor"),
        plausible_text
      )
    }

    log <- nomo_log_add(
      log,
      stage = "efa",
      object = "model",
      metric = "retention_ambiguity",
      value = k,
      reference = "Retention evidence identifies solutions to investigate; it does not prove dimensionality",
      severity = "review",
      observation = retention_observation,
      recommendation = paste(
        "Fit and compare substantively plausible neighboring EFA solutions rather",
        "than treating the count from nomo_factors() as proof."
      )
    )
  }

  # The wording follows the solution that was fitted (#145, efa-4): one factor
  # is not rotated, an unrotated or orthogonal solution has no factor
  # correlations to examine, and only an oblique one does.
  rotation_text <- if (k < 2L) {
    list(
      severity = "info",
      observation = sprintf("Extraction = %s; a one-factor solution is not rotated.", fm),
      recommendation = "Interpret the loadings directly; one factor has no factor correlations."
    )
  } else if (identical(rotation, "none")) {
    list(
      severity = "review",
      observation = sprintf("Extraction = %s; the solution was left unrotated.", fm),
      recommendation = paste(
        "An unrotated solution was researcher-selected; its loadings are not",
        "rotated toward simple structure and its factors are uncorrelated by",
        "construction, so justify the choice."
      )
    )
  } else if (isTRUE(oblique)) {
    list(
      severity = "info",
      observation = sprintf("Extraction = %s; rotation = %s (oblique).", fm, rotation),
      recommendation = "Interpret the pattern matrix first and examine factor correlations."
    )
  } else {
    list(
      severity = "review",
      observation = sprintf("Extraction = %s; rotation = %s (orthogonal).", fm, rotation),
      recommendation = paste(
        "Orthogonal rotation was researcher-selected; justify the assumption that",
        "factors are uncorrelated."
      )
    )
  }
  log <- nomo_log_add(
    log,
    stage = "efa",
    object = "model",
    metric = "extraction_rotation",
    value = NA_real_,
    reference = "Common-factor extraction; oblique rotation is the default",
    severity = rotation_text$severity,
    observation = paste(rotation_text$observation, extraction_note),
    recommendation = rotation_text$recommendation
  )

  log <- nomo_log_add(
    log,
    stage = "efa",
    object = "correlation_matrix",
    metric = "correlation_method",
    value = NA_real_,
    reference = "Indicator type should inform the correlation model",
    severity = "info",
    observation = sprintf(
      "Correlation method = %s; missing-data handling = %s; minimum pairwise N = %d.",
      correlation_method, missing, min_pairwise_n
    ),
    recommendation = "Confirm modeling types and missing-data handling are substantively appropriate."
  )

  inherited_types <- item_types$item[
    item_types$source == "inherited_from_nomo_factors"
  ]
  if (length(inherited_types)) {
    log <- nomo_log_add(
      log,
      stage = "efa",
      object = paste(inherited_types, collapse = ", "),
      metric = "modeling_types_inherited",
      value = length(inherited_types),
      reference = "Carry forward explicit nomo_factors() modeling decisions unless the researcher overrides them",
      severity = "info",
      observation = paste(
        "Modeling types were inherited from the supplied `nomo_factors` object for:",
        paste(inherited_types, collapse = ", ")
      ),
      recommendation = paste(
        "Confirm that the item set and measurement-level decisions from",
        "nomo_factors() remain appropriate for this EFA."
      )
    )
  }

  overrides <- item_types$item[item_types$source == "user_override"]
  if (length(overrides)) {
    log <- nomo_log_add(
      log,
      stage = "efa",
      object = paste(overrides, collapse = ", "),
      metric = "modeling_type_override",
      value = length(overrides),
      reference = "Researcher-specified modeling interpretation",
      severity = "info",
      observation = paste(
        "Explicit modeling-type overrides were used for:",
        paste(overrides, collapse = ", ")
      ),
      recommendation = "Document why these indicators were treated at the declared measurement level."
    )
  }

  # In the words nomo_factors() uses for numeric-discrete items (usefulness-04).
  if (length(few_categories)) {
    log <- nomo_log_add(
      log,
      stage = "efa",
      object = paste(few_categories, collapse = ", "),
      metric = "few_categories",
      value = length(few_categories),
      reference = "Numeric storage does not establish ordinal measurement",
      severity = "review",
      observation = sprintf(
        "%s with 4 or fewer observed categories %s modeled as continuous: %s.",
        nomo_present_count(length(few_categories), "numeric-discrete item"),
        nomo_present_noun(length(few_categories), "was", "were"),
        paste(few_categories, collapse = ", ")
      ),
      recommendation = paste(
        "If these are Likert/ordered indicators, rerun with `types` marking them",
        "as ordinal, which uses polychoric correlations, and compare the loadings."
      )
    )
  }

  if (smoothed) {
    log <- nomo_log_add(
      log,
      stage = "efa",
      object = "correlation_matrix",
      metric = "smoothing",
      value = original_min_eigen,
      reference = "No silent positive-definite repair",
      severity = "review",
      observation = "The observed correlation matrix was explicitly smoothed before EFA.",
      recommendation = "Report the smoothing and investigate redundancy, sparse categories, missingness, or coding."
    )
  } else if (isTRUE(original_min_eigen <= 1e-08)) {
    log <- nomo_log_add(
      log,
      stage = "efa",
      object = "correlation_matrix",
      metric = "smoothing",
      value = original_min_eigen,
      reference = "No silent positive-definite repair",
      severity = "review",
      observation = paste(
        "The observed correlation matrix is nearly singular. `smooth = TRUE` let the",
        "EFA use it as it is, because smoothing would bring it closer to singular."
      ),
      recommendation = "Report this and look for an item that is almost a sum or mean of others."
    )
  }

  # Problems with the solution itself (#145, efa-1 and efa-3).
  if (is.finite(dof) && dof <= 0) {
    log <- nomo_log_add(
      log,
      stage = "efa",
      object = "model",
      metric = "identification",
      value = dof,
      reference = "A k-factor model of p items has ((p - k)^2 - (p + k)) / 2 degrees of freedom",
      severity = if (dof < 0) "concern" else "review",
      observation = nomo_efa_dof_text(k, n_items, dof),
      recommendation = if (dof < 0) {
        "Fit fewer factors; the loadings and residuals of this solution are not interpretable."
      } else {
        paste(
          "Do not read the small residuals as good fit; judge the solution by its",
          "loadings, communalities, and interpretability."
        )
      }
    )
  }

  for (item in heywood) {
    h2 <- item_summary$communality[item_summary$item == item]
    log <- nomo_log_add(
      log,
      stage = "efa",
      object = item,
      metric = "heywood",
      value = h2,
      reference = "A communality of .995 or more leaves a unique variance at or near 0 (a Heywood case)",
      severity = "concern",
      observation = nomo_efa_heywood_text(item, h2),
      recommendation = paste(
        "Do not interpret this solution as it stands; try fewer factors, another",
        "extraction method, or more cases, and inspect the item for redundancy."
      )
    )
  }

  nonconverged <- nomo_efa_nonconverged(engine_messages)
  if (any(nonconverged)) {
    log <- nomo_log_add(
      log,
      stage = "efa",
      object = "model",
      metric = "convergence",
      value = NA_real_,
      reference = "Estimates are interpretable only when the extraction converged",
      severity = "concern",
      observation = sprintf(
        "The %s extraction did not converge: psych::fa() reported \"%s\".",
        fm, engine_messages[nonconverged][[1L]]
      ),
      recommendation = paste(
        "Do not interpret this solution as it stands; try another extraction",
        "method or fewer factors."
      )
    )
  }
  # psych's ultra-Heywood warning says what the heywood row above says.
  other_messages <- engine_messages[!nonconverged &
                                      !(grepl("Heywood", engine_messages) & length(heywood) > 0L)]
  if (length(other_messages)) {
    log <- nomo_log_add(
      log,
      stage = "efa",
      object = "model",
      metric = "engine_warnings",
      value = length(other_messages),
      reference = "Engine warnings and messages are recorded, never suppressed",
      severity = "review",
      observation = paste0(
        "psych::fa() reported: ",
        paste0("\"", other_messages, "\"", collapse = "; "),
        "."
      ),
      recommendation = "Read the message with the solution and decide whether the solution can be interpreted."
    )
  }

  loading_ref <- nomo_null_default(guidance$efa_loading_reference, 0.40)
  cross_ref <- nomo_null_default(guidance$efa_crossloading_reference, 0.30)
  communality_ref <- nomo_null_default(guidance$efa_communality_reference, 0.40)
  for (i in seq_len(nrow(item_summary))) {
    row <- item_summary[i, ]
    if (row$attention == "KEEP") next

    log <- nomo_log_add(
      log,
      stage = "efa",
      object = row$item,
      metric = "item_structure_review",
      value = abs(row$primary_loading),
      reference = sprintf(
        "Review references: loading %s, cross-loading %s, communality %s",
        nomo_present_stat(loading_ref, "loading"),
        nomo_present_stat(cross_ref, "loading"),
        nomo_present_stat(communality_ref, "proportion")
      ),
      severity = if (row$attention == "STRONG REVIEW") "concern" else "review",
      observation = row$explanation,
      recommendation = paste(
        "Inspect theory/content coverage, wording, redundancy, cross-loading,",
        "communality, and factor interpretability. Do not delete automatically."
      )
    )
  }

  log <- nomo_log_add(
    log,
    stage = "efa",
    object = "model",
    metric = "rmsr",
    value = rmsr,
    reference = "Residual size is descriptive evidence, not a binary fit rule",
    severity = "info",
    observation = sprintf("Off-diagonal RMSR = %s.", nomo_present_stat(rmsr, "fit")),
    recommendation = "Inspect the largest localized residuals alongside the loading pattern."
  )

  if (isTRUE(kmo$available)) {
    kmo_concern <- nomo_null_default(guidance$factor_kmo_concern_reference, 0.50)
    kmo_review <- nomo_null_default(guidance$factor_kmo_review_reference, 0.60)
    kmo_severity <- if (kmo$overall < kmo_concern) {
      "concern"
    } else if (kmo$overall < kmo_review) {
      "review"
    } else {
      "info"
    }
    log <- nomo_log_add(
      log,
      stage = "efa",
      object = "sample",
      metric = "kmo",
      value = kmo$overall,
      reference = "KMO is supporting adequacy evidence, not an item-retention rule",
      severity = kmo_severity,
      observation = switch(
        kmo_severity,
        info = sprintf("Overall KMO = %s.", nomo_present_stat(kmo$overall, "proportion")),
        sprintf(
          "Overall KMO = %s, below the %s %s reference.",
          nomo_present_stat(kmo$overall, "proportion",
                            reference = if (kmo_severity == "concern") kmo_concern else kmo_review),
          nomo_present_stat(if (kmo_severity == "concern") kmo_concern else kmo_review, "proportion"),
          kmo_severity
        )
      ),
      recommendation = "Use KMO with the broader structural evidence rather than as a stand-alone gate."
    )
  }

  # Under pairwise deletion, rows with little or no item data count in
  # `n_cases` but not in the correlations, so the prompt uses the smallest
  # jointly observed N, as nomo_factors() does.
  small_n_ref <- nomo_null_default(guidance$factor_small_n_reference, 100L)
  if (min_pairwise_n < small_n_ref) {
    pairwise_text <- if (min_pairwise_n < n_cases) {
      sprintf(
        "; the smallest number observed jointly on an item pair was %d",
        min_pairwise_n
      )
    } else {
      ""
    }
    log <- nomo_log_add(
      log,
      stage = "efa",
      object = "sample",
      metric = "sample_size",
      value = min_pairwise_n,
      reference = sprintf("%d cases is a review reference, not a universal minimum", small_n_ref),
      severity = "review",
      observation = sprintf(
        "%d cases were analyzed for %d items%s (%.1f cases per item).",
        n_cases, n_items, pairwise_text, min_pairwise_n / n_items
      ),
      recommendation = paste(
        "Evaluate sample adequacy jointly with communalities, loading magnitude,",
        "factor overdetermination, KMO, convergence, and stability; do not use a",
        "single cases-per-item rule as a pass/fail threshold."
      )
    )
  }

  log
}


# The rotations psych::fa() runs without further arguments, by whether they
# keep the factors correlated. Target rotations need a target matrix, which
# nomo_efa() does not pass: without one, psych stops or silently uses Promax
# (#145, efa-4). psych's "bifactor" and "biquartimin" rotations call a
# criterion (vgQ.bimin) that GPArotation finds only when psych is attached,
# and they fail for two factors even then, so they are refused with the reason
# as well (checked with psych 2.6.5 and GPArotation 2026.8.2).
nomo_efa_rotations <- list(
  oblique = c("oblimin", "quartimin", "simplimax", "geominQ", "bentlerQ",
              "promax", "Promax", "cluster"),
  orthogonal = c("varimax", "Varimax", "quartimax", "equamax", "varimin",
                 "geominT", "bentlerT"),
  unrotated = "none",
  target = c("targetQ", "targetT", "TargetQ", "TargetT", "specialQ", "specialT"),
  general = c("bifactor", "biquartimin")
)


nomo_efa_check_rotation <- function(rotation) {
  if (rotation %in% nomo_efa_rotations$target) {
    stop(
      sprintf(
        paste(
          "`rotation = \"%s\"` needs a target matrix, which `nomo_efa()` does",
          "not pass to psych::fa(). Choose an oblique rotation such as",
          "\"oblimin\", or fit the target rotation with psych::fa() directly."
        ),
        rotation
      ),
      call. = FALSE
    )
  }
  if (rotation %in% nomo_efa_rotations$general) {
    stop(
      sprintf(
        paste(
          "`rotation = \"%s\"` is not available: psych::fa() runs it through",
          "GPArotation only when psych is attached, and only for three or more",
          "factors. Choose an oblique rotation such as \"oblimin\", or test a general",
          "factor with `nomo_model(structure = \"bifactor\")`, `nomo_cfa()`, and",
          "`nomo_hierarchical()`."
        ),
        rotation
      ),
      call. = FALSE
    )
  }
  choices <- unlist(nomo_efa_rotations[c("oblique", "orthogonal", "unrotated")],
                    use.names = FALSE)
  if (!rotation %in% choices) {
    stop(
      sprintf(
        "`rotation` must be one of %s, not \"%s\".",
        nomo_present_or(sprintf("\"%s\"", choices)), rotation
      ),
      call. = FALSE
    )
  }
  invisible(rotation)
}


# psych announces loading GPArotation as a message; it says nothing about the
# solution, so it is not recorded. Repeated messages are recorded once.
nomo_efa_engine_messages <- function(messages) {
  messages <- trimws(gsub("\\s+", " ", messages))
  messages <- messages[nzchar(messages) & !grepl("^Loading required namespace", messages)]
  unique(messages)
}


# The items with 4 or fewer observed categories that were modeled as
# continuous, with Pearson correlations, without a `types` declaration making
# them so (usefulness-04). Categories are counted over all such items
# together, as nomo_cfa() counts them over a factor's indicators, so a
# five-point item whose answers fall in three categories is not named.
nomo_efa_few_categories <- function(selected, item_types) {
  continuous <- item_types$item[item_types$model_type == "continuous" &
                                  item_types$source != "user_override"]
  values <- unique(stats::na.omit(unlist(selected[continuous], use.names = FALSE)))
  if (!length(continuous) || length(values) > 4L) return(character())
  continuous
}


# "3 factors on 4 items leave -3 degrees of freedom: ..." (#145, efa-3).
nomo_efa_dof_text <- function(k, n_items, dof) {
  lead <- sprintf(
    "%s on %s %s %s degrees of freedom",
    nomo_present_count(k, "factor"), nomo_present_count(n_items, "item"),
    nomo_present_noun(k, "leaves", "leave"), nomo_present_df(dof)
  )
  if (dof < 0) {
    paste0(lead, ": more parameters than the correlations can identify, so the",
           " residuals are not interpretable and an RMSR near 0 is not evidence of fit.")
  } else {
    paste0(lead, ": the model reproduces the correlations exactly, so an RMSR near",
           " 0 is not evidence of fit.")
  }
}


# "The communality of b2 is 1.004, so its unique variance is below 0" (#145,
# efa-1); without an item, "The communality is ...", for a bullet that names
# the item already. The communality shows the decimals that tell it apart from
# 1, and the unique variance (1 minus the communality) takes as many: ".997,
# so its unique variance (.003) is at or near 0".
nomo_efa_heywood_text <- function(item, h2) {
  shown <- nomo_present_stat(h2, "proportion", reference = 1)
  subject <- if (is.null(item)) "The communality" else sprintf("The communality of %s", item)
  if (h2 > 1) {
    sprintf(
      "%s is %s, so its unique variance is below 0: an improper (ultra-Heywood) solution.",
      subject, shown
    )
  } else if (h2 == 1) {
    sprintf("%s is %s, so its unique variance is 0: an improper (Heywood) solution.",
            subject, shown)
  } else {
    digits <- nchar(shown) - as.integer(regexpr(".", shown, fixed = TRUE))
    sprintf(
      "%s is %s, so its unique variance (%s) is at or near 0: an improper (Heywood) solution.",
      subject, shown, nomo_present_number(1 - h2, digits, bounded = TRUE)
    )
  }
}
