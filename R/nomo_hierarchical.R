# Hierarchical measurement evidence: bifactor and higher-order models ----------

#' Evaluate general-factor strength in bifactor and higher-order models
#'
#' `nomo_hierarchical()` answers the question behind many published scales that
#' report both a total score and subscale scores: how much of each score
#' reflects a general factor, and how much reliable variance does each subscale
#' carry beyond it? It evaluates a fitted bifactor or higher-order CFA and
#' reports omega total, omega hierarchical, explained common variance (ECV),
#' the percentage of uncontaminated correlations (PUC), and subscale omega and
#' omega hierarchical subscale, each with its estimand stated.
#'
#' @details
#' **Structure.** The structure is read from the fitted model, so syntax written
#' by hand works as well as syntax from [nomo_model()]:
#'
#' * *Higher-order:* one second-order factor measured by first-order factors,
#'   each measured by its own items. The first-order factors' disturbances are
#'   the group sources. Their loadings are the Schmid-Leiman decomposition of
#'   the higher-order solution, which is exact for a confirmatory model.
#' * *Bifactor:* one general factor measured by every item, plus group factors
#'   measured by disjoint subsets of items. Items may load on the general factor
#'   alone.
#'
#' The general and group sources must be orthogonal, because variance can be
#' attributed to a source only when sources do not covary. A model that allows
#' them to correlate is refused with an explanation.
#'
#' **Estimands.** Every omega is the proportion of the variance of a
#' unit-weighted composite that a set of sources explains. With continuous
#' indicators the composite is the observed sum score. With ordered indicators
#' the indices describe the *latent-response* composite, an upper bound on the
#' reliability of the observed ordinal sum score; the observed ordinal-scale
#' version is not provided. They are computed on the latent responses'
#' correlation scale, so they are the same whether the model was fitted with
#' lavaan's delta or theta parameterization. ECV and PUC describe the item set
#' and do not depend on the denominator.
#'
#' **No verdicts.** The indices are reported with plain-language
#' interpretation, but no value is treated as a pass/fail threshold. Reise
#' (2012) notes that no benchmark value of ECV establishes when a general factor
#' is strong enough, and that when PUC is very high, even modest ECV can yield
#' relatively unbiased estimates from a unidimensional model.
#'
#' **Choosing a structure.** A bifactor model will usually fit at least as well
#' as a correlated-factors or higher-order model of the same items, including
#' when it is not the model that generated the data (Reise, 2012), and a
#' higher-order model is a constrained version of the bifactor model (Yung,
#' Thissen, & McLeod, 1999). Bonifay, Lane, and Reise (2017) treat that
#' tendency to show superior goodness of fit as a particular concern, and note
#' that the superior performance "may be a symptom of overfitting", capturing
#' unwanted noise as well as real trends. Murray and Johnson (2013) compared
#' these two structures directly and found the comparison itself biased: unless
#' there was essentially no unmodeled complexity, their simulation favored the
#' bifactor model even when a higher-order model generated the data, and they
#' concluded that the choice "should not rely on which is better fitting".
#' Compare the alternatives with
#' [nomo_compare()] and choose on substantive grounds, not on fit alone.
#' `nomo_hierarchical()` does not choose.
#'
#' **Factor scores: two indices that answer different questions.** The
#' `factors` table reports, for the general factor and each group factor,
#' factor determinacy and construct replicability.
#'
#' *Factor determinacy* (Beauducel, 2011; Rodriguez, Reise, & Haviland, 2016)
#' is the correlation between a factor and its estimated factor score. It is
#' computed from the whole model-reproduced correlation matrix, so a group
#' factor's score estimate can use the other items to partial out the general
#' factor. `determinacy_r2` is its square, the proportion of variance in factor
#' scores explained by the factor, and `min_competing_r` is the minimum possible
#' correlation between two equally valid sets of factor scores, twice the
#' squared determinacy minus one. A negative value there means two researchers
#' scoring the same data could rank people in opposite orders and both be
#' consistent with the model.
#'
#' *Construct replicability* H (Hancock & Mueller, 2001) is the proportion of
#' variance in a factor explainable by its own indicators when optimally
#' weighted. It uses only that factor's loadings and treats the remainder of
#' each item as uncorrelated residual.
#'
#' When the data are unidimensional, H equals `determinacy_r2`, the squared
#' determinacy. The two can differ under a bifactor model, where an item's
#' residual with respect to one factor contains the other factors and is
#' correlated across items. Rodriguez et al. (2016) state this and decline to
#' prefer either, so both are reported.
#' Determinacy is always computed from the model-reproduced matrix, whatever
#' `obs.var` is set to, because that is what the formula is defined on.
#'
#' Gorsuch (1983, p. 260) judged factor score estimates that correlate about
#' .80 with their factors adequate for most scientific purposes. Grice (2001)
#' gives above .90 where the scores are to serve as substitutes for the
#' factors, Rodriguez et al. (2016) give above .70 as a reference for the
#' minimum correlation between competing score sets, and Hancock and Mueller
#' (2001) proposed .70 as a standard for H. Grice (2001) and Rodriguez et al.
#' (2016) attribute the .90 and the .70 to Gorsuch (1983), but his text gives
#' only the .80 (p. 260), so each value is credited to the work that states it.
#' These are reported as their authors' references where a value falls below
#' them, as with fixed fit-index cutoffs elsewhere in the package, and are
#' never applied as rules.
#'
#' **Improper solutions.** A negative variance estimate, a residual variance or
#' the variance of a general or group source (in a higher-order model, a
#' first-order factor's disturbance), makes the solution improper. The
#' indices that depend on a negative source variance are `NA`, and a concern
#' note says which variance is negative.
#'
#' @param fit A `nomo_cfa` object or fitted `lavaan` model containing a
#'   bifactor or higher-order measurement model. Single-group, single-level
#'   models only.
#' @param general Optional name of the general (bifactor) or second-order
#'   (higher-order) factor. If `NULL`, it is identified from the model and the
#'   call is refused if that is ambiguous.
#' @param obs.var Logical. `TRUE` (default, matching [nomo_reliability()]) uses
#'   observed covariances in each omega's denominator; `FALSE` uses
#'   model-implied covariances, which reproduces the formulas in Rodriguez,
#'   Reise, and Haviland (2016).
#' @param guidance Guidance settings from [nomo_defaults()].
#'   A list holding only the settings to change is completed from the defaults;
#'   a name that is not a setting is an error.
#'
#' @return A `nomo_hierarchical` object. The fields to read are:
#'
#'   * `structure`: `"bifactor"` or `"higher_order"`, as detected.
#'   * `general` and `groups`: the general (or second-order) factor, and each
#'     group factor with its items.
#'   * `estimand`: `"observed_composite"` with continuous indicators and
#'     `"latent_response"` with ordered ones (see **Estimands**).
#'   * `indices`: omega total, omega hierarchical, the share of omega total
#'     that is general, ECV, and PUC, each with its estimand and
#'     interpretation.
#'   * `subscales`: omega subscale and omega hierarchical subscale for each
#'     group factor.
#'   * `factors`: for the general factor and each group factor, factor
#'     determinacy, its square, the minimum correlation between competing sets
#'     of factor scores, and construct replicability H (see **Factor scores**).
#'   * `loadings`: each item's standardized general and group loadings,
#'     communality, and share of common variance that is general.
#'   * `notes`: each note's `topic`, `severity`, and full text (`note`), with
#'     a one-sentence version (`brief`); and `decision_log`.
#'
#'   Other fields record the call, the settings used, and the fitted model.
#'   They may change between releases and are not part of the stable interface
#'   (see `?nomologR`).
#'
#'   `print()` shows the cases the model analyzed, the indices for the total
#'   score and the item set, the subscale and factor-score tables, and one
#'   sentence for each flagged note; `summary()` adds each index's
#'   interpretation and every note in full.
#'
#' @references
#' Beauducel, A. (2011). Indeterminacy of factor score estimates in slightly
#' misspecified confirmatory factor models. *Journal of Modern Applied
#' Statistical Methods, 10*(2), 583-598.
#' \doi{10.22237/jmasm/1320120900}
#'
#' Bonifay, W., Lane, S. P., & Reise, S. P. (2017). Three concerns with applying
#' a bifactor model as a structure of psychopathology. *Clinical Psychological
#' Science, 5*(1), 184-186. \doi{10.1177/2167702616657069}
#'
#' Gorsuch, R. L. (1983). *Factor analysis* (2nd ed.). Lawrence Erlbaum.
#'
#' Grice, J. W. (2001). Computing and evaluating factor scores.
#' *Psychological Methods, 6*(4), 430-450.
#' \doi{10.1037/1082-989X.6.4.430}
#'
#' Hancock, G. R., & Mueller, R. O. (2001). Rethinking construct reliability
#' within latent variable systems. In R. Cudeck, S. du Toit, & D. Sörbom (Eds.),
#' *Structural equation modeling: Present and future* (pp. 195-216). Scientific
#' Software International.
#'
#' Holzinger, K. J., & Swineford, F. (1937). The bi-factor method.
#' *Psychometrika, 2*(1), 41-54. \doi{10.1007/BF02287965}
#'
#' Murray, A. L., & Johnson, W. (2013). The limitations of model fit in
#' comparing the bi-factor versus higher-order models of human cognitive
#' ability structure. *Intelligence, 41*(5), 407-422.
#' \doi{10.1016/j.intell.2013.06.004}
#'
#' Reise, S. P. (2012). The rediscovery of bifactor measurement models.
#' *Multivariate Behavioral Research, 47*(5), 667-696.
#' \doi{10.1080/00273171.2012.715555}
#'
#' Reise, S. P., Bonifay, W. E., & Haviland, M. G. (2013). Scoring and modeling
#' psychological measures in the presence of multidimensionality. *Journal of
#' Personality Assessment, 95*(2), 129-140.
#' \doi{10.1080/00223891.2012.725437}
#'
#' Rodriguez, A., Reise, S. P., & Haviland, M. G. (2016). Evaluating bifactor
#' models: Calculating and interpreting statistical indices. *Psychological
#' Methods, 21*(2), 137-150. \doi{10.1037/met0000045}
#'
#' Schmid, J., & Leiman, J. M. (1957). The development of hierarchical factor
#' solutions. *Psychometrika, 22*(1), 53-61. \doi{10.1007/BF02289209}
#'
#' Yung, Y.-F., Thissen, D., & McLeod, L. D. (1999). On the relationship
#' between the higher-order factor model and the hierarchical factor model.
#' *Psychometrika, 64*(2), 113-128. \doi{10.1007/BF02294531}
#'
#' @family reliability and construct-validity evidence
#' @export
#'
#' @examples
#' set.seed(2026)
#' n <- 500
#' g <- rnorm(n)
#' s <- matrix(rnorm(n * 3), n, 3)
#' dat <- as.data.frame(sapply(1:9, function(i) {
#'   .6 * g + .45 * s[, ceiling(i / 3)] + rnorm(n, sd = .65)
#' }))
#' names(dat) <- paste0("x", 1:9)
#'
#' factors <- list(
#'   A = c("x1", "x2", "x3"),
#'   B = c("x4", "x5", "x6"),
#'   C = c("x7", "x8", "x9")
#' )
#'
#' bf <- nomo_cfa(nomo_model(factors, structure = "bifactor"), data = dat)
#' h <- nomo_hierarchical(bf)
#' h
#' nomo_table(h, "subscales")
nomo_hierarchical <- function(fit,
                              general = NULL,
                              obs.var = TRUE,
                              guidance = nomo_defaults()) {
  if (!is.logical(obs.var) || length(obs.var) != 1L || is.na(obs.var)) {
    stop("`obs.var` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(general) &&
      (!is.character(general) || length(general) != 1L || is.na(general) ||
         !nzchar(general))) {
    stop("`general` must be NULL or a single factor name.", call. = FALSE)
  }
  if (!is.list(guidance)) {
    stop("`guidance` must be a list from `nomo_defaults()`.", call. = FALSE)
  }
  nomo_defaults_check_safeguards(guidance)
  guidance <- nomo_guidance_complete(guidance)

  input <- nomo_hierarchical_input(fit)
  structure <- nomo_hierarchical_structure(input, general)
  matrices <- nomo_hierarchical_matrices(input$fit, structure, obs.var)
  computed <- nomo_hierarchical_compute(matrices, structure)

  notes <- nomo_hierarchical_notes(input, structure, matrices, computed, obs.var)

  out <- list(
    call = match.call(),
    source = input$source,
    structure = structure$type,
    general = structure$general,
    groups = structure$groups,
    items = structure$items,
    ordered = input$ordered,
    obs.var = obs.var,
    estimand = if (length(input$ordered)) "latent_response" else "observed_composite",
    indices = computed$indices,
    subscales = computed$subscales,
    loadings = computed$loadings,
    factors = computed$factors,
    notes = notes,
    decision_log = nomo_hierarchical_decision_log(structure, notes, computed),
    fit = input$fit,
    guidance = guidance
  )
  class(out) <- c("nomo_hierarchical", "list")
  out
}


# Input validation -------------------------------------------------------------

nomo_hierarchical_input <- function(x) {
  source <- "lavaan"
  if (inherits(x, "nomo_cfa")) {
    x <- x$fit
    source <- "nomo_cfa"
  }

  is_lavaan <- inherits(x, "lavaan") ||
    tryCatch(methods::is(x, "lavaan"), error = function(e) FALSE)
  if (!is_lavaan) {
    stop("`fit` must be a `nomo_cfa` object or fitted `lavaan` model.", call. = FALSE)
  }

  if (!isTRUE(tryCatch(lavaan::lavInspect(x, "converged"), error = function(e) FALSE))) {
    stop(
      "`fit` did not converge. Hierarchical indices are not computed from a nonconverged model.",
      call. = FALSE
    )
  }

  ngroups <- tryCatch(lavaan::lavInspect(x, "ngroups"), error = function(e) 1L)
  nlevels <- tryCatch(lavaan::lavInspect(x, "nlevels"), error = function(e) 1L)
  if (!identical(as.integer(ngroups), 1L) || !identical(as.integer(nlevels), 1L)) {
    stop(
      "`nomo_hierarchical()` supports single-group, single-level models only.",
      call. = FALSE
    )
  }

  pe <- lavaan::parameterEstimates(x)
  lv <- as.character(lavaan::lavNames(x, type = "lv"))
  ov <- as.character(lavaan::lavNames(x, type = "ov"))

  structural <- pe$op == "~" & pe$lhs %in% lv & pe$rhs %in% lv
  if (any(structural)) {
    stop(
      paste(
        "`fit` contains latent regressions. `nomo_hierarchical()` evaluates",
        "measurement models; fit the bifactor or higher-order model on its own."
      ),
      call. = FALSE
    )
  }

  # What lavaan fitted as ordered, including columns stored as ordered factors
  # that `ordered` did not name (#145).
  ordered <- unique(as.character(lavaan::lavNames(x, type = "ov.ord")))

  list(fit = x, source = source, pe = pe, lv = lv, ov = ov, ordered = ordered)
}


# Structure detection ----------------------------------------------------------

nomo_hierarchical_structure <- function(input, general = NULL) {
  pe <- input$pe
  lv <- input$lv
  ov <- input$ov
  loadings <- pe[pe$op == "=~", c("lhs", "rhs"), drop = FALSE]

  second_order <- unique(loadings$lhs[loadings$rhs %in% lv])

  if (length(second_order)) {
    return(nomo_hierarchical_structure_higher(loadings, lv, ov, second_order, general))
  }
  nomo_hierarchical_structure_bifactor(loadings, lv, ov, general)
}


nomo_hierarchical_structure_higher <- function(loadings, lv, ov, second_order, general) {
  if (length(second_order) > 1L) {
    stop(
      "`fit` has more than one second-order factor (",
      paste(second_order, collapse = ", "),
      "). `nomo_hierarchical()` supports a single second-order factor.",
      call. = FALSE
    )
  }
  if (!is.null(general) && !identical(general, second_order)) {
    stop(
      "`general` = '", general, "' is not the second-order factor; the model's ",
      "second-order factor is '", second_order, "'.",
      call. = FALSE
    )
  }
  general <- second_order

  if (any(loadings$lhs == general & loadings$rhs %in% ov)) {
    stop(
      "The second-order factor '", general, "' also loads directly on items. ",
      "Mixed higher-order and bifactor structures are not supported.",
      call. = FALSE
    )
  }

  first_order <- loadings$rhs[loadings$lhs == general]
  others <- setdiff(lv, c(general, first_order))
  if (length(others)) {
    stop(
      "Every first-order factor must load on '", general, "'; ",
      paste(others, collapse = ", "), " does not.",
      call. = FALSE
    )
  }

  groups <- lapply(first_order, function(f) {
    loadings$rhs[loadings$lhs == f & loadings$rhs %in% ov]
  })
  names(groups) <- first_order

  items <- unlist(groups, use.names = FALSE)
  if (anyDuplicated(items)) {
    stop(
      "An item loads on more than one first-order factor (",
      paste(unique(items[duplicated(items)]), collapse = ", "),
      "). Cross-loadings are not supported in a higher-order model here.",
      call. = FALSE
    )
  }

  list(
    type = "higher_order",
    general = general,
    groups = groups,
    items = ov[ov %in% items]
  )
}


nomo_hierarchical_structure_bifactor <- function(loadings, lv, ov, general) {
  item_loadings <- loadings[loadings$rhs %in% ov, , drop = FALSE]
  items <- ov[ov %in% item_loadings$rhs]

  covers_all <- vapply(lv, function(f) {
    all(items %in% item_loadings$rhs[item_loadings$lhs == f])
  }, logical(1))

  if (!is.null(general)) {
    if (!general %in% lv) {
      stop("`general` = '", general, "' is not a factor in `fit`.", call. = FALSE)
    }
    if (!covers_all[[general]]) {
      stop(
        "'", general, "' does not load on every item, so it is not a general ",
        "factor of a bifactor model.",
        call. = FALSE
      )
    }
  } else {
    candidates <- lv[covers_all]
    if (!length(candidates)) {
      stop(
        paste(
          "`fit` is neither a higher-order model (no factor is measured by",
          "other factors) nor a bifactor model (no factor loads on every item).",
          "For correlated first-order factors use `nomo_reliability()`."
        ),
        call. = FALSE
      )
    }
    if (length(candidates) > 1L) {
      stop(
        "More than one factor loads on every item (",
        paste(candidates, collapse = ", "),
        "). Name the general factor with `general`.",
        call. = FALSE
      )
    }
    general <- candidates
  }

  group_names <- setdiff(lv, general)
  if (!length(group_names)) {
    stop(
      paste(
        "`fit` has a single factor and no group factors, so there is no",
        "hierarchical structure to evaluate. Use `nomo_reliability()`."
      ),
      call. = FALSE
    )
  }

  groups <- lapply(group_names, function(f) {
    ov[ov %in% item_loadings$rhs[item_loadings$lhs == f]]
  })
  names(groups) <- group_names

  in_groups <- unlist(groups, use.names = FALSE)
  if (anyDuplicated(in_groups)) {
    stop(
      "An item loads on more than one group factor (",
      paste(unique(in_groups[duplicated(in_groups)]), collapse = ", "),
      "). Each item may belong to at most one group factor.",
      call. = FALSE
    )
  }

  list(type = "bifactor", general = general, groups = groups, items = items)
}


# Matrices ---------------------------------------------------------------------

# Writes the model in reduced form so both structures are handled by one
# engine. With A = (I - B)^-1, the loading of item i on source j is
# (Lambda A)[i, j], and when the sources are orthogonal the variance that
# source j contributes to a unit-weighted composite w is psi_jj * (w' Lambda A_j)^2.
# For a higher-order model the sources are the second-order factor and the
# first-order disturbances, which is the Schmid-Leiman decomposition.
nomo_hierarchical_matrices <- function(fit, structure, obs.var) {
  est <- lavaan::lavInspect(fit, "est")
  lambda <- est$lambda
  psi <- est$psi
  beta <- est$beta
  latent <- colnames(lambda)

  A <- if (is.null(beta)) diag(length(latent)) else solve(diag(length(latent)) - beta)
  dimnames(A) <- list(latent, latent)
  source_loadings <- lambda %*% A

  sources <- c(structure$general, names(structure$groups))
  source_psi <- psi[sources, sources, drop = FALSE]
  off <- source_psi
  diag(off) <- 0
  if (any(abs(off) > 1e-8)) {
    stop(
      paste(
        "The general and group sources are not orthogonal in `fit`. Variance",
        "can be attributed to a source only when sources do not covary. Fix",
        "the covariances among the general and group factors to zero",
        "(`nomo_model(structure = \"bifactor\")` does this) and refit."
      ),
      call. = FALSE
    )
  }

  implied <- as.matrix(lavaan::lavInspect(fit, "implied")$cov)
  denominator_cov <- if (isTRUE(obs.var)) {
    as.matrix(lavaan::lavInspect(fit, "sampstat")$cov)
  } else {
    implied
  }

  theta <- est$theta

  # The loadings must be on the scale of the covariances they are divided by.
  # For ordered indicators the implied and sample matrices are correlations of
  # the latent responses, while under parameterization = "theta" the loadings
  # are on a scale whose residual variances are fixed. Rescaling each item by
  # the ratio of its implied variance to the variance its loadings reproduce
  # puts both on one scale; the ratio is one for continuous indicators and for
  # the delta parameterization (#145).
  items <- rownames(source_loadings)
  reproduced <- diag(source_loadings %*% psi %*% t(source_loadings) + theta)
  ratio <- diag(implied)[items] / reproduced
  ratio[!is.finite(ratio) | ratio <= 0] <- 1
  source_loadings <- source_loadings * sqrt(ratio)
  theta <- theta * tcrossprod(sqrt(ratio))

  list(
    source_loadings = source_loadings,
    psi = psi,
    implied = implied,
    denominator_cov = denominator_cov,
    theta = theta,
    sources = sources
  )
}


# Computation ------------------------------------------------------------------

nomo_hierarchical_compute <- function(matrices, structure) {
  items <- structure$items
  general <- structure$general
  groups <- structure$groups
  LA <- matrices$source_loadings
  psi <- matrices$psi
  S <- matrices$denominator_cov

  # A negative source variance (a Heywood case, common for a first-order
  # disturbance in a higher-order model) has no square root and attributes
  # negative variance to its source. What depends on it is NA, and the notes
  # flag the improper solution (#145).
  usable <- diag(psi) >= 0
  root <- function(source) if (usable[[source]]) sqrt(psi[source, source]) else NA_real_
  contribution <- function(weight_items, source) {
    w <- as.numeric(rownames(LA) %in% weight_items)
    if (!usable[[source]]) return(NA_real_)
    psi[source, source] * sum(w * LA[, source])^2
  }
  denominator <- function(weight_items) sum(S[weight_items, weight_items])

  total_denominator <- denominator(items)
  general_total <- contribution(items, general)
  common_total <- general_total + sum(vapply(
    names(groups), function(k) contribution(items, k), numeric(1)
  ))

  omega_total <- common_total / total_denominator
  omega_h <- general_total / total_denominator

  sd_items <- sqrt(diag(matrices$implied)[items])
  general_std <- LA[items, general] * root(general) / sd_items
  group_of <- vapply(items, function(i) {
    k <- names(groups)[vapply(groups, function(g) i %in% g, logical(1))]
    if (length(k)) k else NA_character_
  }, character(1))
  group_std <- vapply(items, function(i) {
    k <- group_of[[i]]
    if (is.na(k)) return(0)
    LA[i, k] * root(k) / sd_items[[i]]
  }, numeric(1))

  ecv <- sum(general_std^2) / sum(general_std^2 + group_std^2)

  n <- length(items)
  within_pairs <- sum(vapply(groups, function(g) choose(length(g), 2), numeric(1)))
  puc <- 1 - within_pairs / choose(n, 2)

  subscales <- tibble::tibble(
    subscale = names(groups),
    n_items = as.integer(lengths(groups)),
    omega_subscale = vapply(names(groups), function(k) {
      (contribution(groups[[k]], general) + contribution(groups[[k]], k)) /
        denominator(groups[[k]])
    }, numeric(1), USE.NAMES = FALSE),
    omega_hierarchical_subscale = vapply(names(groups), function(k) {
      contribution(groups[[k]], k) / denominator(groups[[k]])
    }, numeric(1), USE.NAMES = FALSE),
    items = unname(vapply(groups, paste, character(1), collapse = ", "))
  )
  subscales$omega_hs_relative <- subscales$omega_hierarchical_subscale /
    subscales$omega_subscale
  subscales <- subscales[, c(
    "subscale", "n_items", "omega_subscale", "omega_hierarchical_subscale",
    "omega_hs_relative", "items"
  )]

  loadings <- tibble::tibble(
    item = items,
    subscale = unname(group_of),
    general_loading = unname(general_std),
    group_loading = unname(group_std),
    communality = unname(general_std^2 + group_std^2),
    item_ecv = unname(general_std^2 / (general_std^2 + group_std^2))
  )

  indices <- tibble::tibble(
    index = c(
      "omega_total", "omega_hierarchical", "omega_hierarchical_relative",
      "ecv", "puc"
    ),
    estimate = c(omega_total, omega_h, omega_h / omega_total, ecv, puc),
    estimand = c(
      "Proportion of total-score variance explained by all common sources",
      "Proportion of total-score variance explained by the general factor",
      "Share of the total score's reliable variance that is general",
      "Share of common item variance explained by the general factor",
      "Share of item correlations influenced only by the general factor"
    )
  )
  indices$interpretation <- nomo_hierarchical_interpretation(indices, structure)

  factors <- nomo_hierarchical_factor_scores(
    matrices = matrices,
    structure = structure,
    items = items,
    general_std = general_std,
    group_std = group_std,
    group_of = group_of
  )

  list(
    indices = indices, subscales = subscales, loadings = loadings,
    factors = factors
  )
}


# Factor determinacy and construct replicability -------------------------------
#
# Both describe how well a factor is recovered, and they are not the same
# quantity under a bifactor model. Factor determinacy (Beauducel, 2011,
# Equation 4; Rodriguez, Reise, & Haviland, 2016, Equation 8) is the correlation
# between a factor and its estimated factor score, computed from the whole
# model-reproduced correlation matrix, so estimating a group factor can use the
# other items to partial out the general factor. Construct replicability
# (Hancock & Mueller, 2001; Rodriguez et al., 2016, Equation 9) uses only that
# factor's own loadings and treats 1 - lambda^2 as uncorrelated residual, which
# is true for a unidimensional construct and not for a factor in a bifactor
# model. The two are identical when the data are unidimensional and can differ
# otherwise, which Rodriguez et al. state in their footnote 8 without advancing
# either one over the other. Both are therefore reported.
#
# Determinacy is computed from the model-reproduced matrix whatever `obs.var`
# is, because that is what Beauducel's formula is defined on.
nomo_hierarchical_factor_scores <- function(matrices,
                                            structure,
                                            items,
                                            general_std,
                                            group_std,
                                            group_of) {
  general <- structure$general
  groups <- structure$groups
  sources <- c(general, names(groups))

  lambda <- matrix(
    0,
    nrow = length(items), ncol = length(sources),
    dimnames = list(items, sources)
  )
  lambda[, general] <- general_std
  for (k in names(groups)) {
    in_k <- !is.na(group_of) & group_of == k
    lambda[in_k, k] <- group_std[in_k]
  }

  implied <- matrices$implied[items, items, drop = FALSE]
  scale <- sqrt(diag(implied))
  reproduced <- implied / tcrossprod(scale)

  inverse <- tryCatch(solve(reproduced), error = function(e) NULL)

  determinacy <- rep(NA_real_, length(sources))
  names(determinacy) <- sources
  if (!is.null(inverse)) {
    quadratic <- diag(t(lambda) %*% inverse %*% lambda)
    quadratic[quadratic < 0] <- NA_real_
    determinacy <- sqrt(pmin(quadratic, 1))
  }

  # A loading that is NA, from a negative source variance, leaves H undefined.
  replicability <- vapply(sources, function(k) {
    l <- lambda[, k]
    l <- l[is.na(l) | l != 0]
    if (!length(l) || anyNA(l) || any(abs(l) >= 1)) return(NA_real_)
    1 / (1 + 1 / sum(l^2 / (1 - l^2)))
  }, numeric(1))

  tibble::tibble(
    factor = sources,
    role = c("general", rep("group", length(groups))),
    n_items = as.integer(c(
      length(items),
      vapply(groups, length, integer(1), USE.NAMES = FALSE)
    )),
    factor_determinacy = unname(determinacy),
    determinacy_r2 = unname(determinacy^2),
    min_competing_r = unname(2 * determinacy^2 - 1),
    construct_replicability = unname(replicability)
  )
}


nomo_hierarchical_interpretation <- function(indices, structure) {
  value <- function(name) indices$estimate[indices$index == name]
  general_label <- if (identical(structure$type, "higher_order")) {
    sprintf("the second-order factor (%s)", structure$general)
  } else {
    sprintf("the general factor (%s)", structure$general)
  }
  capitalize <- function(x) paste0(toupper(substr(x, 1L, 1L)), substring(x, 2L))
  # Shares print as proportions do (#144).
  share <- function(name) nomo_present_stat(value(name), "proportion")

  text <- c(
    sprintf(
      "Common sources explain %s of the variance of the unit-weighted total score.",
      share("omega_total")
    ),
    sprintf(
      "%s explains %s of the variance of the unit-weighted total score.",
      capitalize(general_label),
      share("omega_hierarchical")
    ),
    sprintf(
      "Of the total score's reliable variance, %s reflects %s and the rest reflects group factors.",
      share("omega_hierarchical_relative"),
      general_label
    ),
    sprintf(
      paste(
        "%s explains %s of the common variance across items. Higher values",
        "indicate a stronger general factor relative to the group factors; no",
        "benchmark value establishes that the items are unidimensional."
      ),
      capitalize(general_label),
      share("ecv")
    ),
    sprintf(
      paste(
        "Of the item correlations, %s are influenced only by the general factor.",
        "When this share is very high, even a modest ECV can yield relatively",
        "unbiased estimates from a unidimensional model."
      ),
      share("puc")
    )
  )
  # An index that rests on a negative variance is not computed.
  missing <- !is.finite(indices$estimate)
  text[missing] <- paste(
    "Not computed: a variance estimate this index depends on is negative,",
    "so the solution is improper."
  )
  text
}


# Notes and decision log -------------------------------------------------------

nomo_hierarchical_notes <- function(input, structure, matrices, computed, obs.var) {
  # Each note has its full text, which summary() and the decision log give,
  # and one sentence for print() (#145).
  notes <- tibble::tibble(
    topic = character(),
    severity = character(),
    note = character(),
    brief = character()
  )
  add <- function(notes, topic, severity, note, brief = note) {
    tibble::add_row(notes, topic = topic, severity = severity, note = note, brief = brief)
  }

  k <- length(structure$groups)

  if (identical(structure$type, "higher_order")) {
    notes <- add(notes, "structure", "info", sprintf(
      paste(
        "Higher-order model: %s explains the correlations among %d first-order",
        "factors (%s). Group sources are the first-order disturbances, so the",
        "loadings are the Schmid-Leiman decomposition of this solution."
      ),
      structure$general, k, paste(names(structure$groups), collapse = ", ")
    ))
    if (k == 3L) {
      notes <- add(notes, "identification", "review", paste(
        "With three first-order factors the second-order part is just",
        "identified. This model fits exactly as well as the correlated-factors",
        "model, so fit cannot distinguish them."
      ), brief = paste(
        "With three first-order factors the second-order part is just",
        "identified, so fit cannot distinguish it from the correlated-factors model."
      ))
    }
  } else {
    only_general <- setdiff(structure$items, unlist(structure$groups, use.names = FALSE))
    notes <- add(notes, "structure", "info", sprintf(
      paste(
        "Bifactor model: %s is measured by all %d items, with %s",
        "(%s).%s"
      ),
      structure$general, length(structure$items), nomo_present_count(k, "group factor"),
      paste(names(structure$groups), collapse = ", "),
      if (length(only_general)) {
        sprintf(
          " %s %s %s on the general factor only.",
          nomo_present_noun(length(only_general), "Item", "Items"),
          paste(only_general, collapse = ", "),
          nomo_present_noun(length(only_general), "loads", "load")
        )
      } else {
        ""
      }
    ))
    if (k == 2L) {
      notes <- add(notes, "identification", "review", paste(
        "With only two group factors, a bifactor model can be empirically",
        "under-identified or unstable. Check lavaan's warnings and standard",
        "errors before interpreting the group factors."
      ), brief = paste(
        "With only two group factors, the bifactor model can be empirically",
        "under-identified or unstable."
      ))
    }
  }

  # A caution that holds for every bifactor and higher-order model, whatever
  # the data show, so it is information rather than a flag (#145).
  notes <- add(notes, "model_choice", "info", brief = paste(
    "Fit alone does not choose between a bifactor and a higher-order model;",
    "see the summary or ?nomo_hierarchical."
  ), note = paste(
    "A bifactor model will usually fit at least as well as correlated-factors",
    "or higher-order models of the same items, even when it did not generate",
    "the data (Reise, 2012), and a higher-order model is a constrained version",
    "of it (Yung, Thissen, & McLeod, 1999). Bonifay, Lane, and Reise (2017)",
    "call the bifactor model's tendency to show superior goodness of fit in",
    "model comparison studies a particular concern, and say that superior fit",
    "may be a symptom of overfitting: modeling not only the trends in the data",
    "but also unwanted noise. Murray and Johnson (2013) compared these two",
    "structures directly and found the comparison biased in favor of the",
    "bifactor model: unless there was essentially no unmodeled complexity,",
    "their simulation favored the bifactor model even when a higher-order",
    "model generated the data. They concluded that which model to adopt",
    "should not rely on which is better fitting. Compare the alternatives with",
    "nomo_compare() and choose on substantive grounds, not on fit alone."
  ))

  notes <- nomo_hierarchical_factor_score_notes(notes, add, computed$factors)

  if (length(input$ordered)) {
    notes <- add(notes, "estimand", "info", paste(
      "Indicators are ordered, so each omega describes the latent-response",
      "composite: an upper bound on the reliability of the observed ordinal sum",
      "score, which is not provided here."
    ))
  } else {
    notes <- add(notes, "estimand", "info", sprintf(
      "Each omega describes a unit-weighted observed composite, with %s covariances in the denominator.",
      if (isTRUE(obs.var)) "observed" else "model-implied"
    ))
  }

  # A loading is NA when its source variance is negative.
  mixed <- vapply(names(structure$groups), function(g) {
    l <- computed$loadings$group_loading[computed$loadings$subscale %in% g]
    any(l > 0, na.rm = TRUE) && any(l < 0, na.rm = TRUE)
  }, logical(1))
  if (any(mixed)) {
    shown <- names(mixed)[mixed]
    notes <- add(notes, "group_loadings", "review", paste0(
      nomo_present_noun(length(shown), "Group factor ", "Group factors "),
      paste(shown, collapse = ", "),
      nomo_present_noun(length(shown), " has", " have"),
      " loadings of mixed sign, so what the group factor represents ",
      "after the general factor is removed is unclear. Inspect the item ",
      "content before interpreting its subscale score."
    ), brief = paste0(
      nomo_present_noun(length(shown), "Group factor ", "Group factors "),
      paste(shown, collapse = ", "),
      nomo_present_noun(length(shown), " has", " have"),
      " loadings of mixed sign, so what ",
      nomo_present_noun(length(shown), "it represents", "they represent"),
      " beyond the general factor is unclear."
    ))
  }

  theta <- matrices$theta
  negative <- rownames(theta)[diag(theta) < 0]
  if (length(negative)) {
    notes <- add(notes, "improper_solution", "concern", paste0(
      "Negative residual variance for ", paste(negative, collapse = ", "),
      ". The solution is improper and the indices should not be interpreted ",
      "until the cause is understood."
    ), brief = paste0(
      "Negative residual variance for ", paste(negative, collapse = ", "),
      ": the solution is improper."
    ))
  }

  # A negative variance of the general or a group source, such as a
  # first-order disturbance in a higher-order model (#145).
  psi <- diag(matrices$psi)[matrices$sources]
  negative <- names(psi)[psi < 0]
  if (length(negative)) {
    what <- if (identical(structure$type, "higher_order")) {
      nomo_present_noun(length(negative), "disturbance variance", "disturbance variances")
    } else {
      nomo_present_noun(length(negative), "factor variance", "factor variances")
    }
    notes <- add(notes, "improper_solution", "concern", paste0(
      "Negative ", what, " for ", paste(negative, collapse = ", "),
      ". The solution is improper: the indices that depend on ",
      nomo_present_noun(length(negative), "this variance", "these variances"),
      " are not computed, and the others should not be interpreted until the ",
      "cause is understood."
    ), brief = paste0(
      "Negative ", what, " for ", paste(negative, collapse = ", "),
      ": the solution is improper, and the indices that depend on ",
      nomo_present_noun(length(negative), "it", "them"), " are not computed."
    ))
  }

  notes
}


# Determinacy and replicability describe different things, and a researcher
# reading them side by side will not know that unless told. Each threshold is
# credited to the work that states it and reported as context, never applied.
nomo_hierarchical_factor_score_notes <- function(notes, add, factors) {
  if (is.null(factors) || !nrow(factors)) return(notes)

  notes <- add(notes, "factor_scores", "info", paste(
    "Factor determinacy is the correlation between a factor and its estimated",
    "factor score (Beauducel, 2011; Rodriguez, Reise, & Haviland, 2016). It is",
    "computed from the whole model-reproduced correlation matrix, so a group",
    "factor's score can use the other items to partial out the general factor.",
    "Construct replicability H (Hancock & Mueller, 2001) uses only that",
    "factor's own loadings and treats the rest of each item as uncorrelated",
    "residual. When the data are unidimensional, H equals the squared",
    "determinacy (`determinacy_r2`); under a bifactor model the two can",
    "differ, which Rodriguez et al. note without preferring either. Read each",
    "as the question it answers."
  ), brief = paste(
    "Factor determinacy and construct replicability H answer different",
    "questions; the summary explains each."
  ))

  undetermined <- factors$factor[
    is.finite(factors$factor_determinacy) & factors$factor_determinacy <= 0.90
  ]
  if (length(undetermined)) {
    notes <- add(notes, "factor_scores", "review", paste0(
      "Factor determinacy is at or below .90 for ",
      paste(undetermined, collapse = ", "),
      ". Gorsuch (1983, p. 260) judged factor score estimates that correlate ",
      "about .80 with their factors adequate for most scientific purposes, and ",
      "Grice (2001) gives above .90 where the estimates are to serve as ",
      "substitutes for the factors. These are reported as context, not rules ",
      "applied here; the score may still be usable for some purposes."
    ), brief = paste0(
      "Factor determinacy is at or below .90 for ",
      paste(undetermined, collapse = ", "),
      "; Grice (2001) gives above .90 for factor score estimates that serve as ",
      "substitutes for the factors."
    ))
  }

  opposed <- factors$factor[
    is.finite(factors$min_competing_r) & factors$min_competing_r <= 0.70
  ]
  if (length(opposed)) {
    lowest <- paste(sprintf(
      "%s (%s)", opposed,
      nomo_present_stat(factors$min_competing_r[factors$factor %in% opposed], "r")
    ), collapse = ", ")
    notes <- add(notes, "factor_scores", "review", paste0(
      "Two equally valid sets of factor scores could correlate as low as ",
      lowest,
      ". Rodriguez et al. (2016) give above .70 as a reference for this ",
      "minimum. A negative value means two researchers scoring the same data ",
      "could rank people in opposite orders and both be consistent with the ",
      "model."
    ), brief = paste0(
      "Two equally valid sets of factor scores could correlate as low as ",
      lowest, ", below the .70 that Rodriguez et al. (2016) give as a reference."
    ))
  }

  unreplicable <- factors$factor[
    is.finite(factors$construct_replicability) &
      factors$construct_replicability < 0.70
  ]
  if (length(unreplicable)) {
    notes <- add(notes, "factor_scores", "review", paste0(
      "Construct replicability H is below .70 for ",
      paste(unreplicable, collapse = ", "),
      ". Hancock and Mueller (2001) proposed .70 as a standard; a factor below ",
      "it is not well defined by its own indicators and is expected to change ",
      "across studies. Reported as their standard, not applied as a rule."
    ), brief = paste0(
      "Construct replicability H is below .70, the standard Hancock and ",
      "Mueller (2001) proposed, for ", paste(unreplicable, collapse = ", "), "."
    ))
  }

  if (anyNA(factors$factor_determinacy) || anyNA(factors$construct_replicability)) {
    notes <- add(notes, "factor_scores", "concern", paste(
      "Determinacy or replicability could not be computed for at least one",
      "factor. This happens when the model-reproduced correlation matrix is",
      "singular, when a source variance is negative, or when a standardized",
      "loading is at or beyond one; the last two are themselves improper",
      "solutions. The affected values are left missing (shown as --) rather",
      "than guessed."
    ), brief = "Determinacy or replicability could not be computed for at least one factor.")
  }

  notes
}


nomo_hierarchical_decision_log <- function(structure, notes, computed) {
  log <- nomo_log_new()

  for (i in seq_len(nrow(computed$indices))) {
    row <- computed$indices[i, ]
    log <- nomo_log_add(
      log,
      stage = "hierarchical",
      object = structure$general,
      metric = row$index,
      value = row$estimate,
      reference = "Descriptive index; no pass/fail threshold is applied",
      severity = "info",
      observation = row$interpretation
    )
  }

  for (i in seq_len(nrow(computed$subscales))) {
    row <- computed$subscales[i, ]
    log <- nomo_log_add(
      log,
      stage = "hierarchical",
      object = row$subscale,
      metric = "omega_hierarchical_subscale",
      value = row$omega_hierarchical_subscale,
      reference = "Descriptive index; no pass/fail threshold is applied",
      severity = "info",
      observation = if (is.finite(row$omega_hierarchical_subscale)) {
        sprintf(
          paste(
            "After removing the general factor, %s of the %s composite's",
            "variance is reliable variance specific to %s (omega subscale = %s)."
          ),
          nomo_present_stat(row$omega_hierarchical_subscale, "proportion"),
          row$subscale, row$subscale,
          nomo_present_stat(row$omega_subscale, "reliability")
        )
      } else {
        sprintf(
          "Omega hierarchical subscale for %s is not computed: its variance estimate is negative.",
          row$subscale
        )
      },
      recommendation = paste(
        "Report a subscale score only if the reliable variance it carries",
        "beyond the general factor supports its intended use."
      )
    )
  }

  for (i in seq_len(nrow(notes))) {
    log <- nomo_log_add(
      log,
      stage = "hierarchical",
      object = structure$general,
      metric = notes$topic[[i]],
      reference = "Model structure and estimand",
      severity = notes$severity[[i]],
      observation = notes$note[[i]]
    )
  }

  log
}
