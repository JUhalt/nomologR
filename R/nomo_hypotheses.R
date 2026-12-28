# Theory-specified nomological expectations -----------------------------------

nomo_expectation_scalar <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x)) {
    stop(sprintf("`%s` must be one finite numeric value.", name), call. = FALSE)
  }
  as.numeric(x)
}


nomo_expectation_new <- function(prediction,
                                 lower,
                                 upper,
                                 lower_inclusive,
                                 upper_inclusive,
                                 scale,
                                 origin,
                                 magnitude_specified,
                                 confirmable) {
  structure(
    list(
      prediction = prediction,
      lower = lower,
      upper = upper,
      lower_inclusive = lower_inclusive,
      upper_inclusive = upper_inclusive,
      scale = scale,
      origin = origin,
      magnitude_specified = magnitude_specified,
      confirmable = confirmable
    ),
    class = c("nomo_expectation", "list")
  )
}


#' Specify directional or negligible theoretical expectations
#'
#' These helpers create machine-readable theoretical expectations for use with
#' [nomo_hypotheses()]. They describe what theory predicts before the empirical
#' network is evaluated.
#'
#' `positive()` and `negative()` can express direction alone or add a
#' researcher-specified magnitude boundary. `negligible()` deliberately
#' distinguishes an unquantified null-like expectation from a quantitative
#' smallest effect size of interest (SESOI) region.
#'
#' A bare `negligible()` expectation is **not confirmable as negligible** from a
#' non-significant p value. Supply `within = c(lower, upper)` when theory or the
#' study design provides a defensible negligible-effect region.
#'
#' @param min Optional finite lower bound. For `positive()` it must be greater
#'   than zero. For `negative()` it must be less than zero.
#' @param max Optional finite upper bound. For `positive()` it must be greater
#'   than zero. For `negative()` it must be less than zero.
#' @param within Optional length-two finite numeric vector defining the
#'   negligible-effect region. The interval must contain zero.
#' @param scale Scale on which the expectation is defined. Standardized
#'   coefficients are the default because magnitude expectations such as `.20`
#'   are otherwise not portable across arbitrary raw units. For an observed
#'   variable, `"unstandardized"` is its raw units. A latent variable has no
#'   raw units: its metric is set by the identification [nomo_network()] fits
#'   with. With the default `std.lv = TRUE`, an exogenous factor has variance
#'   1 and an endogenous factor has residual variance 1, so the same
#'   unstandardized bound can be met under `std.lv = TRUE` and missed under
#'   `std.lv = FALSE`, which scales each factor by its first indicator.
#' @param origin Whether the expectation was specified `a_priori` or added
#'   `post_hoc`. Post hoc expectations remain machine-readable but are never
#'   presented as confirmatory evidence: [nomo_network()] marks them
#'   "(post hoc)" wherever their concordance is printed or plotted, and its
#'   interpretation calls them exploratory.
#'
#' @return An object of class `nomo_expectation`, a list with these fields:
#'
#'   * `prediction`: `"positive"`, `"negative"`, or `"negligible"`.
#'   * `lower` and `upper`: the bounds of the predicted region. Without `min`,
#'     `positive()` has `lower` 0, and without `max`, `upper` `Inf`; without
#'     `max`, `negative()` has `upper` 0, and without `min`, `lower` `-Inf`. A
#'     `negligible()` without `within` has `NA` for both.
#'   * `lower_inclusive` and `upper_inclusive`: whether the region includes
#'     each bound: `TRUE` for a bound given in `min`, `max`, or `within`,
#'     `FALSE` for a bound of 0 or infinity filled in, and `NA` for a
#'     `negligible()` without `within`.
#'   * `scale` and `origin`, as given.
#'   * `magnitude_specified`: `TRUE` when `min`, `max`, or `within` was given.
#'   * `confirmable`: `FALSE` only for a `negligible()` without `within`,
#'     which data cannot confirm.
#'
#'   `print()` shows the prediction, its region in words, the scale, the
#'   origin, and whether the prediction can be confirmed. A bound prints with
#'   the decimals it was given, from two to four, and with its leading zero,
#'   because the relation is not known yet; the table of [nomo_hypotheses()]
#'   drops the zero for a standardized association, which cannot exceed 1.
#'   Expectations become a theory specification when [nomo_hypotheses()]
#'   names the relation each predicts.
#' @family theory-specified nomological network
#' @name nomo_expectations
#'
#' @examples
#' positive()
#' positive(min = .20)
#' negative(max = -.20)
#' negligible()
#' negligible(within = c(-.10, .10))
NULL


#' @rdname nomo_expectations
#' @export
positive <- function(min = NULL,
                     max = NULL,
                     scale = c("standardized", "unstandardized"),
                     origin = c("a_priori", "post_hoc")) {
  scale <- nomo_match_arg(scale)
  origin <- nomo_match_arg(origin)

  if (!is.null(min)) {
    min <- nomo_expectation_scalar(min, "min")
    if (min <= 0) {
      stop("`min` for `positive()` must be greater than zero.", call. = FALSE)
    }
  }

  if (!is.null(max)) {
    max <- nomo_expectation_scalar(max, "max")
    if (max <= 0) {
      stop("`max` for `positive()` must be greater than zero.", call. = FALSE)
    }
  }

  lower <- if (is.null(min)) 0 else min
  upper <- if (is.null(max)) Inf else max

  if (upper <= lower) {
    stop("For `positive()`, `max` must be greater than `min`.", call. = FALSE)
  }

  nomo_expectation_new(
    prediction = "positive",
    lower = lower,
    upper = upper,
    lower_inclusive = !is.null(min),
    upper_inclusive = !is.null(max),
    scale = scale,
    origin = origin,
    magnitude_specified = !is.null(min) || !is.null(max),
    confirmable = TRUE
  )
}


#' @rdname nomo_expectations
#' @export
negative <- function(max = NULL,
                     min = NULL,
                     scale = c("standardized", "unstandardized"),
                     origin = c("a_priori", "post_hoc")) {
  scale <- nomo_match_arg(scale)
  origin <- nomo_match_arg(origin)

  if (!is.null(max)) {
    max <- nomo_expectation_scalar(max, "max")
    if (max >= 0) {
      stop("`max` for `negative()` must be less than zero.", call. = FALSE)
    }
  }

  if (!is.null(min)) {
    min <- nomo_expectation_scalar(min, "min")
    if (min >= 0) {
      stop("`min` for `negative()` must be less than zero.", call. = FALSE)
    }
  }

  lower <- if (is.null(min)) -Inf else min
  upper <- if (is.null(max)) 0 else max

  if (upper <= lower) {
    stop("For `negative()`, `max` must be greater than `min`.", call. = FALSE)
  }

  nomo_expectation_new(
    prediction = "negative",
    lower = lower,
    upper = upper,
    lower_inclusive = !is.null(min),
    upper_inclusive = !is.null(max),
    scale = scale,
    origin = origin,
    magnitude_specified = !is.null(min) || !is.null(max),
    confirmable = TRUE
  )
}


#' @rdname nomo_expectations
#' @export
negligible <- function(within = NULL,
                       scale = c("standardized", "unstandardized"),
                       origin = c("a_priori", "post_hoc")) {
  scale <- nomo_match_arg(scale)
  origin <- nomo_match_arg(origin)

  if (is.null(within)) {
    return(
      nomo_expectation_new(
        prediction = "negligible",
        lower = NA_real_,
        upper = NA_real_,
        lower_inclusive = NA,
        upper_inclusive = NA,
        scale = scale,
        origin = origin,
        magnitude_specified = FALSE,
        confirmable = FALSE
      )
    )
  }

  if (!is.numeric(within) || length(within) != 2L ||
      anyNA(within) || any(!is.finite(within))) {
    stop("`within` must be two finite numeric bounds.", call. = FALSE)
  }

  within <- as.numeric(within)
  if (within[[1L]] >= within[[2L]]) {
    stop("`within` must be ordered from a lower to a higher bound.", call. = FALSE)
  }
  if (within[[1L]] > 0 || within[[2L]] < 0) {
    stop("A negligible-effect region must include zero.", call. = FALSE)
  }

  nomo_expectation_new(
    prediction = "negligible",
    lower = within[[1L]],
    upper = within[[2L]],
    lower_inclusive = TRUE,
    upper_inclusive = TRUE,
    scale = scale,
    origin = origin,
    magnitude_specified = TRUE,
    confirmable = TRUE
  )
}


nomo_parse_relation <- function(label) {
  if (!is.character(label) || length(label) != 1L || is.na(label) ||
      !nzchar(trimws(label))) {
    stop("Each hypothesis name must be one non-empty relation.", call. = FALSE)
  }

  label <- trimws(label)

  if (grepl("<->", label, fixed = TRUE)) {
    pieces <- strsplit(label, "<->", fixed = TRUE)[[1L]]
    operator <- "<->"
    relation_type <- "association"
  } else if (grepl("->", label, fixed = TRUE)) {
    pieces <- strsplit(label, "->", fixed = TRUE)[[1L]]
    operator <- "->"
    relation_type <- "directed"
  } else {
    stop(
      sprintf(
        "Hypothesis `%s` must use `->` for a directed path or `<->` for an association.",
        label
      ),
      call. = FALSE
    )
  }

  pieces <- trimws(pieces)
  if (length(pieces) != 2L || any(!nzchar(pieces))) {
    stop(
      sprintf("Hypothesis `%s` must contain exactly two non-empty nodes.", label),
      call. = FALSE
    )
  }

  if (identical(pieces[[1L]], pieces[[2L]])) {
    stop("A nomological relation must connect two different nodes.", call. = FALSE)
  }

  canonical <- if (identical(operator, "<->")) {
    paste(sort(pieces), collapse = "<->")
  } else {
    paste(pieces, collapse = "->")
  }

  list(
    source = pieces[[1L]],
    target = pieces[[2L]],
    operator = operator,
    relation_type = relation_type,
    canonical = canonical
  )
}


nomo_expectation_region_label <- function(expectation) {
  if (identical(expectation$prediction, "negligible") &&
      !isTRUE(expectation$magnitude_specified)) {
    return("negligible region not specified")
  }

  left <- if (isTRUE(expectation$lower_inclusive)) "[" else "("
  right <- if (isTRUE(expectation$upper_inclusive)) "]" else ")"

  lower <- if (is.infinite(expectation$lower) && expectation$lower < 0) {
    "-Inf"
  } else {
    format(expectation$lower, trim = TRUE, digits = 4)
  }

  upper <- if (is.infinite(expectation$upper) && expectation$upper > 0) {
    "+Inf"
  } else {
    format(expectation$upper, trim = TRUE, digits = 4)
  }

  paste0(left, lower, ", ", upper, right)
}


# One expectation before it is attached to a relation: the prediction, its
# region in words, the scale, the origin, and whether it can be confirmed. The
# relation is not known yet, so a bound keeps its leading zero, as a path's
# does in the hypothesis table; that table drops it only for a standardized
# association, which cannot exceed 1 (#145, helppages-10). A region's bounds
# print with the decimals the researcher gave them, from two to four, so
# `digits`, which every print method takes, has no statistic to change.
#' @export
print.nomo_expectation <- function(x, digits = NULL, ...) {
  if (!is.null(digits)) {
    message(
      "`digits` changes nothing here: a region's bounds print with the ",
      "decimals they were given, from two to four."
    )
  }
  shown <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  nomo_present_header("nomo_expectation", c(
    positive = "Positive relation", negative = "Negative relation",
    negligible = "Negligible relation"
  )[[x$prediction]])
  nomo_present_facts(c(
    paste0("Region: ", nomo_network_region_text(shown, "estimate")),
    paste0("Scale: ", x$scale),
    paste0("Origin: ", nomo_present_origin(x$origin)),
    paste0("Confirmable: ", if (isTRUE(x$confirmable)) "yes" else "no")
  ))
  if (!isTRUE(x$confirmable)) {
    nomo_present_text(
      "A negligible() prediction without a region cannot be confirmed merely ",
      "because p > .05; give `within` to make it confirmable."
    )
  }
  nomo_present_pointer(
    "nomo_hypotheses(\"A -> B\" = x)",
    "a relation with this prediction"
  )
  invisible(x)
}


#' Specify a priori expectations for a nomological network
#'
#' `nomo_hypotheses()` converts named theoretical predictions into a
#' machine-readable object that can later be evaluated by [nomo_network()].
#' Relations use `A -> B` for directed structural paths and `A <-> B` for
#' associations/covariances.
#'
#' The function records theory; it does not inspect data, fit a model, or infer
#' predictions from statistical significance.
#'
#' A pair of variables carries a directed path or an association, not both.
#' Hypotheses that give the same two variables both are refused, because the
#' two cannot be estimated side by side. Directed paths in both directions are
#' accepted here, because whether a reciprocal pair is identified depends on
#' the model. [nomo_network()] evaluates both when `model` itself writes the
#' two paths, as a model of reciprocal effects identified by instruments does,
#' and stops rather than add one of them.
#'
#' @param ... Named expectations (see [nomo_expectations]), each created by
#'   [positive()], [negative()],
#'   or [negligible()]. Names must specify relations using `->` or `<->`.
#'
#' @return A `nomo_hypotheses` object whose `hypotheses` field is one row per
#'   hypothesis: its relation, prediction, theoretical region, scale, and
#'   origin. `n` is the number of hypotheses.
#'
#'   `print()` shows the relations with each predicted region in words, their
#'   scale, and their origin. `summary()` adds the counts by origin, how many
#'   predictions can be confirmed as specified, and what each prediction
#'   claims.
#'
#' @references
#' Cronbach, L. J., & Meehl, P. E. (1955). Construct validity in psychological
#' tests. *Psychological Bulletin, 52*(4), 281-302. \doi{10.1037/h0040957}
#'
#' Lakens, D., Scheel, A. M., & Isager, P. M. (2018). Equivalence testing for
#' psychological research: A tutorial. *Advances in Methods and Practices in
#' Psychological Science, 1*(2), 259-269. \doi{10.1177/2515245918770963}
#'
#' Nosek, B. A., Ebersole, C. R., DeHaven, A. C., & Mellor, D. T. (2018). The
#' preregistration revolution. *Proceedings of the National Academy of
#' Sciences, 115*(11), 2600-2606. \doi{10.1073/pnas.1708274114}
#'
#' Schuirmann, D. J. (1987). A comparison of the two one-sided tests procedure
#' and the power approach for assessing the equivalence of average
#' bioavailability. *Journal of Pharmacokinetics and Biopharmaceutics, 15*(6),
#' 657-680. \doi{10.1007/BF01068419}
#'
#' @seealso [nomo_network()] to evaluate the hypotheses.
#' @family theory-specified nomological network
#' @export
#'
#' @examples
#' h <- nomo_hypotheses(
#'   "GSE -> Spirituality" = positive(),
#'   "GSE -> Religiosity" = negligible(within = c(-.10, .10)),
#'   "Religiosity <-> Spirituality" = positive(min = .20)
#' )
#' h
nomo_hypotheses <- function(...) {
  dots <- list(...)

  if (!length(dots)) {
    stop("Supply at least one named theoretical expectation.", call. = FALSE)
  }

  labels <- names(dots)
  if (is.null(labels) || anyNA(labels) || any(!nzchar(trimws(labels)))) {
    stop(
      "Every expectation supplied to `nomo_hypotheses()` must be named with its relation.",
      call. = FALSE
    )
  }

  labels <- trimws(labels)
  if (anyDuplicated(labels)) {
    stop("Hypothesis relation names must be unique.", call. = FALSE)
  }

  bad <- !vapply(dots, inherits, logical(1), what = "nomo_expectation")
  if (any(bad)) {
    stop(
      "Every hypothesis value must be created by `positive()`, `negative()`, or `negligible()`.",
      call. = FALSE
    )
  }

  parsed <- lapply(labels, nomo_parse_relation)
  canonical <- vapply(parsed, `[[`, character(1), "canonical")

  if (anyDuplicated(canonical)) {
    stop(
      paste0(
        "The same logical relation was specified more than once. ",
        "For associations, `A <-> B` and `B <-> A` are the same relation."
      ),
      call. = FALSE
    )
  }

  # A pair of variables carries a directed path or an association, not both.
  # Directed paths in both directions are not refused here: whether a
  # reciprocal pair is identified depends on the model, which only
  # nomo_network() sees. It evaluates a pair the model writes and refuses to
  # add one.
  pairs <- vapply(
    parsed,
    function(p) paste(sort(c(p$source, p$target)), collapse = "<->"),
    character(1)
  )
  association <- vapply(parsed, `[[`, character(1), "relation_type") ==
    "association"
  clash <- which(!association & pairs %in% pairs[association])
  if (length(clash)) {
    partner <- which(association & pairs == pairs[[clash[[1L]]]])
    both <- sort(c(clash[[1L]], partner[[1L]]))
    stop(
      sprintf(
        paste(
          "Hypotheses `%s` and `%s` give the same two variables both a",
          "directed path and an association. A pair of variables can carry one",
          "or the other; keep the relation the theory predicts."
        ),
        labels[[both[[1L]]]],
        labels[[both[[2L]]]]
      ),
      call. = FALSE
    )
  }

  rows <- lapply(seq_along(dots), function(i) {
    e <- dots[[i]]
    p <- parsed[[i]]

    tibble::tibble(
      id = paste0("H", i),
      relation = labels[[i]],
      source = p$source,
      target = p$target,
      operator = p$operator,
      relation_type = p$relation_type,
      prediction = e$prediction,
      lower = e$lower,
      upper = e$upper,
      lower_inclusive = e$lower_inclusive,
      upper_inclusive = e$upper_inclusive,
      region = nomo_expectation_region_label(e),
      scale = e$scale,
      origin = e$origin,
      magnitude_specified = isTRUE(e$magnitude_specified),
      confirmable = isTRUE(e$confirmable)
    )
  })

  table <- dplyr::bind_rows(rows)

  out <- list(
    call = match.call(),
    hypotheses = table,
    n = nrow(table)
  )
  class(out) <- c("nomo_hypotheses", "list")
  out
}


# The scale of the relations in one sentence: "Every relation is on the
# standardized scale.", or which relations are on which scale.
nomo_hypotheses_scale_note <- function(h) {
  scales <- unique(h$scale)
  if (length(scales) == 1L) return(sprintf("Every relation is on the %s scale.", scales))
  paste0(paste(vapply(scales, function(s) {
    ids <- h$id[h$scale == s]
    sprintf("%s %s %s", nomo_present_or(ids, "and"),
            nomo_present_noun(length(ids), "is", "are"), s)
  }, character(1)), collapse = "; "), ".")
}


# The hypothesis table as print() and summary() show it, with each region in
# words and its bounds as given (">= 0.20", "[-.15, .15]"). When every relation
# is on one scale, the scale is stated once rather than repeated in each row.
nomo_hypotheses_present_table <- function(hypotheses) {
  show <- as.data.frame(hypotheses, stringsAsFactors = FALSE)
  show$origin_shown <- nomo_present_origin(show$origin, cell = TRUE)
  show$region_shown <- nomo_network_region_text(
    show, nomo_network_kind(show$scale, show$relation_type)
  )
  # The scale is stated beneath the table, where no console width hides it.
  nomo_present_table(
    show,
    c("ID" = "id", "Relation" = "relation", "Prediction" = "prediction",
      "Region" = "region_shown", "Origin" = "origin_shown"),
    more = "nomo_table(x)",
    keep = c(nomo_present_keep, "Prediction", "Region")
  )
  notes <- c(
    nomo_hypotheses_scale_note(show),
    if (any(!show$confirmable)) {
      paste(
        "A region that is \"not specified\" belongs to a negligible() prediction",
        "without a smallest effect size of interest (SESOI), which cannot be",
        "confirmed merely because p > .05."
      )
    }
  )
  nomo_present_text(paste(notes, collapse = " "), indent = 2L)
}


#' @rdname printing
#' @export
print.nomo_hypotheses <- function(x, digits = NULL, ...) {
  nomo_present_local_digits(digits)
  nomo_present_header("nomo_hypotheses", "Theory-specified relations")
  nomo_present_facts(c(
    sprintf("Relations: %d", x$n),
    sprintf("A priori: %d", sum(x$hypotheses$origin == "a_priori")),
    sprintf("Post hoc: %d", sum(x$hypotheses$origin == "post_hoc"))
  ))
  cat("\n")
  nomo_hypotheses_present_table(x$hypotheses)

  cat("\n")
  nomo_present_text(
    "The relations record theory; only nomo_network() evaluates them against ",
    "data."
  )
  nomo_present_pointer(
    c("nomo_table(x)", "nomo_network(model, data, x)"),
    c("every column", "the evidence")
  )

  invisible(x)
}


#' @export
summary.nomo_hypotheses <- function(object, ...) {
  out <- list(
    n = object$n,
    a_priori = sum(object$hypotheses$origin == "a_priori"),
    post_hoc = sum(object$hypotheses$origin == "post_hoc"),
    quantitatively_confirmable = sum(object$hypotheses$confirmable),
    hypotheses = object$hypotheses
  )
  class(out) <- c("summary_nomo_hypotheses", "list")
  out
}


#' @rdname printing
#' @export
print.summary_nomo_hypotheses <- function(x, digits = NULL, ...) {
  nomo_present_local_digits(digits)
  nomo_present_header("nomo_hypotheses", "Theory-specified relations", summary = TRUE)
  nomo_present_facts(c(
    sprintf("Relations: %d", x$n),
    sprintf("A priori: %d", x$a_priori),
    sprintf("Post hoc: %d", x$post_hoc)
  ))
  nomo_present_facts(sprintf(
    "Confirmable as specified: %d of %d", x$quantitatively_confirmable, x$n
  ))
  cat("\n")
  nomo_hypotheses_present_table(x$hypotheses)

  h <- x$hypotheses
  nomo_present_section("What each prediction claims")
  nomo_present_bullets(sprintf(
    "%s %s: %s%s", h$id, h$relation,
    c(positive = "a positive relation", negative = "a negative relation",
      negligible = "a negligible relation")[h$prediction],
    ifelse(h$magnitude_specified,
           paste0(" (region: ", nomo_network_region_text(
             h, nomo_network_kind(h$scale, h$relation_type)
           ), ")."),
           ifelse(h$prediction == "negligible",
                  " with no region, so it cannot be confirmed.",
                  " of any size."))
  ))
  nomo_present_pointer("nomo_table(x)", "every column")
  invisible(x)
}
