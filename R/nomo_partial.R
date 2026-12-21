# Researcher-specified partial invariance --------------------------------------

#' Specify researcher-controlled partial-invariance releases
#'
#' `nomo_partial()` records equality constraints that the researcher has decided
#' to release at a specific invariance level. It does not inspect modification
#' indices, search for a better-fitting model, or choose releases automatically.
#'
#' Releases are written using ordinary lavaan parameter syntax accepted by the
#' `group.partial` argument of `semTools::measEq.syntax()`, for example
#' `"F =~ x2"`, `"x3 ~ 1"`, or `"u2 | t1"`.
#'
#' A release first requested at one level is carried forward to later,
#' more-restrictive levels so that a loading freed at the metric level does not
#' silently become constrained again at the scalar level.
#'
#' [nomo_invariance()] and [nomo_invariance_longitudinal()] check each release
#' against the model when they fit it. A release must name a loading,
#' intercept, threshold, or residual variance of an indicator in the model,
#' and must free it in the generated model; otherwise it is an error. It
#' applies from the level that first holds its parameter type equal: declared
#' earlier, it is moved to that level, and the decision log says so; declared
#' later, it is an error, because the two models would not be nested.
#'
#' @param level Character vector naming the first invariance level at which each
#'   release should apply. Supported labels are `thresholds`, `metric`, `scalar`,
#'   `strong`, and `strict`; the applicable subset depends on the indicator
#'   category structure. It should be the level that first holds the released
#'   parameter's type equal, such as `metric` for a loading.
#' @param syntax Character vector of lavaan parameter expressions to exclude from
#'   the corresponding equality constraints, naming the factors and indicators
#'   as the model does.
#' @param rationale Character vector documenting why each release was chosen.
#'   A single rationale may be recycled across multiple releases.
#'
#' @return A `nomo_partial` object whose `releases` field is one row per
#'   release: its identifier, level, syntax, and rationale. `n` is the number
#'   of releases. `print()` lists each release with its level and rationale,
#'   and `as.data.frame()` returns `releases` as a data frame.
#'
#' @references
#' Byrne, B. M., Shavelson, R. J., & Muthén, B. (1989). Testing for the
#' equivalence of factor covariance and mean structures: The issue of partial
#' measurement invariance. *Psychological Bulletin, 105*(3), 456-466.
#' \doi{10.1037/0033-2909.105.3.456}
#'
#' Putnick, D. L., & Bornstein, M. H. (2016). Measurement invariance
#' conventions and reporting: The state of the art and future directions for
#' psychological research. *Developmental Review, 41*, 71-90.
#' \doi{10.1016/j.dr.2016.06.004}
#'
#' @family measurement invariance
#' @export
#'
#' @examples
#' partial <- nomo_partial(
#'   level = c("metric", "scalar"),
#'   syntax = c("F =~ x2", "x3 ~ 1"),
#'   rationale = c(
#'     "Loading difference was theoretically anticipated.",
#'     "Intercept difference was prespecified from prior evidence."
#'   )
#' )
#' partial
nomo_partial <- function(level, syntax, rationale) {
  if (!is.character(level) || !length(level) || anyNA(level)) {
    stop("`level` must be a non-empty character vector.", call. = FALSE)
  }
  if (!is.character(syntax) || !length(syntax) || anyNA(syntax)) {
    stop("`syntax` must be a non-empty character vector.", call. = FALSE)
  }
  if (!is.character(rationale) || !length(rationale) || anyNA(rationale)) {
    stop("`rationale` must be a non-empty character vector.", call. = FALSE)
  }

  level <- tolower(trimws(level))
  syntax <- trimws(syntax)
  rationale <- trimws(rationale)

  if (any(!nzchar(level)) || any(!nzchar(syntax)) || any(!nzchar(rationale))) {
    stop("`level`, `syntax`, and `rationale` may not contain blank values.", call. = FALSE)
  }

  allowed <- c("thresholds", "metric", "scalar", "strong", "strict")
  bad <- setdiff(unique(level), allowed)
  if (length(bad)) {
    stop(
      sprintf(
        "Unknown partial-invariance level(s): %s.",
        paste(bad, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  n <- max(length(level), length(syntax))
  if (!length(level) %in% c(1L, n) || !length(syntax) %in% c(1L, n)) {
    stop("`level` and `syntax` must have length 1 or a common length.", call. = FALSE)
  }
  if (!length(rationale) %in% c(1L, n)) {
    stop("`rationale` must have length 1 or match the number of releases.", call. = FALSE)
  }

  level <- rep(level, length.out = n)
  syntax <- rep(syntax, length.out = n)
  rationale <- rep(rationale, length.out = n)

  releases <- tibble::tibble(
    release_id = paste0("P", seq_len(n)),
    level = level,
    syntax = syntax,
    rationale = rationale
  )

  key <- paste(releases$level, releases$syntax, sep = "::")
  if (anyDuplicated(key)) {
    stop("The same partial-invariance release was specified more than once.", call. = FALSE)
  }

  out <- list(
    call = match.call(),
    releases = releases,
    n = nrow(releases)
  )
  class(out) <- c("nomo_partial", "list")
  out
}


#' @rdname printing
#' @export
print.nomo_partial <- function(x, digits = NULL, ...) {
  nomo_present_digits_unused(digits, "a `nomo_partial` prints parameter releases, not statistics.")
  nomo_present_header("nomo_partial", "Partial invariance releases")
  nomo_present_facts(sprintf("Releases: %d (researcher specified)", x$n))
  nomo_present_section("Releases")
  nomo_partial_present_releases(x$releases)
  cat("\n")
  nomo_present_text(
    "No release was selected automatically by nomologR. Each applies from the ",
    "level that first holds its parameter equal."
  )
  nomo_present_pointer(
    "nomo_invariance(..., partial = x)",
    "the models fitted with these releases"
  )
  invisible(x)
}


# The releases are the object's one table. Base R's method for a list would
# evaluate the stored call again, and again for the object that returns,
# until "node stack overflow" (#145); R/nomo_as_data_frame.R has the rest.
#' @export
as.data.frame.nomo_partial <- function(x, row.names = NULL, optional = FALSE, ...) {
  as.data.frame(x$releases, row.names = row.names, optional = optional, ...)
}


# One bullet per release, "P1 (scalar): ag3 ~ 1. Rationale.", with the release
# kept on one line. The invariance summary lists them the same way.
nomo_partial_present_releases <- function(releases) {
  nomo_present_bullets(sprintf(
    "%s (%s): %s. %s", releases$release_id, releases$level,
    gsub(" ", nomo_present_nbsp, releases$syntax, fixed = TRUE), releases$rationale
  ))
}
