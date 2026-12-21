#' Default guidance settings for nomologR
#'
#' The numerical values returned by this function are teaching/reference points,
#' not universal pass/fail criteria. They are intended to trigger inspection and
#' explanation in downstream `nomologR` functions.
#'
#' @param profile Guidance profile. `"teaching"`, the only profile, holds
#'   reference values commonly taught in measurement courses.
#'
#' @details
#' Each value is a commonly taught reference point from the literature cited in
#' the corresponding analysis function (for example, [nomo_efa()],
#' [nomo_cfa()], [nomo_reliability()], and [nomo_validity()]). Changing a
#' reference changes which evidence is flagged for review; it never deletes
#' items, respecifies models, or declares validity.
#'
#' Every function that takes `guidance` completes the list it is given from
#' `nomo_defaults()`, so a list can hold only the settings to change, such as
#' `guidance = list(efa_loading_reference = 0.60)`. `fit_reference` is
#' completed the same way: `list(fit_reference = list(cfi = 0.90))` keeps the
#' other three fit references. A name that is not a setting is an error, so a
#' misspelled setting stops the call instead of changing nothing. Starting from
#' `nomo_defaults()` and changing the settings you need, as the example does,
#' gives the same result.
#'
#' `long_string_min_items` is a count of items, not a reference value for a
#' statistic: [nomo_screen()] flags a case on long-string only when at least
#' that many items are screened, because half the length of a shorter item set
#' is a run that attentive respondents give often.
#'
#' `factor_cd_population`, `factor_cd_samples`, and `factor_cd_alpha` are the
#' simulation settings for the comparison-data criterion of [nomo_factors()]:
#' the size of each simulated population, the number of samples drawn per
#' candidate structure, and the significance level of the test that stops
#' adding factors. The defaults (5000 cases, 100 samples, .30) are smaller than
#' those of [EFAtools::efa_cd()] (10000 cases, 500 samples) to keep the run
#' short; raise them for a final analysis.
#'
#' `auto_delete` and `auto_respecify` are always `FALSE`. They record a design
#' rule rather than switch a feature: nomologR never deletes an item or
#' respecifies a model on its own. Every function that takes `guidance` stops
#' with an explanation when either is set to `TRUE`: [nomo_screen()],
#' [nomo_factors()], [nomo_efa()], [nomo_cfa()], [nomo_esem()],
#' [nomo_compare()], [nomo_split()], [nomo_reliability()], [nomo_validity()],
#' [nomo_hierarchical()], [nomo_scores()], [nomo_invariance()],
#' [nomo_invariance_longitudinal()], [nomo_network()], and [nomo_run()].
#'
#' @return A named list of guidance settings. Each is listed below with its
#'   default, its unit, and the function and flag it controls. Most settings
#'   change only which evidence is flagged. `factor_parallel_iterations`,
#'   `factor_parallel_quantile`, `factor_cd_population`, `factor_cd_samples`,
#'   and `factor_cd_alpha` change how [nomo_factors()] computes parallel
#'   analysis, NEST, Hull, and comparison data, and so the factor counts those
#'   criteria suggest. No setting changes an estimate of a fitted model.
#'
#'   \describe{
#'     \item{`profile`}{`"teaching"`, the name of the profile. No flag reads
#'       it.}
#'     \item{`item_total_reference`}{.30, a correlation. [nomo_screen()] flags
#'       an item for review when its corrected item-rest correlation is below
#'       it (metric `corrected_item_rest` in the decision log). A negative
#'       item-rest correlation is flagged whatever this value is.}
#'     \item{`response_concentration_reference`}{.80, a proportion of an
#'       item's observed responses. [nomo_screen()] flags an item for review
#'       when at least this share falls in one category (metric
#'       `response_concentration`, or `floor_concentration` or
#'       `ceiling_concentration` at an end of the scale).}
#'     \item{`nzv_frequency_ratio_reference`}{19, a ratio: the count of the
#'       most common response over the count of the second most common.
#'       [nomo_screen()] flags an item for near-zero variance (metric
#'       `near_zero_variance`) when its ratio is at or above this value and its
#'       `percent_unique` is at or below `nzv_percent_unique_reference`.}
#'     \item{`nzv_percent_unique_reference`}{10, a percentage from 0 to 100:
#'       distinct responses as a percentage of the observed responses, the
#'       scale of `percent_unique` in the item summary of [nomo_screen()].
#'       See `nzv_frequency_ratio_reference`.}
#'     \item{`long_string_min_items`}{20, a number of items. [nomo_screen()]
#'       with `effort = TRUE` flags a case on long-string only when at least
#'       this many items are screened; see Details.}
#'     \item{`factor_small_n_reference`}{100, a number of cases.
#'       [nomo_factors()] (metric `small_sample_prompt`) and [nomo_efa()]
#'       (metric `sample_size`) flag for review a smallest number of cases
#'       observed jointly on an item pair below it, and [nomo_split()] (metric
#'       `split_sample_size`) a calibration or validation sample below it.}
#'     \item{`factor_kmo_review_reference`}{.60, an overall KMO, from 0 to 1.
#'       [nomo_factors()] and [nomo_efa()] flag an overall KMO below it for
#'       review (metric `kmo`).}
#'     \item{`factor_kmo_concern_reference`}{.50, an overall KMO. Below it, the
#'       `kmo` row of [nomo_factors()] and [nomo_efa()] is a concern instead.}
#'     \item{`factor_parallel_iterations`}{100, a number of simulated data
#'       sets. It is the default `n_iter` of [nomo_factors()]: the null-data
#'       iterations of parallel analysis and the simulated data sets of NEST
#'       and Hull. It must be at least 10.}
#'     \item{`factor_parallel_quantile`}{.95, a quantile between 0 and 1. It
#'       is the default `quantile` of [nomo_factors()]: the quantile of the
#'       null eigenvalues an observed eigenvalue must exceed under the
#'       `"percentile"` and `"crawford"` rules. Hull uses the same quantile in
#'       the parallel analysis that sets the most factors it considers.}
#'     \item{`factor_cd_population`}{5000, a number of cases: the size of each
#'       population that comparison data (`criterion_set = "all"` in
#'       [nomo_factors()]) simulates. It is raised to the number of cases
#'       analyzed when that is larger.}
#'     \item{`factor_cd_samples`}{100, the number of samples comparison data
#'       draws from each simulated population.}
#'     \item{`factor_cd_alpha`}{.30, a significance level. Comparison data
#'       stops adding factors when one more factor does not improve the fit
#'       at this level.}
#'     \item{`efa_loading_reference`}{.40, an absolute pattern loading.
#'       [nomo_efa()] marks a primary loading below it as weak
#'       (`weak_primary`), and [nomo_esem()] flags a main loading below it for
#'       review.}
#'     \item{`efa_crossloading_reference`}{.30, an absolute pattern loading.
#'       [nomo_efa()] marks a secondary loading at or above it as a
#'       cross-loading (`cross_loading`), and [nomo_esem()] flags a
#'       cross-loading at or above it for review.}
#'     \item{`efa_communality_reference`}{.40, a communality, the proportion
#'       of an item's variance the factors explain. [nomo_efa()] marks a
#'       communality below it as low (`low_communality`). How the three marks
#'       set `attention` is stated in [nomo_efa()].}
#'     \item{`cfa_loading_reference`}{.50, an absolute standardized loading.
#'       [nomo_cfa()] and [nomo_validity()] mark a loading below it
#'       `"REVIEW"` in `standardized_loadings`, and [nomo_network()] flags a
#'       measurement loading below it for review in the `loadings` table of
#'       `measurement_context`.}
#'     \item{`fit_reference`}{A list of four fit-index references: `cfi` .95
#'       and `tli` .95, below which an index is flagged, and `rmsea` .06 and
#'       `srmr` .08, above which it is. [nomo_cfa()] marks such an index
#'       `"review"` in `fit_evidence`. [nomo_reliability()] then records that
#'       the model shows strain (`model_strain`). [nomo_network()] flags the
#'       indices beyond them for the fitted network and for its measurement
#'       model.}
#'     \item{`reliability_reference`}{.70, a reliability coefficient.
#'       [nomo_reliability()] flags an omega or alpha below it for review.}
#'     \item{`ave_reference`}{.50, an average variance extracted, a
#'       proportion. [nomo_validity()] flags an AVE below it for review.}
#'     \item{`htmt_reference`}{.85, a heterotrait-monotrait ratio.
#'       [nomo_validity()] flags for review an HTMT2 or HTMT above it, and a
#'       latent correlation whose interval limit farthest from zero, or whose
#'       estimate when there is no interval, is above it.}
#'     \item{`auto_delete`, `auto_respecify`}{`FALSE`. Neither can be `TRUE`;
#'       see Details.}
#'     \item{`interpretation`}{A sentence saying that the references prompt
#'       discussion and decide nothing. It is kept with the settings; no
#'       function reads it.}
#'   }
#' @family guided workflow and reporting
#' @export
#'
#' @examples
#' guidance <- nomo_defaults()
#' guidance$efa_loading_reference
#' guidance$fit_reference
#'
#' # A deliberately stricter loading reference flags more items for review.
#' stricter <- nomo_defaults()
#' stricter$efa_loading_reference <- 0.60
#' efa <- nomo_efa(nomo_demo_continuous, factors = 2, guidance = stricter)
#' efa$item_summary[, c("item", "primary_loading", "attention")]
nomo_defaults <- function(profile = "teaching") {
  profile <- nomo_match_arg(profile, choices = "teaching")

  list(
    profile = profile,
    item_total_reference = 0.30,
    response_concentration_reference = 0.80,
    nzv_frequency_ratio_reference = 19,
    nzv_percent_unique_reference = 10,
    long_string_min_items = 20L,
    factor_small_n_reference = 100L,
    factor_kmo_review_reference = 0.60,
    factor_kmo_concern_reference = 0.50,
    factor_parallel_iterations = 100L,
    factor_parallel_quantile = 0.95,
    factor_cd_population = 5000L,
    factor_cd_samples = 100L,
    factor_cd_alpha = 0.30,
    efa_loading_reference = 0.40,
    efa_crossloading_reference = 0.30,
    efa_communality_reference = 0.40,
    cfa_loading_reference = 0.50,
    fit_reference = list(
      cfi = 0.95,
      tli = 0.95,
      rmsea = 0.06,
      srmr = 0.08
    ),
    reliability_reference = 0.70,
    ave_reference = 0.50,
    htmt_reference = 0.85,
    auto_delete = FALSE,
    auto_respecify = FALSE,
    interpretation = paste(
      "Reference values trigger discussion; they do not automatically",
      "determine item retention, model respecification, or validity."
    )
  )
}


# `auto_delete` and `auto_respecify` are not switches: nomologR never deletes
# an item or respecifies a model. A guidance list that sets either to TRUE
# would otherwise be accepted and silently ignored (#145, defaults-dead-fields).
nomo_defaults_check_safeguards <- function(guidance) {
  set <- c("auto_delete", "auto_respecify")[c(
    isTRUE(guidance$auto_delete), isTRUE(guidance$auto_respecify)
  )]
  if (length(set)) {
    stop(
      sprintf(
        paste(
          "%s cannot be `TRUE`: nomologR never deletes an item or respecifies",
          "a model on its own. Flags in the results mark what to review."
        ),
        nomo_present_or(sprintf("`guidance$%s`", set))
      ),
      call. = FALSE
    )
  }
  invisible(guidance)
}


# A guidance list completed from nomo_defaults() (helppages-1). Every function
# that takes `guidance` calls this first, so a list holding only the settings
# to change gets the defaults for the rest, and no function runs without a
# reference and so drops the flags that depend on it. `fit_reference` is
# completed the same way. A complete list is returned as given, so it gives
# the results it gave before. A name that is not a setting is refused: a
# misspelled setting would otherwise change nothing. A value that is not a list
# is returned as given, for the caller's own check to refuse.
nomo_guidance_complete <- function(guidance) {
  if (!is.list(guidance)) return(guidance)
  defaults <- nomo_defaults()
  guidance <- nomo_guidance_fill(
    guidance, defaults, "`guidance`", c("setting", "settings"),
    "The settings are the names of `nomo_defaults()`."
  )
  if (is.list(guidance$fit_reference)) {
    guidance$fit_reference <- nomo_guidance_fill(
      guidance$fit_reference, defaults$fit_reference, "`guidance$fit_reference`",
      c("index", "indices"), "The indices are cfi, tli, rmsea, and srmr."
    )
  }
  guidance
}


# `given` with every entry of `defaults` it lacks or holds as NULL, in the
# order of `defaults`; `given` itself when it lacks none.
nomo_guidance_fill <- function(given, defaults, label, nouns, known) {
  given_names <- names(given)
  if (length(given) && (is.null(given_names) || any(!nzchar(given_names)))) {
    stop(sprintf("Every entry of %s must be named, as in `nomo_defaults()`.", label),
         call. = FALSE)
  }
  unknown <- setdiff(given_names, names(defaults))
  if (length(unknown)) {
    stop(
      sprintf("%s has %s: %s. %s", label,
              nomo_present_noun(length(unknown), paste("an unknown", nouns[[1L]]),
                                paste("unknown", nouns[[2L]])),
              paste(unknown, collapse = ", "), known),
      call. = FALSE
    )
  }
  empty <- vapply(given, is.null, logical(1))
  if (!any(empty) && all(names(defaults) %in% given_names)) return(given)
  out <- defaults
  out[given_names[!empty]] <- given[!empty]
  out
}
