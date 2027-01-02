# Convergent and discriminant validity evidence -------------------------------

#' Convergent and discriminant construct-validity evidence
#'
#' `nomo_validity()` summarizes several complementary forms of measurement
#' evidence from a fitted first-order CFA. Convergent evidence includes
#' standardized loadings and average variance extracted (AVE). Discriminant
#' evidence includes latent-factor correlations and, where appropriate, HTMT2
#' as the primary heterotrait-monotrait summary, with the original HTMT available
#' as a sensitivity/teaching comparison.
#'
#' The function deliberately avoids a binary declaration that a construct is
#' "valid" or "invalid". Numerical references trigger inspection and
#' explanation. HTMT-family results are considered together with theory,
#' indicator content, CFA fit, and latent-factor overlap. The Fornell-Larcker
#' comparison is available only by explicit request and is labeled legacy/
#' supporting evidence because simulation work has shown that it can miss
#' discriminant-validity problems that HTMT detects.
#'
#' An indicator that loads on its factor with the opposite sign to the factor's
#' other indicators, as a reverse-keyed item does until it is recoded, is flagged for
#' review in `standardized_loadings` and recorded as a concern: AVE and HTMT do
#' not depend on the signs, but a unit-weighted score does. When most of a
#' factor's loadings are negative, the concern adds that the factor's
#' correlations with other factors change sign.
#'
#' @section Items never answered by the same person:
#' In a planned-missing design, two items can be on different forms, so that no
#' case has both. Nothing is then known of their correlation, but lavaan fills
#' in a value the data do not support: exactly 0 under pairwise deletion, and 0
#' or another arbitrary value under full information. With a 0, HTMT2 would be
#' 0 for two constructs the items belong to, which looks like clear separation,
#' and infinite when the items belong to the same construct. So **no HTMT2 or
#' HTMT is given** for a pair of constructs when two of their items, from either
#' construct or one from each, have no case in common. The pair's row stays,
#' with `NA` and the items by name, and its flag in `summary()` and
#' [nomo_table()] rests on the latent correlation. Listwise deletion uses
#' complete cases only, where this cannot happen.
#'
#' **Every other pair** is then computed from the items of its own two
#' constructs, in the estimate and in every resample. With all items at once,
#' the value lavaan fills in can change the other correlations too: under full
#' information and with strong loadings, the other pairs' HTMT2 and HTMT came
#' out too low. When every two items have cases in common, all items are used
#' at once, as [semTools::htmt()] does.
#'
#' The latent correlation is good evidence here when the CFA was fitted with
#' `missing = "fiml"`, which uses the items each case has. A CFA with pairwise
#' deletion takes the unknown correlation as 0 too, so its latent correlations
#' can be off. When no case has items of both constructs, the latent
#' correlation is unknown as well. It is then `NA` in `latent_correlations` and
#' left out of the other tables, whatever `htmt` is, and for a construct with
#' one item too. The output says when either is so. [nomo_cfa()] still lists
#' the value lavaan gives.
#'
#' @section Bootstrap intervals for HTMT2 and HTMT:
#' HTMT2 and HTMT are point estimates. With `ci = "bootstrap"`, each one also
#' gets a percentile interval: whole cases are resampled, and the correlations
#' and both ratios are computed again in every resample, for the same model and
#' with the same missing-data handling and ordered indicators as the estimate.
#' Cases are taken to be independent, so a model fitted with lavaan's `cluster`
#' argument gets no intervals, and `ci_status` says so.
#'
#' **The interval does not change a flag.** A pair is flagged when its estimate
#' is above `htmt_reference` in `guidance`, as it is without intervals. The
#' interval is shown beside it, and the pair's `interpretation`, `print()`, and
#' `summary()` say whether the interval's upper limit is below the reference.
#' An upper limit below it is stronger evidence that two constructs are
#' separate than an estimate below it, because it allows for sampling error. An
#' estimate below the reference whose upper limit is not is worth reporting as
#' such, although nothing flags it. (A latent correlation is read by its
#' interval, as Rönkkö and Cho, 2022, recommend.)
#'
#' **Henseler et al. (2015)** use such an interval as a test of whether HTMT is
#' below 1. They take a 90% interval, because the test has one side and a 5%
#' error rate, and adjust it for the number of pairs (Bonferroni). For *k*
#' pairs that is `ci_level = 1 - 0.10 / k`. Two things differ here: the limits
#' are percentiles of the resamples, where their simulation used a normal
#' approximation, and they are compared with the review reference, .85 by
#' default, which asks more of the data than a limit below 1. No adjustment is
#' made for the number of pairs.
#'
#' **Correlations near zero.** Both ratios use absolute correlations, so they
#' cannot fall below zero, and resampling raises the correlations that are near
#' it. Between two constructs that are almost unrelated this raises the ratio,
#' and the interval lies too high, which does not make the constructs look more
#' separate than they are. When a correlation *within* a construct is near zero
#' it lowers the ratio, and **the interval can lie too low**: its upper limit
#' can then be below the reference too often. Either way the interval may leave
#' out the estimate, which the `interpretation` points out. HTMT2 uses
#' geometric means, so a single correlation near zero pulls it towards 0
#' (between constructs) or makes it very large (within a construct), and its
#' interval can be wide for items with two categories.
#'
#' **Infinite values.** HTMT2 is infinite in a resample in which a correlation
#' within a construct is exactly zero, as happens with items of two categories,
#' and HTMT when all of a construct's correlations are. Such a value counts as
#' the largest there is. When there are enough of them to reach the upper
#' limit, `ci_upper` is `Inf`, and it is not below the reference.
#'
#' **Failed resamples.** A resample gives no value when, for example, an
#' indicator has no variance in it, or no case in it has both of two
#' indicators that an HTMT2 or HTMT in the results rests on. A pair of
#' constructs without a value, because it has items that were never observed
#' together in the data, has no interval either, and does not make resamples
#' fail. `ci_n_success` counts the resamples each interval rests on, and
#' `ci_status` says how many were left out and why. An interval is given only
#' when at least half of the resamples gave a value. The ones that fail are not
#' a random part of them, so once they are the majority, the rest no longer show
#' how the value varies from sample to sample.
#'
#' **Time.** The correlations take most of it, and full information and ordered
#' indicators can be slow. Measured as processor time on one computer that was
#' busy with other work, 1,000 resamples of nine items and 301 cases took about
#' 20 seconds for complete continuous items, 2 to 5 minutes under full
#' information with 5% of the values missing, and 5 to 7 minutes for ordered
#' items with five categories. With 18 items and 600 cases, the last two took 8
#' to 12 and 11 to 20 minutes. `ci_ncpus` shares the work among processes. In
#' this session, a progress bar counts the resamples;
#' `options(nomologR.progress = FALSE)` turns bars off, and **Progress bars** in
#' [nomologR-package] says when a bar is shown.
#'
#' @param fit A fitted [nomo_cfa()] object or fitted `lavaan` CFA model.
#' @param ave_obs_var Logical passed to [semTools::AVE()]. `TRUE` (default) uses
#'   observed variances in the denominator; `FALSE` uses model-implied
#'   variances. For ordinal indicators, `semTools` calculates AVE from the
#'   polychoric correlation structure in the model's unstandardized metric, so
#'   a fit with lavaan's theta parameterization gives a different AVE from the
#'   delta fit of the same model; the decision log then gives the mean squared
#'   standardized loading, which is the same under either.
#' @param htmt Which heterotrait-monotrait summaries to request: `"both"`
#'   (default), `"htmt2"`, `"htmt"`, or `"none"`. HTMT2 is prioritized
#'   because its geometric-mean formulation is designed for congeneric
#'   indicators; original HTMT assumes tau-equivalence.
#' @param htmt_missing Missing-data handling for the correlations behind HTMT
#'   and HTMT2, passed to [semTools::htmt()]. The default, `"default"`, follows
#'   the fitted model, so HTMT rests on the same cases as the CFA: `"fiml"`
#'   when the CFA used full-information maximum likelihood, `"pairwise"` when
#'   it used pairwise deletion, and `"listwise"` otherwise. Other supported
#'   values are `"listwise"`, `"pairwise"`, `"direct"`, `"ml"`, and `"fiml"`.
#'   Under all but `"listwise"`, a pair of constructs with two items that no
#'   case has both of gets no value, and the other pairs are computed from the
#'   items of their own two constructs; see **Items never answered by the same
#'   person**.
#'   The handling used and the number of cases appear in `htmt_status` and the
#'   decision log.
#' @param fornell_larcker Logical. If `TRUE`, also produce a legacy
#'   Fornell-Larcker matrix and pairwise comparison where available. It is not
#'   used as the primary discriminant-validity criterion.
#' @param guidance Guidance settings from [nomo_defaults()].
#'   A list holding only the settings to change is completed from the defaults;
#'   a name that is not a setting is an error. The AVE and HTMT references are
#'   review prompts rather than universal pass/fail cutoffs.
#' @param ci Character. `"none"` (default) returns HTMT2 and HTMT as point
#'   estimates. `"bootstrap"` adds a percentile confidence interval to each; see
#'   **Bootstrap intervals for HTMT2 and HTMT**.
#' @param ci_level Confidence level for the bootstrap intervals. Default is
#'   `0.95`. The intervals of the latent correlations are `lavaan`'s and stay at
#'   95%.
#' @param ci_boot Number of bootstrap resamples when `ci = "bootstrap"`, a whole
#'   number of at least 20. Default is `1000`.
#' @param ci_seed Optional integer seed for reproducible bootstrap intervals.
#'   The session's random-number state is restored afterwards.
#' @param ci_ncpus Number of worker processes for the bootstrap. The default,
#'   `1`, runs serially. The resamples are drawn before the work is shared out,
#'   so the intervals are the same on any number of workers. More workers are
#'   not always faster, because each one must start and load its packages.
#'   Workers must be able to load lavaan and semTools from the library.
#'
#' @return A `nomo_validity` object. The fields to read are:
#'
#'   * `ave`: average variance extracted per construct, as convergent
#'     evidence. AVE is not defined for a factor with a cross-loaded
#'     indicator; its row has an `NA` estimate and the attention
#'     `"unavailable"`.
#'   * `latent_correlations`: construct correlations with intervals, and their
#'     `reference` and `attention`. A correlation is flagged for review when it
#'     could exceed the HTMT-family reference: the upper limit of its interval
#'     (Rönkkö & Cho, 2022), or the estimate when there is no interval, is
#'     above it. A correlation beyond 1 in absolute value is a concern. One
#'     between two constructs that no case has items of both of is `NA`. A
#'     correlation the model fixes, such as the zero correlations of a
#'     bifactor model or `A ~~ 0*B`, is listed at its fixed value. It is a
#'     constraint, not an estimate, and so no evidence that two constructs are
#'     separate: `print()`, `summary()`, `plot()`, [nomo_table()], and
#'     [nomo_apa_table()] leave it out, and the summary names the pair as
#'     fixed.
#'   * `htmt2` and `htmt`: heterotrait-monotrait ratios per pair. An estimate
#'     is `NA` for a pair with items that were never answered by the same
#'     person, `Inf` when a correlation within a construct is exactly zero (for
#'     HTMT, when all of them are), and `NaN`, undefined, when one between the
#'     two constructs is zero as well. A correlation below 1e-12 in absolute
#'     value counts as zero.
#'   * `discriminant`: each pair's separation evidence with its reference and
#'     interpretation. An infinite or undefined value is a concern, and a pair
#'     without one is for review, because its evidence has to come from
#'     elsewhere. When `ci = "bootstrap"` gave intervals, this table, `htmt2`,
#'     and `htmt` end with the columns `ci_lower`, `ci_upper`, and
#'     `ci_n_success`, the number of resamples that gave a value. `ci_upper`
#'     can be `Inf`, as **Bootstrap intervals for HTMT2 and HTMT** explains.
#'   * `htmt_status`: which HTMT variants were computed, and why any was not.
#'     For a computed variant, `missing` is the missing-data handling used and
#'     `n` the number of cases: the complete cases under listwise deletion, the
#'     smallest pairwise count behind a value that is given under pairwise
#'     deletion, and every case with an indicator observed otherwise. A variant
#'     is not available when every pair has items that were never answered by
#'     the same person. HTMT is not defined with one construct or for a
#'     construct with one indicator, which has no within-construct
#'     correlations; such pairs are left out, and the decision log records it
#'     as information rather than as missing evidence.
#'   * `ci_status`: how the bootstrap intervals were made, one row with the
#'     columns of the `ci_status` of [nomo_reliability()]. `available` is `TRUE`
#'     when every HTMT-family value has an interval, and `reason` says why one
#'     has none, which pairs have no value to give one for, and what happened
#'     in resamples that failed, gave an infinite value, or gave a warning.
#'     Where HTMT itself is not computed, as with several groups, one
#'     construct, or `htmt = "none"`, there is no interval either, and `reason`
#'     says why.
#'   * `fornell_larcker_pairs`: the historical comparison, when requested.
#'   * `standardized_loadings`, `references`, and `decision_log`.
#'
#'   `attention` in `standardized_loadings` is `"KEEP"`, `"REVIEW"`, or
#'   `"STRONG REVIEW"`, as in [nomo_cfa()]. `attention` in `ave`,
#'   `latent_correlations`, and `discriminant`, and `severity` in
#'   `decision_log`, are `"info"`, `"review"`, or `"concern"`. In `ave` and
#'   `latent_correlations`, `attention` is also `"unavailable"` for a value
#'   that was not computed: the AVE of a factor with a cross-loaded indicator,
#'   or a latent correlation with no finite estimate. `attention` in
#'   `fornell_larcker_pairs` is
#'   `"info"` or `"review"`, or `"unavailable"` when the comparison could not
#'   be computed, as when an AVE is missing or negative and so has no square
#'   root. See **Conventions in returned tables** in `?nomologR`.
#'
#'   In the `"discriminant"` table of [nomo_table()], `signal` is the
#'   HTMT-family flag (HTMT2, or HTMT when HTMT2 was not computed). Where
#'   neither was computed, as with several groups, a cross-loading, items never
#'   answered by the same person, or `htmt = "none"`, it is the latent
#'   correlation's `attention`, so the pair is still evaluated; a latent
#'   correlation beyond 1 is a concern either way.
#'   Beside an HTMT-family value, a latent correlation flagged for review is
#'   recorded in the decision log as information, and the summary names the
#'   pair.
#'
#'   Other fields record the call, the settings used, and intermediate engine
#'   results. They may change between releases and are not part of the stable
#'   interface (see `?nomologR`).
#'
#'   `print()` gives the cases the model analyzed, counts the convergent and
#'   construct-separation flags, and names each flagged construct or pair;
#'   `summary()` adds the AVE and loading summary for each construct, the
#'   latent correlation and HTMT-family values for each pair, and the full
#'   reason for each flag.
#'
#' @references
#' Historical context:
#'
#' Campbell, D. T., & Fiske, D. W. (1959). Convergent and discriminant
#' validation by the multitrait-multimethod matrix. *Psychological Bulletin,
#' 56*(2), 81-105. \doi{10.1037/h0046016}
#'
#' Fornell, C., & Larcker, D. F. (1981). Evaluating structural equation models
#' with unobservable variables and measurement error. *Journal of Marketing
#' Research, 18*(1), 39-50. \doi{10.2307/3151312}
#'
#' Contemporary construct-separation evidence:
#'
#' Henseler, J., Ringle, C. M., & Sarstedt, M. (2015). A new criterion for
#' assessing discriminant validity in variance-based structural equation
#' modeling. *Journal of the Academy of Marketing Science, 43*(1), 115-135.
#' \doi{10.1007/s11747-014-0403-8}
#'
#' Roemer, E., Schuberth, F., & Henseler, J. (2021). HTMT2--An improved
#' criterion for assessing discriminant validity in structural equation
#' modeling. *Industrial Management & Data Systems, 121*(12), 2637-2650.
#' \doi{10.1108/IMDS-02-2021-0082}
#'
#' Rönkkö, M., & Cho, E. (2022). An updated guideline for assessing
#' discriminant validity. *Organizational Research Methods, 25*(1), 6-47.
#' \doi{10.1177/1094428120968614}
#'
#' Voorhees, C. M., Brady, M. K., Calantone, R., & Ramirez, E. (2016).
#' Discriminant validity testing in marketing: An analysis, causes for concern,
#' and proposed remedies. *Journal of the Academy of Marketing Science, 44*(1),
#' 119-134. \doi{10.1007/s11747-015-0455-4}
#'
#' @family reliability and construct-validity evidence
#' @export
#'
#' @examples
#' model <- '
#'   visual  =~ x1 + x2 + x3
#'   textual =~ x4 + x5 + x6
#'   speed   =~ x7 + x8 + x9
#' '
#' cfa <- nomo_cfa(model, data = lavaan::HolzingerSwineford1939)
#' val <- nomo_validity(cfa)
#' summary(val)
#' val$decision_log
#'
#' \donttest{
#' # Bootstrap intervals for HTMT2 and HTMT; use many more resamples (such as
#' # 1000) for final reporting.
#' val_ci <- nomo_validity(cfa, ci = "bootstrap", ci_boot = 20, ci_seed = 2026)
#' nomo_table(val_ci, "discriminant")
#' val_ci$discriminant$interpretation
#' }
nomo_validity <- function(fit,
                          ave_obs_var = TRUE,
                          htmt = c("both", "htmt2", "htmt", "none"),
                          htmt_missing = "default",
                          fornell_larcker = FALSE,
                          guidance = nomo_defaults(),
                          ci = c("none", "bootstrap"),
                          ci_level = 0.95,
                          ci_boot = 1000L,
                          ci_seed = NULL,
                          ci_ncpus = 1L) {
  if (!is.logical(ave_obs_var) || length(ave_obs_var) != 1L || is.na(ave_obs_var)) {
    stop("`ave_obs_var` must be TRUE or FALSE.", call. = FALSE)
  }
  htmt <- nomo_match_arg(htmt)
  if (!is.character(htmt_missing) || length(htmt_missing) != 1L ||
      is.na(htmt_missing) || !nzchar(trimws(htmt_missing))) {
    stop("`htmt_missing` must be one non-empty character value.", call. = FALSE)
  }
  htmt_missing <- tolower(trimws(htmt_missing))
  allowed_missing <- c("default", "listwise", "pairwise", "direct", "ml", "fiml")
  if (!htmt_missing %in% allowed_missing) {
    stop(
      paste0("`htmt_missing` must be one of: ", paste(allowed_missing, collapse = ", "), "."),
      call. = FALSE
    )
  }
  if (!is.logical(fornell_larcker) || length(fornell_larcker) != 1L ||
      is.na(fornell_larcker)) {
    stop("`fornell_larcker` must be TRUE or FALSE.", call. = FALSE)
  }
  ci <- nomo_match_arg(ci)
  ci_settings <- nomo_bootstrap_settings(ci_level, ci_boot, ci_seed, ci_ncpus)

  guidance <- nomo_guidance_complete(guidance)
  loading_reference <- nomo_guidance_value(guidance, "cfa_loading_reference")
  ave_reference <- nomo_guidance_value(guidance, "ave_reference")
  htmt_reference <- nomo_guidance_value(guidance, "htmt_reference")
  nomo_defaults_check_safeguards(guidance)
  # References print as the values they are compared with (#144).
  ave_reference_shown <- nomo_present_stat(ave_reference, "reliability")
  htmt_reference_shown <- nomo_present_stat(htmt_reference, "htmt", given = TRUE)

  fit_info <- nomo_measurement_fit(
    fit,
    allow_cross_loadings = TRUE
  )

  loadings <- nomo_validity_standardized_loadings(fit_info$fit, guidance)

  ave_warnings <- character()
  ave_engine <- tryCatch(
    withCallingHandlers(
      semTools::AVE(
        fit_info$fit,
        obs.var = ave_obs_var,
        return.df = TRUE
      ),
      warning = function(w) {
        ave_warnings <<- unique(c(ave_warnings, conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      stop(paste0("AVE estimation failed: ", conditionMessage(e)), call. = FALSE)
    }
  )

  ave <- nomo_validity_ave_tidy(ave_engine, construct_names = fit_info$latent_names)
  if (nrow(ave)) {
    # semTools::AVE() is not defined for a factor with a cross-loaded
    # indicator. That NA is expected, so it is reported as not computed rather
    # than as an inadmissible value (#145).
    pe <- fit_info$parameter_estimates
    cross_factors <- unique(
      pe$lhs[pe$op == "=~" & pe$rhs %in% fit_info$cross_loaded_items]
    )
    cross_na <- !is.finite(ave$estimate) & ave$construct %in% cross_factors
    ave$reference <- ave_reference
    ave$attention <- ifelse(
      cross_na,
      "unavailable",
      ifelse(
        !is.finite(ave$estimate) | ave$estimate < 0 | ave$estimate > 1,
        "concern",
        ifelse(ave$estimate < ave_reference, "review", "info")
      )
    )
    ave$interpretation <- vapply(seq_len(nrow(ave)), function(i) {
      estimate <- ave$estimate[[i]]
      # The group or level, when there are several, so each row says which.
      label <- if (ave$block[[i]] == "overall") "AVE" else paste("AVE in", ave$block[[i]])
      if (cross_na[[i]]) {
        paste(
          "AVE is not computed for a factor with a cross-loaded indicator,",
          "because its share of that indicator's variance is not defined.",
          "The cross-loading entry in the decision log explains the model."
        )
      } else if (!is.finite(estimate) || estimate < 0 || estimate > 1) {
        paste(
          "AVE is unavailable or outside its conventional 0-1 range.",
          "Inspect model admissibility, cross-loadings, and indicator specification before interpretation."
        )
      } else if (estimate < ave_reference) {
        # The sentence print() gives, then what to inspect (#145, out-7).
        paste0(
          label, " ", nomo_present_stat(estimate, "reliability", reference = ave_reference),
          " is below the review reference ", ave_reference_shown,
          ". Inspect standardized loadings, indicator-specific error, and content coverage; do not automatically delete items."
        )
      } else {
        paste0(
          label, " ", nomo_present_stat(estimate, "reliability", reference = ave_reference),
          " is at or above the review reference ", ave_reference_shown,
          ". This contributes convergent evidence but does not establish construct validity by itself."
        )
      }
    }, character(1))
  }

  latent_correlations <- nomo_validity_latent_correlations(fit_info$fit)
  latent_unlinked <- nomo_validity_unlinked(fit_info)
  if (nrow(latent_correlations)) {
    # The data say nothing about the correlation of two constructs that no case
    # has an item of both of. lavaan leaves it at its start, near 0, which would
    # read as separation, so it is not given (#207). One that the model fixes is
    # a constraint, whatever the data are.
    unlinked <- !nomo_validity_latent_fixed(latent_correlations, fit_info$fit)$fixed &
      !is.na(nomo_validity_apart_row(latent_correlations, latent_unlinked, block = TRUE))
    latent_correlations[unlinked, c("correlation", "ci_lower", "ci_upper")] <- NA_real_
    latent_correlations <- nomo_validity_latent_attention(
      latent_correlations, htmt_reference
    )
    latent_correlations$interpretation[unlinked] <- paste(
      "No case has items of both constructs, so their latent correlation is unknown.",
      "The value lavaan gives for it is no evidence and is left out."
    )
    latent_unlinked <- latent_correlations[unlinked, c("construct_1", "construct_2", "block")]
  }

  htmt_inputs <- nomo_validity_htmt_inputs(fit_info)
  htmt2_matrix <- NULL
  htmt_matrix <- NULL
  htmt_status <- tibble::tibble(
    method = character(),
    requested = logical(),
    available = logical(),
    reason = character(),
    missing = character(),
    n = integer()
  )

  # Pairs of constructs with items that were never observed together get no
  # value (#207). When that is every pair, `apart_reason` says so.
  htmt_apart <- NULL
  apart_reason <- ""

  want_htmt2 <- htmt %in% c("both", "htmt2")
  want_htmt <- htmt %in% c("both", "htmt")

  add_status <- function(method, requested, available, reason = "",
                         missing = NA_character_, n = NA_integer_) {
    tibble::tibble(
      method = method,
      requested = requested,
      available = available,
      reason = reason,
      missing = missing,
      n = if (isTRUE(available)) as.integer(n) else NA_integer_
    )
  }

  if (htmt == "none") {
    htmt_status <- dplyr::bind_rows(
      add_status("HTMT2", FALSE, FALSE, "Not requested."),
      add_status("HTMT", FALSE, FALSE, "Not requested.")
    )
  } else if (!isTRUE(htmt_inputs$available)) {
    if (want_htmt2) {
      htmt_status <- dplyr::bind_rows(
        htmt_status,
        add_status("HTMT2", TRUE, FALSE, htmt_inputs$reason)
      )
    }
    if (want_htmt) {
      htmt_status <- dplyr::bind_rows(
        htmt_status,
        add_status("HTMT", TRUE, FALSE, htmt_inputs$reason)
      )
    }
  } else {
    # "default" follows the fitted model's own missing-data handling, so HTMT
    # and the CFA rest on the same cases; the cases used are recorded (#145).
    htmt_missing_used <- if (identical(htmt_missing, "default")) {
      nomo_validity_htmt_missing(fit_info$fit)
    } else {
      htmt_missing
    }
    htmt_apart <- nomo_validity_htmt_apart(htmt_inputs, htmt_missing_used)
    htmt_apart$pairs$cfa_zero <- nomo_validity_cfa_zero(fit_info$fit)
    htmt_n <- NA_integer_
    # Whether no pair of constructs is left to give a value for (#207).
    if (nrow(htmt_apart$pairs) == choose(length(htmt_inputs$items), 2L)) {
      apart_reason <- paste0(
        "No pair of constructs ",
        if (length(htmt_inputs$single)) "with at least two indicators each ",
        "has a value, because ",
        nomo_validity_apart_why(unique(unlist(htmt_apart$pairs$items))), "."
      )
    } else {
      htmt_n <- nomo_validity_htmt_n(htmt_inputs$data, htmt_missing_used, htmt_apart$used)
    }

    # Both ratios come from the same correlations (nomo_validity_htmt_ratios()).
    htmt_blocks <- nomo_validity_htmt_blocks(htmt_inputs$model, htmt_apart$pairs)
    methods <- c(if (want_htmt2) "HTMT2", if (want_htmt) "HTMT")
    htmt_error <- apart_reason
    matrices <- tryCatch(
      nomo_validity_htmt_matrices(htmt_inputs, htmt_blocks, htmt_missing_used, methods),
      error = function(e) {
        htmt_error <<- conditionMessage(e)
        NULL
      }
    )
    htmt2_matrix <- matrices[["HTMT2"]]
    htmt_matrix <- matrices[["HTMT"]]
    for (method in methods) {
      htmt_status <- dplyr::bind_rows(
        htmt_status,
        add_status(method, TRUE, !nzchar(htmt_error), htmt_error,
                   missing = htmt_missing_used, n = htmt_n)
      )
    }
  }

  htmt2 <- if (is.matrix(htmt2_matrix)) {
    nomo_matrix_pairs(htmt2_matrix, value_name = "estimate")
  } else {
    tibble::tibble()
  }
  if (nrow(htmt2)) htmt2$method <- "HTMT2"

  htmt_original <- if (is.matrix(htmt_matrix)) {
    nomo_matrix_pairs(htmt_matrix, value_name = "estimate")
  } else {
    tibble::tibble()
  }
  if (nrow(htmt_original)) htmt_original$method <- "HTMT"

  discriminant <- dplyr::bind_rows(htmt2, htmt_original)
  # For each row, its row in htmt_apart$pairs, or NA when it has a value.
  apart_row <- rep(NA_integer_, nrow(discriminant))
  if (nrow(discriminant)) {
    apart_row <- nomo_validity_apart_row(discriminant, htmt_apart$pairs)
    discriminant$reference <- htmt_reference
    # A pair without a value has to be judged from other evidence, so it is for
    # review: nothing was found wrong with it, and nothing in its favor (#207).
    discriminant$attention <- ifelse(
      !is.na(apart_row), "review",
      ifelse(
        !is.finite(discriminant$estimate) | discriminant$estimate < 0,
        "concern",
        ifelse(discriminant$estimate > htmt_reference, "review", "info")
      )
    )
    discriminant$interpretation <- vapply(seq_len(nrow(discriminant)), function(i) {
      method <- discriminant$method[[i]]
      estimate <- discriminant$estimate[[i]]
      if (!is.na(apart_row[[i]])) {
        pair <- htmt_apart$pairs[apart_row[[i]], ]
        paste0(
          "No ", method, " value is given, because ", nomo_validity_apart_why(pair$items[[1L]]),
          ". ", method, " needs every correlation between the two constructs' items and ",
          "within each construct.",
          if (pair$linked) {
            " Read the latent correlation instead, where the model estimates one."
          },
          nomo_validity_apart_latent(pair)
        )
      } else if (is.infinite(estimate) || is.nan(estimate)) {
        paste0(
          method, " ", nomo_validity_not_finite_text(method, estimate),
          ". This is no evidence that the two constructs are separate. Inspect the ",
          "correlations among each construct's items, and read the latent correlation."
        )
      } else if (!is.finite(estimate) || estimate < 0) {
        paste(method, "is unavailable or inadmissible; inspect the observed-correlation structure.")
      } else if (estimate > htmt_reference) {
        paste0(
          method, " (", nomo_present_stat(estimate, "htmt", reference = htmt_reference),
          ") exceeds the configured review reference (", htmt_reference_shown,
          "). This raises a construct-separation concern; inspect theoretical distinctiveness, item content, cross-construct overlap, and latent correlations rather than automatically merging or deleting constructs."
        )
      } else {
        paste0(
          method, " (", nomo_present_stat(estimate, "htmt", reference = htmt_reference),
          ") does not exceed the configured review reference (", htmt_reference_shown,
          "). This contributes evidence of empirical separation but is not a declaration that discriminant validity has been established."
        )
      }
    }, character(1))
  }

  # Bootstrap intervals for the values above (#203). They are shown beside each
  # value and its flag, which the estimate alone decides, as it does without
  # them. The columns are added only when intervals were requested.
  ci_status <- nomo_validity_ci_status(
    ci, ci_settings, "Bootstrap confidence intervals were not requested."
  )
  if (identical(ci, "bootstrap")) {
    ci_status$reason <- nomo_validity_ci_unavailable(
      htmt, htmt_status, anyNA(apart_row), fit_info$fit
    )
  }
  if (!nzchar(ci_status$reason)) {
    boot <- nomo_validity_bootstrap_ci(
      discriminant, htmt_inputs, htmt_missing_used, ci_settings,
      estimated = is.na(apart_row), blocks = htmt_blocks
    )
    ci_status <- boot$status
    if (nrow(htmt_apart$pairs)) {
      ci_status$reason <- trimws(paste0(
        ci_status$reason, " No interval is given for ",
        nomo_validity_name_pairs(paste(
          htmt_apart$pairs$construct_1, htmt_apart$pairs$construct_2, sep = " vs. "
        )),
        ": there is no ", nomo_present_or(unique(discriminant$method)),
        " value to give one for."
      ))
    }
    discriminant <- dplyr::bind_cols(discriminant, boot$intervals)
    htmt2 <- dplyr::bind_cols(htmt2, boot$intervals[discriminant$method == "HTMT2", ])
    htmt_original <- dplyr::bind_cols(
      htmt_original, boot$intervals[discriminant$method == "HTMT", ]
    )
    discriminant$interpretation <- paste(
      discriminant$interpretation,
      vapply(seq_len(nrow(discriminant)), function(i) {
        if (!is.na(apart_row[[i]])) {
          return("No bootstrap interval is given, for the same reason.")
        }
        nomo_validity_interval_text(discriminant[i, ], ci_settings, htmt_reference)
      }, character(1))
    )
  }

  fornell <- list(matrix = NULL, pairs = tibble::tibble(), reason = "Not requested.")
  if (fornell_larcker) {
    if (fit_info$ngroups == 1L && fit_info$nlevels == 1L) {
      fornell <- nomo_validity_fornell_larcker(fit_info$fit, ave, latent_unlinked)
    } else {
      fornell$reason <- paste(
        "Legacy Fornell-Larcker output is currently restricted to a single-group,",
        "single-level measurement model rather than silently combining blocks."
      )
    }
  }

  fit_context <- nomo_reliability_fit_context(
    fit_info$fit, guidance, fit_info$wrapper$fit_measures_all
  )

  references <- tibble::tibble(
    topic = c(
      "AVE",
      "HTMT",
      "HTMT2",
      "legacy_discriminant_evidence"
    ),
    citation = c(
      "Fornell & Larcker (1981)",
      "Henseler, Ringle, & Sarstedt (2015)",
      "Roemer, Schuberth, & Henseler (2021)",
      "Henseler et al. (2015); Voorhees et al. (2016)"
    ),
    purpose = c(
      "Treat AVE as convergent evidence about indicators, not as reliability or a binary validity verdict.",
      "Use heterotrait-monotrait evidence because legacy approaches can miss construct-overlap problems.",
      "Prioritize HTMT2 for congeneric indicators because it relaxes the original HTMT tau-equivalence assumption.",
      "Retain Fornell-Larcker only as optional historical/supporting information rather than the primary discriminant criterion."
    )
  )

  log <- nomo_log_new()
  log <- nomo_log_add(
    log,
    stage = "validity",
    object = "measurement_model",
    metric = "evidence_strategy",
    reference = "Fornell & Larcker (1981); Henseler et al. (2015); Roemer et al. (2021)",
    severity = "info",
    observation = paste(
      "Convergent and discriminant evidence are triangulated rather than reduced to one cutoff.",
      "HTMT2 is prioritized over original HTMT for congeneric indicators; Fornell-Larcker is optional legacy evidence."
    ),
    recommendation = "Interpret numerical evidence with theory, indicator content, CFA fit, and the intended construct distinctions.",
    rationale = "No single index is sufficient to declare a construct valid or invalid."
  )

  weak_loadings <- if (nrow(loadings)) {
    loadings[loadings$attention %in% c("REVIEW", "STRONG REVIEW"), , drop = FALSE]
  } else {
    loadings
  }
  if (nrow(weak_loadings)) {
    # The observation states the loading beside its reference, both formatted
    # as loadings (#144); a loading that is not finite keeps the CFA's text.
    extreme <- weak_loadings$attention == "STRONG REVIEW"
    loading_shown <- nomo_present_stat(
      weak_loadings$loading, "loading",
      reference = sign(weak_loadings$loading) * ifelse(extreme, 1, loading_reference)
    )
    # Any other flag keeps the CFA's explanation: below the reference it is
    # the sentence this function once wrote itself, followed by the sign's
    # when the loading also runs against its factor (usefulness-02).
    loading_observation <- ifelse(
      extreme,
      paste0(
        "Standardized loading ", loading_shown, " exceeds 1 in absolute value; ",
        "inspect for a Heywood case or improper solution, model misspecification, ",
        "sampling instability, or identification issues."
      ),
      weak_loadings$explanation
    )
    for (i in seq_len(nrow(weak_loadings))) {
      log <- nomo_log_add(
        log,
        stage = "validity",
        object = weak_loadings$item[[i]],
        metric = "standardized_loading",
        value = weak_loadings$loading[[i]],
        reference = paste0(
          "configured review reference = ", nomo_present_stat(loading_reference, "loading")
        ),
        severity = if (weak_loadings$attention[[i]] == "STRONG REVIEW") "concern" else "review",
        observation = loading_observation[[i]],
        recommendation = "Inspect item content, precision, and model specification; do not automatically delete the indicator.",
        rationale = "Loading strength is one component of convergent evidence and must be interpreted in context."
      )
    }
  }

  # Indicators that load against their factor, as unrecoded reverse-keyed
  # items do, and the factors that most of their loadings run against, whose
  # correlations then change sign (usefulness-02).
  against <- nomo_cfa_against_items(fit_info$fit)
  log <- nomo_reliability_signs_log(log, against, "validity", reversed = attr(against, "reversed"))

  if (nrow(ave)) {
    for (i in seq_len(nrow(ave))) {
      severity <- if (ave$attention[[i]] == "concern") {
        "concern"
      } else if (ave$attention[[i]] == "review") {
        "review"
      } else {
        "info"
      }
      log <- nomo_log_add(
        log,
        stage = "validity",
        object = ave$construct[[i]],
        metric = "AVE",
        value = ave$estimate[[i]],
        reference = paste0("configured review reference = ", ave_reference_shown),
        severity = severity,
        observation = ave$interpretation[[i]],
        recommendation = if (ave$attention[[i]] == "unavailable") {
          paste(
            "Use the standardized loadings as this factor's convergent",
            "evidence; do not change indicator membership only to obtain AVE."
          )
        } else if (severity == "info") {
          "Carry AVE forward as one piece of convergent evidence."
        } else {
          "Inspect standardized loadings, item content, error variance, and dimensionality before deciding whether any scale revision is warranted."
        },
        rationale = "AVE summarizes captured indicator variance; it is not a reliability coefficient or a pass/fail validity test."
      )
    }
  }

  # An ordered-indicator fit with the theta parameterization gives a different
  # AVE from the delta fit of the same model. The mean squared standardized
  # loading is the delta value, whatever the parameterization (#145).
  if (nrow(ave) && nomo_measurement_theta(fit_info) && nrow(loadings)) {
    ordered_factors <- unique(loadings$factor[loadings$item %in% fit_info$ordered])
    delta_ave <- vapply(ordered_factors, function(f) {
      mean(loadings$loading[loadings$factor == f]^2)
    }, numeric(1))
    log <- nomo_log_add(
      log,
      stage = "validity",
      object = paste(ordered_factors, collapse = ", "),
      metric = "parameterization",
      reference = "lavaan parameterization = \"theta\"",
      severity = "review",
      observation = paste0(
        "The model was fitted with lavaan's theta parameterization, and ",
        "semTools computes AVE in the model's unstandardized metric, so AVE ",
        "differs from that of a delta-parameterized fit of the same model. The ",
        "mean squared standardized loading, which is AVE under either, is ",
        paste(sprintf(
          "%s for %s",
          nomo_present_stat(delta_ave, "reliability", reference = ave_reference),
          ordered_factors
        ), collapse = ", "),
        "."
      ),
      recommendation = paste(
        "Report the mean squared standardized loading, or refit with",
        "`parameterization = \"delta\"`, before comparing AVE with its reference."
      ),
      rationale = "A coefficient should not depend on an identification choice that leaves the model unchanged."
    )
  }

  # A latent correlation is logged when its pair has no HTMT-family value, and
  # so no other record of its separation, or when it is flagged. It sets the
  # pair's flag only in the first case, as the fix plan has it: beside an
  # HTMT-family value, which sets the flag, a flagged latent correlation is
  # recorded as information, unless it is beyond 1 and so inadmissible (#145).
  if (nrow(latent_correlations)) {
    pair_key <- function(a, b, block) {
      paste(pmin(a, b), pmax(a, b), block, sep = "\r")
    }
    latent_keys <- pair_key(latent_correlations$construct_1,
                            latent_correlations$construct_2, latent_correlations$block)
    htmt_value <- rep(NA_real_, nrow(latent_correlations))
    htmt_method <- rep(NA_character_, nrow(latent_correlations))
    if (nrow(discriminant)) {
      keys <- pair_key(discriminant$construct_1, discriminant$construct_2, discriminant$block)
      # HTMT2 leads, so it is matched last and replaces HTMT.
      for (method in c("HTMT", "HTMT2")) {
        hit <- discriminant$method == method & nomo_validity_has_ratio(discriminant$estimate)
        pos <- match(latent_keys, keys[hit])
        found <- !is.na(pos)
        htmt_value[found] <- discriminant$estimate[hit][pos[found]]
        htmt_method[found] <- method
      }
    }
    with_htmt <- nomo_validity_has_ratio(htmt_value)
    logged <- is.finite(latent_correlations$correlation) & (
      latent_correlations$attention != "info" | !with_htmt
    )
    # A correlation the model fixes is logged as the constraint it is, never
    # as evidence about the pair or as a flag (#145).
    fixed_by_model <- nomo_validity_latent_fixed(latent_correlations, fit_info$fit)$fixed
    for (i in which(logged)) {
      row <- latent_correlations[i, , drop = FALSE]
      sets_flag <- !with_htmt[[i]] || row$attention == "concern"
      severity <- if (sets_flag) row$attention else "info"
      observation <- row$interpretation
      if (fixed_by_model[[i]]) {
        sets_flag <- FALSE
        severity <- "info"
        observation <- paste0(
          "The model fixes this latent correlation",
          if (isTRUE(row$correlation == 0)) " at 0" else "",
          ", so it is not an estimate and is no evidence that the two ",
          "constructs are separate."
        )
      } else if (!sets_flag) {
        observation <- paste0(
          observation, " ", htmt_method[[i]],
          if (is.nan(htmt_value[[i]])) {
            " is undefined"
          } else {
            paste0(
              " (", nomo_present_stat(htmt_value[[i]], "htmt", reference = htmt_reference), ") is ",
              if (htmt_value[[i]] > htmt_reference) "above the reference as well" else "within the reference"
            )
          },
          ", and the HTMT-family value sets this pair's flag."
        )
      }
      log <- nomo_log_add(
        log,
        stage = "validity",
        object = nomo_validity_pair_label(row$construct_1, row$construct_2, row$block),
        metric = "latent_correlation",
        value = row$correlation,
        reference = paste0(
          "configured review reference = ", nomo_present_stat(htmt_reference, "r", given = TRUE),
          ", read from the interval's limit farthest from zero (R\u00f6nkk\u00f6 & Cho, 2022)"
        ),
        severity = severity,
        observation = observation,
        recommendation = if (fixed_by_model[[i]]) {
          paste(
            "Report it as a constraint of the model. Evidence that the two",
            "constructs are separate needs a model that estimates their",
            "correlation, or an HTMT-family value."
          )
        } else if (!sets_flag) {
          paste(
            "Report the latent correlation's interval beside the HTMT-family",
            "value; the pair's flag follows the HTMT-family value."
          )
        } else if (severity == "info") {
          paste(
            "No HTMT-family value was computed for this pair, so this is its",
            "construct-separation evidence; interpret it with theory and the",
            "intended distinction between the constructs."
          )
        } else {
          paste(
            "Investigate construct overlap, item content, and theory; do not",
            "automatically merge constructs or delete indicators."
          )
        },
        rationale = paste(
          "Two constructs whose latent correlation could exceed the reference",
          "may not be empirically distinct, whether or not HTMT can be computed."
        )
      )
    }
  }

  if (nrow(discriminant)) {
    # The pair is named in model order, as the latent correlation's row is.
    named <- nomo_validity_orient_pairs(
      discriminant, unique(c(loadings[["factor"]], fit_info$latent_names))
    )
    for (i in which(is.na(apart_row))) {
      severity <- if (discriminant$attention[[i]] == "concern") {
        "concern"
      } else if (discriminant$attention[[i]] == "review") {
        "review"
      } else {
        "info"
      }
      log <- nomo_log_add(
        log,
        stage = "validity",
        object = paste(named$construct_1[[i]], named$construct_2[[i]], sep = " vs "),
        metric = discriminant$method[[i]],
        value = discriminant$estimate[[i]],
        reference = paste0("configured review reference = ", htmt_reference_shown),
        severity = severity,
        observation = discriminant$interpretation[[i]],
        recommendation = if (severity == "info") {
          "Interpret this alongside latent correlations and theoretical distinctiveness."
        } else if (!is.finite(discriminant$estimate[[i]])) {
          paste(
            "Find out why items of one construct do not correlate: inspect their content,",
            "coding, and loadings. Report the latent correlation as this pair's",
            "construct-separation evidence."
          )
        } else {
          "Investigate construct overlap, item wording/content, cross-loadings, and theory; do not automatically merge constructs or delete indicators."
        },
        rationale = "HTMT-family reference values are review heuristics rather than universal validity thresholds."
      )
    }
  }

  # One row for every pair of constructs without a value (#207), in place of one
  # for each pair and method, and of those for a method that has no value at all.
  if (!all(is.na(apart_row))) {
    apart <- htmt_apart$pairs
    items <- unique(unlist(apart$items))
    one <- nrow(apart) == 1L
    log <- nomo_log_add(
      log,
      stage = "validity",
      object = nomo_validity_up_to_three(
        paste(apart$construct_1, apart$construct_2, sep = " vs ")
      ),
      metric = "htmt_no_joint_cases",
      value = length(items),
      reference = "semTools::htmt(); lavaan::lavCor()",
      severity = "review",
      observation = paste0(
        "No ", nomo_present_or(unique(discriminant$method)), " value is given for ",
        if (one) "this pair" else paste("these", nrow(apart), "pairs of constructs"),
        ", because ", nomo_validity_apart_why(items), ".", nomo_validity_apart_latent(apart),
        if (!nzchar(apart_reason)) {
          paste(
            " The ratio of every other pair of constructs was computed from the items of its",
            "own two constructs, which no unknown correlation affects."
          )
        }
      ),
      recommendation = paste(
        "Report that", if (one) "this pair has" else "these pairs have",
        "no HTMT-family value, and why.",
        if (any(apart$linked)) {
          paste(
            "Use the latent correlation, where the model estimates one from the data,",
            "as the construct-separation evidence."
          )
        } else {
          "These data cannot show whether the constructs are distinct; that needs cases with items of both."
        }
      ),
      rationale = paste(
        "lavaan fills in a correlation for two items that no case has both of,",
        if (identical(htmt_missing_used, "pairwise")) "exactly 0." else "0 or another arbitrary value.",
        "An HTMT-family value computed with it would say nothing about the constructs."
      )
    )
  }

  # Pairs of constructs without a latent correlation for the same reason, but
  # without a row above: HTMT was not requested or is not defined for them (#207).
  unlinked <- latent_unlinked[
    is.na(nomo_validity_apart_row(latent_unlinked, if (!all(is.na(apart_row))) htmt_apart$pairs)),
  ]
  if (nrow(unlinked)) {
    log <- nomo_log_add(
      log,
      stage = "validity",
      object = nomo_validity_up_to_three(
        nomo_validity_pair_label(unlinked$construct_1, unlinked$construct_2, unlinked$block)
      ),
      metric = "latent_no_joint_cases",
      value = nrow(unlinked),
      reference = "lavaan::lavInspect(fit, \"data\")",
      severity = "review",
      observation = nomo_validity_unlinked_text(nomo_validity_unit(
        paste(unlinked$construct_1, unlinked$construct_2, sep = " vs. "), unlinked$block
      )),
      recommendation = paste(
        "These data cannot show whether the constructs are distinct; that needs",
        "cases with items of both."
      ),
      rationale = "A correlation that no case informs can take any value without changing how well the model fits."
    )
  }

  unavailable <- htmt_status[
    htmt_status$requested & !htmt_status$available &
      !(nzchar(apart_reason) & htmt_status$reason == apart_reason),
    ,
    drop = FALSE
  ]
  # A statistic that cannot exist for this model, such as HTMT with one
  # construct, is information, not a gap in the evidence to review (#145).
  htmt_applicable <- !identical(htmt_inputs$applicable, FALSE)
  if (nrow(unavailable)) {
    for (i in seq_len(nrow(unavailable))) {
      log <- nomo_log_add(
        log,
        stage = "validity",
        object = "measurement_model",
        metric = unavailable$method[[i]],
        severity = if (htmt_applicable) "review" else "info",
        observation = paste(unavailable$method[[i]], "was not computed:", unavailable$reason[[i]]),
        recommendation = if (htmt_applicable) {
          "Use the available measurement evidence and report the stated limitation explicitly rather than substituting a different estimand silently."
        } else {
          "No action needed: HTMT is not defined for this model, and the latent correlations, if any, carry the construct-separation evidence."
        },
        rationale = "Unavailable evidence should be disclosed, not manufactured by changing the analysis."
      )
    }
  }
  single <- htmt_inputs$single
  if (length(single) && htmt != "none") {
    log <- nomo_log_add(
      log,
      stage = "validity",
      object = paste(single, collapse = ", "),
      metric = "htmt_single_indicator",
      value = length(single),
      reference = "semTools::htmt()",
      severity = "info",
      observation = paste0(
        "HTMT-family values are not defined for pairs that include ",
        paste(single, collapse = ", "), ", ",
        nomo_present_noun(length(single), "a construct", "constructs"),
        " with one indicator and so no within-construct correlations.",
        if (all(is.na(apart_row)) && any(htmt_status$available)) {
          " They were computed for the other pairs."
        }
      ),
      recommendation = "The latent correlation is the construct-separation evidence for those pairs.",
      rationale = "A statistic is reported only where it is defined."
    )
  }

  computed_htmt <- htmt_status[htmt_status$available, , drop = FALSE]
  if (nrow(computed_htmt)) {
    missing_used <- computed_htmt$missing[[1L]]
    n_used <- computed_htmt$n[[1L]]
    n_fit <- sum(lavaan::lavInspect(fit_info$fit, "nobs"))
    # Under the CFA's own handling, HTMT and the CFA rest on the same cases by
    # construction. Under pairwise deletion the smallest pairwise count is below
    # the CFA's total N, but the CFA's own correlations rest on the same counts,
    # so only a different handling is compared with the CFA's N (#145).
    same_handling <- identical(
      if (missing_used %in% c("ml", "direct")) "fiml" else missing_used,
      nomo_validity_htmt_missing(fit_info$fit)
    )
    fewer <- !same_handling && isTRUE(n_used < n_fit)
    log <- nomo_log_add(
      log,
      stage = "validity",
      object = "measurement_model",
      metric = "htmt_missing_data",
      value = n_used,
      reference = "semTools::htmt(); lavaan::lavCor()",
      severity = if (fewer) "review" else "info",
      observation = sprintf(
        "HTMT-family correlations used `missing = \"%s\"` (%s): n = %d, %s, of the %d cases the CFA analyzed.",
        missing_used,
        if (identical(htmt_missing, "default")) {
          "the fitted model's own missing-data handling"
        } else if (same_handling) {
          "as requested, the fitted model's own missing-data handling"
        } else {
          "as requested"
        },
        n_used,
        switch(
          missing_used,
          listwise = "the complete cases",
          pairwise = paste0(
            "the smallest number of cases for any pair of indicators",
            if (!all(is.na(apart_row))) " behind a value that is given"
          ),
          "the cases with any indicator observed"
        ),
        n_fit
      ),
      recommendation = if (fewer) {
        paste(
          "HTMT rests on fewer cases than the CFA. Report both sample sizes, or",
          "set `htmt_missing` to the CFA's missing-data handling."
        )
      } else if (same_handling) {
        paste(
          "No action needed; HTMT and the CFA use the same missing-data handling",
          "on the same cases."
        )
      } else {
        "No action needed; HTMT and the CFA rest on the same cases."
      },
      rationale = "Evidence computed on different cases should say so."
    )
  }

  if (identical(ci, "bootstrap")) {
    log <- nomo_validity_ci_log(log, ci_status, applicable = htmt_applicable)
  }

  if (length(fit_info$cross_loaded_items)) {
    log <- nomo_log_add(
      log,
      stage = "validity",
      object = paste(fit_info$cross_loaded_items, collapse = ", "),
      metric = "cross_loading",
      severity = "review",
      observation = paste(
        "Cross-loaded indicators were retained for inspection.",
        "semTools::AVE() returns NA for affected factors, and HTMT-family evidence is not computed because trait membership is ambiguous."
      ),
      recommendation = "Return to the theoretical measurement model and cross-loading evidence; do not force simple-structure validity coefficients.",
      rationale = "Changing indicator membership solely to obtain AVE or HTMT would alter the substantive model."
    )
  }

  if (fornell_larcker) {
    log <- nomo_log_add(
      log,
      stage = "validity",
      object = "measurement_model",
      metric = "Fornell-Larcker",
      severity = "info",
      observation = if (!is.null(fornell$matrix)) {
        "A legacy Fornell-Larcker comparison was produced as supporting information."
      } else {
        paste("Legacy Fornell-Larcker output was unavailable:", fornell$reason)
      },
      recommendation = "Do not prioritize the Fornell-Larcker rule over HTMT-family evidence, CFA results, and theory.",
      rationale = "Simulation research shows that legacy discriminant-validity criteria can fail to detect construct overlap in common conditions."
    )
  }

  if (identical(fit_info$post_check, FALSE)) {
    log <- nomo_log_add(
      log,
      stage = "validity",
      object = "measurement_model",
      metric = "lavaan_post_check",
      severity = "concern",
      observation = "lavaan's post-fitting admissibility check did not pass.",
      recommendation = "Investigate the improper solution before interpreting convergent or discriminant evidence.",
      rationale = "Validity summaries can be distorted by inadmissible measurement-model estimates."
    )
  }

  out <- list(
    call = match.call(),
    source = fit_info$source,
    ordered = fit_info$ordered,
    ngroups = fit_info$ngroups,
    nlevels = fit_info$nlevels,
    cross_loaded_items = fit_info$cross_loaded_items,
    ave_obs_var = ave_obs_var,
    loading_reference = loading_reference,
    ave_reference = ave_reference,
    htmt_reference = htmt_reference,
    standardized_loadings = loadings,
    ave_engine = ave_engine,
    ave = ave,
    ave_warnings = ave_warnings,
    latent_correlations = latent_correlations,
    htmt_requested = htmt,
    htmt_missing = htmt_missing,
    htmt_status = htmt_status,
    htmt_applicable = htmt_applicable,
    htmt_apart = if (!all(is.na(apart_row))) htmt_apart$pairs,
    htmt_single = single,
    latent_unlinked = latent_unlinked,
    htmt2_matrix = htmt2_matrix,
    htmt_matrix = htmt_matrix,
    htmt2 = htmt2,
    htmt = htmt_original,
    discriminant = discriminant,
    ci = ci,
    ci_level = ci_settings$level,
    ci_boot = ci_settings$R,
    ci_seed = ci_settings$seed,
    ci_ncpus = ci_settings$ncpus,
    ci_status = ci_status,
    fornell_larcker_requested = fornell_larcker,
    fornell_larcker = fornell$matrix,
    fornell_larcker_pairs = fornell$pairs,
    fornell_larcker_reason = fornell$reason,
    fit_context = fit_context,
    references = references,
    decision_log = log,
    guidance = guidance,
    fit = fit_info$fit
  )
  class(out) <- c("nomo_validity", "list")
  out
}


# A pair of constructs as the decision log names it, with its group or level
# when the model has more than one block.
nomo_validity_pair_label <- function(construct_1, construct_2, block = "overall") {
  pair <- paste(construct_1, construct_2, sep = " vs ")
  ifelse(block == "overall", pair, paste0(pair, " (", block, ")"))
}


# Latent correlations flagged against the HTMT-family reference (#145). Without
# this, a pair whose latent correlation is .98 went unflagged whenever HTMT
# could not be computed (several groups, a cross-loading, a covariance-matrix
# fit) or was not requested. The value read is the limit of the interval
# farthest from zero, as Ronkko and Cho (2022) recommend, or the estimate when
# there is no interval. A correlation beyond 1 is inadmissible.
nomo_validity_latent_attention <- function(latent, reference) {
  r <- latent$correlation
  limit <- pmax(abs(latent$ci_lower), abs(latent$ci_upper))
  read <- ifelse(is.finite(limit), limit, abs(r))
  latent$abs_correlation <- abs(r)
  latent$reference <- reference
  latent$attention <- ifelse(
    !is.finite(r), "unavailable",
    ifelse(abs(r) > 1, "concern", ifelse(read > reference, "review", "info"))
  )
  reference_shown <- nomo_present_stat(reference, "r", given = TRUE)
  latent$interpretation <- vapply(seq_len(nrow(latent)), function(i) {
    if (!is.finite(r[[i]])) {
      return("The latent correlation could not be computed.")
    }
    value <- paste0("r = ", nomo_present_stat(r[[i]], "r"))
    interval <- nomo_present_ci(latent$ci_lower[[i]], latent$ci_upper[[i]], kind = "r")
    if (interval != nomo_present_missing) value <- paste0(value, ", 95% CI ", interval)
    beyond <- if (is.finite(limit[[i]]) && limit[[i]] > 1) {
      " The interval runs past 1, which a correlation cannot reach; it is lavaan's symmetric interval."
    } else {
      ""
    }
    switch(
      latent$attention[[i]],
      concern = paste0(
        "The latent correlation (", value, ") is beyond 1 in absolute value, ",
        "which is inadmissible. Inspect the measurement model before ",
        "interpreting construct separation.", beyond
      ),
      review = paste0(
        "The latent correlation (", value, ") could exceed the configured ",
        "review reference (", reference_shown, "): the ",
        if (is.finite(limit[[i]])) "limit of its interval farthest from zero" else "estimate",
        " is ", nomo_present_stat(read[[i]], "r", reference = reference),
        ". The two constructs may not be empirically distinct (R\u00f6nkk\u00f6 & Cho, 2022);",
        " inspect theory, item content, and HTMT-family evidence rather than",
        " automatically merging constructs.",
        beyond
      ),
      paste0(
        "The latent correlation (", value, ") stays within the configured ",
        "review reference (", reference_shown, "). Interpret its magnitude with ",
        "HTMT-family evidence, theory, and the intended distinction between ",
        "constructs.", beyond
      )
    )
  }, character(1))
  latent
}
