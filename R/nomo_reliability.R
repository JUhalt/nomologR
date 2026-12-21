# Reliability evidence ---------------------------------------------------------

#' Model-based reliability evidence
#'
#' `nomo_reliability()` estimates score reliability from a fitted first-order
#' CFA measurement model. The primary estimate is a model-based omega-type
#' composite reliability from [semTools::compRelSEM()]. Coefficient alpha is
#' available as a familiar secondary statistic and is explicitly qualified by
#' its stronger assumptions.
#'
#' The function is deliberately measurement-first: it refuses nonconverged
#' models, structural SEMs, higher-order models, and cross-loaded first-order
#' indicators. When global CFA strain or an improper solution is present,
#' reliability is still inspectable but the decision log warns that
#' model-based reliability can be distorted by misspecification. An indicator
#' that loads on its factor with the opposite sign to the factor's other
#' indicators, as a reverse-keyed item does until it is recoded, is a concern:
#' omega and alpha describe the unit-weighted sum, in which such an item counts
#' against the factor. Recode reverse-keyed items before fitting the CFA.
#'
#' For ordered indicators, the observed-score omega (`ordinal_scale = TRUE`)
#' is the same whether lavaan fitted the model with its delta or theta
#' parameterization. The latent-response coefficients (`ordinal_scale =
#' FALSE`) are computed in the model's unstandardized metric and differ between
#' the two; with a theta-parameterized fit the decision log says so.
#'
#' Bootstrap intervals refit the model to resampled cases, so they need the
#' raw data: a model fitted from a covariance matrix has none, and its
#' `ci_status` says so. A long bootstrap shows a progress bar counting the
#' resamples, except on workers (`ci_ncpus` above 1).
#' `options(nomologR.progress = FALSE)` turns bars off; **Progress bars** in
#' [nomologR-package] says when a bar is shown.
#'
#' Average variance extracted (AVE) is not a reliability coefficient and is
#' intentionally handled by [nomo_validity()] instead.
#'
#' @param fit A fitted [nomo_cfa()] object or a fitted `lavaan` CFA model.
#' @param obs.var Logical passed to [semTools::compRelSEM()]. `TRUE` (default)
#'   uses observed covariances in the denominator; `FALSE` uses model-implied
#'   covariances.
#' @param ordinal_scale Logical passed as `ord.scale` to
#'   [semTools::compRelSEM()]. For an all-ordered composite, `TRUE` (default)
#'   estimates reliability on the actual ordinal-score scale using the
#'   Green-Yang correction implemented by `semTools`; `FALSE` estimates the
#'   latent-response-scale coefficient.
#' @param include_alpha Logical. If `TRUE` (default), also return coefficient
#'   alpha as a secondary statistic where the requested estimand is defined.
#'   For ordered indicators with `ordinal_scale = TRUE`, observed-score alpha is
#'   deliberately reported as unavailable rather than silently switching to
#'   latent-response ("ordinal alpha") or numeric-score alpha. Alpha is not
#'   treated as the preferred reliability estimate for a general congeneric CFA.
#' @param ci Character. `"none"` (default) returns point estimates only.
#'   `"bootstrap"` adds nonparametric percentile confidence intervals by
#'   repeatedly refitting the same CFA with [lavaan::bootstrapLavaan()].
#' @param ci_level Confidence level for bootstrap intervals. Default is `0.95`.
#' @param ci_boot Number of ordinary bootstrap resamples when
#'   `ci = "bootstrap"`, a whole number of at least 20. Default is `1000`.
#' @param ci_seed Optional integer seed for reproducible bootstrap intervals.
#'   The session's random-number state is restored afterwards.
#' @param ci_ncpus Number of worker processes for the bootstrap. The default,
#'   `1`, runs serially. Values above one use lavaan's `snow` backend, which
#'   works on Windows, macOS, and Linux. The draws depend on the worker count as
#'   well as the seed, so a result is reproducible for a given seed *and* worker
#'   count, and both are recorded. More workers are not always faster: each
#'   worker must start and load its packages, and in the package's own timing,
#'   eight workers were slower than four. Workers must be able to load
#'   nomologR, lavaan, and semTools from the library.
#' @param guidance Guidance settings from [nomo_defaults()].
#'   A list holding only the settings to change is completed from the defaults;
#'   a name that is not a setting is an error. The configured reliability
#'   reference is a review prompt, not a pass/fail criterion.
#'
#' @return A `nomo_reliability` object. The fields to read are:
#'
#'   * `omega`: model-based omega per construct, with bootstrap intervals when
#'     `ci = "bootstrap"`.
#'   * `alpha`: coefficient alpha, reported as secondary.
#'   * `evidence`: both coefficients with their references and
#'     interpretations.
#'   * `alpha_status` and `ci_status`: what was computed, and why anything was
#'     not.
#'   * `model_strain` and `improper_solution`: whether the measurement model
#'     showed strain that qualifies the coefficients.
#'   * `references` and `decision_log`.
#'
#'   `attention` in `evidence` and `severity` in `decision_log` are `"info"`,
#'   `"review"`, or `"concern"`, as is `signal` in the `"coefficients"` table
#'   of [nomo_table()]. See **Conventions in returned tables** in `?nomologR`.
#'
#'   Other fields record the call, the settings used, and intermediate engine
#'   results. They may change between releases and are not part of the stable
#'   interface (see `?nomologR`).
#'
#'   `print()` shows the cases the model analyzed, the range of omega, the
#'   flags it raised against the review reference, and how uncertainty was
#'   handled; `summary()` adds each
#'   construct's omega and alpha with their intervals and score scales, the
#'   reason any alpha was not computed, and every flag in the decision log
#'   with its reason.
#'
#' @references
#' Historical context:
#'
#' Cronbach, L. J. (1951). Coefficient alpha and the internal structure of
#' tests. *Psychometrika, 16*(3), 297-334. \doi{10.1007/BF02310555}
#'
#' Contemporary model-based reliability:
#'
#' Bell, S. M., Chalmers, R. P., & Flora, D. B. (2024). The impact of
#' measurement model misspecification on coefficient omega estimates of
#' composite reliability. *Educational and Psychological Measurement, 84*(1),
#' 5-39. \doi{10.1177/00131644231155804}
#'
#' Dunn, T. J., Baguley, T., & Brunsden, V. (2014). From alpha to omega: A
#' practical solution to the pervasive problem of internal consistency
#' estimation. *British Journal of Psychology, 105*(3), 399-412.
#' \doi{10.1111/bjop.12046}
#'
#' Flora, D. B. (2020). Your coefficient alpha is probably wrong, but which
#' coefficient omega is right? A tutorial on using R to obtain better reliability
#' estimates. *Advances in Methods and Practices in Psychological Science,
#' 3*(4), 484-501. \doi{10.1177/2515245920951747}
#'
#' Green, S. B., & Yang, Y. (2009). Reliability of summed item scores using
#' structural equation modeling: An alternative to coefficient alpha.
#' *Psychometrika, 74*(1), 155-167. \doi{10.1007/s11336-008-9099-3}
#'
#' Kelley, K., & Pornprasertmanit, S. (2016). Confidence intervals for
#' population reliability coefficients: Evaluation of methods,
#' recommendations, and software for composite measures.
#' *Psychological Methods, 21*(1), 69-92. \doi{10.1037/a0040086}
#'
#' McNeish, D. (2018). Thanks coefficient alpha, we'll take it from here.
#' *Psychological Methods, 23*(3), 412-433. \doi{10.1037/met0000144}
#'
#' Sijtsma, K. (2009). On the use, the misuse, and the very limited usefulness
#' of Cronbach's alpha. *Psychometrika, 74*(1), 107-120.
#' \doi{10.1007/s11336-008-9101-0}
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
#' rel <- nomo_reliability(cfa)
#' summary(rel)
#' rel$decision_log
#'
#' \donttest{
#' # Bootstrap intervals refit the same CFA repeatedly; use more resamples
#' # (for example 1000) for final reporting.
#' rel_ci <- nomo_reliability(cfa, ci = "bootstrap", ci_boot = 50, ci_seed = 2026)
#' summary(rel_ci)
#' }
nomo_reliability <- function(fit,
                             obs.var = TRUE,
                             ordinal_scale = TRUE,
                             include_alpha = TRUE,
                             ci = c("none", "bootstrap"),
                             ci_level = 0.95,
                             ci_boot = 1000L,
                             ci_seed = NULL,
                             ci_ncpus = 1L,
                             guidance = nomo_defaults()) {
  if (!is.logical(obs.var) || length(obs.var) != 1L || is.na(obs.var)) {
    stop("`obs.var` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(ordinal_scale) || length(ordinal_scale) != 1L ||
      is.na(ordinal_scale)) {
    stop("`ordinal_scale` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(include_alpha) || length(include_alpha) != 1L ||
      is.na(include_alpha)) {
    stop("`include_alpha` must be TRUE or FALSE.", call. = FALSE)
  }

  ci <- nomo_match_arg(ci)
  # Checked before any coercion: a vector, a string, or a fraction was once
  # silently cut to its first element or truncated (#145).
  if (!is.numeric(ci_level) || length(ci_level) != 1L || !is.finite(ci_level) ||
        ci_level <= 0 || ci_level >= 1) {
    stop("`ci_level` must be one number strictly between 0 and 1.", call. = FALSE)
  }
  ci_level <- as.numeric(ci_level)
  if (!is.numeric(ci_boot) || length(ci_boot) != 1L || !is.finite(ci_boot) ||
        ci_boot != round(ci_boot) || ci_boot < 20) {
    stop("`ci_boot` must be one whole number of at least 20.", call. = FALSE)
  }
  ci_boot <- as.integer(ci_boot)
  if (!is.null(ci_seed)) {
    if (!is.numeric(ci_seed) || length(ci_seed) != 1L || !is.finite(ci_seed) ||
          ci_seed != round(ci_seed) || abs(ci_seed) > .Machine$integer.max) {
      stop("`ci_seed` must be NULL or one finite whole number.", call. = FALSE)
    }
    ci_seed <- as.integer(ci_seed)
  }
  if (!is.numeric(ci_ncpus) || length(ci_ncpus) != 1L || !is.finite(ci_ncpus) ||
        ci_ncpus < 1 || ci_ncpus != round(ci_ncpus)) {
    stop("`ci_ncpus` must be one whole number of at least 1.", call. = FALSE)
  }
  ci_ncpus <- as.integer(ci_ncpus)

  guidance <- nomo_guidance_complete(guidance)
  reference <- nomo_guidance_value(guidance, "reliability_reference")
  nomo_defaults_check_safeguards(guidance)
  fit_info <- nomo_measurement_fit(fit)
  type_context <- nomo_reliability_item_types(fit_info)

  mixed <- type_context[type_context$indicator_type == "mixed", , drop = FALSE]
  if (nrow(mixed)) {
    stop(
      paste0(
        "Reliability is not computed for a composite that mixes ordered and continuous indicators. Mixed construct(s): ",
        paste(mixed$construct, collapse = ", "),
        ". `semTools::compRelSEM()` does not define this coefficient for mixed indicator types."
      ),
      call. = FALSE
    )
  }

  omega_engine <- tryCatch(
    semTools::compRelSEM(
      fit_info$fit,
      obs.var = obs.var,
      tau.eq = FALSE,
      ord.scale = ordinal_scale,
      simplify = TRUE
    ),
    error = function(e) {
      stop(
        paste0("Omega/composite-reliability estimation failed: ", conditionMessage(e)),
        call. = FALSE
      )
    }
  )

  # Alpha is deliberately secondary, and its estimand must remain explicit.
  # Current semTools does not permit tau.eq = TRUE together with
  # ord.scale = TRUE for ordered composites.  That combination would conflate
  # alpha for observed integer-scored categories with the model-based
  # latent-response framework used by the ordered CFA.  We therefore compute
  # alpha only where the requested estimand is defined by the fitted model.
  alpha_engine <- NULL
  # Keep a stable zero-row schema so downstream availability checks are
  # warning-free when alpha is intentionally not estimated.
  alpha_tbl <- tibble::tibble(
    construct = character(),
    block = character(),
    metric = character(),
    estimate = numeric()
  )
  alpha_status <- tibble::tibble(
    construct = type_context$construct,
    indicator_type = type_context$indicator_type,
    requested = rep(include_alpha, nrow(type_context)),
    available = rep(FALSE, nrow(type_context)),
    score_scale = rep(NA_character_, nrow(type_context)),
    reason = rep(if (include_alpha) "" else "Coefficient alpha was not requested.", nrow(type_context))
  )

  if (include_alpha) {
    ordered_constructs <- type_context$construct[
      type_context$indicator_type == "ordered"
    ]
    continuous_constructs <- type_context$construct[
      type_context$indicator_type == "continuous"
    ]

    if (length(ordered_constructs) && ordinal_scale) {
      # For models containing continuous factors as well, semTools >= 0.5-9
      # allows tau.eq to name only the composites for which alpha is requested.
      # Ordered composites are intentionally skipped on the observed ordinal
      # scale rather than forcing a non-equivalent alternative.
      if (length(continuous_constructs)) {
        alpha_engine <- tryCatch(
          semTools::compRelSEM(
            fit_info$fit,
            obs.var = obs.var,
            tau.eq = continuous_constructs,
            ord.scale = TRUE,
            simplify = TRUE
          ),
          error = function(e) {
            stop(
              paste0("Coefficient-alpha estimation failed for continuous composites: ", conditionMessage(e)),
              call. = FALSE
            )
          }
        )
        alpha_tbl <- nomo_reliability_tidy(alpha_engine, metric = "alpha", construct_names = fit_info$latent_names)
        alpha_tbl <- alpha_tbl[
          alpha_tbl$construct %in% continuous_constructs,
          ,
          drop = FALSE
        ]
      }

      continuous_idx <- alpha_status$construct %in% continuous_constructs
      alpha_status$available[continuous_idx] <-
        alpha_status$construct[continuous_idx] %in% alpha_tbl$construct
      alpha_status$score_scale[continuous_idx] <- "observed_continuous"
      alpha_status$reason[continuous_idx] <- ifelse(
        alpha_status$available[continuous_idx],
        paste(
          "Alpha was computed for the continuous composite as a secondary statistic.",
          "Its reliability interpretation still depends on essential tau-equivalence."
        ),
        paste(
          "Alpha was requested for the continuous composite but was not returned by the reliability engine.",
          "Inspect the fitted model and engine output before interpretation."
        )
      )

      alpha_status$available[alpha_status$construct %in% ordered_constructs] <- FALSE
      alpha_status$score_scale[alpha_status$construct %in% ordered_constructs] <- "observed_ordinal"
      alpha_status$reason[alpha_status$construct %in% ordered_constructs] <- paste(
        "Observed-scale alpha is not computed from an ordered-indicator CFA.",
        "Current semTools intentionally disallows ord.scale = TRUE with tau-equivalent alpha for ordered composites because that is a different scoring analysis from model-based ordinal reliability.",
        "Use the observed-scale omega estimate as the primary reliability evidence; calculate observed-score alpha separately only when that estimand is substantively required."
      )
    } else {
      alpha_engine <- tryCatch(
        semTools::compRelSEM(
          fit_info$fit,
          obs.var = obs.var,
          tau.eq = TRUE,
          ord.scale = ordinal_scale,
          simplify = TRUE
        ),
        error = function(e) {
          stop(
            paste0("Coefficient-alpha estimation failed: ", conditionMessage(e)),
            call. = FALSE
          )
        }
      )
      alpha_tbl <- nomo_reliability_tidy(alpha_engine, metric = "alpha", construct_names = fit_info$latent_names)
      alpha_status$available <- alpha_status$construct %in% alpha_tbl$construct
      alpha_status$score_scale <- ifelse(
        alpha_status$indicator_type == "ordered",
        "latent_response",
        "observed_continuous"
      )
      # The reason follows what was returned, not only the indicator type.
      alpha_status$reason <- ifelse(
        !alpha_status$available,
        paste(
          "Alpha was requested but was not returned by the reliability engine.",
          "Inspect the fitted model and engine output before interpretation."
        ),
        ifelse(
          alpha_status$indicator_type == "ordered",
          paste(
            "Alpha is calculated on the polychoric/latent-response scale.",
            "This is not alpha for the observed summed ordinal score and should be labeled accordingly."
          ),
          paste(
            "Alpha was computed for the continuous composite as a secondary statistic.",
            "Its reliability interpretation depends on essential tau-equivalence."
          )
        )
      )
    }
  }

  # A factor with one indicator has no internal-consistency reliability: the
  # model cannot separate that indicator's true-score variance from its error
  # variance, and semTools reports no composite for it (#145).
  single_indicator <- type_context$construct[type_context$n_items == 1L]
  single_indicator_reason <- paste(
    "No reliability is estimated for a single-indicator factor: with one",
    "indicator, the model cannot separate its true-score variance from its",
    "error variance."
  )
  alpha_status$reason[alpha_status$construct %in% single_indicator] <-
    single_indicator_reason

  omega_tbl <- nomo_reliability_tidy(omega_engine, metric = "omega", construct_names = fit_info$latent_names)

  evidence <- dplyr::bind_rows(omega_tbl, alpha_tbl)
  if (!nrow(evidence)) {
    stop(
      "Reliability coefficients were returned by the engine but could not be converted to a tidy result.",
      call. = FALSE
    )
  }

  evidence$reference <- reference
  evidence$attention <- ifelse(
    !is.finite(evidence$estimate) |
      evidence$estimate < 0 |
      evidence$estimate > 1,
    "concern",
    ifelse(evidence$estimate < reference, "review", "info")
  )

  # The reference prints as the coefficient does (#144), and a value just
  # below it shows the decimals that tell them apart.
  reference_shown <- nomo_present_stat(reference, "reliability")
  evidence$interpretation <- vapply(seq_len(nrow(evidence)), function(i) {
    metric <- evidence$metric[[i]]
    estimate <- evidence$estimate[[i]]
    label <- if (identical(metric, "alpha")) "Alpha" else "Omega"
    shown <- nomo_present_stat(estimate, "reliability", reference = reference)

    if (!is.finite(estimate) || estimate < 0 || estimate > 1) {
      # The coefficient and its value are named, so a guided run's flag says
      # which it is (usefulness-15).
      core <- paste(
        if (is.finite(estimate)) {
          paste0(label, " (", shown, ") is outside the 0 to 1 range of a reliability coefficient.")
        } else {
          paste(label, "could not be computed.")
        },
        "Inspect model admissibility, coding, and the measurement model before interpretation."
      )
    } else if (estimate < reference) {
      core <- paste0(
        label, " (", shown, ") is below the configured review reference (",
        reference_shown,
        "). This is a prompt to investigate score precision for the intended use, not an automatic scale-revision rule."
      )
    } else {
      core <- paste0(
        label, " (", shown, ") is at or above the configured review reference (",
        reference_shown,
        "). This contributes evidence of score consistency for this sample/model but does not establish construct validity."
      )
    }

    if (identical(metric, "alpha")) {
      paste(
        core,
        "Alpha is secondary here because its reliability interpretation relies on stronger assumptions, including essential tau-equivalence, than a general congeneric CFA."
      )
    } else {
      core
    }
  }, character(1))

  evidence$ci_lower <- NA_real_
  evidence$ci_upper <- NA_real_
  evidence$ci_n_success <- NA_integer_

  ci_status <- tibble::tibble(
    method = ci,
    level = ci_level,
    requested_draws = if (identical(ci, "bootstrap")) ci_boot else 0L,
    min_successful_draws = NA_integer_,
    available = FALSE,
    seed = if (is.null(ci_seed)) NA_integer_ else ci_seed,
    workers = if (identical(ci, "bootstrap")) ci_ncpus else NA_integer_,
    reason = if (identical(ci, "none")) {
      "Bootstrap confidence intervals were not requested."
    } else {
      ""
    }
  )

  if (identical(ci, "bootstrap")) {
    ci_result <- nomo_reliability_bootstrap_ci(
      fit_info = fit_info,
      evidence = evidence,
      type_context = type_context,
      obs.var = obs.var,
      ordinal_scale = ordinal_scale,
      include_alpha = include_alpha,
      level = ci_level,
      R = ci_boot,
      seed = ci_seed,
      ncpus = ci_ncpus,
      # lavaan keeps no cases for a model fitted from a covariance matrix.
      raw_data = !is.null(tryCatch(
        lavaan::lavInspect(fit_info$fit, "data"),
        error = function(e) NULL
      ))
    )

    if (nrow(ci_result$intervals)) {
      point_key <- paste(evidence$metric, evidence$construct, evidence$block, sep = "::")
      ci_key <- paste(
        ci_result$intervals$metric,
        ci_result$intervals$construct,
        ci_result$intervals$block,
        sep = "::"
      )
      idx <- match(point_key, ci_key)
      matched <- !is.na(idx)
      evidence$ci_lower[matched] <- ci_result$intervals$ci_lower[idx[matched]]
      evidence$ci_upper[matched] <- ci_result$intervals$ci_upper[idx[matched]]
      evidence$ci_n_success[matched] <- ci_result$intervals$n_success[idx[matched]]
    }
    ci_status <- ci_result$status
  }

  fit_context <- nomo_reliability_fit_context(
    fit_info$fit, guidance, fit_info$wrapper$fit_measures_all
  )
  model_strain <- FALSE
  if (nrow(fit_context) && "attention" %in% names(fit_context)) {
    model_strain <- any(fit_context$attention %in% c("review", "concern"), na.rm = TRUE)
  }
  improper <- identical(fit_info$post_check, FALSE)

  references <- tibble::tibble(
    topic = c(
      "omega_over_alpha",
      "omega_selection",
      "model_misspecification",
      "ordinal_reliability",
      "reliability_uncertainty"
    ),
    citation = c(
      "Dunn, Baguley, & Brunsden (2014)",
      "Flora (2020)",
      "Bell, Chalmers, & Flora (2024)",
      "Green & Yang (2009); semTools::compRelSEM()",
      "Kelley & Pornprasertmanit (2016)"
    ),
    purpose = c(
      "Use model-based omega rather than mechanically relying on alpha.",
      "Choose the omega coefficient to match the target score and measurement model.",
      "Interpret model-based reliability in light of measurement-model specification and fit.",
      "For ordered composites, distinguish the actual observed ordinal-score scale from the latent-response scale.",
      "Report interval estimates when sampling uncertainty matters; bootstrap intervals are explicit rather than silently expensive."
    )
  )

  log <- nomo_log_new()
  log <- nomo_log_add(
    log,
    stage = "reliability",
    object = "measurement_model",
    metric = "coefficient_choice",
    reference = "Dunn et al. (2014); Flora (2020)",
    severity = "info",
    observation = paste(
      "Model-based omega is the primary reliability coefficient.",
      "Alpha is secondary when requested."
    ),
    recommendation = "Interpret reliability for the intended score and fitted measurement model rather than selecting the largest coefficient.",
    rationale = "A congeneric CFA generally does not justify treating coefficient alpha as the default reliability estimator."
  )

  ordered_constructs <- type_context$construct[type_context$indicator_type == "ordered"]
  if (length(ordered_constructs)) {
    log <- nomo_log_add(
      log,
      stage = "reliability",
      object = paste(ordered_constructs, collapse = ", "),
      metric = "ordinal_scale",
      reference = "Green & Yang (2009); semTools::compRelSEM()",
      severity = "info",
      observation = if (ordinal_scale) {
        paste(
          "Reliability for all-ordered composites is estimated on the actual ordinal-score scale",
          "using the Green-Yang correction implemented by semTools."
        )
      } else {
        paste(
          "Reliability for all-ordered composites is estimated on the latent-response scale.",
          "That coefficient describes a hypothetical continuous response composite, not the observed summed ordinal score."
        )
      },
      recommendation = if (ordinal_scale) {
        "Use this coefficient when the practical score is formed from the observed ordinal responses."
      } else {
        "Label the latent-response-scale interpretation explicitly in reports."
      },
      rationale = "Observed ordinal scores and their underlying latent responses are different score scales."
    )

    # Same model, same fit, same standardized loadings; only the latent-response
    # coefficients change with the parameterization (#145).
    if (!ordinal_scale && nomo_measurement_theta(fit_info)) {
      log <- nomo_log_add(
        log,
        stage = "reliability",
        object = paste(ordered_constructs, collapse = ", "),
        metric = "parameterization",
        reference = "lavaan parameterization = \"theta\"",
        severity = "review",
        observation = paste(
          "The model was fitted with lavaan's theta parameterization. The",
          "latent-response omega and alpha are computed in the model's",
          "unstandardized metric, so they differ from those of a",
          "delta-parameterized fit of the same model, whose fit and",
          "standardized loadings are identical."
        ),
        recommendation = paste(
          "Refit with `parameterization = \"delta\"` before reporting",
          "latent-response coefficients, or report the observed-score omega",
          "(`ordinal_scale = TRUE`), which is the same under either",
          "parameterization."
        ),
        rationale = "A coefficient should not depend on an identification choice that leaves the model unchanged."
      )
    }
  }

  if (length(single_indicator)) {
    log <- nomo_log_add(
      log,
      stage = "reliability",
      object = paste(single_indicator, collapse = ", "),
      metric = "single_indicator_factor",
      value = length(single_indicator),
      reference = "semTools::compRelSEM()",
      severity = "info",
      observation = single_indicator_reason,
      recommendation = paste(
        "If this score's precision matters, take its reliability from another",
        "source, such as a test-retest study or a published estimate, and",
        "report where it came from."
      ),
      rationale = "A coefficient is reported only where the fitted model defines it."
    )
  }

  if (model_strain || improper) {
    log <- nomo_log_add(
      log,
      stage = "reliability",
      object = "measurement_model",
      metric = "model_dependence",
      reference = "Bell, Chalmers, & Flora (2024)",
      severity = if (improper) "concern" else "review",
      observation = if (improper) {
        paste(
          "lavaan's post-fitting admissibility check did not pass.",
          "Model-based reliability can be distorted by an improper or misspecified solution."
        )
      } else {
        paste(
          "At least one CFA fit reference is flagged for review.",
          "Model-based omega is conditional on the adequacy of the fitted measurement model."
        )
      },
      recommendation = "Investigate the CFA before treating the reliability coefficient as stable evidence.",
      rationale = "Simulation work shows omega can be biased when the measurement model is misspecified."
    )
  }

  # Indicators that load against their factor, as unrecoded reverse-keyed
  # items do, count against it in the sum omega and alpha describe, which can
  # take both toward 0 or below (usefulness-02).
  log <- nomo_reliability_signs_log(log, nomo_cfa_against_items(fit_info$fit), "reliability")

  if (include_alpha) {
    skipped_alpha <- alpha_status[!alpha_status$available, , drop = FALSE]
    computed_alpha <- alpha_status[alpha_status$available, , drop = FALSE]

    if (nrow(computed_alpha)) {
      log <- nomo_log_add(
        log,
        stage = "reliability",
        object = paste(computed_alpha$construct, collapse = ", "),
        metric = "alpha_assumptions",
        reference = "Dunn et al. (2014); Flora (2020)",
        severity = "info",
        observation = paste(
          "Coefficient alpha is shown for familiarity and comparison where its requested estimand is defined.",
          "nomologR does not infer essential tau-equivalence merely because alpha is large."
        ),
        recommendation = "Report alpha only with its assumptions and alongside the primary model-based reliability estimate.",
        rationale = "A high alpha can occur even when the measurement model or construct interpretation is problematic."
      )
    }

    if (nrow(skipped_alpha)) {
      for (j in seq_len(nrow(skipped_alpha))) {
        log <- nomo_log_add(
          log,
          stage = "reliability",
          object = skipped_alpha$construct[[j]],
          metric = "alpha_availability",
          reference = "semTools::compRelSEM(); Green & Yang (2009)",
          severity = "info",
          observation = skipped_alpha$reason[[j]],
          recommendation = paste(
            "Do not substitute a numerically different alpha definition without stating the score scale and estimand.",
            "Use the model-based omega result as the primary reliability evidence."
          ),
          rationale = "The package discloses an unavailable secondary coefficient rather than silently changing the reliability estimand."
        )
      }
    }
  }

  for (i in seq_len(nrow(evidence))) {
    sev <- switch(
      evidence$attention[[i]],
      concern = "concern",
      review = "review",
      "info"
    )
    log <- nomo_log_add(
      log,
      stage = "reliability",
      object = evidence$construct[[i]],
      metric = evidence$metric[[i]],
      value = evidence$estimate[[i]],
      reference = paste0("configured review reference = ", reference_shown),
      severity = sev,
      observation = evidence$interpretation[[i]],
      recommendation = if (sev == "info") {
        "Carry this reliability evidence forward with dimensionality, fit, validity, and intended-score context."
      } else {
        "Inspect score purpose, indicator quality, dimensionality, and CFA evidence before changing the scale."
      },
      decision = "",
      rationale = "Reference values trigger review; they do not create automatic retain/delete or valid/invalid decisions."
    )
  }

  # The draws depend on the worker count as well as the seed, so both belong in
  # the record a report carries: with only the seed, a reader rerunning the
  # analysis on a different number of workers would get different intervals and
  # no way to know why.
  # Requested intervals that could not be computed are disclosed, as an
  # unavailable HTMT is (#145).
  if (identical(ci, "bootstrap") && !isTRUE(ci_status$available[[1L]])) {
    log <- nomo_log_add(
      log,
      stage = "reliability",
      object = "uncertainty",
      metric = "bootstrap_ci",
      reference = "lavaan::bootstrapLavaan()",
      severity = "review",
      observation = paste(
        "Bootstrap intervals were requested but are not available:",
        ci_status$reason[[1L]]
      ),
      recommendation = paste(
        "Report the point estimates without intervals, or resolve the stated",
        "problem and rerun."
      ),
      rationale = "Unavailable evidence should be disclosed, not manufactured by changing the analysis."
    )
  }

  # Nothing was drawn from a model without raw data.
  if (identical(ci, "bootstrap") && !is.na(ci_status$min_successful_draws[[1L]])) {
    seed_text <- if (is.null(ci_seed)) "no seed" else paste("seed", ci_seed)
    workers_text <- if (ci_ncpus == 1L) {
      "serially"
    } else {
      sprintf("on %d snow workers", ci_ncpus)
    }
    log <- nomo_log_add(
      log,
      stage = "reliability",
      object = "uncertainty",
      metric = "bootstrap_reproducibility",
      value = ci_ncpus,
      reference = "lavaan::bootstrapLavaan(); draws depend on seed and worker count",
      severity = if (is.null(ci_seed)) "review" else "info",
      observation = sprintf(
        "%d bootstrap resamples were drawn with %s, %s.",
        ci_boot, seed_text, workers_text
      ),
      recommendation = if (is.null(ci_seed)) {
        paste(
          "No seed was set, so these intervals cannot be reproduced exactly.",
          "Set `ci_seed` if the intervals will be reported."
        )
      } else {
        paste(
          "These intervals are reproducible with the same seed and the same",
          "number of workers. A different worker count draws different",
          "resamples, so intervals will differ slightly."
        )
      }
    )
  }

  omega_tbl <- evidence[evidence$metric == "omega", c(
    "construct", "block", "metric", "estimate",
    "ci_lower", "ci_upper", "ci_n_success"
  ), drop = FALSE]
  alpha_tbl <- evidence[evidence$metric == "alpha", c(
    "construct", "block", "metric", "estimate",
    "ci_lower", "ci_upper", "ci_n_success"
  ), drop = FALSE]

  out <- list(
    call = match.call(),
    source = fit_info$source,
    ordered = fit_info$ordered,
    item_type_context = type_context,
    obs.var = obs.var,
    ordinal_scale = ordinal_scale,
    include_alpha = include_alpha,
    ci = ci,
    ci_level = ci_level,
    ci_boot = ci_boot,
    ci_seed = ci_seed,
    ci_ncpus = ci_ncpus,
    ci_status = ci_status,
    omega_engine = omega_engine,
    alpha_engine = alpha_engine,
    alpha_status = alpha_status,
    omega = omega_tbl,
    alpha = alpha_tbl,
    evidence = evidence,
    fit_context = fit_context,
    model_strain = model_strain,
    improper_solution = improper,
    references = references,
    decision_log = log,
    guidance = guidance,
    fit = fit_info$fit
  )
  class(out) <- c("nomo_reliability", "list")
  out
}


# A concern for each factor with indicators that load against it, as
# unrecoded reverse-keyed items do (usefulness-02), for nomo_reliability() and
# nomo_validity(). `against` is from nomo_cfa_against_items(). `reversed` names
# the factors most of whose loadings are negative, which run opposite to most
# of their items, so their correlations with other factors change sign.
nomo_reliability_signs_log <- function(log, against, stage, reversed = character()) {
  for (f in names(against)) {
    items <- against[[f]]
    n <- length(items)
    found <- sprintf(
      "%s %s on %s with the opposite sign to its other indicators.",
      nomo_present_or(items, "and"), nomo_present_noun(n, "loads", "load"), f
    )
    log <- nomo_log_add(
      log, stage = stage, object = f, metric = "loading_signs", value = n,
      reference = "The indicators of a reflective factor load on it with one sign",
      severity = "concern",
      observation = if (identical(stage, "reliability")) {
        paste(found, "Omega and alpha describe the unit-weighted sum, in which",
              nomo_present_noun(n, "this item counts", "these items count"),
              "against the factor.")
      } else {
        paste0(
          found, " AVE and HTMT do not depend on the signs, but a unit-weighted ",
          "sum, omega, and alpha count ", nomo_present_noun(n, "it", "them"),
          " against the factor.",
          if (f %in% reversed) {
            sprintf(
              paste(
                " Most of %s's loadings are negative, so %s runs opposite to most",
                "of its items, and its correlations with other factors change sign."
              ),
              f, f
            )
          }
        )
      },
      recommendation = paste(
        "Recode reverse-keyed items, refit the CFA, and estimate",
        if (identical(stage, "reliability")) "reliability again." else "the evidence again."
      ),
      rationale = "A score adds its items as they are coded, whatever sign the model gives them."
    )
  }
  log
}
