# Reliability uncertainty helpers ---------------------------------------------

# The bootstrap arguments nomo_reliability() and nomo_validity() share, checked
# before any coercion: a vector, a string, or a fraction was once silently cut
# to its first element or truncated (#145).
nomo_bootstrap_settings <- function(ci_level, ci_boot, ci_seed, ci_ncpus) {
  if (!is.numeric(ci_level) || length(ci_level) != 1L || !is.finite(ci_level) ||
        ci_level <= 0 || ci_level >= 1) {
    stop("`ci_level` must be one number strictly between 0 and 1.", call. = FALSE)
  }
  if (!is.numeric(ci_boot) || length(ci_boot) != 1L || !is.finite(ci_boot) ||
        ci_boot != round(ci_boot) || ci_boot < 20) {
    stop("`ci_boot` must be one whole number of at least 20.", call. = FALSE)
  }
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
  list(level = as.numeric(ci_level), R = as.integer(ci_boot), seed = ci_seed,
       ncpus = as.integer(ci_ncpus))
}


nomo_reliability_boot_stat <- function(fit,
                                       expected_keys,
                                       construct_names,
                                       type_context,
                                       obs.var,
                                       ordinal_scale,
                                       include_alpha) {
  out <- stats::setNames(rep(NA_real_, length(expected_keys)), expected_keys)

  omega_engine <- tryCatch(
    semTools::compRelSEM(
      fit,
      obs.var = obs.var,
      tau.eq = FALSE,
      ord.scale = ordinal_scale,
      simplify = TRUE
    ),
    error = function(e) NULL
  )
  omega_tbl <- if (is.null(omega_engine)) {
    tibble::tibble()
  } else {
    nomo_reliability_tidy(
      omega_engine,
      metric = "omega",
      construct_names = construct_names
    )
  }

  alpha_tbl <- tibble::tibble(
    construct = character(),
    block = character(),
    metric = character(),
    estimate = numeric()
  )

  if (isTRUE(include_alpha)) {
    ordered_constructs <- type_context$construct[
      type_context$indicator_type == "ordered"
    ]
    continuous_constructs <- type_context$construct[
      type_context$indicator_type == "continuous"
    ]

    if (length(ordered_constructs) && isTRUE(ordinal_scale)) {
      if (length(continuous_constructs)) {
        alpha_engine <- tryCatch(
          semTools::compRelSEM(
            fit,
            obs.var = obs.var,
            tau.eq = continuous_constructs,
            ord.scale = TRUE,
            simplify = TRUE
          ),
          error = function(e) NULL
        )
        if (!is.null(alpha_engine)) {
          alpha_tbl <- nomo_reliability_tidy(
            alpha_engine,
            metric = "alpha",
            construct_names = construct_names
          )
          if (nrow(alpha_tbl)) {
            alpha_tbl <- alpha_tbl[
              alpha_tbl$construct %in% continuous_constructs,
              ,
              drop = FALSE
            ]
          }
        }
      }
    } else {
      alpha_engine <- tryCatch(
        semTools::compRelSEM(
          fit,
          obs.var = obs.var,
          tau.eq = TRUE,
          ord.scale = ordinal_scale,
          simplify = TRUE
        ),
        error = function(e) NULL
      )
      if (!is.null(alpha_engine)) {
        alpha_tbl <- nomo_reliability_tidy(
          alpha_engine,
          metric = "alpha",
          construct_names = construct_names
        )
      }
    }
  }

  tidy <- dplyr::bind_rows(omega_tbl, alpha_tbl)
  if (!nrow(tidy)) return(out)

  keys <- paste(tidy$metric, tidy$construct, tidy$block, sep = "::")
  idx <- match(keys, expected_keys)
  keep <- !is.na(idx) & is.finite(tidy$estimate)
  out[idx[keep]] <- tidy$estimate[keep]
  out
}


nomo_reliability_bootstrap_ci <- function(fit_info,
                                          evidence,
                                          type_context,
                                          obs.var,
                                          ordinal_scale,
                                          include_alpha,
                                          level,
                                          R,
                                          seed,
                                          ncpus = 1L,
                                          raw_data = TRUE) {
  expected_keys <- paste(
    evidence$metric, evidence$construct, evidence$block, sep = "::"
  )

  empty_intervals <- tibble::tibble(
    construct = evidence$construct,
    block = evidence$block,
    metric = evidence$metric,
    ci_lower = rep(NA_real_, nrow(evidence)),
    ci_upper = rep(NA_real_, nrow(evidence)),
    n_success = rep(0L, nrow(evidence))
  )

  status <- function(available, min_success, reason) {
    tibble::tibble(
      method = "bootstrap",
      level = level,
      requested_draws = R,
      min_successful_draws = as.integer(min_success),
      available = isTRUE(available),
      seed = if (is.null(seed)) NA_integer_ else as.integer(seed),
      workers = as.integer(ncpus),
      reason = reason
    )
  }

  # A model fitted from a covariance matrix has no cases to resample. lavaan
  # would fail with a message about an argument it uses internally (#145).
  if (!isTRUE(raw_data)) {
    return(list(
      intervals = empty_intervals,
      status = status(
        FALSE, NA_integer_,
        "Bootstrap intervals need the raw data; this model was fitted from a covariance matrix."
      )
    ))
  }

  bootstrap <- function() {
    lavaan::bootstrapLavaan(
      fit_info$fit,
      R = R,
      type = "ordinary",
      FUN = statistic,
      # snow rather than multicore, because forking is unavailable on Windows
      # and one backend everywhere keeps results comparable across platforms.
      parallel = if (ncpus > 1L) "snow" else "no",
      ncpus = ncpus,
      iseed = seed,
      expected_keys = expected_keys,
      construct_names = fit_info$latent_names,
      type_context = type_context,
      obs.var = obs.var,
      ordinal_scale = ordinal_scale,
      include_alpha = include_alpha
    )
  }
  # With a seed, the bootstrap runs inside withr::with_seed(), which puts the
  # session's random-number state back as it was afterwards, whatever lavaan's
  # version does and also when the bootstrap fails or is interrupted. lavaan
  # still seeds the draws itself from `iseed`, so the intervals are the ones
  # it gives without withr. What withr's seed adds is a state for the length
  # of the call in a session that had none: without one,
  # parallel::clusterSetRNGStream(), which lavaan calls for snow workers,
  # leaves the session on the L'Ecuyer-CMRG generator. Without a seed, the
  # draws use the session's stream as it stands.
  #
  # lavaan calls FUN on the fitted model once before the resamples and then on
  # each resample whose model converges. The first call is not counted, so a
  # serial bootstrap counts the R resamples, one fewer for each that fails.
  # Workers in other processes cannot update this console's bar, so a
  # bootstrap on workers shows none and FUN is passed as it is.
  bar <- if (ncpus <= 1L) nomo_progress_start(R, "Reliability bootstrap: resamples")
  statistic <- nomo_progress_counting(bar, nomo_reliability_boot_stat, skip = 1L)
  draws <- tryCatch(
    if (is.null(seed)) {
      bootstrap()
    } else {
      withr::with_seed(seed, bootstrap())
    },
    error = function(e) e
  )
  nomo_progress_done(bar)

  if (inherits(draws, "error")) {
    return(list(
      intervals = empty_intervals,
      status = status(FALSE, 0L, paste0("Bootstrap failed: ", conditionMessage(draws)))
    ))
  }

  draws <- as.matrix(draws)
  if (!nrow(draws) || ncol(draws) != length(expected_keys)) {
    return(list(
      intervals = empty_intervals,
      status = status(
        FALSE, 0L,
        "Bootstrap draws could not be aligned with the reported reliability coefficients."
      )
    ))
  }

  if (is.null(colnames(draws)) || any(!nzchar(colnames(draws)))) {
    colnames(draws) <- expected_keys
  }

  alpha <- (1 - level) / 2
  probs <- c(alpha, 1 - alpha)

  vals_by_key <- lapply(expected_keys, function(key) {
    # A key with no column of draws matches NA, which selects a column of NA
    # values; the finite filter drops them, so the key has no draws.
    vals <- draws[, match(key, colnames(draws))]
    vals <- vals[is.finite(vals)]
    if (length(vals) >= 10L) {
      q <- stats::quantile(vals, probs = probs, names = FALSE, type = 7)
      c(lo = q[[1L]], hi = q[[2L]], n = length(vals))
    } else {
      c(lo = NA_real_, hi = NA_real_, n = length(vals))
    }
  })
  mat <- do.call(rbind, vals_by_key)

  intervals <- tibble::tibble(
    construct = evidence$construct,
    block = evidence$block,
    metric = evidence$metric,
    ci_lower = as.numeric(mat[, "lo"]),
    ci_upper = as.numeric(mat[, "hi"]),
    n_success = as.integer(mat[, "n"])
  )

  # nomo_reliability() stops before this when it has no coefficient, so there
  # is a row for each one.
  min_success <- min(intervals$n_success)
  available <- nrow(intervals) > 0L &&
    all(is.finite(intervals$ci_lower)) &&
    all(is.finite(intervals$ci_upper))

  reason <- if (available) {
    if (min_success < ceiling(0.8 * R)) {
      paste0(
        "Intervals were computed, but at least one coefficient used only ",
        min_success, " of ", R, " finite bootstrap draws."
      )
    } else ""
  } else {
    paste0(
      "At least one coefficient had too few finite bootstrap draws; minimum successful draws = ",
      min_success, " of ", R, "."
    )
  }

  list(
    intervals = intervals,
    status = status(available, min_success, reason)
  )
}
