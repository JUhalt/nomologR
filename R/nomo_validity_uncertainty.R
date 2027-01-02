# HTMT uncertainty helpers (#203) ----------------------------------------------
#
# nomo_validity(ci = "bootstrap") gives each HTMT2 and HTMT value a percentile
# interval from resampled cases. The arguments, the recorded seed, and the
# progress bar are those of nomo_reliability().
#
# Each resample repeats what semTools::htmt() does for the point estimate: the
# correlations of the indicators under the same missing-data handling and
# ordered settings, then the ratio. semTools computes the correlations again on
# every call, and they take most of the time, so here they are computed once
# for a resample and passed to semTools::htmt() as `sample.cov`, for HTMT2 and
# HTMT alike. Both ratios then come from the same resamples as well. For
# continuous indicators without missing values, and under listwise deletion,
# lavaan::lavCor() returns Pearson correlations, and stats::cor() gives the
# same ones in a fraction of the time. The model is passed as lavaan's parameter
# table, which saves parsing it for every ratio.
# tests/testthat/test-nomo-validity-ci.R compares all of this with
# semTools::htmt() on the data.


# The HTMT-family values of one resample, `rows` of `data`: the pairs of each
# method in turn, in the order of nomo_matrix_pairs(). A resample that fails
# keeps its NA values and the reason; one that only warns keeps the warning
# beside its values.
#
# `used` marks the correlations that a ratio with an estimate rests on, over the
# columns of `data`. A resample fails only when one of these has no case with
# both indicators. In a planned-missing design, others never have one (#207).
#
# Nothing here calls another function of this package, so that a worker needs
# only lavaan and semTools (nomo_validity_boot_workers()).
nomo_validity_boot_stat <- function(rows, data, model, missing, ordered, methods,
                                    pearson, size, used = TRUE) {
  out <- list(values = rep(NA_real_, size), error = "", warning = "")
  text <- function(condition) {
    x <- sub("^lavaan->[^:]*:", "", conditionMessage(condition))
    sub("[.]+$", "", trimws(gsub("[[:space:]]+", " ", x)))
  }
  tryCatch({
    resample <- data[rows, , drop = FALSE]
    # For two indicators that no case has both of, lavaan::lavCor() gives a
    # correlation of exactly 0, not none, and HTMT2 would be 0 with it.
    if (!pearson && missing != "listwise" &&
        any(crossprod(!is.na(as.matrix(resample))) == 0 & used)) {
      stop("two indicators were never observed together")
    }
    withCallingHandlers(
      if (pearson) {
        r <- stats::cor(resample, use = "complete.obs")
      } else {
        # lavaan prints a table of the variables before some of its errors.
        utils::capture.output(
          r <- lavaan::lavCor(resample, missing = missing, ordered = ordered)
        )
      },
      warning = function(w) {
        # Only correlations that are not used have no joint case by now, and
        # that is known of the data, not news about this resample.
        if (!grepl("(zero|0%) coverage", text(w))) out$warning <<- text(w)
        invokeRestart("muffleWarning")
      }
    )
    # semTools::htmt() averages over the correlations there are, so a missing
    # one would change what is estimated without a word.
    if (anyNA(r)) stop("a correlation was undefined, as for an indicator without variance")
    r <- matrix(r, nrow = ncol(resample),
                dimnames = list(colnames(resample), colnames(resample)))
    # A correlation that is zero up to rounding, as one of two-category items
    # can be, would give a ratio of a few thousand in place of an infinite one.
    r[abs(r) < 1e-12] <- 0
    out$values <- unlist(lapply(methods, function(method) {
      # The one warning says that the model is already a parameter table.
      ratio <- suppressWarnings(semTools::htmt(
        model = model, sample.cov = r, absolute = TRUE, htmt2 = method == "HTMT2"
      ))
      ratio[lower.tri(ratio)]
    }))
  }, error = function(e) out$error <<- text(e))
  out
}


# The same, shared among worker processes. The function is sent without this
# package's namespace, which the workers would otherwise load.
nomo_validity_boot_workers <- function(draws, ncpus, ...) {
  statistic <- nomo_validity_boot_stat
  environment(statistic) <- baseenv()
  cluster <- parallel::makePSOCKcluster(ncpus)
  on.exit(parallel::stopCluster(cluster))
  parallel::parLapply(cluster, draws, statistic, ...)
}


# One row describing the intervals, with the columns of nomo_reliability()'s
# `ci_status`.
nomo_validity_ci_status <- function(ci, settings, reason, available = FALSE,
                                    min_success = NA_integer_) {
  bootstrap <- identical(ci, "bootstrap")
  tibble::tibble(
    method = ci,
    level = settings$level,
    requested_draws = if (bootstrap) settings$R else 0L,
    min_successful_draws = as.integer(min_success),
    available = available,
    seed = if (is.null(settings$seed)) NA_integer_ else settings$seed,
    workers = if (bootstrap) settings$ncpus else NA_integer_,
    reason = reason
  )
}


# Percentile intervals for the HTMT-family values in `pairs`, the rows of the
# `discriminant` table. `inputs` is from nomo_validity_htmt_inputs() and
# `missing` the handling its point estimates used.
#
# A correlation of zero within a construct makes the denominator of HTMT2 zero,
# and the ratio infinite. Such a value is the largest there is, not a missing
# one: leaving it out would lower the upper limit, and so make two constructs
# look more separate. It is ranked with the others, and when there are enough
# of them the upper limit is infinite too. Only a ratio of 0 to 0 is undefined.
#
# An interval needs a value from at least half of the resamples. The
# resamples that fail are not a random part of them: they are the ones in which
# an indicator lost its variance or a correlation could not be estimated. Once
# they are the majority, the rest no longer describe how the ratio varies from
# sample to sample. With the 20 resamples `ci_boot` requires, half is also
# the 10 finite draws nomo_reliability() asks for.
#
# `estimated` says which rows of `pairs` have an estimate. The others get no
# interval and do not count as failures (#207). `used` is from
# nomo_validity_htmt_apart().
nomo_validity_bootstrap_ci <- function(pairs, inputs, missing, settings,
                                       estimated = rep(TRUE, nrow(pairs)), used = TRUE) {
  n <- nrow(inputs$data)
  R <- settings$R
  # nomo_run() announces its long steps, and listens for this so that it
  # announces only a bootstrap that runs. Without a listener it does nothing.
  signalCondition(structure(
    class = c("nomo_validity_bootstrap", "condition"),
    list(message = "The HTMT bootstrap starts.", call = NULL,
         methods = unique(pairs$method), resamples = R)
  ))
  draw <- function() lapply(seq_len(R), function(i) sample.int(n, replace = TRUE))
  # Every resample is drawn here, before the work is shared out, so the
  # intervals do not depend on the number of workers. The random numbers are
  # used for nothing else: with a seed, withr puts the session's state back as
  # soon as the resamples are drawn; without one, they use its stream as it
  # stands.
  draws <- if (is.null(settings$seed)) draw() else withr::with_seed(settings$seed, draw())

  pearson <- !length(inputs$ordered) &&
    (identical(missing, "listwise") || !anyNA(inputs$data))
  # Workers in other processes cannot update this console's bar, so a
  # bootstrap on workers shows none.
  bar <- if (settings$ncpus <= 1L) nomo_progress_start(R, "HTMT bootstrap: resamples")
  run <- if (settings$ncpus <= 1L) {
    function(...) lapply(draws, nomo_progress_counting(bar, nomo_validity_boot_stat), ...)
  } else {
    function(...) nomo_validity_boot_workers(draws, settings$ncpus, ...)
  }
  results <- tryCatch(
    run(
      data = if (pearson) as.matrix(inputs$data) else inputs$data,
      model = lavaan::lavaanify(inputs$model),
      missing = missing,
      ordered = if (length(inputs$ordered)) inputs$ordered,
      methods = unique(pairs$method),
      pearson = pearson,
      size = nrow(pairs),
      used = used
    ),
    error = function(e) e
  )
  nomo_progress_done(bar)

  intervals <- tibble::tibble(
    ci_lower = rep(NA_real_, nrow(pairs)), ci_upper = NA_real_, ci_n_success = 0L
  )
  # Each resample's own failure is part of its result, so this is a failure of
  # the workers.
  if (inherits(results, "error")) {
    return(list(intervals = intervals, status = nomo_validity_ci_status(
      "bootstrap", settings, min_success = 0L,
      reason = paste0("The bootstrap could not run: ", conditionMessage(results))
    )))
  }

  values <- matrix(unlist(lapply(results, `[[`, "values")), nrow = nrow(pairs))
  # What a resample gave for these rests on a correlation that is unknown.
  values[!estimated, ] <- NA_real_
  intervals$ci_n_success <- as.integer(rowSums(!is.na(values)))
  given <- intervals$ci_n_success >= R / 2
  tail <- (1 - settings$level) / 2
  for (i in which(given)) {
    limits <- stats::quantile(values[i, ], c(tail, 1 - tail), na.rm = TRUE,
                              names = FALSE, type = 7)
    intervals$ci_lower[[i]] <- limits[[1L]]
    intervals$ci_upper[[i]] <- limits[[2L]]
  }

  list(intervals = intervals, status = nomo_validity_ci_status(
    "bootstrap", settings, available = all(given[estimated]),
    min_success = min(intervals$ci_n_success[estimated]),
    reason = nomo_validity_boot_reason(
      values[estimated, , drop = FALSE], pairs$method[estimated],
      errors = vapply(results, `[[`, character(1), "error"),
      warnings = vapply(results, `[[`, character(1), "warning")
    )
  ))
}


# What happened in the resamples, in words: those left out, intervals not
# given, infinite values, and those kept with a warning. Empty when there is
# nothing to say. `values` has a row for each ratio, whose method is in
# `methods`, and a column for each resample.
nomo_validity_boot_reason <- function(values, methods, errors, warnings) {
  R <- ncol(values)
  commonest <- function(text) {
    paste0(" (most often: ", names(which.max(table(text[nzchar(text)]))), ")")
  }
  without <- colSums(is.na(values))
  failed <- sum(without > 0L)
  # A resample can leave one ratio without a value and give the others theirs.
  partly <- any(without > 0L & without < nrow(values))
  errors[without > 0L & !nzchar(errors)] <-
    "correlations of zero both within and between constructs left the ratio undefined"
  n_success <- rowSums(!is.na(values))
  missing <- sum(n_success < R / 2)
  infinite <- is.infinite(values)
  warnings <- warnings[without < nrow(values)]
  kept <- sum(nzchar(warnings))
  paste(c(
    if (failed > 0L) {
      sprintf(
        "%d of the %d resamples gave no value%s and %s left out%s%s.", failed, R,
        if (partly) " for at least one ratio" else "",
        nomo_present_noun(failed, "was", "were"),
        if (partly) " of that ratio's interval" else "", commonest(errors)
      )
    },
    if (missing > 0L) {
      paste0(
        "An interval needs a value from at least half of the resamples, so ",
        if (missing == length(n_success)) {
          "none is given."
        } else {
          sprintf("%d of %s %s none.", missing,
                  nomo_present_count(length(n_success), "ratio"),
                  nomo_present_noun(missing, "has", "have"))
        }
      )
    },
    if (any(infinite)) {
      sprintf(
        paste(
          "%s was infinite in %d of the %d resamples, because a correlation within",
          "a construct was zero; an infinite value is kept as the largest there is."
        ),
        nomo_present_or(unique(methods[rowSums(infinite) > 0L])),
        sum(colSums(infinite) > 0L), R
      )
    },
    if (kept > 0L) {
      sprintf("%s gave a warning and %s kept%s.", nomo_present_count(kept, "resample"),
              nomo_present_noun(kept, "was", "were"), commonest(warnings))
    }
  ), collapse = " ")
}


# Why intervals cannot be computed, or "". `computed` says whether there is an
# HTMT-family value to give one for.
#
# Cases in clusters are not independent: whole clusters would have to be
# resampled, and lavaan::lavInspect() does not say which cluster a case is in
# when the model has one level.
nomo_validity_ci_unavailable <- function(htmt, htmt_status, computed, fit) {
  if (identical(htmt, "none")) {
    return("The intervals are for HTMT2 and HTMT, and `htmt = \"none\"` asks for neither.")
  }
  if (!computed) {
    reasons <- unique(htmt_status$reason)
    return(paste(c("No HTMT2 or HTMT value was computed to give an interval for.",
                   reasons[nzchar(reasons)]), collapse = " "))
  }
  cluster <- lavaan::lavInspect(fit, "cluster")
  if (length(cluster)) {
    return(sprintf(
      paste(
        "The model was fitted with clustered cases (`cluster = \"%s\"`). Resampling",
        "single cases would treat them as independent and give intervals that are",
        "too narrow."
      ),
      cluster[[1L]]
    ))
  }
  ""
}


# What an interval says of the pair, added to its `interpretation`. Resampling
# raises the absolute value of a correlation near zero. Between constructs that
# raises the ratio, and within one it lowers it, so that the estimate can lie
# outside its interval on either side. Only the second makes two constructs
# look more separate than they are.
nomo_validity_interval_text <- function(row, settings, reference) {
  if (is.na(row$ci_upper)) {
    return(sprintf(
      "No bootstrap interval is given: %d of %d resamples gave a value.",
      row$ci_n_success, settings$R
    ))
  }
  stated <- nomo_present_stat(reference, "htmt", given = TRUE)
  paste0(
    "Its ", sub(" CI$", "", nomo_present_ci_label(settings$level)),
    " percentile bootstrap interval is ",
    nomo_validity_interval_cell(row$ci_lower, row$ci_upper, reference),
    if (is.infinite(row$ci_upper)) {
      paste0(
        ". It has no finite upper limit, because a correlation within a construct ",
        "was zero in too many resamples, so the upper limit is not below the ",
        "reference (", stated, ")."
      )
    } else {
      paste0(
        "; the upper limit (", nomo_present_stat(row$ci_upper, "htmt", reference = reference),
        ") is ", if (row$ci_upper < reference) "below" else "not below",
        " the reference (", stated, ")."
      )
    },
    if (isTRUE(row$estimate < row$ci_lower)) {
      paste(
        " The interval lies above the estimate, as can happen when the",
        "correlations between two constructs are near zero: the ratio uses",
        "absolute correlations, which resampling then raises."
      )
    },
    if (isTRUE(row$estimate > row$ci_upper)) {
      paste(
        " The interval lies below the estimate, as can happen when a correlation",
        "within one of the constructs is near zero: resampling raises its",
        "absolute value, which lowers the ratio. The upper limit may then be",
        "too low."
      )
    }
  )
}


# The decision-log rows for intervals that were requested.
nomo_validity_ci_log <- function(log, status, applicable) {
  reason <- status$reason[[1L]]
  drawn <- !is.na(status$min_successful_draws[[1L]])
  few <- drawn && status$min_successful_draws[[1L]] < 0.8 * status$requested_draws[[1L]]
  if (nzchar(reason)) {
    log <- nomo_log_add(
      log,
      stage = "validity",
      object = "measurement_model",
      metric = "bootstrap_ci",
      value = status$min_successful_draws[[1L]],
      reference = "Percentile bootstrap of semTools::htmt()",
      severity = if (few || (!drawn && applicable)) "review" else "info",
      observation = if (drawn) {
        paste("Bootstrap intervals for the HTMT-family values:", reason)
      } else {
        paste("Bootstrap intervals were requested but are not available:", reason)
      },
      recommendation = if (few) {
        paste(
          "Find out why the resamples failed, for example an indicator with",
          "almost no variance or a rarely used category, before reporting an",
          "interval."
        )
      } else if (drawn) {
        "Report the number of resamples the intervals rest on."
      } else {
        paste(
          "Report the construct-separation evidence there is without an",
          "HTMT-family interval. A latent correlation has an interval of its own."
        )
      },
      rationale = "Unavailable evidence should be disclosed, not manufactured by changing the analysis."
    )
  }
  if (!drawn) return(log)

  seed <- status$seed[[1L]]
  nomo_log_add(
    log,
    stage = "validity",
    object = "measurement_model",
    metric = "bootstrap_reproducibility",
    value = status$workers[[1L]],
    reference = "Henseler et al. (2015); percentile bootstrap of semTools::htmt()",
    severity = if (is.na(seed)) "review" else "info",
    observation = sprintf(
      "%d bootstrap resamples of the cases were drawn with %s for the HTMT-family intervals, %s.",
      status$requested_draws[[1L]],
      if (is.na(seed)) "no seed" else paste("seed", seed),
      if (status$workers[[1L]] == 1L) "serially" else paste("on", status$workers[[1L]], "workers")
    ),
    recommendation = paste(
      if (is.na(seed)) {
        paste(
          "No seed was set, so these intervals cannot be reproduced exactly.",
          "Set `ci_seed` if the intervals will be reported."
        )
      } else {
        paste(
          "These intervals are reproducible with the same seed, on any number",
          "of workers."
        )
      },
      "A pair's flag follows its estimate, not its interval."
    ),
    rationale = paste(
      "An interval shows how far an HTMT-family value could differ in another",
      "sample of this size; its reference stays a review heuristic."
    )
  )
}
