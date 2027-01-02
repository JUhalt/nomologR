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
# Nothing here calls another function of this package, so that a worker needs
# only lavaan and semTools (nomo_validity_boot_workers()).
nomo_validity_boot_stat <- function(rows, data, model, missing, ordered, methods,
                                    pearson, size) {
  out <- list(values = rep(NA_real_, size), error = "", warning = "")
  text <- function(condition) {
    x <- sub("^lavaan->[^:]*:", "", conditionMessage(condition))
    sub("[.]+$", "", trimws(gsub("[[:space:]]+", " ", x)))
  }
  tryCatch({
    resample <- data[rows, , drop = FALSE]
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
        out$warning <<- text(w)
        invokeRestart("muffleWarning")
      }
    )
    # semTools::htmt() averages over the correlations there are, so a missing
    # one would change what is estimated without a word.
    if (anyNA(r)) stop("a correlation was undefined, as for an indicator without variance")
    r <- matrix(r, nrow = ncol(resample),
                dimnames = list(colnames(resample), colnames(resample)))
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
# An interval needs a finite value from at least half of the resamples. The
# resamples that fail are not a random part of them: they are the ones in which
# an indicator lost its variance or a correlation could not be estimated. Once
# they are the majority, the rest no longer describe how the ratio varies from
# sample to sample. With the 20 resamples `ci_boot` requires, half is also
# the 10 finite draws nomo_reliability() asks for.
nomo_validity_bootstrap_ci <- function(pairs, inputs, missing, settings) {
  n <- nrow(inputs$data)
  R <- settings$R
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
      size = nrow(pairs)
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
  intervals$ci_n_success <- as.integer(rowSums(is.finite(values)))
  given <- intervals$ci_n_success >= R / 2
  tail <- (1 - settings$level) / 2
  for (i in which(given)) {
    limits <- stats::quantile(values[i, is.finite(values[i, ])], c(tail, 1 - tail),
                              names = FALSE, type = 7)
    intervals$ci_lower[[i]] <- limits[[1L]]
    intervals$ci_upper[[i]] <- limits[[2L]]
  }

  list(intervals = intervals, status = nomo_validity_ci_status(
    "bootstrap", settings, available = all(given),
    min_success = min(intervals$ci_n_success),
    reason = nomo_validity_boot_reason(
      intervals$ci_n_success, R,
      errors = vapply(results, `[[`, character(1), "error"),
      warnings = vapply(results, `[[`, character(1), "warning")
    )
  ))
}


# What happened in the resamples, in words: those left out, intervals not
# given, and those kept with a warning. Empty when there is nothing to say.
nomo_validity_boot_reason <- function(n_success, R, errors, warnings) {
  commonest <- function(text) {
    text <- text[nzchar(text)]
    if (!length(text)) return("")
    paste0(" (most often: ", names(which.max(table(text))), ")")
  }
  failed <- R - min(n_success)
  missing <- sum(n_success < R / 2)
  kept <- sum(nzchar(warnings) & !nzchar(errors))
  paste(c(
    if (failed > 0L) {
      sprintf(
        "%d of the %d resamples gave no finite value%s and %s left out%s.", failed, R,
        if (length(unique(n_success)) > 1L) " for at least one pair" else "",
        nomo_present_noun(failed, "was", "were"), commonest(errors)
      )
    },
    if (missing > 0L) {
      paste0(
        "An interval needs a value from at least half of the resamples, so ",
        if (missing == length(n_success)) {
          "none is given."
        } else {
          sprintf("%d of %s %s none.", missing,
                  nomo_present_count(length(n_success), "value"),
                  nomo_present_noun(missing, "has", "have"))
        }
      )
    },
    if (kept > 0L) {
      sprintf("%s gave a warning and %s kept%s.", nomo_present_count(kept, "resample"),
              nomo_present_noun(kept, "was", "were"), commonest(warnings[!nzchar(errors)]))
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


# What an interval says of the pair, added to its `interpretation`.
nomo_validity_interval_text <- function(row, settings, reference) {
  if (!is.finite(row$ci_upper)) {
    return(sprintf(
      "No bootstrap interval is given: %d of %d resamples gave a finite value.",
      row$ci_n_success, settings$R
    ))
  }
  paste0(
    "Its ", sub(" CI$", "", nomo_present_ci_label(settings$level)),
    " percentile bootstrap interval is ",
    nomo_present_ci(row$ci_lower, row$ci_upper, kind = "htmt"), "; the upper limit (",
    nomo_present_stat(row$ci_upper, "htmt", reference = reference), ") is ",
    if (row$ci_upper < reference) "below" else "not below", " the reference (",
    nomo_present_stat(reference, "htmt"), ").",
    if (isTRUE(row$estimate < row$ci_lower)) {
      paste(
        " The interval lies above the estimate, as can happen when the",
        "correlations between two constructs are near zero: the ratio uses",
        "absolute correlations, which resampling then raises."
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
