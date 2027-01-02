# Fit cutoffs for one model (#23) ----------------------------------------------------
#
# Written from the published descriptions of dynamic fit index cutoffs: McNeish
# and Wolf (2023) for models with several factors, their paper on one-factor
# models, and the supplement to Wolf and McNeish's paper on software. No code
# of the authors' `dynamic` package, which is licensed under AGPL-3, was read
# or used. Tests compare the results with the cutoffs those papers print.

nomo_fit_cutoffs_indices <- c("srmr", "rmsea", "cfi")

# The residual correlation added between two items of a one-factor model.
nomo_fit_cutoffs_residual <- 0.30

# A cross-loading takes at most this share of the largest one the item can
# hold, so that no residual variance reaches zero.
nomo_fit_cutoffs_share <- 0.95

# The fewest samples a cutoff is read from.
nomo_fit_cutoffs_least <- 20L


#' Fit cutoffs simulated for your own model
#'
#' `nomo_fit_cutoffs()` asks what SRMR, RMSEA, and CFI would look like for a
#' fitted confirmatory factor model if the model were correct, and if it left
#' out something of a known size. It simulates both cases at the model's own
#' sample size, loadings, and factor correlations, and reports the values that
#' tell them apart. These are the dynamic fit index cutoffs of McNeish and Wolf
#' (2023a, 2023b).
#'
#' @details
#' **Experimental.** This function is experimental. Its arguments and output
#' may change during 1.x, without a deprecation period, as it is extended
#' beyond continuous items. Any change will be described in NEWS; see the
#' package help page, `?nomologR`, for the stability policy.
#'
#' Fixed cutoffs such as an RMSEA of .06 come from a simulation of one kind of
#' model (Hu & Bentler, 1999): three factors with five items each and strong
#' loadings. Fit indices also respond to the number of items and factors, the
#' size of the loadings, and the sample size, so the same value can mean
#' different things for different models.
#'
#' **The misspecifications.** Each level leaves more out of the model than the
#' one before it, and keeps what the earlier levels left out.
#'
#' * *One factor:* residual correlations of .30 between pairs of items, taken
#'   from the weakest loading upwards, with no item in two pairs. Levels 1, 2,
#'   and 3 involve about a third, two thirds, and all of the items.
#' * *Several factors:* level 1 leaves out one cross-loading, level 2 two, and
#'   so on, up to one fewer than the number of factors. Each goes to the item
#'   with the weakest loading not yet used, from the factor with the highest
#'   reliability (coefficient H) that is not already paired with the item's own
#'   factor. Its size is the item's own loading, or 95% of the largest value
#'   that leaves the item a residual variance, if that is smaller.
#'
#' Small models can have fewer levels, because a level that would leave no
#' degrees of freedom is not simulated.
#'
#' **The cutoffs.** For each level and index, the cutoff is the value that
#' flags at least 95% of the samples from the misspecified model and at most 5%
#' of those from the correct one. If no value does both, 90% and 10% are tried.
#' If no value does that either, the cutoff is `NA`, printed as "none": at this
#' sample size the index cannot tell that misspecification from sampling error.
#'
#' **Reading them.** The levels are yardsticks, not a diagnosis. An RMSEA
#' between the level 1 and level 2 cutoffs means the misfit is about as large
#' as those misspecifications would cause. It does not mean the model leaves
#' out those cross-loadings or residual correlations, and no level is a pass
#' mark. When the indices disagree, look at where the model misfits, with the
#' residuals and modification indices of [nomo_cfa()], before changing it.
#'
#' **What it covers.** Models for continuous items, fitted by maximum
#' likelihood (`"ML"`, with lavaan's default normal likelihood) to one group
#' with complete data, in which every factor
#' has at least one item that loads on no other factor. Samples are drawn from
#' a multivariate normal distribution, so skewed items or items with few
#' categories are not represented. Other models are refused with the reason.
#'
#' A long run shows a progress bar counting the samples, over every level.
#' `options(nomologR.progress = FALSE)` turns bars off; **Progress bars** in
#' [nomologR-package] says when a bar is shown.
#'
#' @param fit A [nomo_cfa()] object, or a `lavaan` fit.
#' @param reps Samples to simulate from the correct model and from each level,
#'   at least 20. Default 500, the number the authors of the method use.
#' @param seed Optional integer seed, for a reproducible simulation. The
#'   session's random-number state is restored afterwards.
#'
#' @return A `nomo_fit_cutoffs` object. The fields to read are:
#'
#' * `cutoffs`: one row per level and index, with the `cutoff`, the `criterion`
#'   it meets (`"95/5"`, `"90/10"`, or `"none"`), an approximate 95% interval
#'   for the simulation error of the cutoff (`mc_low`, `mc_high`), and the
#'   proportions of misspecified and correct samples it flags
#'   (`misspecified_flagged`, `correct_flagged`).
#' * `observed`: each index as computed for the fitted model, and `level`, the
#'   lowest level whose cutoff it is no worse than. `level` is one more than
#'   the number of levels when the misfit is beyond them all, and `NA` when a
#'   level without a cutoff leaves the place open.
#' * `misspecifications`: what each level adds, and its standardized size.
#' * `convergence`: the samples drawn from each model and those whose fit
#'   converged. Only those are used.
#' * `replications`: the three indices in every sample.
#'
#' `n`, `df`, `reps`, `seed` (`NA` without one), and `decision_log` record how
#' the result was made. [nomo_table()] returns each table; its default `type`
#' is `"cutoffs"`. `print()` shows the cutoffs beside the observed values,
#' `summary()` adds the simulation error and the misspecifications, and
#' `plot()` draws the simulated distributions. The other fields may change
#' between releases and are not part of the stable interface (see
#' `?nomologR`).
#'
#' @references
#' Hu, L.-T., & Bentler, P. M. (1999). Cutoff criteria for fit indexes in
#' covariance structure analysis: Conventional criteria versus new
#' alternatives. *Structural Equation Modeling, 6*(1), 1-55.
#' \doi{10.1080/10705519909540118}
#'
#' McNeish, D., & Wolf, M. G. (2023a). Dynamic fit index cutoffs for
#' confirmatory factor analysis models. *Psychological Methods, 28*(1), 61-88.
#' \doi{10.1037/met0000425}
#'
#' McNeish, D., & Wolf, M. G. (2023b). Dynamic fit index cutoffs for one-factor
#' models. *Behavior Research Methods, 55*(3), 1157-1174.
#' \doi{10.3758/s13428-022-01847-y}
#'
#' @seealso [nomo_cfa()] for the fitted model and where it misfits;
#'   [nomo_power_rmsea()] for the power of the RMSEA tests.
#'
#' @examples
#' model <- nomo_model(list(A = paste0("a", 1:4), B = paste0("b", 1:4)))
#' fit <- nomo_cfa(model, nomo_demo_continuous)
#'
#' \donttest{
#' # Twenty samples show the result in a second or two; they are far too few to
#' # judge a model by.
#' quick <- nomo_fit_cutoffs(fit, reps = 20, seed = 2026)
#' nomo_table(quick)
#'
#' # Use 500 samples, the default, for results you report.
#' cutoffs <- nomo_fit_cutoffs(fit, reps = 100, seed = 2026)
#' cutoffs
#' }
#' @family confirmatory measurement model
#' @export
nomo_fit_cutoffs <- function(fit, reps = 500, seed = NULL) {
  if (!nomo_is_whole_number(reps) || reps < nomo_fit_cutoffs_least) {
    stop("`reps` must be one whole number of at least 20, within R's integer range.",
         call. = FALSE)
  }
  if (!is.null(seed) && !nomo_is_whole_number(seed)) {
    stop("`seed` must be NULL or one whole number within R's integer range.", call. = FALSE)
  }
  reps <- as.integer(reps)
  source <- nomo_fit_cutoffs_source(fit)
  design <- nomo_fit_cutoffs_design(source)

  populations <- c(list(source$sigma), design$populations)
  levels <- seq_along(populations) - 1L
  simulate <- function() {
    bar <- nomo_progress_start(length(populations) * reps, "Fit cutoffs: samples")
    lapply(populations, function(sigma) {
      nomo_fit_cutoffs_sample(sigma, source, reps, bar)
    })
  }
  # Only the samples draw random numbers, as in nomo_power_simulate().
  runs <- if (is.null(seed)) simulate() else withr::with_seed(as.integer(seed), simulate())

  converged <- vapply(runs, function(m) sum(stats::complete.cases(m)), integer(1))
  few <- converged < nomo_fit_cutoffs_least
  if (any(few)) {
    stop(
      sprintf(
        paste(
          "Fewer than %d of the %d samples from %s gave a converged fit, too few",
          "to place a cutoff. The model may be too weakly identified at this",
          "sample size."
        ),
        nomo_fit_cutoffs_least, reps,
        nomo_present_or(ifelse(levels[few] == 0L, "the correct model",
                               paste("level", levels[few])), "and")
      ),
      call. = FALSE
    )
  }

  replications <- dplyr::bind_rows(lapply(seq_along(runs), function(i) {
    tibble::add_column(tibble::as_tibble(runs[[i]]), level = levels[[i]],
                       sample = seq_len(reps), .before = 1L)
  }))
  cutoffs <- dplyr::bind_rows(lapply(levels[-1L], function(level) {
    dplyr::bind_rows(lapply(nomo_fit_cutoffs_indices, function(index) {
      placed <- nomo_fit_cutoffs_place(runs[[1L]][, index], runs[[level + 1L]][, index],
                                       higher_is_better = index == "cfi")
      tibble::add_column(placed, level = level, index = index, .before = 1L)
    }))
  }))

  out <- list(
    call = match.call(),
    n = source$n,
    df = source$df,
    n_factors = ncol(source$lambda),
    reps = reps,
    seed = if (is.null(seed)) NA_integer_ else as.integer(seed),
    cutoffs = cutoffs,
    observed = nomo_fit_cutoffs_observed(source$observed, cutoffs),
    misspecifications = design$misspecifications,
    convergence = tibble::tibble(level = levels, samples = reps, converged = converged),
    replications = replications
  )
  out$decision_log <- nomo_fit_cutoffs_log(out)
  class(out) <- c("nomo_fit_cutoffs", "list")
  out
}


# The fitted model -----------------------------------------------------------------

nomo_fit_cutoffs_refuse <- function(...) {
  stop(paste("`nomo_fit_cutoffs()` cannot use this model:", ...), call. = FALSE)
}


nomo_fit_cutoffs_definite <- function(m) {
  min(eigen(m, symmetric = TRUE, only.values = TRUE)$values) > 1e-8
}


# What the simulation needs from the fit, after refusing the models the
# published method does not cover.
nomo_fit_cutoffs_source <- function(fit) {
  read <- nomo_measurement_fit(fit, allow_cross_loadings = TRUE)
  x <- read$fit
  if (lavaan::lavInspect(x, "ngroups") > 1L || lavaan::lavInspect(x, "nlevels") > 1L) {
    nomo_fit_cutoffs_refuse("it has several groups or levels. Fit it in one group.")
  }
  if (length(lavaan::lavNames(x, "ov.ord"))) {
    nomo_fit_cutoffs_refuse(
      "its items are ordered categories, and the samples it draws are continuous."
    )
  }
  options <- lavaan::lavInspect(x, "options")
  measures <- lavaan::fitMeasures(x)
  # Robust variants such as MLR are "ML" to lavaan, with a scaled test beside it.
  if (!identical(options$estimator, "ML") || "chisq.scaled" %in% names(measures)) {
    nomo_fit_cutoffs_refuse(
      "it was not fitted by plain maximum likelihood. The cutoffs are for the",
      "uncorrected fit indices, so refit it with `estimator = \"ML\"` to use them."
    )
  }
  # The Wishart likelihood (also set by mimic = "EQS") computes the indices
  # from N - 1 and the unbiased covariance matrix; the samples are fitted with
  # the normal likelihood, so the observed values would be on another footing.
  if (!identical(options$likelihood, "normal")) {
    nomo_fit_cutoffs_refuse(
      "it was fitted with the Wishart likelihood, and the samples are fitted with the",
      "normal one. Refit it with `likelihood = \"normal\"` to use the cutoffs."
    )
  }
  if (isTRUE(options$meanstructure)) {
    nomo_fit_cutoffs_refuse(
      "it estimates means, as a model fitted with `missing = \"fiml\"` does.",
      "Refit it to complete data, without intercepts."
    )
  }
  table <- as.data.frame(lavaan::parTable(x))
  items <- unique(table$rhs[table$op == "=~"])
  if (length(setdiff(lavaan::lavNames(x, "ov"), items))) {
    nomo_fit_cutoffs_refuse("it holds observed variables that are not items of a factor.")
  }
  df <- as.integer(measures[["df"]])
  if (df < 1L) nomo_fit_cutoffs_refuse("it has no degrees of freedom, so it fits any data.")

  standardized <- lavaan::lavInspect(x, "std")
  lambda <- unclass(standardized$lambda)
  theta <- unclass(standardized$theta)
  phi <- unclass(standardized$psi)
  if (!nomo_fit_cutoffs_definite(theta) || !nomo_fit_cutoffs_definite(phi)) {
    nomo_fit_cutoffs_refuse(
      "its solution is improper, such as a residual variance at or below zero,",
      "so it does not describe a population to draw samples from."
    )
  }
  own <- rowSums(lambda != 0) == 1L
  if (any(colSums(lambda[own, , drop = FALSE] != 0) == 0)) {
    nomo_fit_cutoffs_refuse(
      "every item of at least one factor also loads on another, as in a",
      "bifactor model, which needs a different set of misspecifications."
    )
  }

  sigma <- unclass(lavaan::lavInspect(x, "cov.ov"))
  sigma <- sigma[rownames(lambda), rownames(lambda), drop = FALSE]
  list(
    table = table, n = as.integer(lavaan::lavInspect(x, "nobs")), df = df,
    lambda = lambda, theta = theta, phi = phi, sigma = sigma, scale = sqrt(diag(sigma)),
    observed = measures[nomo_fit_cutoffs_indices]
  )
}


# The misspecifications --------------------------------------------------------------

# Each level's additions, cumulative, and the population covariance matrix they
# give in the metric of the data. A level that would use up the model's degrees
# of freedom is left out.
nomo_fit_cutoffs_design <- function(source) {
  one <- ncol(source$lambda) == 1L
  additions <- if (one) nomo_fit_cutoffs_pairs(source) else nomo_fit_cutoffs_cross(source)
  counts <- seq_len(nrow(additions))
  if (one) {
    # About a third, two thirds, and all of the pairs (McNeish & Wolf, 2023a).
    pairs <- nrow(additions)
    counts <- unique(c(floor(pairs / 3 + 0.5), floor(2 * pairs / 3), pairs))
  }
  counts <- counts[counts >= 1 & counts < source$df]
  if (!length(counts)) {
    nomo_fit_cutoffs_refuse(
      "it has too few items or degrees of freedom to leave anything out of it."
    )
  }
  build <- if (one) nomo_fit_cutoffs_sigma_pairs else nomo_fit_cutoffs_sigma_cross
  populations <- lapply(counts, function(k) {
    build(source, additions[seq_len(k), , drop = FALSE])
  })
  if (!all(vapply(populations, function(s) nomo_fit_cutoffs_definite(stats::cov2cor(s)),
                  logical(1)))) {
    nomo_fit_cutoffs_refuse(
      "with something left out of it, its covariances are not possible ones,",
      "which can happen when items already have strong residual correlations."
    )
  }
  list(
    populations = populations,
    misspecifications = tibble::add_column(
      additions[seq_len(max(counts)), , drop = FALSE],
      level = rep(seq_along(counts), diff(c(0, counts))), .before = 1L
    )
  )
}


# One factor: pairs of items from the weakest loading upwards. An item that
# already has a residual covariance is passed over.
nomo_fit_cutoffs_pairs <- function(source) {
  loading <- source$lambda[, 1L]
  covaries <- rowSums(source$theta != 0) > 1L
  items <- names(sort(abs(loading[!covaries])))
  k <- length(items) %/% 2L
  tibble::tibble(
    type = rep("residual correlation", k),
    lhs = items[2L * seq_len(k) - 1L],
    rhs = items[2L * seq_len(k)],
    size = rep(nomo_fit_cutoffs_residual, k)
  )
}


nomo_fit_cutoffs_sigma_pairs <- function(source, additions) {
  sigma <- source$sigma
  residual <- sqrt(diag(source$theta)) * source$scale
  for (i in seq_len(nrow(additions))) {
    a <- additions$lhs[[i]]
    b <- additions$rhs[[i]]
    value <- sigma[a, b] + additions$size[[i]] * residual[[a]] * residual[[b]]
    sigma[a, b] <- value
    sigma[b, a] <- value
  }
  sigma
}


# Coefficient H, the reliability of an optimally weighted composite.
nomo_fit_cutoffs_h <- function(lambda) {
  apply(lambda, 2L, function(l) {
    s <- sum(l^2 / (1 - l^2))
    s / (1 + s)
  })
}


# Several factors: cross-loadings, each on the weakest item not yet used, from
# the most reliable factor not yet paired with the item's own. Items that load
# on one factor are candidates, those of factors with three or more items
# first (McNeish & Wolf, 2023a, footnote 6).
nomo_fit_cutoffs_cross <- function(source) {
  lambda <- source$lambda
  factors <- colnames(lambda)
  single <- which(rowSums(lambda != 0) == 1L)
  home <- unname(apply(lambda[single, , drop = FALSE] != 0, 1L, which))
  loading <- lambda[cbind(single, home)]
  few <- colSums(lambda != 0)[home] < 3L
  reliability <- order(-nomo_fit_cutoffs_h(lambda))
  used <- diag(length(factors)) == 1

  rows <- list()
  for (i in order(few, abs(loading))) {
    if (length(rows) == length(factors) - 1L) break
    # A factor has as many partners as there are cross-loadings to place, so
    # one is always left here.
    from <- reliability[!used[home[[i]], reliability]][[1L]]
    used[home[[i]], from] <- TRUE
    used[from, home[[i]]] <- TRUE
    item <- rownames(lambda)[single[[i]]]
    # The largest cross-loading c solves c^2 + 2 c l r = residual variance,
    # with l the item's loading and r the correlation of the two factors.
    shared <- loading[[i]] * source$phi[home[[i]], from]
    largest <- sqrt(shared^2 + source$theta[item, item]) - shared
    rows[[length(rows) + 1L]] <- tibble::tibble(
      type = "cross-loading", lhs = factors[[from]], rhs = item,
      size = min(nomo_fit_cutoffs_share * largest, abs(loading[[i]]))
    )
  }
  dplyr::bind_rows(rows)
}


# The cross-loadings change the item's covariances, and its residual variance
# gives way so that its total variance stays as it was.
nomo_fit_cutoffs_sigma_cross <- function(source, additions) {
  lambda <- source$lambda
  lambda[cbind(additions$rhs, additions$lhs)] <- additions$size
  sigma <- lambda %*% source$phi %*% t(lambda) + source$theta
  diag(sigma) <- 1
  sigma * tcrossprod(source$scale)
}


# The samples ----------------------------------------------------------------------

# SRMR, RMSEA, and CFI of the model in `reps` samples from `sigma`. For
# complete data and a model without means, the covariance matrix holds all that
# maximum likelihood uses, so it is drawn directly from its Wishart
# distribution. It is drawn before lavaan is called: lavaan puts the
# random-number state back as it found it, which would undo a draw made inside
# the call and give every sample the same data.
nomo_fit_cutoffs_sample <- function(sigma, source, reps, bar = NULL) {
  out <- matrix(NA_real_, reps, length(nomo_fit_cutoffs_indices),
                dimnames = list(NULL, nomo_fit_cutoffs_indices))
  template <- nomo_fit_cutoffs_template(source)
  for (r in seq_len(reps)) {
    drawn <- stats::rWishart(1L, source$n - 1L, sigma)[, , 1L] / source$n
    dimnames(drawn) <- dimnames(sigma)
    out[r, ] <- nomo_fit_cutoffs_refit(template, drawn, source$n)
    nomo_progress_tick(bar)
  }
  out
}


# The fitted model's own parameter table, so its constraints and fixed values
# hold, with the options every refit shares. lavaan spends most of a small
# model's time setting these up, so it is done once.
nomo_fit_cutoffs_template <- function(source) {
  fit <- suppressWarnings(lavaan::lavaan(
    source$table, sample.cov = source$sigma, sample.nobs = source$n,
    sample.cov.rescale = FALSE, estimator = "ML", se = "none", test = "standard"
  ))
  list(options = fit@Options, table = fit@ParTable)
}


nomo_fit_cutoffs_refit <- function(template, covariance, n) {
  fit <- tryCatch(
    suppressWarnings(lavaan::lavaan(
      slotOptions = template$options, slotParTable = template$table,
      sample.cov = covariance, sample.nobs = n
    )),
    error = function(e) NULL
  )
  if (is.null(fit) || !isTRUE(lavaan::lavInspect(fit, "converged"))) return(rep(NA_real_, 3L))
  unname(lavaan::fitMeasures(fit, nomo_fit_cutoffs_indices))
}


# The cutoffs ----------------------------------------------------------------------

# One cutoff. Values are turned so that larger means worse; the cutoff is the
# 5th percentile of the misspecified samples when the 95th percentile of the
# correct ones is no worse, and otherwise the same at 10%.
nomo_fit_cutoffs_place <- function(correct, misspecified, higher_is_better) {
  turn <- if (higher_is_better) -1 else 1
  correct <- turn * correct[is.finite(correct)]
  misspecified <- turn * misspecified[is.finite(misspecified)]
  for (error in c(0.05, 0.10)) {
    cutoff <- stats::quantile(misspecified, error, names = FALSE)
    if (stats::quantile(correct, 1 - error, names = FALSE) > cutoff) next
    # The simulation error of a percentile, from the binomial distribution of
    # the number of samples below it.
    n <- length(misspecified)
    ranks <- pmin(pmax(stats::qbinom(c(0.025, 0.975), n, error) + c(0, 1), 1), n)
    limits <- sort(turn * sort(misspecified)[ranks])
    # Computed first: inside tibble(), `cutoff` would be the column just made.
    flagged <- c(mean(misspecified >= cutoff), mean(correct > cutoff))
    return(tibble::tibble(
      cutoff = turn * cutoff,
      criterion = if (error == 0.05) "95/5" else "90/10",
      mc_low = limits[[1L]], mc_high = limits[[2L]],
      misspecified_flagged = flagged[[1L]],
      correct_flagged = flagged[[2L]]
    ))
  }
  tibble::tibble(cutoff = NA_real_, criterion = "none", mc_low = NA_real_, mc_high = NA_real_,
                 misspecified_flagged = NA_real_, correct_flagged = NA_real_)
}


# Where each observed index falls: the lowest level whose cutoff it is no worse
# than. A level without a cutoff leaves open whether the index would have met
# it, so the place is then unknown.
nomo_fit_cutoffs_observed <- function(observed, cutoffs) {
  level <- vapply(nomo_fit_cutoffs_indices, function(index) {
    rows <- cutoffs[cutoffs$index == index, , drop = FALSE]
    turn <- if (index == "cfi") -1 else 1
    met <- turn * observed[[index]] <= turn * rows$cutoff
    first <- which(met | is.na(met))
    if (!length(first)) return(nrow(rows) + 1L)
    if (is.na(met[[first[[1L]]]])) NA_integer_ else first[[1L]]
  }, integer(1), USE.NAMES = FALSE)
  tibble::tibble(index = nomo_fit_cutoffs_indices, observed = as.numeric(observed),
                 level = level)
}


nomo_fit_cutoffs_log <- function(x) {
  failed <- sum(x$convergence$samples - x$convergence$converged)
  log <- nomo_log_add(
    nomo_log_new(), "cfa", "Fit cutoffs", "samples", value = x$reps, severity = "info",
    observation = sprintf(
      "Cutoffs were simulated for this model with %d samples of N = %d per level%s.",
      x$reps, x$n, if (is.na(x$seed)) ", without a seed" else sprintf(" (seed %d)", x$seed)
    ),
    recommendation = paste(
      "Report the number of samples, the seed, and what each level leaves out.",
      "The levels are yardsticks for the size of misfit, not pass marks."
    )
  )
  log <- nomo_log_add(
    log, "cfa", "Fit cutoffs", "misspecifications", value = nrow(x$misspecifications),
    severity = "info",
    observation = sprintf(
      "The levels leave out %s, chosen by the published rule and not by the researcher.",
      if (x$n_factors == 1L) "residual correlations of .30 between items" else "cross-loadings"
    ),
    recommendation = "Judge whether misfit of this size matters for the use of the scale."
  )
  if (x$reps < 500L) {
    log <- nomo_log_add(
      log, "cfa", "Number of samples", "samples", value = x$reps, reference = "500",
      severity = "review",
      observation = sprintf("%d samples per level were drawn, fewer than 500", x$reps),
      recommendation = "Use at least 500 for cutoffs you report."
    )
  }
  if (failed > 0L) {
    log <- nomo_log_add(
      log, "cfa", "Convergence", "failed", value = failed, reference = "0",
      severity = "review",
      observation = sprintf(
        "The model did not converge in %d of %d samples, which are left out of the cutoffs",
        failed, sum(x$convergence$samples)
      ),
      recommendation = "nomo_table(x, \"convergence\") gives the count at each level."
    )
  }
  log
}


# Presentation ----------------------------------------------------------------------

nomo_fit_cutoffs_label <- function(level) {
  ifelse(level == 0L, "Correct model", paste("Level", level))
}


# A fit index as the package prints it: only CFI cannot exceed 1. A simulated
# cutoff, and the index read against it, has three decimals, since a cutoff's
# simulation error is often smaller than .01.
nomo_fit_cutoffs_value <- function(value, index) {
  nomo_present_stat(value, if (index == "cfi") "fit_bounded" else "fit", digits = 3L)
}


# Where an observed index falls, in words.
nomo_fit_cutoffs_reading <- function(level, levels) {
  if (is.na(level)) return("not placed, because a level has no cutoff")
  if (level == 1L) return("no worse than level 1")
  if (level > levels) return(sprintf("beyond level %d", levels))
  sprintf("between levels %d and %d", level - 1L, level)
}


#' @rdname printing
#' @export
print.nomo_fit_cutoffs <- function(x, digits = NULL, ...) {
  nomo_present_local_digits(digits)
  nomo_fit_cutoffs_present(x)
  invisible(x)
}


# summary() adds the simulation error of each cutoff and what each level leaves
# out, which are tables of the object itself.
#' @export
summary.nomo_fit_cutoffs <- function(object, ...) {
  class(object) <- c("summary_nomo_fit_cutoffs", "list")
  object
}


#' @rdname printing
#' @export
print.summary_nomo_fit_cutoffs <- function(x, digits = NULL, ...) {
  nomo_present_local_digits(digits)
  nomo_fit_cutoffs_present(x, detail = TRUE)
  invisible(x)
}


#' @export
nomo_table.nomo_fit_cutoffs <- function(x, type = c("cutoffs", "observed", "misspecifications",
                                                    "convergence", "replications",
                                                    "decision_log"), ...) {
  type <- nomo_match_arg(type)
  x[[type]]
}


nomo_fit_cutoffs_present <- function(x, detail = FALSE) {
  levels <- max(x$cutoffs$level)
  one <- x$n_factors == 1L
  nomo_present_header("nomo_fit_cutoffs", "Fit cutoffs simulated for this model",
                      summary = detail, source = "McNeish and Wolf (2023)")
  nomo_present_facts(c(
    sprintf("N: %d", x$n), sprintf("df: %s", nomo_present_stat(x$df, "df")),
    sprintf("Samples per level: %d", x$reps),
    sprintf("Seed: %s", if (is.na(x$seed)) "none" else x$seed)
  ))

  shown <- data.frame(row = c("This model", nomo_fit_cutoffs_label(seq_len(levels))))
  for (index in nomo_fit_cutoffs_indices) {
    rows <- x$cutoffs[x$cutoffs$index == index, , drop = FALSE]
    shown[[index]] <- c(
      nomo_fit_cutoffs_value(x$observed$observed[x$observed$index == index], index),
      ifelse(rows$criterion == "none", "none",
             paste0(nomo_fit_cutoffs_value(rows$cutoff, index),
                    ifelse(rows$criterion == "90/10", "*", "")))
    )
  }
  nomo_present_section("This model and the cutoffs")
  nomo_present_table(shown, c("Model" = "row", SRMR = "srmr", RMSEA = "rmsea", CFI = "cfi"),
                     more = "nomo_table(x)", keep = c("SRMR", "RMSEA", "CFI"))
  if (any(x$cutoffs$criterion == "90/10")) {
    nomo_present_text("* Flags at least 90% of misspecified samples and at most 10% of ",
                      "correct ones, rather than 95% and 5%.", indent = 2L)
  }
  if (any(x$cutoffs$criterion == "none")) {
    nomo_present_text("none: at this sample size, no value tells that level from a ",
                      "correct model.", indent = 2L)
  }

  nomo_present_section("Size of the misfit")
  nomo_present_bullets(sprintf(
    "%s: %s.", toupper(x$observed$index),
    vapply(x$observed$level, nomo_fit_cutoffs_reading, character(1), levels = levels)
  ))

  nomo_present_section("What each level leaves out")
  what <- if (one) "residual correlation" else "cross-loading"
  count <- vapply(seq_len(levels), function(k) sum(x$misspecifications$level <= k), integer(1))
  nomo_present_bullets(sprintf(
    "Level %d: %s%s.", seq_len(levels),
    vapply(count, nomo_present_count, character(1), singular = what),
    if (one) " of .30" else ""
  ))
  if (isTRUE(detail)) nomo_fit_cutoffs_detail(x, one)

  nomo_present_flagged(x$decision_log, recommendation = TRUE)
  cat("\n")
  nomo_present_text(
    "The levels are yardsticks for the size of misfit. They do not say what is ",
    "wrong with the model, and none is a pass mark."
  )
  nomo_present_pointer(
    c(if (isTRUE(detail)) character() else "summary(x)", "plot(x)"),
    c(if (isTRUE(detail)) character() else "how precise the cutoffs are",
      "the simulated distributions")
  )
  invisible(x)
}


# What summary() adds.
nomo_fit_cutoffs_detail <- function(x, one) {
  nomo_present_section(if (one) "The residual correlations" else "The cross-loadings")
  nomo_present_table(
    x$misspecifications,
    c("From level" = "level", if (one) c("Item" = "lhs", "With item" = "rhs") else
      c("Factor" = "lhs", "Item" = "rhs"), "Size" = "size"),
    formats = list(size = function(v) nomo_present_stat(v, if (one) "r" else "loading")),
    more = "nomo_table(x, \"misspecifications\")",
    keep = c(nomo_present_keep, "Item", "With item", "Size")
  )

  placed <- x$cutoffs[x$cutoffs$criterion != "none", , drop = FALSE]
  if (!nrow(placed)) return(invisible(NULL))
  value <- function(column) {
    vapply(seq_len(nrow(placed)), function(i) {
      nomo_fit_cutoffs_value(placed[[column]][[i]], placed$index[[i]])
    }, character(1))
  }
  placed$label <- toupper(placed$index)
  placed$shown <- value("cutoff")
  placed$error <- paste(value("mc_low"), "to", value("mc_high"))
  share <- function(v) nomo_present_percent(v, base = x$reps)
  nomo_present_section("How precise the cutoffs are")
  nomo_present_table(
    placed,
    c("Level" = "level", "Index" = "label", "Cutoff" = "shown", "Simulation error" = "error",
      "Misspecified" = "misspecified_flagged", "Correct" = "correct_flagged"),
    formats = list(misspecified_flagged = share, correct_flagged = share),
    more = "nomo_table(x)",
    keep = c(nomo_present_keep, "Index", "Cutoff", "Misspecified", "Correct")
  )
  nomo_present_key(c(
    "Simulation error" = paste(
      "Approximate 95% interval for the cutoff, given the number of samples"
    ),
    "Misspecified, Correct" = "Share of the samples of each kind that the cutoff flags"
  ))
}


# Plot -----------------------------------------------------------------------------

#' Plot simulated fit cutoffs
#'
#' @param x A `nomo_fit_cutoffs` object from [nomo_fit_cutoffs()].
#' @param type Plot type. `"distributions"`, the only one, draws the simulated
#'   values of each fit index.
#' @param ... Unused.
#'
#' @return A `ggplot2` object with one panel per fit index. Each row is the
#'   correct model or a level of misspecification, with a box from the 5th to
#'   the 95th percentile of its samples and a line at the median. A cross marks
#'   a level's cutoff, and the dashed line is the value of the fitted model.
#'
#' @examples
#' model <- nomo_model(list(A = paste0("a", 1:4), B = paste0("b", 1:4)))
#' fit <- nomo_cfa(model, nomo_demo_continuous)
#' \donttest{
#' p <- plot(nomo_fit_cutoffs(fit, reps = 20, seed = 2026))
#' }
#' @export
plot.nomo_fit_cutoffs <- function(x, type = c("distributions"), ...) {
  type <- nomo_match_arg(type)
  labels <- nomo_fit_cutoffs_label(sort(unique(x$replications$level)))
  row <- function(level) factor(nomo_fit_cutoffs_label(level), levels = rev(labels))
  panel <- function(index) factor(toupper(index), levels = toupper(nomo_fit_cutoffs_indices))

  boxes <- dplyr::bind_rows(lapply(nomo_fit_cutoffs_indices, function(index) {
    dplyr::bind_rows(lapply(split(x$replications, x$replications$level), function(d) {
      q <- stats::quantile(d[[index]], c(0.05, 0.5, 0.95), na.rm = TRUE, names = FALSE)
      data.frame(index = panel(index), row = row(d$level[[1L]]),
                 low = q[[1L]], middle = q[[2L]], high = q[[3L]])
    }))
  }))
  marks <- x$cutoffs[x$cutoffs$criterion != "none", , drop = FALSE]
  marks <- data.frame(index = panel(marks$index), row = row(marks$level), cutoff = marks$cutoff)
  model <- data.frame(index = panel(x$observed$index), observed = x$observed$observed)

  ggplot2::ggplot(boxes, ggplot2::aes(y = row)) +
    ggplot2::geom_vline(data = model, ggplot2::aes(xintercept = observed), linetype = 2) +
    ggplot2::geom_crossbar(ggplot2::aes(x = middle, xmin = low, xmax = high),
                           width = 0.5, fill = "grey85", colour = "grey35") +
    ggplot2::geom_point(data = marks, ggplot2::aes(x = cutoff), shape = 4, size = 3,
                        stroke = 1.2) +
    ggplot2::facet_wrap(stats::as.formula("~ index"), scales = "free_x") +
    ggplot2::scale_x_continuous(labels = nomo_plot_bounded_labels) +
    nomo_plot_labs(
      title = "Fit indices simulated for this model",
      subtitle = sprintf("%d samples of N = %d per row.", x$reps, x$n),
      x = "Value of the fit index", y = NULL,
      caption = paste(
        "Boxes: 5th to 95th percentile, with the median. Crosses: cutoffs.",
        "Dashed line: the fitted model. McNeish and Wolf (2023)."
      )
    ) +
    ggplot2::theme_minimal()
}
