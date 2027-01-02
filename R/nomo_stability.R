# Bootstrap stability of an exploratory analysis (#196) ------------------------------
#
# The cases are resampled with replacement and the exploratory analysis is run
# again on each resample: the cheap factor-count criteria, and an EFA with the
# full sample's settings. The shares of resamples that agree with the full
# sample are reported as they are; no threshold is applied to them.
#
# Written from Christensen and Golino (2021), who define structural consistency
# and item stability, and Zientek and Thompson (2007), who rotate every
# resample's solution toward a common target before they compute the standard
# errors of its loadings. Christensen and Golino's EGAnet package, which is
# licensed under AGPL-3, was neither read nor used.

# The fewest resamples allowed, and the default.
nomo_stability_least <- 10L
nomo_stability_usual <- 200L

# The factor-count criteria that are cheap enough to repeat. The others
# simulate their own comparison data, or are shown only as history.
nomo_stability_criteria <- c("parallel", "map_original", "map_revised", "ekc")

# The marks nomo_efa() puts on an item, as columns of its item summary.
nomo_stability_marks <- c("weak_primary", "cross_loading", "low_communality")


#' Bootstrap stability of an exploratory factor analysis
#'
#' `nomo_stability()` asks how much the number of factors and the pattern of
#' loadings would vary from sample to sample. It draws new samples from your
#' cases, with replacement, and repeats the exploratory analysis on each: the
#' factor-count criteria, and the EFA with the settings you chose. It reports
#' how often the results agree with those of the full sample, and the standard
#' error of every loading.
#'
#' @details
#' **Experimental.** This function is experimental. Its arguments and output
#' may change during 1.x, without a deprecation period, as it is tried on more
#' kinds of data. Any change will be described in NEWS; see the package help
#' page, `?nomologR`, for the stability policy.
#'
#' **What is held fixed.** Every resample has as many cases as the full-sample
#' analysis and uses its choices: the number of factors, the extraction and
#' rotation, the type of each item, the type of correlation, and the handling of
#' missing data. A resample in which nobody chose one of an item's categories is
#' still analyzed with the full sample's type of correlation. With
#' `missing = "complete"`, the complete cases are resampled. Every random number
#' is drawn before the work starts, including the starting positions of each
#' rotation, so the same `seed` gives the same result with any number of
#' `workers`.
#'
#' **The number of factors.** Parallel analysis, both forms of MAP, and the
#' empirical Kaiser criterion are repeated, if the full-sample result has them,
#' with its settings. Parallel analysis needs null eigenvalues. They are computed
#' once, from the full sample, and every resample's eigenvalues are compared with
#' them. Criteria that simulate their own comparison data, NEST and comparison
#' data, are not repeated, because that would multiply the run time. The Hull
#' method and the eigenvalue-greater-than-one rule are not repeated either.
#'
#' **The structure.** The order and the direction of the factors are arbitrary
#' in every solution, so each resample's solution is aligned with the full
#' sample's in two steps:
#'
#' 1. The factors are paired with the full-sample factors so that the sum of
#'    Tucker's congruence coefficients, ignoring sign, is as large as possible,
#'    and turned where a coefficient is negative.
#' 2. The matched solution is rotated as close to the full-sample pattern as
#'    possible, by an oblique or an orthogonal target rotation to match the kind
#'    of rotation you chose.
#'
#' **The loadings come from step 2.** Zientek and Thompson (2007) show why a
#' mean or a standard error of a loading needs solutions that were all rotated
#' to a common target.
#'
#' **The shares for items and structure come from step 1**, which is the
#' solution [nomo_efa()] would have shown you for that sample, with its factors
#' put in order. A target rotation pulls every resample toward the full sample,
#' so shares taken after it look better than the analysis is. In four simulated
#' data sets of 200 cases with an item that loaded equally on two factors, that
#' item kept its primary factor in .85 of the resamples on average before the
#' target rotation and in .89 after it. When one factor too many was extracted
#' from three of them, every item kept its factor in .18 of the resamples before
#' it and in .31 after it.
#'
#' **Resamples that fail.** A resample can have an item without variation, a
#' correlation matrix that is not positive definite, or an EFA that does not
#' converge. It is left out of the results it has no value for, and `diagnostics`
#' gives the reason and the count. Shares are over the resamples that did give a
#' value, so many failures make them look better than they should. A solution with
#' an improper (Heywood) communality is counted in `diagnostics` but kept. It is a
#' solution you could have met, and leaving it out would describe only the
#' samples that behaved well.
#'
#' **Reading the shares.** They are shares of resamples, each with a Monte Carlo
#' standard error for the number of resamples: at most .04 with 200. It is 0 for
#' a share of 0 or 1, which does not mean that the share is certain. No value is
#' marked as stable or unstable. For a related method, exploratory graph
#' analysis, Christensen and Golino (2021) found that items become less stable
#' below about .65 to .75. That range was not derived for factor analysis, and
#' is given here only as context. With one factor, every item keeps its primary
#' factor by definition, and only the counts, the marks, and the loadings are
#' informative.
#'
#' The bootstrap treats your sample as the population. It shows sampling
#' variation, not whether the items or the cases were well chosen, and it does
#' not replace a new sample.
#'
#' **Run time.** An EFA with several factors takes a noticeable part of a second,
#' and polychoric correlations take longer, so 200 resamples can take minutes.
#' `workers` divides them among processes on your computer. A long run on one
#' process shows a progress bar counting the resamples;
#' `options(nomologR.progress = FALSE)` turns bars off. **Progress bars** in
#' [nomologR-package] says when a bar is shown.
#'
#' @param data The data frame `efa` was fitted to.
#' @param efa The full-sample [nomo_efa()] result. Its settings are used in
#'   every resample, and its pattern matrix is the one they are compared with.
#' @param counts Optional full-sample [nomo_factors()] result for the same items,
#'   whose criteria and settings are used in every resample. Without one,
#'   [nomo_factors()] is run once with its defaults, and the decision log says
#'   so.
#' @param resamples Number of resamples, at least 10. Default 200.
#' @param seed Optional integer seed, for a reproducible result. The session's
#'   random-number state is restored afterwards.
#' @param workers Number of processes to divide the resamples among. Default 1.
#'   More than one starts R processes that load the installed nomologR, and
#'   shows no progress bar. The result does not depend on it.
#'
#' @return A `nomo_stability` object. The fields to read are:
#'
#' * `factor_counts`: one row per criterion and number of factors, with the
#'   `share` of resamples that suggested it, its Monte Carlo standard error
#'   (`mc_se`), the number of `resamples` for which the criterion gave a value,
#'   and whether the full sample suggested it (`full_sample`).
#' * `structure`: structural consistency, with its `mc_se`. In the row `"all"`
#'   it is the `share` of resamples in which every item kept its primary factor.
#'   In the row of a factor it is the share in which the same items, no more and
#'   no fewer, loaded most on that factor, as Christensen and Golino (2021)
#'   define it.
#' * `items`: one row per item, with its `primary_factor` in the full sample,
#'   the share of resamples in which it loaded most on the same factor
#'   (`same_primary`), and the share in which it had each mark of [nomo_efa()]
#'   (`weak_primary`, `cross_loading`, and `low_communality`). Each share has a
#'   column ending in `_mc_se`, and each mark one ending in `_full` that says
#'   whether the item has it in the full sample.
#' * `loadings`: one row per item and factor, with the full-sample `loading` and
#'   the `mean`, standard deviation (`se`, the bootstrap standard error), and
#'   2.5th and 97.5th percentiles (`low` and `high`) over the resamples.
#' * `diagnostics`: what went wrong in any resample, how often, and what it was
#'   left out of.
#' * `replications`: one row per resample, with the number of factors each
#'   criterion suggested and whether the structure was kept.
#'
#' `n_cases`, `n_items`, `n_factors`, `resamples`, `seed` (`NA` without one),
#' `workers`, and `decision_log` record how the result was made. [nomo_table()]
#' returns each table; its default `type` is `"factor_counts"`. `print()` shows
#' the shares, `summary()` adds the primary loadings and any problems, and
#' `plot()` draws the item shares or the factor counts. The other fields may
#' change between releases and are not part of the stable interface (see
#' `?nomologR`).
#'
#' @references
#' Christensen, A. P., & Golino, H. (2021). Estimating the stability of
#' psychological dimensions via bootstrap exploratory graph analysis: A Monte
#' Carlo simulation and tutorial. *Psych, 3*(3), 479-500.
#' \doi{10.3390/psych3030032}
#'
#' Zientek, L. R., & Thompson, B. (2007). Applying the bootstrap to the
#' multivariate case: Bootstrap component/factor analysis. *Behavior Research
#' Methods, 39*(2), 318-325. \doi{10.3758/BF03193163}
#'
#' @seealso [nomo_factors()] and [nomo_efa()] for the full-sample results;
#'   [nomo_split()] to hold out cases for a confirmatory model.
#'
#' @examples
#' items <- paste0("a", 1:5)
#' efa <- nomo_efa(nomo_demo_continuous, items = items, factors = 1)
#' counts <- nomo_factors(nomo_demo_continuous, items = items, n_iter = 10)
#' # Ten resamples run quickly and show the result; they are far too few to
#' # judge an analysis by.
#' quick <- nomo_stability(nomo_demo_continuous, efa, counts,
#'                         resamples = 10, seed = 2026)
#' nomo_table(quick)
#'
#' \donttest{
#' # Use 200 resamples, the default, for results you report.
#' counts <- nomo_factors(nomo_demo_continuous, n_iter = 10)
#' efa <- nomo_efa(nomo_demo_continuous, factors = counts)
#' stability <- nomo_stability(nomo_demo_continuous, efa, counts,
#'                             resamples = 10, seed = 2026)
#' stability
#' summary(stability)
#' }
#' @family item audit and exploratory structure
#' @export
nomo_stability <- function(data, efa, counts = NULL, resamples = 200, seed = NULL,
                           workers = 1) {
  if (!nomo_is_whole_number(resamples) || resamples < nomo_stability_least) {
    stop("`resamples` must be one whole number of at least 10, within R's integer range.",
         call. = FALSE)
  }
  if (!is.null(seed) && !nomo_is_whole_number(seed)) {
    stop("`seed` must be NULL or one whole number within R's integer range.", call. = FALSE)
  }
  if (!nomo_is_whole_number(workers) || workers < 1) {
    stop("`workers` must be one whole number of at least 1.", call. = FALSE)
  }
  resamples <- as.integer(resamples)
  setup <- nomo_stability_setup(data, efa)
  supplied <- !is.null(counts)
  if (supplied) {
    nomo_stability_check_counts(counts, efa)
  } else {
    counts <- nomo_factors(
      data, items = efa$items, correlation = efa$correlation_method,
      types = stats::setNames(efa$item_types$model_type, efa$item_types$item),
      missing = efa$missing, smooth = efa$smoothed, guidance = efa$guidance
    )
  }
  setup <- c(setup, nomo_stability_count_setup(counts))

  # Every random number is drawn here, before the work is divided, so the
  # result is the same on one process and on several.
  draws <- nomo_stability_draw(nrow(setup$data), resamples, seed)
  workers <- min(as.integer(workers), resamples)
  runs <- if (workers == 1L) {
    nomo_stability_run(draws, setup, show = TRUE)
  } else {
    nomo_stability_on_workers(draws, setup, workers)
  }

  out <- list(
    call = match.call(),
    n_cases = nrow(setup$data),
    n_items = length(setup$items),
    n_factors = setup$k,
    rotation = efa$rotation,
    fm = efa$fm,
    correlation_method = setup$method,
    missing = efa$missing,
    parallel_rule = counts$parallel$rule,
    resamples = resamples,
    seed = if (is.null(seed)) NA_integer_ else as.integer(seed),
    workers = workers,
    counts_supplied = supplied
  )
  out <- c(out, nomo_stability_results(runs, setup, efa))
  out$decision_log <- nomo_stability_log(out, counts)
  class(out) <- c("nomo_stability", "list")
  out
}


# The full-sample results ------------------------------------------------------------

# What each resample needs from the full-sample EFA: the analyzed data as
# numbers, converted once with the full sample's modeling types, and every
# setting. A resample never chooses a setting of its own.
nomo_stability_setup <- function(data, efa) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  if (!inherits(efa, "nomo_efa")) {
    stop("`efa` must be a result of `nomo_efa()`.", call. = FALSE)
  }
  absent <- setdiff(efa$items, names(data))
  if (length(absent)) {
    stop(sprintf("`data` lacks %s of `efa`: %s.",
                 nomo_present_noun(length(absent), "an item", "items"),
                 paste(absent, collapse = ", ")), call. = FALSE)
  }
  x <- suppressWarnings(nomo_factors_numeric_data(data[efa$items], efa$item_types))
  complete <- !anyNA(x)
  if (efa$missing == "complete") {
    x <- x[stats::complete.cases(x), , drop = FALSE]
    complete <- TRUE
  }
  if (nrow(x) != efa$n_cases) {
    stop(sprintf("`data` has %d cases to analyze, and `efa` was fitted to %d. %s",
                 nrow(x), efa$n_cases, "Pass the data that `efa` was fitted to."),
         call. = FALSE)
  }

  setup <- list(
    data = x, items = efa$items, model_types = efa$item_types$model_type,
    method = efa$correlation_method, use = efa$missing, smooth = isTRUE(efa$smoothed),
    # Without one sample size for the whole matrix, psych::fa() is given none.
    n_obs = if (complete) nrow(x),
    k = efa$n_factors, rotation = efa$rotation, fm = efa$fm, oblique = isTRUE(efa$oblique),
    target = efa$pattern_matrix, references = nomo_efa_references(efa$guidance)
  )
  again <- nomo_stability_try(nomo_stability_correlate(x, setup)$corr)
  if (!nomo_stability_same(again, efa$correlation_matrix)) {
    stop("`data` does not reproduce the correlations in `efa`. ",
         "Pass the data that `efa` was fitted to, unchanged.", call. = FALSE)
  }
  setup
}


# A full-sample factor-count result describes the same analysis only when it
# used the same items, correlations, and missing-data handling.
nomo_stability_check_counts <- function(counts, efa) {
  if (!inherits(counts, "nomo_factors")) {
    stop("`counts` must be NULL or a result of `nomo_factors()`.", call. = FALSE)
  }
  same <- setequal(counts$items, efa$items) && identical(counts$missing, efa$missing) &&
    nomo_stability_same(counts$correlation_matrix[efa$items, efa$items], efa$correlation_matrix)
  if (!same) {
    stop("`counts` and `efa` were not computed from the same data, items, type of ",
         "correlation, and missing-data handling.", call. = FALSE)
  }
}


# Two correlation matrices of the same data agree closely whatever the order
# of the items, which a polychoric correlation depends on very slightly.
nomo_stability_same <- function(a, b) {
  is.numeric(a) && isTRUE(all(abs(a - b) < 1e-4))
}


# The criteria to repeat, those of them the full sample had, with the settings
# of the full-sample run. The null eigenvalues of parallel analysis are the full
# sample's: drawing new ones for every resample would multiply the run time and
# add simulation error to what is meant to show sampling error.
nomo_stability_count_setup <- function(counts) {
  evidence <- counts$evidence[counts$evidence$criterion %in% nomo_stability_criteria, ,
                              drop = FALSE]
  list(
    criteria = tibble::tibble(criterion = evidence$criterion, method = evidence$method,
                              full_sample = evidence$n_factors),
    counts_fm = counts$fm,
    reference = counts$parallel$table$random_reference,
    max_factors = nrow(counts$map$table) - 1L
  )
}


# The resamples ----------------------------------------------------------------------

# The rows of each resample, and a seed for each one's rotation, which psych
# begins from random starting positions.
nomo_stability_draw <- function(n, resamples, seed) {
  draw <- function() {
    list(
      rows = matrix(sample.int(n, as.numeric(n) * resamples, replace = TRUE), nrow = n),
      starts = sample.int(.Machine$integer.max, resamples)
    )
  }
  if (is.null(seed)) draw() else withr::with_seed(as.integer(seed), draw())
}


# The resamples in `draws`, one after another. The generator is named, since a
# worker has R's default one whatever the session uses.
nomo_stability_run <- function(draws, setup, show = FALSE) {
  resamples <- length(draws$starts)
  bar <- if (show) nomo_progress_start(resamples, "Stability: resamples")
  lapply(seq_len(resamples), function(i) {
    out <- withr::with_seed(
      draws$starts[[i]], nomo_stability_one(draws$rows[, i], setup),
      .rng_kind = "Mersenne-Twister", .rng_normal_kind = "Inversion",
      .rng_sample_kind = "Rejection"
    )
    nomo_progress_tick(bar)
    out
  })
}


nomo_stability_on_workers <- function(draws, setup, workers) {
  # Choosing a port for the workers can draw a random number.
  cluster <- withr::with_preserve_seed(parallel::makePSOCKcluster(workers))
  on.exit(parallel::stopCluster(cluster))
  # On Unix, psych's polychoric correlations would start processes of their own
  # on each worker.
  parallel::clusterCall(cluster, options, mc.cores = 1L)
  parts <- lapply(parallel::splitIndices(length(draws$starts), workers), function(i) {
    list(rows = draws$rows[, i, drop = FALSE], starts = draws$starts[i])
  })
  do.call(c, parallel::clusterApply(cluster, parts, nomo_stability_run, setup = setup))
}


# A value, or the message of the error that prevented it.
nomo_stability_try <- function(expr) {
  tryCatch(expr, error = function(e) conditionMessage(e))
}


# One resample: the suggested number of factors by each criterion, the aligned
# EFA solution, and, by the step it stopped at, the reason for anything that
# could not be computed.
nomo_stability_one <- function(rows, setup) {
  x <- setup$data[rows, , drop = FALSE]
  out <- list(counts = rep(NA_integer_, nrow(setup$criteria)), problems = character())
  read <- nomo_stability_try(nomo_stability_correlate(x, setup))
  if (is.character(read)) {
    out$problems <- c("Correlations" = read)
    return(out)
  }

  counts <- nomo_stability_count(read, setup)
  failed <- vapply(counts, is.character, logical(1))
  out$counts[!failed] <- as.integer(unlist(counts[!failed]))
  out$problems <- stats::setNames(as.character(counts[failed]), setup$criteria$method[failed])

  solution <- nomo_stability_try(nomo_stability_solve(read, setup))
  if (is.character(solution)) {
    out$problems <- c(out$problems, "EFA" = solution)
    return(out)
  }
  out$improper <- any(nomo_efa_improper(solution$communality, solution$uniqueness))
  matched <- nomo_stability_match(solution$pattern, solution$phi, setup$target)
  marks <- lapply(seq_along(setup$items), function(i) {
    nomo_efa_item_marks(matched$pattern[i, ], solution$communality[[i]], setup$references)
  })
  out$primary <- vapply(marks, `[[`, integer(1), "primary")
  out$marks <- vapply(nomo_stability_marks, function(mark) {
    vapply(marks, `[[`, logical(1), mark)
  }, logical(length(marks)))

  rotated <- nomo_stability_try(nomo_stability_rotate(matched$pattern, matched$phi, setup))
  if (is.character(rotated)) {
    out$problems <- c(out$problems, "Target rotation" = rotated)
  } else {
    out$loadings <- rotated
  }
  out
}


# The correlations of the analyzed items with the full sample's type of
# correlation, or an error that says why this resample has none. A matrix that
# is not positive definite is smoothed only when the full sample's was.
nomo_stability_correlate <- function(x, setup) {
  constant <- vapply(x, function(v) length(unique(v[!is.na(v)])) < 2L, logical(1))
  if (any(constant)) {
    stop("Every case drawn has the same response to ",
         nomo_present_or(names(x)[constant], "and"), ".")
  }
  corr <- suppressWarnings(
    nomo_factors_correlation(x, setup$model_types, setup$method, setup$use)
  )
  pairs <- nomo_factors_pairwise_n(x)
  if (min(pairs) < 3L || any(!is.finite(corr))) {
    stop("Two items have too few cases in common for a correlation.")
  }
  if (min(eigen(corr, symmetric = TRUE, only.values = TRUE)$values) <= 1e-08) {
    if (!setup$smooth) stop("The correlation matrix is not positive definite.")
    corr <- suppressWarnings(psych::cor.smooth(corr))
  }
  list(corr = corr, pairs = pairs)
}


# The number of factors each criterion suggests, or the reason it gives none.
nomo_stability_count <- function(read, setup) {
  map <- nomo_factors_map(read$corr, setup$max_factors)
  lapply(setup$criteria$criterion, function(id) {
    switch(id,
      parallel = nomo_stability_try(nomo_factors_stopping_count(
        setup$reference,
        nomo_factors_factor_eigenvalues(read$corr, setup$counts_fm,
                                        if (setup$counts_fm == "minchi") read$pairs)
      )),
      map_original = map$n_factors_original,
      map_revised = map$n_factors_revised,
      ekc = {
        ekc <- nomo_factors_ekc(read$corr, setup$n_obs)
        if (ekc$available) ekc$n_factors else ekc$reason
      }
    )
  })
}


# The EFA with the full sample's settings. nomo_efa() keeps a solution that did
# not converge and flags it; here it would be counted as if it were a solution.
nomo_stability_solve <- function(read, setup) {
  fitted <- nomo_efa_fit(read$corr, setup$k, setup$rotation, setup$fm,
                         n_obs = setup$n_obs, np_obs = read$pairs)
  solution <- nomo_efa_solution(fitted$fit, setup$items)
  if (any(nomo_efa_nonconverged(fitted$messages)) || any(!is.finite(solution$pattern))) {
    stop("The extraction or the rotation did not converge.")
  }
  solution
}


# Alignment --------------------------------------------------------------------------
#
# The order and the direction of the factors are arbitrary in every solution,
# so they are settled first. The matched solution is then rotated to the full
# sample's pattern, which a mean or a standard error of a loading needs (Zientek
# & Thompson, 2007).

# The solution with its factors in the order and direction of `target`: the
# pairing with the largest sum of absolute congruence coefficients, each factor
# turned so that its coefficient is positive.
nomo_stability_match <- function(pattern, phi, target) {
  congruence <- crossprod(pattern, target) /
    sqrt(tcrossprod(colSums(pattern^2), colSums(target^2)))
  from <- nomo_stability_assign(abs(congruence))
  turn <- ifelse(congruence[cbind(from, seq_along(from))] < 0, -1, 1)
  pattern <- sweep(pattern[, from, drop = FALSE], 2L, turn, `*`)
  phi <- phi[from, from, drop = FALSE] * tcrossprod(turn)
  dimnames(pattern) <- dimnames(target)
  list(pattern = pattern, phi = phi)
}


# The row to pair with each column of a square matrix so that the sum of the
# paired values is as large as possible, by the Hungarian method with row and
# column potentials. Taking the best pair first and then the next can end with
# a worse pairing overall.
nomo_stability_assign <- function(value) {
  k <- ncol(value)
  cost <- max(value) - value
  # Position 1 of each vector stands for "no column yet".
  row_potential <- numeric(k)
  column_potential <- numeric(k + 1L)
  paired <- integer(k + 1L)
  for (row in seq_len(k)) {
    paired[[1L]] <- row
    at <- 1L
    slack <- rep(Inf, k + 1L)
    previous <- rep(1L, k + 1L)
    used <- rep(FALSE, k + 1L)
    while (paired[[at]] != 0L) {
      used[[at]] <- TRUE
      open <- which(!used)
      through <- cost[paired[[at]], open - 1L] - row_potential[[paired[[at]]]] -
        column_potential[open]
      closer <- through < slack[open]
      slack[open[closer]] <- through[closer]
      previous[open[closer]] <- at
      at_next <- open[[which.min(slack[open])]]
      step <- slack[[at_next]]
      row_potential[paired[used]] <- row_potential[paired[used]] + step
      column_potential[used] <- column_potential[used] - step
      slack[open] <- slack[open] - step
      at <- at_next
    }
    while (at != 1L) {
      paired[[at]] <- paired[[previous[[at]]]]
      at <- previous[[at]]
    }
  }
  paired[-1L]
}


# The matched solution rotated as close to the full-sample pattern as its own
# kind of rotation allows. An oblique rotation starts from the resample's own
# factors: with the factor correlations written as T'T, the pattern times T' is
# an orthogonal solution, and T rotates it back to the pattern.
nomo_stability_rotate <- function(pattern, phi, setup) {
  if (setup$k == 1L) return(pattern)
  rotated <- tryCatch(
    if (setup$oblique) {
      start <- chol(phi)
      GPArotation::targetQ(pattern %*% t(start), Tmat = start, Target = setup$target)
    } else {
      GPArotation::targetT(pattern, Target = setup$target)
    },
    warning = function(w) stop("The rotation did not converge.")
  )
  matrix(rotated$loadings, nrow = nrow(pattern), dimnames = dimnames(pattern))
}


# The results ------------------------------------------------------------------------

# The Monte Carlo standard error of a share of `n` resamples.
nomo_stability_se <- function(share, n) sqrt(share * (1 - share) / n)


nomo_stability_results <- function(runs, setup, efa) {
  has <- function(field) vapply(runs, function(run) !is.null(run[[field]]), logical(1))
  problems <- unlist(lapply(runs, `[[`, "problems"))
  solved <- has("primary")
  if (!any(solved)) {
    stop("None of the ", length(runs), " resamples gave an EFA solution. Most often: ",
         names(sort(table(problems), decreasing = TRUE))[[1L]], call. = FALSE)
  }

  # Which factor each item loads on most, and its marks, in each resample's own
  # rotation. See the details of ?nomo_stability for why not in the target one.
  full <- unname(apply(abs(setup$target), 1L, which.max))
  primary <- vapply(runs[solved], `[[`, integer(length(full)), "primary")
  kept <- primary == full
  n <- sum(solved)
  every <- colSums(kept) == length(full)
  # For each full-sample factor: how often did the same items load most on it?
  recovered <- vapply(seq_len(setup$k), function(j) {
    mean(colSums((primary == j) != (full == j)) == 0)
  }, numeric(1))
  consistent <- c(mean(every), recovered)
  marks <- Reduce(`+`, lapply(runs[solved], `[[`, "marks")) / n
  same <- rowMeans(kept)
  items <- tibble::tibble(
    item = setup$items, primary_factor = colnames(setup$target)[full],
    same_primary = same, same_primary_mc_se = nomo_stability_se(same, n)
  )
  for (mark in nomo_stability_marks) {
    items[[paste0(mark, "_full")]] <- efa$item_summary[[mark]]
    items[[mark]] <- marks[, mark]
    items[[paste0(mark, "_mc_se")]] <- nomo_stability_se(marks[, mark], n)
  }

  improper <- vapply(runs, function(run) isTRUE(run$improper), logical(1))
  structure_kept <- rep(NA, length(runs))
  structure_kept[solved] <- every
  counts <- matrix(unlist(lapply(runs, `[[`, "counts")), nrow = length(runs), byrow = TRUE,
                   dimnames = list(NULL, setup$criteria$criterion))
  list(
    factor_counts = nomo_stability_shares(counts, setup$criteria),
    structure = tibble::tibble(
      factor = c("all", colnames(setup$target)),
      items = c(length(full), tabulate(full, setup$k)),
      share = consistent, mc_se = nomo_stability_se(consistent, n), resamples = n
    ),
    items = items,
    loadings = nomo_stability_loadings(lapply(runs[has("loadings")], `[[`, "loadings"),
                                       setup$target),
    diagnostics = nomo_stability_diagnostics(problems, sum(improper)),
    replications = tibble::add_column(
      tibble::as_tibble(counts), resample = seq_along(runs), efa = solved,
      structure_kept = structure_kept, improper = improper,
      problem = vapply(runs, function(run) paste(run$problems, collapse = " "), character(1)),
      .before = 1L
    )
  )
}


# The share of resamples in which each criterion suggested each number of
# factors, over the resamples for which it suggested one.
nomo_stability_shares <- function(counts, criteria) {
  dplyr::bind_rows(lapply(seq_len(nrow(criteria)), function(i) {
    found <- counts[!is.na(counts[, i]), i]
    full <- criteria$full_sample[[i]]
    numbers <- sort(unique(c(full, found)))
    share <- vapply(numbers, function(k) mean(found == k), numeric(1))
    tibble::tibble(
      criterion = criteria$criterion[[i]], method = criteria$method[[i]],
      n_factors = numbers, full_sample = numbers == full, share = share,
      mc_se = nomo_stability_se(share, length(found)), resamples = length(found)
    )
  }))
}


# The distribution of each loading over the target-rotated solutions, one row
# per item and factor, item by item.
nomo_stability_loadings <- function(solutions, target) {
  # With no solution at all, every value is missing.
  values <- matrix(as.numeric(unlist(solutions)), nrow = length(target))
  interval <- apply(values, 1L, stats::quantile, probs = c(0.025, 0.975), names = FALSE)
  out <- tibble::tibble(
    item = rep(rownames(target), ncol(target)),
    factor = rep(colnames(target), each = nrow(target)),
    loading = as.vector(target),
    mean = rowMeans(values),
    se = apply(values, 1L, stats::sd),
    low = interval[1L, ],
    high = interval[2L, ]
  )
  out[order(match(out$item, rownames(target))), ]
}


# What went wrong, how often, and what the resample was left out of.
nomo_stability_diagnostics <- function(problems, improper) {
  effect <- c(
    "Correlations" = "left out of every result",
    "EFA" = "left out of the structure, items, and loadings",
    "Target rotation" = "left out of the loadings"
  )
  steps <- as.character(names(problems))
  left_out <- unname(effect[steps])
  left_out[is.na(left_out)] <- "left out of this criterion"
  out <- tibble::tibble(step = steps, problem = as.character(problems), effect = left_out)
  out <- dplyr::count(out, step, problem, effect, name = "resamples")
  if (improper > 0L) {
    out <- dplyr::bind_rows(out, tibble::tibble(
      step = "EFA", problem = "At least one item has an improper (Heywood) communality.",
      effect = "kept", resamples = improper
    ))
  }
  out
}


nomo_stability_log <- function(x, counts) {
  log <- nomo_log_add(
    nomo_log_new(), "efa", "Stability", "resamples", value = x$resamples, severity = "info",
    observation = sprintf(
      "%d samples of %d cases were drawn from the data with replacement%s.",
      x$resamples, x$n_cases,
      if (is.na(x$seed)) ", without a seed" else sprintf(" (seed %d)", x$seed)
    ),
    recommendation = paste(
      "Report the number of resamples and the seed. The shares describe how the",
      "results vary from sample to sample; no value marks them as stable."
    )
  )
  log <- nomo_log_add(
    log, "efa", "Factor count", "criteria", value = length(unique(x$factor_counts$criterion)),
    severity = "info",
    observation = sprintf(
      paste(
        "%s repeated in each resample. Parallel analysis compared every resample",
        "with the null eigenvalues of the full sample (%s rule)."
      ),
      nomo_stability_sentence(unique(x$factor_counts$method), "was", "were"), x$parallel_rule
    ),
    recommendation = if (x$counts_supplied) "" else paste(
      "No `counts` were given, so `nomo_factors()` was run with its defaults on",
      "the same items."
    )
  )
  left <- counts$evidence$method[!counts$evidence$criterion %in% nomo_stability_criteria]
  status <- counts$criterion_status
  absent <- status$method[status$criterion %in% nomo_stability_criteria &
                            status$status != "available"]
  log <- nomo_log_add(
    log, "efa", "Factor count", "criteria_not_repeated", value = length(left), severity = "info",
    observation = paste0(
      "Criteria that simulate their own comparison data, such as NEST and comparison ",
      "data, are not repeated, because that would multiply the run time.",
      if (length(left)) {
        paste0(" In `counts`, ", nomo_stability_sentence(left, "was", "were"), " not repeated.")
      },
      if (length(absent)) {
        paste0(" ", nomo_stability_sentence(absent, "was", "were"),
               " not available in the full sample.")
      }
    ),
    recommendation = "Read them in the full-sample result of `nomo_factors()`."
  )
  log <- nomo_log_add(
    log, "efa", "Alignment", "alignment", severity = "info",
    observation = paste(
      "Factors were matched to the full-sample factors by Tucker's congruence. The",
      "item and structure shares come from each resample's own rotation, and the",
      "loadings from a rotation toward the full-sample pattern."
    )
  )

  failed <- x$diagnostics[x$diagnostics$effect != "kept", , drop = FALSE]
  incomplete <- sum(nzchar(x$replications$problem))
  if (incomplete > 0L) {
    log <- nomo_log_add(
      log, "efa", "Failed resamples", "failed", value = incomplete, reference = "0",
      severity = "review",
      observation = sprintf(
        "%d of %d resamples could not be analyzed in full. Most often: %s",
        incomplete, x$resamples, failed$problem[[which.max(failed$resamples)]]
      ),
      recommendation = paste(
        "The shares are over the other resamples and may look better than they",
        "should. nomo_table(x, \"diagnostics\") gives every reason."
      )
    )
  }
  improper <- sum(x$replications$improper)
  if (improper > 0L) {
    log <- nomo_log_add(
      log, "efa", "Improper solutions", "heywood", value = improper, reference = "0",
      severity = "review",
      observation = sprintf(
        "%d of %d solutions had an improper (Heywood) communality and were kept",
        improper, sum(x$replications$efa)
      ),
      recommendation = paste(
        "Leaving them out would describe only the samples that behaved well.",
        "Consider whether too many factors were extracted."
      )
    )
  }
  if (x$resamples < nomo_stability_usual) {
    log <- nomo_log_add(
      log, "efa", "Number of resamples", "resamples", value = x$resamples, reference = "200",
      severity = "review",
      observation = sprintf("%d resamples were drawn, fewer than 200", x$resamples),
      recommendation = "Use at least 200 for results you report."
    )
  }
  log
}


# Names and the verb for their number: "MAP and EKC were".
nomo_stability_sentence <- function(names, one, several) {
  paste(nomo_present_or(names, "and"), nomo_present_noun(length(names), one, several))
}


# Presentation -----------------------------------------------------------------------

#' @rdname printing
#' @export
print.nomo_stability <- function(x, digits = NULL, ...) {
  nomo_present_local_digits(digits)
  nomo_stability_present(x)
  invisible(x)
}


# summary() adds the simulation error of the item shares, the loadings, and
# what went wrong, which are tables of the object itself.
#' @export
summary.nomo_stability <- function(object, ...) {
  class(object) <- c("summary_nomo_stability", "list")
  object
}


#' @rdname printing
#' @export
print.summary_nomo_stability <- function(x, digits = NULL, ...) {
  nomo_present_local_digits(digits)
  nomo_stability_present(x, detail = TRUE)
  invisible(x)
}


#' @export
nomo_table.nomo_stability <- function(x, type = c("factor_counts", "structure", "items",
                                                  "loadings", "diagnostics", "replications",
                                                  "decision_log"), ...) {
  type <- nomo_match_arg(type)
  x[[type]]
}


nomo_stability_present <- function(x, detail = FALSE) {
  share <- function(v) nomo_present_stat(v, "proportion")
  nomo_present_header("nomo_stability", "Bootstrap stability of an exploratory analysis",
                      summary = detail)
  nomo_present_facts(c(
    sprintf("Cases: %d", x$n_cases), sprintf("Items: %d", x$n_items),
    sprintf("Factors in the EFA: %d", x$n_factors)
  ))
  nomo_present_facts(c(
    sprintf("Resamples: %d", x$resamples),
    sprintf("With an EFA solution: %d", sum(x$replications$efa)),
    sprintf("Seed: %s", if (is.na(x$seed)) "none" else x$seed)
  ))

  nomo_present_section("Number of factors suggested")
  numbers <- sort(unique(x$factor_counts$n_factors))
  rows <- split(x$factor_counts, factor(x$factor_counts$method, unique(x$factor_counts$method)))
  shown <- dplyr::bind_rows(lapply(rows, function(d) {
    at <- match(numbers, d$n_factors)
    cells <- share(ifelse(is.na(at), 0, d$share[at]))
    data.frame(method = d$method[[1L]], full = d$n_factors[d$full_sample],
               as.list(stats::setNames(cells, paste0("n", numbers))))
  }))
  nomo_present_table(
    shown,
    c("Criterion" = "method", "Full sample" = "full",
      stats::setNames(paste0("n", numbers), numbers)),
    more = "nomo_table(x)", keep = c("Full sample", numbers[numbers == x$n_factors])
  )
  nomo_present_text("Share of resamples that suggested each number of factors.", indent = 2L)

  nomo_present_section("Structure")
  if (x$n_factors == 1L) {
    nomo_present_text("With one factor, every item keeps it by definition.", indent = 2L)
  } else {
    structure <- x$structure
    structure$factor[[1L]] <- "All factors"
    nomo_present_table(
      structure, c("Factor" = "factor", "Items" = "items", "Same items" = "share", "SE" = "mc_se"),
      formats = list(share = share, mc_se = share), more = "nomo_table(x, \"structure\")",
      keep = "Same items"
    )
    nomo_present_text(
      "Share of resamples in which exactly the same items loaded most on the factor, ",
      "with its Monte Carlo standard error.", indent = 2L
    )
  }

  nomo_present_section("Items")
  items <- x$items
  # A space takes the place of a missing star, so the decimals line up.
  starred <- lapply(stats::setNames(nm = nomo_stability_marks), function(mark) {
    full <- items[[paste0(mark, "_full")]]
    function(v) paste0(share(v), ifelse(full, "*", " "))
  })
  nomo_present_table(
    items,
    c("Item" = "item", "Factor" = "primary_factor", "Same factor" = "same_primary",
      if (detail) c("SE" = "same_primary_mc_se"), "Weak primary" = "weak_primary",
      "Cross-loading" = "cross_loading", "Low communality" = "low_communality"),
    formats = c(list(same_primary = share, same_primary_mc_se = share), starred),
    more = "nomo_table(x, \"items\")", keep = c("Factor", "Same factor")
  )
  nomo_present_text(
    "Share of resamples in which the item loaded most on the same factor, and in ",
    "which it had each mark of nomo_efa(). ",
    if (any(unlist(items[paste0(nomo_stability_marks, "_full")]))) {
      "* The item has this mark in the full sample."
    }, indent = 2L
  )
  if (detail) nomo_stability_detail(x)

  nomo_present_flagged(x$decision_log, recommendation = TRUE)
  cat("\n")
  nomo_present_text(
    "The shares show how much these results vary from sample to sample. No value ",
    "marks a result as stable, and no item was removed."
  )
  nomo_present_pointer(
    c(if (!detail) "summary(x)", "plot(x)"),
    c(if (!detail) "the loadings and their standard errors", "the item shares")
  )
  invisible(x)
}


# What summary() adds.
nomo_stability_detail <- function(x) {
  loading <- function(v) nomo_present_stat(v, "loading")
  primary <- x$loadings[x$loadings$factor == x$items$primary_factor[
    match(x$loadings$item, x$items$item)], , drop = FALSE]
  primary$interval <- paste(loading(primary$low), "to", loading(primary$high))
  nomo_present_section("Primary loadings")
  nomo_present_table(
    primary,
    c("Item" = "item", "Factor" = "factor", "Loading" = "loading", "Mean" = "mean",
      "SE" = "se", "95% interval" = "interval"),
    formats = list(loading = loading, mean = loading, se = loading),
    more = "nomo_table(x, \"loadings\")", keep = c("Factor", "Loading", "SE")
  )
  nomo_present_text("nomo_table(x, \"loadings\") has every loading.", indent = 2L)

  if (nrow(x$diagnostics)) {
    nomo_present_section("Problems in the resamples")
    nomo_present_bullets(sprintf(
      "%s, %s, %s: %s", x$diagnostics$step,
      vapply(x$diagnostics$resamples, nomo_present_count, character(1), singular = "resample"),
      x$diagnostics$effect, x$diagnostics$problem
    ))
  }
  nomo_present_key(c(
    "SE of a share" = "Monte Carlo standard error, given the number of resamples",
    "Mean, SE, 95% interval" = paste(
      "Mean, standard deviation, and 2.5th and 97.5th percentiles of the loading",
      "over the resamples, after rotation toward the full-sample pattern"
    )
  ))
}


# Plot -------------------------------------------------------------------------------

#' Plot bootstrap stability
#'
#' @param x A `nomo_stability` object from [nomo_stability()].
#' @param type Plot type. `"items"` shows, for each item, the share of
#'   resamples in which it kept its primary factor. `"factor_counts"` shows how
#'   often each criterion suggested each number of factors.
#' @param ... Unused.
#'
#' @return A `ggplot2` object. In `"items"`, a line spans one Monte Carlo
#'   standard error on each side of the share, and the panels are the
#'   full-sample factors. In `"factor_counts"`, the number suggested in the full
#'   sample is darker, and the panels are the criteria. No threshold is drawn.
#'
#' @examples
#' items <- paste0("a", 1:5)
#' efa <- nomo_efa(nomo_demo_continuous, items = items, factors = 1)
#' counts <- nomo_factors(nomo_demo_continuous, items = items, n_iter = 10)
#' stability <- nomo_stability(nomo_demo_continuous, efa, counts,
#'                             resamples = 10, seed = 2026)
#' p <- plot(stability)
#' p <- plot(stability, type = "factor_counts")
#' @export
plot.nomo_stability <- function(x, type = c("items", "factor_counts"), ...) {
  type <- nomo_match_arg(type)
  if (type == "items") {
    dat <- x$items
    dat$item <- factor(dat$item, levels = rev(dat$item))
    dat$share <- dat$same_primary
    dat$low <- pmax(dat$share - dat$same_primary_mc_se, 0)
    dat$high <- pmin(dat$share + dat$same_primary_mc_se, 1)
    return(
      ggplot2::ggplot(dat, ggplot2::aes(x = share, y = item)) +
        ggplot2::geom_linerange(ggplot2::aes(xmin = low, xmax = high), colour = "grey50") +
        ggplot2::geom_point(size = 2.5, colour = "grey20") +
        ggplot2::facet_grid(rows = ggplot2::vars(primary_factor), scales = "free_y",
                            space = "free_y") +
        ggplot2::scale_x_continuous(limits = c(0, 1), labels = nomo_plot_bounded_labels) +
        nomo_plot_labs(
          title = "How often each item kept its primary factor",
          subtitle = sprintf("%d resamples of %d cases.", sum(x$replications$efa), x$n_cases),
          x = "Share of resamples", y = NULL,
          caption = paste(
            "Lines: one Monte Carlo standard error on each side. No share marks an",
            "item as stable."
          )
        ) +
        ggplot2::theme_minimal()
    )
  }
  dat <- x$factor_counts
  dat$method <- factor(dat$method, levels = unique(dat$method))
  dat$source <- factor(ifelse(dat$full_sample, "Yes", "No"), levels = c("Yes", "No"))
  ggplot2::ggplot(dat, ggplot2::aes(x = factor(n_factors), y = share, fill = source)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::facet_wrap(ggplot2::vars(method)) +
    ggplot2::scale_fill_manual(name = "Suggested in the full sample",
                               values = c(Yes = "grey30", No = "grey75")) +
    ggplot2::scale_y_continuous(limits = c(0, 1), labels = nomo_plot_bounded_labels) +
    nomo_plot_labs(
      title = "How often each number of factors was suggested",
      subtitle = sprintf("%d resamples of %d cases.", x$resamples, x$n_cases),
      x = "Number of factors", y = "Share of resamples",
      caption = "Parallel analysis uses the null eigenvalues of the full sample."
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")
}
