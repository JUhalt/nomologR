# Bootstrap stability of an exploratory analysis (#196) ------------------------------

# Cases whose correlations are exactly those of a model with two factors that
# correlate .30. Three items belong to each, and `mix` loads .45 on both.
stability_data <- function(n = 250L, items = c("a1", "a2", "a3", "b1", "b2", "b3", "mix")) {
  lambda <- rbind(a1 = c(.80, 0), a2 = c(.75, 0), a3 = c(.70, 0),
                  b1 = c(0, .80), b2 = c(0, .75), b3 = c(0, .70), mix = c(.45, .45))
  sigma <- lambda %*% matrix(c(1, .3, .3, 1), 2L) %*% t(lambda)
  diag(sigma) <- 1
  drawn <- withr::with_seed(19601, matrix(stats::rnorm(n * nrow(lambda)), n))
  drawn <- scale(drawn, scale = FALSE)
  drawn <- drawn %*% solve(chol(stats::cov(drawn))) %*% chol(sigma)
  colnames(drawn) <- rownames(lambda)
  as.data.frame(drawn)[items]
}

# A seed is set because psych::fa() starts its rotations at random.
stability_efa <- function(data, factors = 2L, ...) {
  withr::with_seed(19602, nomo_efa(data, factors = factors, ...))
}

stability_counts <- function(data, ...) {
  nomo_factors(data, n_iter = 10L, seed = 19603L, ...)
}

# One analysis of those cases, used by several tests.
stability_example <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      data <- stability_data()
      efa <- stability_efa(data)
      counts <- stability_counts(data)
      cached <<- list(data = data, efa = efa, counts = counts,
                      result = nomo_stability(data, efa, counts, resamples = 30, seed = 7))
    }
    cached
  }
})

# The same call as in the example, with changes.
stability_again <- function(...) {
  x <- stability_example()
  args <- list(data = x$data, efa = x$efa, counts = x$counts, resamples = 30, seed = 7)
  changes <- list(...)
  args[names(changes)] <- changes
  do.call(nomo_stability, args)
}

# What one resample needs, for tests of the steps.
stability_setup <- function(data, efa, counts) {
  c(nomo_stability_setup(data, efa), nomo_stability_count_setup(counts))
}

# Every field but the call and the number of processes.
stability_fields <- function(x) unclass(x)[setdiff(names(x), c("call", "workers"))]


# Results ----------------------------------------------------------------------------

test_that("a clear structure comes back and an item between two factors does not", {
  x <- stability_example()$result
  expect_s3_class(x, "nomo_stability")
  items <- x$items
  clear <- items$item != "mix"
  expect_true(all(items$same_primary[clear] == 1))
  # The item loads equally on both factors in these cases, so which one is its
  # primary factor is settled by chance in every resample.
  expect_gt(items$same_primary[!clear], .2)
  expect_lt(items$same_primary[!clear], .8)
  expect_identical(items$item, names(stability_data()))
  primary <- stability_example()$efa$item_summary$primary_factor
  expect_identical(items$primary_factor, primary)
  expect_identical(items$cross_loading_full, stability_example()$efa$item_summary$cross_loading)
  expect_true(items$cross_loading[!clear] > .9)
  expect_true(all(items$weak_primary[clear] == 0))

  # Only that item moves, so the structure comes back as often as it stays. The
  # share of a factor counts an item that joins it as well as one that leaves.
  expect_identical(x$structure$factor, c("all", "F1", "F2"))
  expect_identical(x$structure$items, c(7L, as.integer(table(primary))))
  expect_equal(x$structure$share, rep(items$same_primary[!clear], 3L))

  # Both MAP forms, EKC, and parallel analysis recover two factors.
  counts <- x$factor_counts
  expect_setequal(counts$criterion, c("parallel", "map_original", "map_revised", "ekc"))
  expect_true(all(counts$share[counts$n_factors == 2L] > .9))
  expect_true(all(counts$resamples == 30L))
  expect_equal(as.numeric(tapply(counts$share, counts$criterion, sum)), rep(1, 4L))
  expect_identical(nrow(x$diagnostics), 0L)
  expect_false("Failed resamples" %in% x$decision_log$object)
})


test_that("a share has the Monte Carlo standard error of a proportion", {
  x <- stability_example()$result
  expect_equal(x$items$same_primary_mc_se,
               sqrt(x$items$same_primary * (1 - x$items$same_primary) / 30))
  expect_equal(x$structure$mc_se, sqrt(x$structure$share * (1 - x$structure$share) / 30))
  expect_equal(x$factor_counts$mc_se,
               sqrt(x$factor_counts$share * (1 - x$factor_counts$share) / 30))
  expect_equal(x$items$cross_loading_mc_se,
               sqrt(x$items$cross_loading * (1 - x$items$cross_loading) / 30))
  expect_equal(nomo_stability_se(.5, 200), sqrt(.25 / 200))
})


test_that("the loadings have the full-sample value and its bootstrap distribution", {
  example <- stability_example()
  x <- example$result
  expect_identical(x$loadings$item, rep(names(example$data), each = 2L))
  expect_identical(x$loadings$factor, rep(c("F1", "F2"), times = 7L))
  expect_equal(x$loadings$loading, as.vector(t(example$efa$pattern_matrix)),
               ignore_attr = TRUE)
  expect_true(all(abs(x$loadings$mean - x$loadings$loading) < .05))
  expect_true(all(x$loadings$se > 0 & x$loadings$se < .15))
  expect_true(all(x$loadings$low < x$loadings$mean & x$loadings$mean < x$loadings$high))
  # Computed once more from two made-up solutions.
  target <- matrix(0, 2L, 2L, dimnames = list(c("i", "j"), c("F1", "F2")))
  two <- nomo_stability_loadings(list(target + 1:4, target + 3:6), target)
  expect_equal(two$item, c("i", "i", "j", "j"))
  expect_equal(two$mean, c(2, 4, 3, 5))
  expect_equal(two$se, rep(sqrt(2), 4L))
  expect_equal(two$low, c(2, 4, 3, 5) - .95)
})


test_that("the seed gives the same result and leaves the session's numbers alone", {
  skip_on_cran()
  first <- stability_example()$result
  withr::with_seed(11, {
    before <- nomo_test_rng_state()
    again <- stability_again()
    expect_identical(nomo_test_rng_state(), before)
  })
  expect_identical(stability_fields(again), stability_fields(first))
  expect_identical(first$seed, 7L)

  # Without a seed, the session's own numbers are used, once, before the work.
  unseeded <- withr::with_seed(7, stability_again(seed = NULL))
  expect_identical(unseeded$items, first$items)
  expect_true(is.na(unseeded$seed))
  expect_match(unseeded$decision_log$observation[[1L]], "without a seed", fixed = TRUE)
})


test_that("a resample is analyzed with R's default generator whatever the session has", {
  example <- stability_example()
  setup <- stability_setup(example$data, example$efa, example$counts)
  draws <- nomo_stability_draw(250L, 2L, 3L)
  expect_identical(dim(draws$rows), c(250L, 2L))
  default <- nomo_stability_run(draws, setup)
  # The outer seed is there for withr to go back to: in a session that has none,
  # it would leave the other generator in place for the tests that follow.
  withr::with_seed(5, withr::with_seed(5, .rng_kind = "Wichmann-Hill", {
    before <- nomo_test_rng_state()
    other <- nomo_stability_run(draws, setup)
    expect_identical(nomo_test_rng_state(), before)
  }))
  expect_identical(other, default)
})


# Workers ----------------------------------------------------------------------------

test_that("the work is divided among workers, which are stopped afterwards", {
  # It replaces functions of parallel, which a test run on CRAN does not do.
  skip_on_cran()
  stopped <- 0L
  sizes <- NULL
  testthat::local_mocked_bindings(
    makePSOCKcluster = function(workers) {
      stats::runif(1L)
      structure(list(workers), class = "cluster")
    },
    clusterCall = function(cl, fun, ...) NULL,
    clusterApply = function(cl, x, fun, ...) {
      sizes <<- vapply(x, function(part) length(part$starts), integer(1))
      lapply(x, fun, ...)
    },
    stopCluster = function(cl) stopped <<- stopped + 1L,
    .package = "parallel"
  )
  withr::with_seed(12, {
    before <- nomo_test_rng_state()
    divided <- stability_again(workers = 4)
    expect_identical(nomo_test_rng_state(), before)
  })
  expect_identical(stability_fields(divided), stability_fields(stability_example()$result))
  expect_identical(divided$workers, 4L)
  expect_length(sizes, 4L)
  expect_identical(sum(sizes), 30L)
  expect_identical(stopped, 1L)
  # There are never more workers than resamples.
  expect_identical(stability_again(resamples = 10, workers = 50)$workers, 10L)
})


test_that("two workers give the result of one process", {
  skip_on_cran()
  # Workers are separate R processes that load the installed nomologR, which
  # may be absent or older than this code under devtools::load_all().
  cl <- tryCatch(parallel::makePSOCKcluster(1L), error = function(e) NULL)
  if (is.null(cl)) skip("could not start a worker process")
  installed <- tryCatch(
    parallel::clusterCall(cl, function() {
      "nomo_stability" %in% getNamespaceExports("nomologR")
    })[[1L]],
    error = function(e) FALSE
  )
  parallel::stopCluster(cl)
  if (!isTRUE(installed)) skip("worker processes cannot load this version of nomologR")
  # CRAN policy: never more than two cores at once.
  expect_identical(stability_fields(stability_again(workers = 2)),
                   stability_fields(stability_example()$result))
})


# Alignment --------------------------------------------------------------------------

test_that("factors are paired so that the sum of the values is the largest possible", {
  permutations <- function(k) {
    if (k == 1L) return(list(1L))
    unlist(lapply(permutations(k - 1L), function(p) {
      lapply(seq_len(k), function(at) append(p, k, after = at - 1L))
    }), recursive = FALSE)
  }
  total <- function(value, rows) sum(value[cbind(rows, seq_along(rows))])
  withr::with_seed(19604, for (k in 1:5) {
    for (repeated in 1:8) {
      value <- matrix(stats::runif(k^2), k)
      best <- max(vapply(permutations(k), total, numeric(1), value = value))
      found <- nomo_stability_assign(value)
      expect_setequal(found, seq_len(k))
      expect_equal(total(value, found), best)
    }
  })
  # Taking the best pair first, .90, would leave .10, a worse sum than .80 + .80.
  expect_identical(nomo_stability_assign(matrix(c(.90, .80, .80, .10), 2L)), 2:1)
})


test_that("a solution is put in the order and direction of the full sample's", {
  target <- stability_example()$efa$pattern_matrix
  phi <- stability_example()$efa$factor_correlations
  turned <- target[, 2:1] %*% diag(c(-1, 1))
  matched <- nomo_stability_match(turned, phi * matrix(c(1, -1, -1, 1), 2L), target)
  expect_equal(matched$pattern, target, ignore_attr = TRUE)
  expect_identical(dimnames(matched$pattern), dimnames(target))
  expect_equal(matched$phi, phi, ignore_attr = TRUE)
  # One factor needs only its direction.
  one <- nomo_stability_match(-target[, 1L, drop = FALSE], matrix(1), target[, 1L, drop = FALSE])
  expect_equal(one$pattern, target[, 1L, drop = FALSE])
})


test_that("a target rotation finds the full-sample pattern again", {
  target <- stability_example()$efa$pattern_matrix
  phi <- stability_example()$efa$factor_correlations
  # Another oblique rotation of the same solution: factors F* = F T.
  turn <- matrix(c(1, .25, -.15, 1), 2L)
  turn <- turn %*% diag(1 / sqrt(diag(t(turn) %*% phi %*% turn)))
  other <- list(pattern = target %*% t(solve(turn)), phi = t(turn) %*% phi %*% turn)
  expect_equal(other$pattern %*% other$phi %*% t(other$pattern),
               target %*% phi %*% t(target), ignore_attr = TRUE)
  expect_gt(max(abs(other$pattern - target)), .05)
  setup <- list(k = 2L, oblique = TRUE, target = target)
  expect_equal(nomo_stability_rotate(other$pattern, other$phi, setup), target,
               tolerance = 1e-3, ignore_attr = TRUE)

  # An orthogonal solution is rotated orthogonally.
  angle <- matrix(c(cos(.3), sin(.3), -sin(.3), cos(.3)), 2L)
  setup$oblique <- FALSE
  expect_equal(nomo_stability_rotate(target %*% angle, diag(2L), setup), target,
               tolerance = 1e-3, ignore_attr = TRUE)
  # One factor is not rotated.
  expect_identical(nomo_stability_rotate(target, phi, list(k = 1L)), target)
})


test_that("orthogonal and one-factor solutions are analyzed", {
  skip_on_cran()
  data <- stats::na.omit(nomo_demo_continuous[c("a1", "a2", "a4", "b1", "b2", "b3")])
  counts <- stability_counts(data)
  efa <- stability_efa(data, rotation = "varimax")
  varimax <- nomo_stability(data, efa, counts, resamples = 10, seed = 1)
  expect_true(all(varimax$items$same_primary == 1))
  expect_equal(varimax$loadings$mean, as.vector(t(efa$pattern_matrix)), tolerance = .1)

  one <- nomo_stability(data, stability_efa(data, factors = 1L), counts, resamples = 10, seed = 1)
  expect_identical(one$structure$share, c(1, 1))
  expect_output(print(one), "With one factor, every item keeps it by definition.", fixed = TRUE)
})


# Resamples that fail ----------------------------------------------------------------

test_that("a resample without correlations is left out with the reason", {
  example <- stability_example()
  setup <- stability_setup(example$data, example$efa, example$counts)
  # Every case drawn is the same one.
  out <- nomo_stability_one(rep(1L, 250L), setup)
  expect_identical(names(out$problems), "Correlations")
  expect_match(out$problems, "Every case drawn has the same response to a1, a2,", fixed = TRUE)
  expect_true(all(is.na(out$counts)))
  expect_null(out$primary)

  # Five cases cannot give seven items a positive definite matrix.
  few <- nomo_stability_one(rep(1:5, 50L), setup)
  expect_identical(few$problems, c(Correlations = "The correlation matrix is not positive definite."))
  # It is smoothed when the full sample's matrix was.
  setup$smooth <- TRUE
  smoothed <- nomo_stability_correlate(example$data[rep(1:5, 50L), ], setup)
  expect_gt(min(eigen(smoothed$corr)$values), 0)

  # Two items that no case answered together.
  apart <- example$data
  apart$a1[1:125] <- NA
  apart$a2[126:250] <- NA
  expect_error(nomo_stability_correlate(apart, setup), "too few cases in common", fixed = TRUE)
})


test_that("an EFA that fails keeps the factor counts of its resample", {
  skip_on_cran()
  example <- stability_example()
  # Every third EFA does not converge, and one stops with an error.
  calls <- 0L
  fit <- nomo_efa_fit
  testthat::local_mocked_bindings(nomo_efa_fit = function(...) {
    calls <<- calls + 1L
    if (calls == 1L) stop("EFA estimation failed: singular.", call. = FALSE)
    out <- fit(...)
    if (calls %% 3L == 0L) out$messages <- "maximum iteration exceeded"
    out
  })
  x <- stability_again(resamples = 12)
  expect_identical(x$diagnostics$resamples, c(1L, 4L))
  expect_setequal(x$diagnostics$problem, c("EFA estimation failed: singular.",
                                           "The extraction or the rotation did not converge."))
  expect_identical(unique(x$diagnostics$effect), "left out of the structure, items, and loadings")
  expect_identical(unique(x$structure$resamples), 7L)
  expect_identical(unique(x$factor_counts$resamples), 12L)
  expect_identical(sum(x$replications$efa), 7L)
  expect_identical(is.na(x$replications$structure_kept), !x$replications$efa)
  failed <- x$decision_log[x$decision_log$object == "Failed resamples", ]
  expect_identical(failed$severity, "review")
  expect_match(failed$observation, "5 of 12 resamples could not be analyzed in full", fixed = TRUE)
  expect_match(failed$observation, "did not converge", fixed = TRUE)
  expect_output(print(x), "With an EFA solution: 7", fixed = TRUE)
  expect_output(print(summary(x)), "Problems in the resamples", fixed = TRUE)
  expect_output(print(summary(x)), "EFA, 1 resample, left out", fixed = TRUE)

  # Nothing can be reported when no resample gives a solution.
  testthat::local_mocked_bindings(nomo_efa_fit = function(...) stop("no solution", call. = FALSE))
  expect_error(stability_again(resamples = 10),
               "None of the 10 resamples gave an EFA solution. Most often: no solution",
               fixed = TRUE)
})


test_that("a criterion or a target rotation that fails costs only its own result", {
  skip_on_cran()
  testthat::local_mocked_bindings(
    nomo_factors_ekc = function(...) list(available = FALSE, reason = "EKC failed."),
    nomo_stability_rotate = function(...) stop("The rotation did not converge.")
  )
  x <- stability_again(resamples = 10)
  expect_setequal(x$diagnostics$step, c("Empirical Kaiser criterion", "Target rotation"))
  expect_setequal(x$diagnostics$effect, c("left out of this criterion", "left out of the loadings"))
  ekc <- x$factor_counts[x$factor_counts$criterion == "ekc", ]
  expect_identical(ekc$resamples, 0L)
  expect_true(is.na(ekc$share))
  expect_identical(unique(x$structure$resamples), 10L)
  expect_true(all(is.na(x$loadings$mean)))
  expect_false(anyNA(x$loadings$loading))
})


test_that("a target rotation that does not converge is a failure", {
  # It replaces a function of GPArotation, which a test run on CRAN does not do.
  skip_on_cran()
  example <- stability_example()
  testthat::local_mocked_bindings(
    targetQ = function(...) warning("Convergence not obtained in GPFoblq."),
    .package = "GPArotation"
  )
  expect_error(
    nomo_stability_rotate(example$efa$pattern_matrix, example$efa$factor_correlations,
                          list(k = 2L, oblique = TRUE, target = example$efa$pattern_matrix)),
    "The rotation did not converge.", fixed = TRUE
  )
})


test_that("an improper solution is counted, flagged, and kept", {
  skip_on_cran()
  calls <- 0L
  testthat::local_mocked_bindings(nomo_efa_improper = function(h2, uniqueness) {
    calls <<- calls + 1L
    seq_along(h2) == 1L & calls <= 4L
  })
  x <- stability_again(resamples = 10)
  expect_identical(x$diagnostics$effect, "kept")
  expect_identical(x$diagnostics$resamples, 4L)
  expect_identical(unique(x$structure$resamples), 10L)
  expect_identical(sum(x$replications$improper), 4L)
  flagged <- x$decision_log[x$decision_log$metric == "heywood", ]
  expect_match(flagged$observation, "4 of 10 solutions", fixed = TRUE)
  expect_identical(flagged$severity, "review")
})


# Settings held at the full sample's -------------------------------------------------

test_that("a resample that loses a category keeps the type of correlation", {
  skip_on_cran()
  items <- c("a1", "a2", "a3", "a4")
  data <- nomo_demo_ordinal[items]
  efa <- stability_efa(data, factors = 1L)
  counts <- stability_counts(data)
  expect_identical(efa$correlation_method, "polychoric")
  setup <- stability_setup(data, efa, counts)
  top <- max(setup$data$a1, na.rm = TRUE)
  rows <- which(is.na(setup$data$a1) | setup$data$a1 < top)
  rows <- rep_len(rows, nrow(data))
  expect_length(unique(stats::na.omit(setup$data$a1[rows])), 4L)
  out <- nomo_stability_one(rows, setup)
  expect_length(out$problems, 0L)
  lost <- nomo_stability_correlate(setup$data[rows, ], setup)$corr
  expect_false(isTRUE(all.equal(lost, stats::cor(setup$data[rows, ], use = "pairwise"),
                                tolerance = 1e-3)))
})


test_that("complete cases are resampled when the analysis used only those", {
  skip_on_cran()
  data <- stability_data()
  data$a1[1:20] <- NA
  efa <- stability_efa(data, missing = "complete")
  counts <- stability_counts(data, missing = "complete")
  setup <- stability_setup(data, efa, counts)
  expect_identical(nrow(setup$data), 230L)
  expect_identical(setup$n_obs, 230L)
  x <- nomo_stability(data, efa, counts, resamples = 10, seed = 1)
  expect_identical(x$n_cases, 230L)
  expect_true("ekc" %in% x$factor_counts$criterion)

  # With pairwise deletion there is no one sample size, so EKC is not available
  # in the full sample or repeated, and the log says so.
  efa <- stability_efa(data)
  counts <- stability_counts(data)
  expect_null(nomo_stability_setup(data, efa)$n_obs)
  x <- nomo_stability(data, efa, counts, resamples = 10, seed = 1)
  expect_false("ekc" %in% x$factor_counts$criterion)
  log <- x$decision_log[x$decision_log$metric == "criteria_not_repeated", ]
  expect_match(log$observation,
               "Empirical Kaiser criterion was not available in the full sample.", fixed = TRUE)
})


test_that("the counts use the full sample's settings, or nomo_factors() is run", {
  example <- stability_example()
  expect_identical(nomo_stability_count_setup(example$counts)$reference,
                   example$counts$parallel$table$random_reference)
  expect_true(example$result$counts_supplied)
  log <- example$result$decision_log
  expect_match(log$observation[log$metric == "criteria"], "were repeated in each resample",
               fixed = TRUE)
  expect_no_match(log$recommendation[log$metric == "criteria"], "No `counts`", fixed = TRUE)

  skip_on_cran()
  # A criterion that is not repeated is named.
  all <- stability_counts(example$data, criterion_set = "all")
  x <- stability_again(counts = all, resamples = 10)
  log <- x$decision_log[x$decision_log$metric == "criteria_not_repeated", ]
  expect_match(log$observation, "In `counts`, NEST", fixed = TRUE)
  expect_setequal(x$factor_counts$criterion, nomo_stability_criteria)

  # Without `counts`, the criteria come from the same items and settings.
  guidance <- nomo_defaults()
  guidance$factor_parallel_iterations <- 10L
  efa <- stability_efa(example$data, items = names(example$data)[1:6], guidance = guidance)
  x <- suppressMessages(nomo_stability(example$data, efa, resamples = 10, seed = 1))
  expect_false(x$counts_supplied)
  expect_match(x$decision_log$recommendation[x$decision_log$metric == "criteria"],
               "`nomo_factors()` was run with its defaults", fixed = TRUE)
  expect_true(all(x$factor_counts$resamples == 10L))
})


test_that("the extraction that needs pairwise Ns is given them", {
  skip_on_cran()
  data <- stability_data(items = c("a1", "a2", "a3", "b1", "b2", "b3"))
  x <- nomo_stability(data, stability_efa(data, fm = "minchi"), stability_counts(data, fm = "minchi"),
                      resamples = 10, seed = 1)
  expect_identical(unique(x$structure$resamples), 10L)
  expect_identical(unique(x$factor_counts$resamples), 10L)
})


# Arguments --------------------------------------------------------------------------

test_that("arguments are checked", {
  example <- stability_example()
  for (bad in list(9, 20.5, NA, "200", c(20, 30))) {
    expect_error(stability_again(resamples = bad), "`resamples` must be", fixed = TRUE)
  }
  expect_error(stability_again(seed = 1.5), "`seed` must be NULL", fixed = TRUE)
  for (bad in list(0, 1.5, NA, "2")) {
    expect_error(stability_again(workers = bad), "`workers` must be", fixed = TRUE)
  }
  expect_error(stability_again(data = as.matrix(example$data)), "`data` must be a data frame.",
               fixed = TRUE)
  expect_error(stability_again(efa = example$counts), "`efa` must be a result of `nomo_efa()`.",
               fixed = TRUE)
  expect_error(stability_again(counts = example$efa), "`counts` must be NULL", fixed = TRUE)
})


test_that("data and counts that are not those of the EFA are refused", {
  example <- stability_example()
  data <- example$data
  expect_error(nomo_stability(data[-1L], example$efa), "`data` lacks an item of `efa`: a1.",
               fixed = TRUE)
  expect_error(nomo_stability(data[-(1:2)], example$efa), "`data` lacks items of `efa`: a1, a2.",
               fixed = TRUE)
  expect_error(nomo_stability(data[-1L, ], example$efa),
               "`data` has 249 cases to analyze, and `efa` was fitted to 250.", fixed = TRUE)
  changed <- data
  changed$a1 <- rev(changed$a1)
  expect_error(nomo_stability(changed, example$efa), "does not reproduce the correlations",
               fixed = TRUE)
  # A column of text has no correlations at all.
  changed$a1 <- "agree"
  expect_error(nomo_stability(changed, example$efa), "does not reproduce the correlations",
               fixed = TRUE)
  # Other items, or other data.
  expect_error(stability_again(counts = stability_counts(data[1:6])), "were not computed from",
               fixed = TRUE)
  other <- data
  other$a1 <- rev(other$a1)
  expect_error(stability_again(counts = stability_counts(other)), "were not computed from",
               fixed = TRUE)
  # The order of the items does not matter.
  reordered <- stability_again(counts = stability_counts(data[7:1]), resamples = 10)
  expect_true(reordered$counts_supplied)
})


# Presentation -----------------------------------------------------------------------

test_that("print() shows the shares and summary() adds the loadings", {
  withr::local_options(width = 80)
  x <- stability_example()$result
  printed <- capture.output(shown <- print(x))
  expect_identical(shown, x)
  expect_lte(max(nchar(printed, type = "width")), 80L)
  text <- paste(printed, collapse = "\n")
  for (heading in c("Number of factors suggested", "Structure", "Items", "Flagged")) {
    expect_match(text, paste0("\n", heading, "\n"), fixed = TRUE)
  }
  expect_match(text, "Resamples: 30 | With an EFA solution: 30 | Seed: 7", fixed = TRUE)
  expect_match(text, "All factors", fixed = TRUE)
  expect_match(text, "[.][0-9]{2}[*]")
  expect_match(text, "30 resamples were drawn, fewer than 200", fixed = TRUE)
  expect_match(text, "No value\\s+marks a result as stable")
  expect_no_match(text, "Primary loadings", fixed = TRUE)
  # Shares and standard errors have two decimals.
  expect_no_match(text, "[.][0-9]{3}")

  summarized <- capture.output(shown <- print(summary(x)))
  expect_s3_class(shown, "summary_nomo_stability")
  expect_lte(max(nchar(summarized, type = "width")), 80L)
  text <- paste(summarized, collapse = "\n")
  expect_match(text, "Primary loadings", fixed = TRUE)
  expect_match(text, "95% interval", fixed = TRUE)
  expect_match(text, "SE of a share", fixed = TRUE)
  expect_no_match(text, "Problems in the resamples", fixed = TRUE)

  # No seed is said to be none, and no mark leaves the star unexplained.
  unseeded <- x
  unseeded$seed <- NA_integer_
  unseeded$items[paste0(nomo_stability_marks, "_full")] <- FALSE
  text <- paste(capture.output(print(unseeded)), collapse = "\n")
  expect_match(text, "Seed: none", fixed = TRUE)
  expect_no_match(text, "*", fixed = TRUE)
})


test_that("no flag about the number of resamples is raised at 200", {
  x <- stability_example()$result
  x$resamples <- 200L
  log <- nomo_stability_log(x, stability_example()$counts)
  expect_false("Number of resamples" %in% log$object)
  expect_true(all(log$severity == "info"))
})


test_that("nomo_table() returns each table", {
  x <- stability_example()$result
  expect_identical(nomo_table(x), x$factor_counts)
  for (type in c("structure", "items", "loadings", "diagnostics", "replications",
                 "decision_log")) {
    expect_identical(nomo_table(x, type), x[[type]], label = type)
  }
  expect_identical(nrow(x$replications), 30L)
  expect_true(all(c("parallel", "map_original", "map_revised", "ekc") %in% names(x$replications)))
  expect_equal(mean(x$replications$structure_kept), x$structure$share[[1L]])
  expect_error(nomo_table(x, "fit"), "type", fixed = TRUE)
})


test_that("plot() draws the item shares and the factor counts", {
  x <- stability_example()$result
  items <- plot(x)
  expect_s3_class(items, "ggplot")
  built <- ggplot2::ggplot_build(items)
  expect_identical(nrow(built$data[[2L]]), 7L)
  expect_true(all(built$data[[1L]]$xmin >= 0 & built$data[[1L]]$xmax <= 1))
  counts <- plot(x, type = "factor_counts")
  expect_s3_class(counts, "ggplot")
  expect_identical(nrow(ggplot2::ggplot_build(counts)$data[[1L]]), nrow(x$factor_counts))
  expect_error(plot(x, type = "loadings"), "type", fixed = TRUE)
})


test_that("nomo_methods() credits the bootstrap and its sources", {
  used <- nomo_methods(stability_example()$result, references = TRUE)
  expect_identical(unique(used$id), "bootstrap_stability")
  expect_setequal(used$citation_key, c("zientek_thompson_2007", "christensen_golino_2021"))
})
