# Fit cutoffs simulated for one model (#23) ------------------------------------------

# A model fitted to a covariance matrix it reproduces exactly, so that its
# standardized solution is the one a paper prints.
fc_exact <- function(model, sigma, n) {
  suppressWarnings(suppressMessages(lavaan::cfa(
    model, sample.cov = sigma, sample.nobs = n, sample.cov.rescale = FALSE, std.lv = TRUE
  )))
}

fc_one_factor <- function(loadings, n) {
  items <- paste0("x", seq_along(loadings))
  sigma <- tcrossprod(loadings)
  diag(sigma) <- 1
  dimnames(sigma) <- list(items, items)
  fc_exact(paste("f =~", paste(items, collapse = " + ")), sigma, n)
}

# The three-factor example of McNeish and Wolf (2023), Table 3.
fc_three_factor <- function() {
  items <- paste0("x", 1:15)
  lambda <- matrix(0, 15, 3)
  lambda[1:5, 1] <- c(.705, .445, .515, .373, .497)
  lambda[4, 2] <- .489
  lambda[6:10, 2] <- c(.595, .507, .559, .532, .638)
  lambda[9, 3] <- .386
  lambda[11:15, 3] <- c(.546, .542, .479, .570, .628)
  phi <- matrix(c(1, .485, .657, .485, 1, .196, .657, .196, 1), 3)
  sigma <- lambda %*% phi %*% t(lambda)
  diag(sigma) <- 1
  dimnames(sigma) <- list(items, items)
  fc_exact(paste("f1 =~ x1 + x2 + x3 + x4 + x5", "f2 =~ x4 + x6 + x7 + x8 + x9 + x10",
                 "f3 =~ x9 + x11 + x12 + x13 + x14 + x15", sep = "\n"), sigma, 500)
}

fc_ab <- "A =~ a1 + a2 + a3 + a4\nB =~ b1 + b2 + b3 + b4"

# One small result shared by the tests of the output.
fc_small <- local({
  made <- NULL
  function() {
    if (is.null(made)) {
      made <<- nomo_fit_cutoffs(nomo_cfa(fc_ab, nomo_demo_continuous), reps = 20, seed = 7)
    }
    made
  }
})


# The published rules ----------------------------------------------------------------

test_that("the cross-loadings are those of the published three-factor example", {
  source <- nomologR:::nomo_fit_cutoffs_source(fc_three_factor())
  # Table 3 prints each factor's coefficient H.
  expect_equal(unname(nomologR:::nomo_fit_cutoffs_h(source$lambda)), c(.676, .733, .710),
               tolerance = .001)
  design <- nomologR:::nomo_fit_cutoffs_design(source)
  added <- design$misspecifications
  # .445 from Factor 2 to Item 2, then .479 from Factor 2 to Item 13 (Table 9).
  expect_identical(added$level, 1:2)
  expect_identical(added$lhs, c("f2", "f2"))
  expect_identical(added$rhs, c("x2", "x13"))
  expect_equal(added$size, c(.445, .479), tolerance = 1e-4)
  # Each item keeps its variance, and only covariances of the item move.
  for (sigma in design$populations) expect_equal(diag(sigma), diag(source$sigma))
  moved <- abs(design$populations[[1L]] - source$sigma) > 1e-10
  expect_true(all(moved[-2L, -2L] == FALSE))
  expect_true(any(moved[2L, ]))
})


test_that("a cross-loading is held to 95% of what the item has room for", {
  # Loadings of .90 leave no room for a second one of .90: with a factor
  # correlation of .30, the largest is sqrt(.27^2 + .19) - .27.
  items <- paste0("x", 1:6)
  lambda <- cbind(c(.90, .92, .94, 0, 0, 0), c(0, 0, 0, .91, .93, .95))
  sigma <- lambda %*% matrix(c(1, .3, .3, 1), 2) %*% t(lambda)
  diag(sigma) <- 1
  dimnames(sigma) <- list(items, items)
  fit <- fc_exact("f1 =~ x1 + x2 + x3\nf2 =~ x4 + x5 + x6", sigma, 300)
  design <- nomologR:::nomo_fit_cutoffs_design(nomologR:::nomo_fit_cutoffs_source(fit))
  expect_identical(design$misspecifications$rhs, "x1")
  expect_equal(design$misspecifications$size, .95 * (sqrt(.27^2 + .19) - .27), tolerance = 1e-4)
})


test_that("factors with fewer than three items and used pairs are passed over", {
  source <- list(
    lambda = matrix(c(.3, .8, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                      0, 0, .5, .55, .8, 0, 0, 0, 0, 0, 0,
                      0, 0, 0, 0, 0, .9, .9, .9, .7, .7, .7), 11,
                    dimnames = list(paste0("x", 1:11), c("two", "low", "high"))),
    theta = diag(11), phi = diag(3)
  )
  dimnames(source$theta) <- list(paste0("x", 1:11), paste0("x", 1:11))
  added <- nomologR:::nomo_fit_cutoffs_cross(source)
  # x1 has the weakest loading but its factor has two items. x3 and x4 are the
  # next, and x4 may not repeat the pair of factors x3 used.
  expect_identical(added$rhs, c("x3", "x4"))
  expect_identical(added$lhs, c("high", "two"))

  # With two factors one pair is available, so there is one cross-loading.
  source$lambda <- source$lambda[3:11, 2:3]
  source$theta <- source$theta[3:11, 3:11]
  source$phi <- diag(2)
  expect_identical(nrow(nomologR:::nomo_fit_cutoffs_cross(source)), 1L)
})


test_that("weak items of one factor each take a different partner", {
  # The three weakest of twelve items belong to f1, and there are three
  # cross-loadings to place, so f1 is paired with each other factor once, the
  # most reliable first.
  items <- paste0("x", 1:12)
  lambda <- matrix(0, 12, 4, dimnames = list(items, paste0("f", 1:4)))
  lambda[1:3, 1] <- c(.30, .31, .32)
  lambda[4:6, 2] <- c(.60, .61, .62)
  lambda[7:9, 3] <- c(.70, .71, .72)
  lambda[10:12, 4] <- c(.80, .81, .82)
  source <- list(lambda = lambda, theta = diag(12), phi = diag(4))
  dimnames(source$theta) <- list(items, items)
  added <- nomologR:::nomo_fit_cutoffs_cross(source)
  expect_identical(added$rhs, c("x1", "x2", "x3"))
  expect_identical(added$lhs, c("f4", "f3", "f2"))
})


test_that("a one-factor model's levels follow the published counts and order", {
  added <- function(loadings, n = 300) {
    nomologR:::nomo_fit_cutoffs_design(
      nomologR:::nomo_fit_cutoffs_source(fc_one_factor(loadings, n))
    )$misspecifications
  }
  # The seven items of the SAQ-7 (McNeish & Wolf, 2023): Items 5 and 6, then 2
  # and 4, then 1 and 7, with Item 3 left out. Item 2 loads negatively.
  saq <- added(c(.590, -.553, .672, .576, .491, .497, .648), 2571)
  expect_identical(saq$level, 1:3)
  expect_identical(saq$lhs, c("x5", "x2", "x1"))
  expect_identical(saq$rhs, c("x6", "x4", "x7"))
  expect_identical(saq$size, rep(.30, 3))
  # Four items have one level, five have two, and twenty-one have three with
  # 3, 6, and 10 residual correlations.
  expect_identical(added(c(.5, .6, .7, .8))$level, 1L)
  expect_identical(added(c(.5, .6, .7, .8, .65))$level, 1:2)
  expect_identical(as.vector(table(added(seq(.40, .80, length.out = 21))$level)), c(3L, 3L, 4L))
})


test_that("an item that already has a residual covariance is not given another", {
  items <- paste0("x", 1:7)
  sigma <- tcrossprod(c(.4, .5, .6, .7, .8, .65, .75))
  sigma[1, 2] <- sigma[2, 1] <- sigma[1, 2] + .20
  diag(sigma) <- 1
  dimnames(sigma) <- list(items, items)
  fit <- fc_exact(paste("f =~", paste(items, collapse = " + "), "\nx1 ~~ x2"), sigma, 300)
  design <- nomologR:::nomo_fit_cutoffs_design(nomologR:::nomo_fit_cutoffs_source(fit))
  expect_false(any(c("x1", "x2") %in% unlist(design$misspecifications[c("lhs", "rhs")])))
  # The population keeps the covariance the model has, and adds .30 of the
  # residual standard deviations to the first new pair.
  first <- design$populations[[1L]]
  expect_equal(first["x1", "x2"], sigma[1, 2], tolerance = 1e-4)
  expect_equal(first["x3", "x6"] - sigma[3, 6], .30 * sqrt((1 - .36) * (1 - .4225)),
               tolerance = 1e-4)
})


test_that("a cutoff follows the 95/5 rule, then the 90/10 rule, then none", {
  place <- nomologR:::nomo_fit_cutoffs_place
  correct <- seq(.01, .03, length.out = 101)
  clear <- place(correct, seq(.05, .09, length.out = 101), FALSE)
  expect_equal(clear$cutoff, .052)
  expect_identical(clear$criterion, "95/5")
  expect_equal(clear$misspecified_flagged, 96 / 101)
  expect_equal(clear$correct_flagged, 0)
  expect_lt(clear$mc_low, clear$cutoff)
  expect_gt(clear$mc_high, clear$cutoff)
  # The 5th percentile, .0276, is under the correct model's 95th, .029; the
  # 10th, .0282, is over its 90th, .028.
  near <- place(correct, seq(.027, .039, length.out = 101), FALSE)
  expect_identical(near$criterion, "90/10")
  expect_equal(near$cutoff, .0282)
  expect_equal(near$correct_flagged, 9 / 101)
  none <- place(correct, seq(.01, .04, length.out = 101), FALSE)
  expect_identical(none$criterion, "none")
  expect_true(all(is.na(none[setdiff(names(none), "criterion")])))
  # CFI is the same rule turned round, and failed samples are left out.
  cfi <- place(c(1 - correct, NA), c(NA, 1 - seq(.05, .09, length.out = 101)), TRUE)
  expect_equal(cfi$cutoff, 1 - .052)
  expect_equal(cfi$misspecified_flagged, 96 / 101)
  expect_equal(cfi$correct_flagged, 0)
  expect_lt(cfi$mc_low, cfi$mc_high)
})


test_that("an observed index is placed among the levels", {
  cutoffs <- tibble::tibble(
    level = rep(1:3, each = 3), index = rep(c("srmr", "rmsea", "cfi"), 3),
    cutoff = c(.03, .04, .98, .05, .06, .95, .07, .08, .92)
  )
  place <- function(values, table = cutoffs) {
    nomologR:::nomo_fit_cutoffs_observed(
      stats::setNames(values, c("srmr", "rmsea", "cfi")), table
    )$level
  }
  expect_identical(place(c(.03, .05, .90)), c(1L, 2L, 4L))
  open <- cutoffs
  open$cutoff[open$level == 1L] <- NA
  # Without a level 1 cutoff, no index can be placed at or above it.
  expect_identical(place(c(.03, .05, .90), open), rep(NA_integer_, 3))
  open <- cutoffs
  open$cutoff[open$level == 3L] <- NA
  expect_identical(place(c(.03, .05, .90), open), c(1L, 2L, NA))
})


# The simulation ---------------------------------------------------------------------

test_that("the samples differ from one another and follow the population", {
  source <- nomologR:::nomo_fit_cutoffs_source(nomo_cfa(fc_ab, nomo_demo_continuous))
  runs <- withr::with_seed(11, nomologR:::nomo_fit_cutoffs_sample(source$sigma, source, 12L))
  # A draw made inside lavaan's call is undone when it returns, and every
  # sample is then the same.
  expect_identical(length(unique(runs[, "srmr"])), 12L)
  expect_true(all(runs[, "srmr"] > 0))
})


test_that("a refit of the model's own sample gives the indices of the fit", {
  fit <- nomo_cfa(fc_ab, nomo_demo_continuous)
  source <- nomologR:::nomo_fit_cutoffs_source(fit)
  observed <- lavaan::lavInspect(fit$fit, "sampstat")$cov
  refit <- nomologR:::nomo_fit_cutoffs_refit(
    nomologR:::nomo_fit_cutoffs_template(source), unclass(observed), source$n
  )
  expect_equal(refit, as.numeric(source$observed), tolerance = 1e-5)
})


test_that("a seed gives the same result again and leaves the session's stream alone", {
  fit <- nomo_cfa(fc_ab, nomo_demo_continuous)
  withr::with_seed(5, {
    before <- nomo_test_rng_state()
    again <- nomo_fit_cutoffs(fit, reps = 20, seed = 7)
    expect_identical(nomo_test_rng_state(), before)
  })
  expect_identical(again$replications, fc_small()$replications)
  unseeded <- withr::with_seed(7, nomo_fit_cutoffs(fit, reps = 20))
  expect_identical(unseeded$seed, NA_integer_)
  expect_equal(unseeded$cutoffs, again$cutoffs)
  expect_match(unseeded$decision_log$observation[[1L]], "without a seed", fixed = TRUE)
})


test_that("the published cutoffs are reproduced", {
  skip_on_cran()
  # SAQ-7 (McNeish & Wolf, 2023, Table 12), N = 2,571, where sampling error is
  # small. The paper used 500 samples, and 100 are drawn here.
  saq <- fc_one_factor(c(.590, -.553, .672, .576, .491, .497, .648), 2571)
  x <- nomo_fit_cutoffs(saq, reps = 100, seed = 2026)
  got <- matrix(x$cutoffs$cutoff, 3, byrow = TRUE)
  published <- rbind(c(.033, .064, .962), c(.044, .088, .927), c(.052, .107, .903))
  expect_true(all(abs(got - published) < .006))
  expect_true(all(x$cutoffs$criterion == "95/5"))
})


# Refusals ---------------------------------------------------------------------------

test_that("models the method does not cover are refused with the reason", {
  data <- nomo_demo_continuous
  complete <- stats::na.omit(data)
  one <- "A =~ a1 + a2 + a3 + a4"
  refused <- function(fit, why) {
    expect_error(suppressWarnings(nomo_fit_cutoffs(fit, reps = 20)), why, fixed = TRUE)
  }
  grouped <- transform(complete, g = rep_len(c("x", "y"), nrow(complete)))
  refused(lavaan::cfa(one, grouped, group = "g"), "several groups or levels")
  cut3 <- as.data.frame(lapply(complete[paste0("a", 1:4)], function(v) as.integer(cut(v, 3))))
  refused(suppressWarnings(nomo_cfa(one, cut3, ordered = paste0("a", 1:4))),
          "ordered categories")
  refused(nomo_cfa(one, complete, estimator = "MLR"), "plain maximum likelihood")
  refused(lavaan::cfa(one, complete, estimator = "GLS"), "plain maximum likelihood")
  refused(lavaan::cfa(one, complete, likelihood = "wishart"), "the Wishart likelihood")
  refused(lavaan::cfa(one, complete, missing = "fiml"), "it estimates means")
  refused(lavaan::sem(paste0(one, "\nA ~~ b1"), complete), "not items of a factor")
  refused(nomo_cfa("A =~ a1 + a2 + a3", complete), "no degrees of freedom")
  expect_error(nomo_fit_cutoffs(1), "must be a `nomo_cfa` object")
  expect_error(nomo_fit_cutoffs(fc_small(), reps = 5), "at least 20")
  expect_error(nomo_fit_cutoffs(nomo_cfa(one, complete), seed = 1.5), "one whole number")
})


test_that("improper solutions and factors without an item of their own are refused", {
  items <- paste0("x", 1:6)
  # A loading over 1, which gives a negative residual variance.
  sigma <- tcrossprod(c(.95, .90, .50, .50))
  diag(sigma) <- 1
  sigma[1, 2] <- sigma[2, 1] <- .97
  dimnames(sigma) <- list(items[1:4], items[1:4])
  improper <- fc_exact("f =~ x1 + x2 + x3 + x4", sigma, 200)
  expect_error(suppressWarnings(nomo_fit_cutoffs(improper)), "its solution is improper", fixed = TRUE)

  general <- c(.6, .6, .6, .6, .6, .6)
  specific <- cbind(c(.4, .4, .4, 0, 0, 0), c(0, 0, 0, .4, .4, .4))
  sigma <- tcrossprod(general) + tcrossprod(specific)
  diag(sigma) <- 1
  dimnames(sigma) <- list(items, items)
  bifactor <- suppressWarnings(lavaan::cfa(
    "g =~ x1 + x2 + x3 + x4 + x5 + x6\ns1 =~ x1 + a*x2 + a*x3\ns2 =~ x4 + b*x5 + b*x6",
    sample.cov = sigma, sample.nobs = 500, std.lv = TRUE, orthogonal = TRUE
  ))
  expect_error(nomo_fit_cutoffs(bifactor), "as in a bifactor model", fixed = TRUE)
})


test_that("a design that cannot be simulated is refused", {
  design <- nomologR:::nomo_fit_cutoffs_design
  source <- nomologR:::nomo_fit_cutoffs_source(fc_one_factor(c(.5, .6, .7, .8), 300))
  source$df <- 1L
  expect_error(design(source), "too few items or degrees of freedom", fixed = TRUE)
  # Covariances that adding .30 would push past what is possible.
  source$df <- 2L
  source$sigma["x1", "x2"] <- source$sigma["x2", "x1"] <- .95
  expect_error(design(source), "covariances are not possible ones", fixed = TRUE)
})


test_that("samples that fail are counted, and too few of them is an error", {
  fit <- nomo_cfa(fc_ab, nomo_demo_continuous)
  real <- nomologR:::nomo_fit_cutoffs_refit
  calls <- 0L
  local_mocked_bindings(nomo_fit_cutoffs_refit = function(...) {
    calls <<- calls + 1L
    if (calls %in% c(3L, 24L)) rep(NA_real_, 3L) else real(...)
  })
  x <- nomo_fit_cutoffs(fit, reps = 21, seed = 1)
  expect_identical(x$convergence$converged, c(20L, 20L))
  expect_identical(sum(is.na(x$replications$cfi)), 2L)
  expect_match(paste(x$decision_log$observation, collapse = " "),
               "did not converge in 2 of 42 samples", fixed = TRUE)
  calls <- 0L
  expect_error(nomo_fit_cutoffs(fit, reps = 20, seed = 1),
               "Fewer than 20 of the 20 samples from the correct model and level 1", fixed = TRUE)
})


test_that("a refit that stops or does not converge gives missing indices", {
  source <- nomologR:::nomo_fit_cutoffs_source(nomo_cfa(fc_ab, nomo_demo_continuous))
  template <- nomologR:::nomo_fit_cutoffs_template(source)
  refit <- nomologR:::nomo_fit_cutoffs_refit
  bad <- source$sigma
  bad[] <- 1
  expect_identical(refit(template, bad, source$n), rep(NA_real_, 3L))
})


# Output -----------------------------------------------------------------------------

test_that("the result holds the tables the help page describes", {
  x <- fc_small()
  expect_identical(class(x), c("nomo_fit_cutoffs", "list"))
  expect_identical(x$cutoffs$level, c(1L, 1L, 1L))
  expect_identical(x$cutoffs$index, c("srmr", "rmsea", "cfi"))
  expect_identical(nrow(x$replications), 40L)
  expect_identical(nomo_table(x), x$cutoffs)
  for (type in c("cutoffs", "observed", "misspecifications", "convergence", "replications",
                 "decision_log")) {
    expect_identical(nomo_table(x, type), x[[type]], label = type)
  }
  expect_error(nomo_table(x, "fit"), "`type` must be one of", fixed = TRUE)
  # The observed values are the fitted model's own.
  fit <- nomo_cfa(fc_ab, nomo_demo_continuous)
  evidence <- fit$fit_evidence
  expect_equal(x$observed$observed[x$observed$index == "cfi"],
               evidence$value[evidence$metric == "CFI"][[1L]])
  expect_identical(nomologR:::nomo_methods_used(x), "model_specific_cutoffs")
  # Its sources are "2023a" and "2023b", and the year is read without the letter.
  method <- nomo_methods(x)
  expect_identical(method$introduced[method$id == "model_specific_cutoffs"], 2023L)
})


test_that("print() and summary() say what the cutoffs are and are not", {
  x <- fc_small()
  shown <- paste(capture.output(print(x)), collapse = "\n")
  expect_match(shown, "<nomo_fit_cutoffs> Fit cutoffs simulated for this model", fixed = TRUE)
  expect_match(shown, "Level 1: 1 cross-loading.", fixed = TRUE)
  expect_match(shown, "none is a pass mark", fixed = TRUE)
  expect_match(gsub("\\s+", " ", shown), "fewer than 500. Use at least 500", fixed = TRUE)
  expect_false(grepl("How precise", shown, fixed = TRUE))
  detail <- paste(capture.output(print(summary(x))), collapse = "\n")
  expect_match(detail, "<nomo_fit_cutoffs summary>", fixed = TRUE)
  expect_match(detail, "The cross-loadings", fixed = TRUE)
  expect_match(detail, "How precise the cutoffs are", fixed = TRUE)
  expect_match(detail, "95.0%|95%")
})


test_that("the output marks looser and missing cutoffs, and where each index falls", {
  x <- fc_small()
  x$n_factors <- 1L
  x$misspecifications <- tibble::tibble(level = 1:2, type = "residual correlation",
                                        lhs = c("a1", "a3"), rhs = c("a2", "a4"), size = .30)
  x$cutoffs <- dplyr::bind_rows(x$cutoffs, x$cutoffs)
  x$cutoffs$level <- rep(1:2, each = 3)
  x$cutoffs$criterion <- c("90/10", "95/5", "none", "95/5", "95/5", "95/5")
  x$cutoffs$cutoff[[3L]] <- NA
  x$observed$level <- c(2L, 3L, NA)
  x$seed <- NA_integer_
  shown <- gsub("\\s+", " ", paste(capture.output(print(summary(x))), collapse = " "))
  expect_match(shown, "* Flags at least 90%", fixed = TRUE)
  expect_match(shown, "none: at this sample size, no value tells that level", fixed = TRUE)
  expect_match(shown, "SRMR: between levels 1 and 2.", fixed = TRUE)
  expect_match(shown, "RMSEA: beyond level 2.", fixed = TRUE)
  expect_match(shown, "CFI: not placed, because a level has no cutoff.", fixed = TRUE)
  expect_match(shown, "Level 2: 2 residual correlations of .30.", fixed = TRUE)
  expect_match(shown, "The residual correlations", fixed = TRUE)
  expect_match(shown, "Seed: none", fixed = TRUE)
  expect_match(nomologR:::nomo_fit_cutoffs_log(x)$observation[[2L]],
               "residual correlations of .30", fixed = TRUE)
  # With no cutoff at all there is no precision to show.
  x$cutoffs$criterion <- "none"
  x$cutoffs$cutoff <- NA_real_
  shown <- paste(capture.output(print(summary(x))), collapse = " ")
  expect_false(grepl("How precise", shown, fixed = TRUE))
})


test_that("a run of 500 converged samples is not flagged", {
  x <- fc_small()
  x$reps <- 500L
  expect_false("review" %in% nomologR:::nomo_fit_cutoffs_log(x)$severity)
})


test_that("the plot draws every row, the cutoffs, and the fitted model", {
  x <- fc_small()
  p <- plot(x)
  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(p)$data
  expect_identical(nrow(built[[2L]]), 6L)
  expect_identical(nrow(built[[3L]]), sum(x$cutoffs$criterion != "none"))
  expect_equal(sort(built[[1L]]$xintercept), sort(x$observed$observed))
  expect_error(plot(x, "boxes"), "`type` must be", fixed = TRUE)
})
