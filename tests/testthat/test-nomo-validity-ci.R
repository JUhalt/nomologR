# Bootstrap intervals for HTMT2 and HTMT (#203) ---------------------------------

htmt_ci_model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"

htmt_ci_fit <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      cached <<- nomo_cfa(htmt_ci_model, data = lavaan::HolzingerSwineford1939)
    }
    cached
  }
})

# 20 resamples, the fewest allowed, so that the tests are quick.
htmt_ci_result <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      cached <<- nomo_validity(htmt_ci_fit(), ci = "bootstrap", ci_boot = 20, ci_seed = 7)
    }
    cached
  }
})

# Two constructs that overlap, so the pair is flagged.
htmt_ci_overlap <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      cached <<- withr::with_seed(203, {
        n <- 200L
        f <- stats::rnorm(n)
        g <- .97 * f + sqrt(1 - .97^2) * stats::rnorm(n)
        item <- function(factor) .8 * factor + stats::rnorm(n, sd = .6)
        data.frame(a1 = item(f), a2 = item(f), a3 = item(f),
                   b1 = item(g), b2 = item(g), b3 = item(g))
      })
    }
    cached
  }
})

printed <- function(x, ...) paste(utils::capture.output(print(x, ...)), collapse = "\n")
squash <- function(x) gsub("\\s+", " ", paste(x, collapse = " "))

settings_of <- function(R = 20L, seed = 1L, ncpus = 1L, level = .95) {
  list(level = level, R = R, seed = seed, ncpus = ncpus)
}

# The result of one resample, for a stand-in of the function that analyzes it.
stand_in <- function(values, error = "", warning = "") {
  list(values = values, error = error, warning = warning)
}


test_that("the bootstrap arguments are those of nomo_reliability()", {
  shared <- c("ci", "ci_level", "ci_boot", "ci_seed", "ci_ncpus")
  expect_identical(formals(nomo_validity)[shared], formals(nomo_reliability)[shared])
  # They come last, so a call that gives its arguments by position still works.
  expect_identical(utils::tail(names(formals(nomo_validity)), 5L), shared)

  expect_error(nomo_validity(NULL, ci = "wrong"), "`ci` must be one of", fixed = TRUE)
  expect_error(nomo_validity(NULL, ci_level = 1), "`ci_level` must be one number", fixed = TRUE)
  expect_error(nomo_validity(NULL, ci_boot = 19), "at least 20")
  expect_error(nomo_validity(NULL, ci_seed = 1.5), "`ci_seed` must be NULL or one", fixed = TRUE)
  expect_error(nomo_validity(NULL, ci_ncpus = 0), "`ci_ncpus` must be one whole", fixed = TRUE)
})


test_that("nothing is added unless intervals are requested, and no value or flag changes then", {
  none <- nomo_validity(htmt_ci_fit())
  boot <- htmt_ci_result()
  interval <- c("ci_lower", "ci_upper", "ci_n_success")
  table_interval <- c("HTMT2_ci_lower", "HTMT2_ci_upper", "HTMT2_ci_n_success",
                      "HTMT_ci_lower", "HTMT_ci_upper", "HTMT_ci_n_success")

  for (field in c("htmt2", "htmt", "discriminant")) {
    expect_false(any(interval %in% names(none[[field]])))
    # At the end, after the columns there were.
    expect_identical(names(boot[[field]]), c(names(none[[field]]), interval))
  }
  unchanged <- setdiff(names(none$discriminant), "interpretation")
  expect_identical(boot$discriminant[unchanged], none$discriminant[unchanged])
  expect_identical(boot$latent_correlations, none$latent_correlations)
  expect_identical(boot$htmt_status, none$htmt_status)

  tab_none <- nomo_table(none, "discriminant")
  tab_boot <- nomo_table(boot, "discriminant")
  expect_identical(utils::tail(names(tab_none), 1L), "signal")
  expect_identical(names(tab_boot), c(names(tab_none), table_interval))
  expect_identical(tab_boot[names(tab_none)], tab_none)

  expect_identical(none$ci_status$method, "none")
  expect_identical(none$ci_status$reason, "Bootstrap confidence intervals were not requested.")
  expect_identical(nomo_table(none, "ci_status"), none$ci_status)
  expect_identical(names(none$ci_status), names(nomo_reliability(htmt_ci_fit())$ci_status))
  for (shown in list(printed(none), printed(summary(none)))) {
    expect_false(grepl("bootstrap|HTMT intervals", shown))
  }
  expect_false(any(grepl("bootstrap", none$decision_log$metric)))
})


test_that("a resample's values are those of semTools::htmt() on its cases", {
  skip_on_cran()
  complete <- lavaan::HolzingerSwineford1939[paste0("x", 1:9)]
  holes <- withr::with_seed(5, {
    complete[matrix(stats::runif(301 * 9) < .04, 301)] <- NA
    complete
  })
  complete <- lavaan::HolzingerSwineford1939[paste0("x", 1:9)]
  ordered <- as.data.frame(lapply(complete, function(v) as.integer(cut(v, 4L))))
  rows <- withr::with_seed(6, sample.int(301L, replace = TRUE))
  methods <- c("HTMT2", "HTMT")

  compare <- function(data, missing, pearson, ordered = NULL) {
    found <- nomo_validity_boot_stat(
      rows, if (pearson) as.matrix(data) else data, lavaan::lavaanify(htmt_ci_model),
      missing, ordered, methods, pearson, size = 6L
    )
    direct <- unlist(lapply(methods, function(method) {
      ratio <- semTools::htmt(htmt_ci_model, data = data[rows, ], missing = missing,
                              ordered = ordered, htmt2 = method == "HTMT2")
      ratio[lower.tri(ratio)]
    }))
    expect_identical(found$error, "")
    expect_equal(found$values, direct, tolerance = 1e-8)
  }
  compare(holes, "listwise", pearson = TRUE)
  compare(holes, "pairwise", pearson = FALSE)
  compare(holes, "fiml", pearson = FALSE)
  # Without missing values, full information gives Pearson correlations too.
  compare(complete, "fiml", pearson = TRUE)
  compare(ordered, "listwise", pearson = FALSE, ordered = names(ordered))
})


test_that("the limits are percentiles over the same resamples for both ratios", {
  boot <- htmt_ci_result()
  data <- as.matrix(lavaan::HolzingerSwineford1939[paste0("x", 1:9)])
  draws <- withr::with_seed(7, lapply(1:20, function(i) sample.int(301L, replace = TRUE)))
  expected <- lapply(c(TRUE, FALSE), function(htmt2) {
    vapply(draws, function(rows) {
      ratio <- semTools::htmt(htmt_ci_model, sample.cov = stats::cor(data[rows, ]),
                              htmt2 = htmt2)
      ratio[lower.tri(ratio)]
    }, numeric(3))
  })
  limits <- function(values, p) apply(values, 1L, stats::quantile, probs = p, names = FALSE)
  # semTools orders the constructs as the model string does, which lists them
  # by name; the pairs are matched by name.
  pairs <- function(a, b) paste(pmin(a, b), pmax(a, b))
  by_model <- pairs(c("textual", "speed", "speed"), c("visual", "visual", "textual"))
  for (i in 1:2) {
    tab <- boot[[c("htmt2", "htmt")[[i]]]]
    at <- match(pairs(tab$construct_1, tab$construct_2), by_model)
    expect_equal(tab$ci_lower, limits(expected[[i]], .025)[at])
    expect_equal(tab$ci_upper, limits(expected[[i]], .975)[at])
  }
  expect_true(all(boot$discriminant$ci_n_success == 20L))
  expect_identical(boot$discriminant$ci_upper, c(boot$htmt2$ci_upper, boot$htmt$ci_upper))
  expect_identical(
    as.list(boot$ci_status),
    list(method = "bootstrap", level = .95, requested_draws = 20L, min_successful_draws = 20L,
         available = TRUE, seed = 7L, workers = 1L, reason = "")
  )
})


test_that("ordered indicators are resampled as ordered", {
  skip_on_cran()
  data <- as.data.frame(lapply(htmt_ci_overlap(), function(v) as.integer(cut(v, 3L))))
  model <- "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3"
  fit <- suppressWarnings(nomo_cfa(model, data, ordered = names(data)))
  out <- suppressWarnings(nomo_validity(fit, htmt = "htmt", ci = "bootstrap", ci_boot = 20,
                                        ci_seed = 4))
  draws <- withr::with_seed(4, lapply(1:20, function(i) sample.int(200L, replace = TRUE)))
  direct <- suppressWarnings(vapply(draws, function(rows) {
    semTools::htmt(model, data = data[rows, ], ordered = names(data), htmt2 = FALSE)[2L, 1L]
  }, numeric(1)))
  expect_equal(c(out$htmt$ci_lower, out$htmt$ci_upper),
               stats::quantile(direct, c(.025, .975), names = FALSE), tolerance = 1e-8)
  expect_identical(out$htmt$ci_n_success, 20L)
})


test_that("the seed is recorded and the random-number state is restored", {
  call <- function(seed) {
    nomo_validity(htmt_ci_fit(), htmt = "htmt", ci = "bootstrap", ci_boot = 20, ci_seed = seed)
  }
  withr::with_seed(11, {
    before <- nomo_test_rng_state()
    seeded <- call(7)
    expect_identical(nomo_test_rng_state(), before)
  })
  expect_identical(seeded$ci_seed, 7L)
  expect_identical(seeded$htmt$ci_upper, htmt_ci_result()$htmt$ci_upper)
  log <- seeded$decision_log[seeded$decision_log$metric == "bootstrap_reproducibility", ]
  expect_identical(log$severity, "info")
  expect_match(log$observation, "20 bootstrap resamples of the cases were drawn with seed 7",
               fixed = TRUE)
  # The variant that was not requested has its columns in the joint table, empty.
  tab <- nomo_table(seeded, "discriminant")
  expect_true(all(is.na(tab$HTMT2_ci_upper)) && all(is.na(tab$HTMT2_ci_n_success)))
  expect_identical(sort(tab$HTMT_ci_upper), sort(seeded$htmt$ci_upper))

  # Without a seed the resamples come from the session's stream, and the result
  # says that it cannot be reproduced.
  withr::with_seed(7, unseeded <- call(NULL))
  expect_identical(unseeded$htmt$ci_upper, seeded$htmt$ci_upper)
  expect_identical(unseeded$ci_status$seed, NA_integer_)
  log <- unseeded$decision_log[unseeded$decision_log$metric == "bootstrap_reproducibility", ]
  expect_identical(log$severity, "review")
  expect_match(printed(unseeded), "Seed: none, so not reproducible", fixed = TRUE)
  # Only HTMT was computed, and only it is named.
  expect_match(squash(printed(unseeded)),
               "The upper limit of the HTMT interval is below the reference (0.85) for 3 of 3 pairs.",
               fixed = TRUE)
})


test_that("workers give the same intervals as one process", {
  skip_on_cran()
  workers <- nomo_validity(htmt_ci_fit(), ci = "bootstrap", ci_boot = 20, ci_seed = 7,
                           ci_ncpus = 2)
  skip_if(grepl("could not run|no package called", workers$ci_status$reason),
          "worker processes could not run the bootstrap")
  expect_equal(workers$discriminant, htmt_ci_result()$discriminant)
  expect_identical(workers$ci_status$workers, 2L)
  expect_match(printed(workers), "Workers: 2", fixed = TRUE)
  expect_match(
    workers$decision_log$observation[workers$decision_log$metric == "bootstrap_reproducibility"],
    "on 2 workers", fixed = TRUE
  )
})


test_that("workers that cannot start are reported", {
  testthat::local_mocked_bindings(
    nomo_validity_boot_workers = function(...) stop("no connection to the worker")
  )
  out <- nomo_validity(htmt_ci_fit(), ci = "bootstrap", ci_boot = 20, ci_seed = 7, ci_ncpus = 2)
  expect_false(out$ci_status$available)
  expect_identical(out$ci_status$reason,
                   "The bootstrap could not run: no connection to the worker")
  expect_true(all(is.na(out$discriminant$ci_upper)))
  expect_match(out$discriminant$interpretation[[1L]],
               "No bootstrap interval is given: 0 of 20 resamples gave a finite value.",
               fixed = TRUE)
  log <- out$decision_log[out$decision_log$metric == "bootstrap_ci", ]
  expect_identical(log$severity, "review")
  expect_match(printed(out), "Bootstrap note: The bootstrap could not run", fixed = TRUE)
})


test_that("one process shows a bar, workers none, and a bar changes no result", {
  skip_on_cran()
  logged <- function(log) {
    c(created = sub("^.* ([0-9]+/[0-9]+) created$", "\\1",
                    grep(" created$", log, value = TRUE)),
      ended = sub("^.* ([0-9]+/[0-9]+) terminated .*$", "\\1",
                  grep(" terminated ", log, value = TRUE)))
  }
  withr::local_options(
    nomologR.progress = NULL, knitr.in.progress = NULL, cli.dynamic = TRUE,
    cli.progress_show_after = 0, cli.progress_handlers_only = "logger"
  )
  log <- utils::capture.output(with_bar <- nomo_validity(
    htmt_ci_fit(), ci = "bootstrap", ci_boot = 20, ci_seed = 7
  ))
  expect_identical(logged(log), c(created = "0/20", ended = "20/20"))
  expect_identical(with_bar$discriminant, htmt_ci_result()$discriminant)

  testthat::local_mocked_bindings(
    nomo_validity_boot_workers = function(draws, ncpus, ...) {
      lapply(draws, nomo_validity_boot_stat, ...)
    }
  )
  log <- utils::capture.output(on_workers <- nomo_validity(
    htmt_ci_fit(), ci = "bootstrap", ci_boot = 20, ci_seed = 7, ci_ncpus = 2
  ))
  expect_identical(log, character())
  expect_identical(on_workers$discriminant, htmt_ci_result()$discriminant)
})


test_that("resamples that fail are counted, explained, and left out", {
  # One case in 60 gives a2 its variance, so about a third of the resamples
  # have none.
  data <- htmt_ci_overlap()[1:60, ]
  data$a2 <- c(1, rep(0, 59))
  inputs <- list(data = data, model = "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3",
                 ordered = character())
  pairs <- tibble::tibble(method = c("HTMT2", "HTMT"))
  out <- nomo_validity_bootstrap_ci(pairs, inputs, "listwise", settings_of(40L))
  present <- withr::with_seed(1, sum(vapply(1:40, function(i) {
    1L %in% sample.int(60L, replace = TRUE)
  }, logical(1))))
  expect_lt(present, 32L)
  expect_gt(present, 20L)
  expect_identical(out$intervals$ci_n_success, rep(present, 2L))
  expect_true(out$status$available)
  expect_match(out$status$reason, sprintf("%d of the 40 resamples gave no finite value", 40L - present),
               fixed = TRUE)
  expect_match(out$status$reason, "a correlation was undefined", fixed = TRUE)

  # Fewer than 80% usable is a review, as in the reliability bootstrap's note.
  log <- nomo_validity_ci_log(nomo_log_new(), out$status, applicable = TRUE)
  expect_identical(log$severity, c("review", "info"))
  expect_match(log$recommendation[[1L]], "Find out why the resamples failed", fixed = TRUE)
  # A few failures are information.
  few <- out$status
  few$min_successful_draws <- 39L
  log <- nomo_validity_ci_log(nomo_log_new(), few, applicable = TRUE)
  expect_identical(log$severity, c("info", "info"))
  expect_match(log$recommendation[[1L]], "Report the number of resamples", fixed = TRUE)
})


test_that("an interval needs a value from at least half of the resamples", {
  inputs <- list(data = htmt_ci_overlap(), model = "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3",
                 ordered = character())
  pairs <- tibble::tibble(method = c("HTMT2", "HTMT"))
  run <- function(values) {
    at <- 0L
    testthat::local_mocked_bindings(nomo_validity_boot_stat = function(...) {
      at <<- at + 1L
      values(at)
    })
    nomo_validity_bootstrap_ci(pairs, inputs, "listwise", settings_of())
  }

  half <- run(function(i) stand_in(c(if (i <= 10L) i / 10 else NA, i / 20)))
  expect_identical(half$intervals$ci_n_success, c(10L, 20L))
  expect_true(all(is.finite(half$intervals$ci_upper)))
  expect_true(half$status$available)
  expect_identical(half$status$reason, paste(
    "10 of the 20 resamples gave no finite value for at least one pair and were left out."
  ))

  fewer <- run(function(i) stand_in(c(if (i <= 9L) i / 10 else Inf, i / 20)))
  expect_identical(fewer$intervals$ci_n_success, c(9L, 20L))
  expect_identical(is.na(fewer$intervals$ci_upper), c(TRUE, FALSE))
  expect_false(fewer$status$available)
  expect_match(fewer$status$reason, "at least half of the resamples, so 1 of 2 values has none.",
               fixed = TRUE)

  none <- run(function(i) stand_in(c(NA_real_, NA_real_), error = "it failed"))
  expect_false(none$status$available)
  expect_identical(none$status$min_successful_draws, 0L)
  expect_identical(none$status$reason, paste(
    "20 of the 20 resamples gave no finite value and were left out (most often: it failed).",
    "An interval needs a value from at least half of the resamples, so none is given."
  ))

  # A resample that only warns is used, and the result says so.
  warned <- run(function(i) stand_in(c(.5, .5), warning = if (i == 3L) "nearly singular" else ""))
  expect_true(warned$status$available)
  expect_identical(warned$status$reason,
                   "1 resample gave a warning and was kept (most often: nearly singular).")
})


test_that("a resample keeps lavaan's reason for a failure or a warning, and prints nothing", {
  skip_on_cran()
  data <- as.data.frame(lapply(htmt_ci_overlap(), function(v) as.integer(cut(v, 3L))))
  model <- lavaan::lavaanify("A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3")
  stat <- function(data, missing = "listwise", ordered = names(data)) {
    nomo_validity_boot_stat(seq_len(nrow(data)), data, model, missing, ordered,
                            c("HTMT2", "HTMT"), FALSE, 2L)
  }
  data$a1 <- 2L
  expect_silent(failed <- stat(data))
  expect_identical(failed$values, c(NA_real_, NA_real_))
  expect_match(failed$error, "only 1 level", fixed = TRUE)
  expect_false(grepl("lavaan->|\n", failed$error))

  empty <- htmt_ci_overlap()
  empty[5L, ] <- NA
  expect_silent(warned <- stat(empty, "fiml", NULL))
  expect_true(all(is.finite(warned$values)))
  expect_match(warned$warning, "cases are empty", fixed = TRUE)
})


test_that("intervals explain themselves where HTMT is not computed", {
  hs <- lavaan::HolzingerSwineford1939
  reason_of <- function(fit, pattern, severity, ...) {
    out <- suppressWarnings(nomo_validity(fit, ci = "bootstrap", ci_boot = 20, ci_seed = 1, ...))
    expect_false(out$ci_status$available)
    expect_identical(out$ci_status$min_successful_draws, NA_integer_)
    expect_match(out$ci_status$reason, pattern, fixed = TRUE)
    log <- out$decision_log[grepl("^bootstrap", out$decision_log$metric), ]
    expect_identical(log$metric, "bootstrap_ci")
    expect_identical(log$severity, severity)
    expect_match(log$observation, pattern, fixed = TRUE)
    for (shown in list(printed(out), printed(summary(out)))) {
      expect_match(shown, "HTMT intervals: not available.", fixed = TRUE)
    }
    # The joint table still has the requested columns, without values.
    tab <- nomo_table(out, "discriminant")
    expect_true(all(c("HTMT2_ci_upper", "HTMT_ci_n_success") %in% names(tab)))
    expect_true(all(is.na(tab$HTMT2_ci_upper)))
    expect_false("htmt_bootstrap_ci" %in% nomo_methods(out)$id)
    invisible(out)
  }
  reason_of(htmt_ci_fit(), "`htmt = \"none\"` asks for neither", "review", htmt = "none")
  reason_of(lavaan::cfa(htmt_ci_model, hs, group = "school"),
            "not silently pooled across groups or levels", "review")
  reason_of(nomo_cfa("visual =~ x1 + x2 + x3 + x9\nspeed =~ x7 + x8 + x9", hs),
            "cross-loaded indicator", "review")
  reason_of(lavaan::cfa(htmt_ci_model, sample.cov = stats::cov(hs[paste0("x", 1:9)]),
                        sample.nobs = 301),
            "Raw observed data could not be recovered", "review")
  reason_of(nomo_cfa("visual =~ x1 + x2 + x3", hs), "this model has one", "info")
  reason_of(nomo_cfa("visual =~ x1 + x2 + x3\nspeed =~ x7", hs),
            "not defined for a construct with one indicator", "info")
  # HTMT itself is computed from clustered cases, and stays.
  hs$class <- rep(1:43, each = 7L)
  clustered <- reason_of(lavaan::cfa(htmt_ci_model, hs, cluster = "class"),
                         "The model was fitted with clustered cases (`cluster = \"class\"`).",
                         "review")
  expect_identical(nrow(clustered$htmt2), 3L)
})


test_that("print, summary, and the tables show the intervals beside the flags", {
  boot <- htmt_ci_result()
  shown <- squash(printed(boot))
  expect_match(shown, "HTMT intervals: 95% percentile bootstrap | Draws: 20 requested", fixed = TRUE)
  expect_match(shown, paste(
    "The upper limits of the HTMT2 and HTMT intervals are below the reference (0.85) for 3 of",
    "3 pairs. A pair's flag follows its estimate, not its interval."
  ), fixed = TRUE)

  withr::local_options(width = 120)
  shown <- printed(summary(boot))
  expect_match(shown, "HTMT2 +HTMT2 95% CI +HTMT +HTMT 95% CI")
  expect_match(shown, nomo_present_ci(boot$htmt2$ci_lower[[1L]], boot$htmt2$ci_upper[[1L]],
                                      kind = "htmt"), fixed = TRUE)
  expect_match(squash(shown), "percentile bootstrap for an HTMT-family value", fixed = TRUE)
  # The leading ratio's interval stays on a narrow console.
  withr::local_options(width = 62)
  narrow <- printed(summary(boot))
  expect_match(narrow, "HTMT2  HTMT2 95% CI", fixed = TRUE)
  expect_match(squash(narrow), "Not shown for width: 95% CI, HTMT, HTMT 95% CI.", fixed = TRUE)

  apa <- nomo_apa_table(boot)
  expect_identical(names(apa$body),
                   c("Construct", "*r* [95% CI]", "HTMT2 [95% CI]", "HTMT [95% CI]"))
  expect_match(apa$body[["HTMT2 [95% CI]"]], "^0\\.[0-9]{2} \\[0\\.[0-9]{2}, 0\\.[0-9]{2}\\]$")
  expect_match(squash(apa$notes$general),
               "The 95% CI of HTMT2 and HTMT is a percentile bootstrap interval, from 20 draws.",
               fixed = TRUE)
  expect_identical(
    nomo_report_column_labels(c("HTMT2_ci_lower", "HTMT_ci_n_success", "HTMT2")),
    c("HTMT2 CI lower", "HTMT CI successful draws", "HTMT2")
  )
  expect_identical(nomo_table(boot, "ci_status"), boot$ci_status)
  expect_true("htmt_bootstrap_ci" %in% nomo_methods(boot)$id)
})


test_that("the estimate decides the flag, whatever the interval's upper limit is", {
  fit <- nomo_cfa("A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3", htmt_ci_overlap())
  # HTMT2 is above the first reference and below the second, which its
  # interval reaches past.
  high <- suppressWarnings(nomo_validity(fit, htmt = "htmt2", ci = "bootstrap", ci_level = .90,
                                         ci_boot = 20, ci_seed = 2))
  estimate <- high$htmt2$estimate
  expect_gt(estimate, .85)
  expect_gt(high$htmt2$ci_upper, estimate)
  expect_identical(high$discriminant$attention, "review")
  expect_match(high$discriminant$interpretation, "Its 90% percentile bootstrap interval is",
               fixed = TRUE)
  expect_match(high$discriminant$interpretation, "is not below the reference (0.85).", fixed = TRUE)
  shown <- squash(printed(high))
  expect_match(shown, "HTMT2 [0-9.]+, 90% CI \\[[0-9.]+, [0-9.]+\\], is above the review reference 0.85")
  expect_match(shown, "CI = confidence interval", fixed = TRUE)
  expect_match(shown, "for 0 of 1 pair, and not for A vs. B.", fixed = TRUE)

  reference <- (estimate + high$htmt2$ci_upper) / 2
  below <- suppressWarnings(nomo_validity(
    fit, htmt = "htmt2", ci = "bootstrap", ci_level = .90, ci_boot = 20, ci_seed = 2,
    guidance = list(htmt_reference = reference)
  ))
  expect_identical(below$discriminant$attention, "info")
  expect_identical(nomo_table(below, "discriminant")$signal, "info")
  expect_match(below$discriminant$interpretation, "is not below the reference", fixed = TRUE)

  # Its own level is in the heading of the APA table, beside the 95% of r.
  apa <- nomo_apa_table(high)
  expect_identical(names(apa$body), c("Construct", "*r* [95% CI]", "HTMT2 [90% CI]"))
})


test_that("the interpretation says when an interval lies above its estimate", {
  row <- tibble::tibble(estimate = .05, ci_lower = .06, ci_upper = .21, ci_n_success = 20L)
  text <- nomo_validity_interval_text(row, settings_of(), .85)
  expect_match(text, "interval is [0.06, 0.21]; the upper limit (0.21) is below the reference (0.85).",
               fixed = TRUE)
  expect_match(text, "The interval lies above the estimate", fixed = TRUE)
  # An upper limit that would print as the reference shows what tells them apart.
  row <- tibble::tibble(estimate = .7, ci_lower = .6, ci_upper = .8496, ci_n_success = 20L)
  text <- nomo_validity_interval_text(row, settings_of(), .85)
  expect_match(text, "the upper limit (0.8496) is below the reference (0.85).", fixed = TRUE)
  expect_false(grepl("lies above", text))
})


test_that("the discriminant plot draws the interval of each ratio", {
  skip_on_cran()
  p <- plot(htmt_ci_result(), type = "discriminant")
  bars <- p$layers[[2L]]$data
  expect_identical(nrow(bars), 3L)
  tab <- nomo_table(htmt_ci_result(), "discriminant")
  expect_identical(bars$ci_upper, tab$HTMT2_ci_upper)
  expect_match(squash(p$labels$subtitle),
               "Bars = 95% percentile bootstrap interval of HTMT2; the flag follows the estimate.",
               fixed = TRUE)
  expect_false(grepl("latent r", p$labels$subtitle))
  expect_identical(nrow(plot(nomo_validity(htmt_ci_fit()), type = "discriminant")$layers[[2L]]$data),
                   0L)
})


test_that("a result saved before there were intervals still prints", {
  old <- nomo_validity(htmt_ci_fit())
  new <- printed(summary(old))
  old[c("ci", "ci_level", "ci_boot", "ci_seed", "ci_ncpus", "ci_status")] <- NULL
  expect_identical(printed(summary(old)), new)
  expect_s3_class(nomo_apa_table(old), "nomo_apa_table")
  expect_s3_class(plot(old, type = "discriminant"), "ggplot")
})


test_that("the help page says what decides the flag, and both pages name the bar", {
  text <- nomo_test_rd_text("nomo_validity", "Bootstrap intervals for HTMT2 and HTMT")
  expect_match(text, "The interval does not change a flag.", fixed = TRUE)
  expect_match(text, "at least half of the resamples", fixed = TRUE)
  expect_match(nomo_test_rd_text("nomologR-package", "Progress bars"),
               "nomo_validity", fixed = TRUE)
})
