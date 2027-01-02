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

# Forty cases on two constructs with items of two categories, which are often
# uncorrelated in a resample.
htmt_ci_binary <- function() {
  withr::with_seed(1, {
    f <- stats::rnorm(40L)
    g <- .5 * f + sqrt(.75) * stats::rnorm(40L)
    item <- function(factor, loading) {
      as.integer(loading * factor + stats::rnorm(40L, sd = sqrt(1 - loading^2)) > .6)
    }
    data.frame(a1 = item(f, .4), a2 = item(f, .4), a3 = item(f, .6),
               b1 = item(g, .6), b2 = item(g, .7), b3 = item(g, .7))
  })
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
      rows, if (pearson) as.matrix(data) else data, nomo_validity_htmt_blocks(htmt_ci_model)$sets,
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
               "No bootstrap interval is given: 0 of 20 resamples gave a value.",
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
  expect_match(out$status$reason,
               sprintf("%d of the 40 resamples gave no value and were left out", 40L - present),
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

  # 0/0, which a resample gives without an error.
  half <- run(function(i) stand_in(c(if (i <= 10L) i / 10 else NaN, i / 20)))
  expect_identical(half$intervals$ci_n_success, c(10L, 20L))
  expect_true(all(is.finite(half$intervals$ci_upper)))
  expect_true(half$status$available)
  # One ratio lost them and the other used them, and the reason says which
  # interval left them out, and why.
  expect_identical(half$status$reason, paste(
    "10 of the 20 resamples gave no value for at least one ratio and were left out of",
    "that ratio's interval (most often: correlations of zero both within and between",
    "constructs left the ratio undefined)."
  ))

  fewer <- run(function(i) stand_in(c(if (i <= 9L) i / 10 else NaN, i / 20)))
  expect_identical(fewer$intervals$ci_n_success, c(9L, 20L))
  expect_identical(is.na(fewer$intervals$ci_upper), c(TRUE, FALSE))
  expect_false(fewer$status$available)
  expect_match(fewer$status$reason, "at least half of the resamples, so 1 of 2 ratios has none.",
               fixed = TRUE)

  none <- run(function(i) stand_in(c(NA_real_, NA_real_), error = "it failed"))
  expect_false(none$status$available)
  expect_identical(none$status$min_successful_draws, 0L)
  expect_identical(none$status$reason, paste(
    "20 of the 20 resamples gave no value and were left out (most often: it failed).",
    "An interval needs a value from at least half of the resamples, so none is given."
  ))

  # A resample that only warns is used, and the result says so.
  warned <- run(function(i) stand_in(c(.5, .5), warning = if (i == 3L) "nearly singular" else ""))
  expect_true(warned$status$available)
  expect_identical(warned$status$reason,
                   "1 resample gave a warning and was kept (most often: nearly singular).")
})


test_that("an infinite ratio is ranked as the largest value, not left out as a failure", {
  data <- htmt_ci_binary()
  model <- "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3"
  out <- nomo_validity_bootstrap_ci(
    tibble::tibble(method = c("HTMT2", "HTMT")),
    list(data = data, model = model, ordered = character()), "listwise", settings_of(40L)
  )
  # HTMT2 from its definition, on the same resamples. stats::cor() gives an
  # exact zero as one of about 1e-17 at times.
  draws <- withr::with_seed(1, lapply(1:40, function(i) sample.int(40L, replace = TRUE)))
  geometric <- function(r) exp(mean(log(r)))
  ratios <- vapply(draws, function(rows) {
    r <- abs(stats::cor(data[rows, ]))
    r[r < 1e-12] <- 0
    within <- function(at) geometric(r[at, at][lower.tri(diag(3L))])
    geometric(r[1:3, 4:6]) / sqrt(within(1:3) * within(4:6))
  }, numeric(1))
  expect_identical(sum(ratios %in% Inf), 2L)
  expect_identical(sum(is.nan(ratios)), 1L)
  expect_identical(out$intervals$ci_n_success, c(39L, 40L))
  expect_identical(out$intervals$ci_upper[[1L]], Inf)
  expect_equal(out$intervals$ci_lower[[1L]],
               stats::quantile(ratios, .025, na.rm = TRUE, names = FALSE))
  expect_true(is.finite(out$intervals$ci_upper[[2L]]))
  expect_identical(out$status$reason, paste(
    "1 of the 40 resamples gave no value for at least one ratio and was left out of that",
    "ratio's interval (most often: correlations of zero both within and between constructs",
    "left the ratio undefined). HTMT2 was infinite in 2 of the 40 resamples, because a",
    "correlation within a construct was zero; an infinite value is kept as the largest",
    "there is."
  ))

  # A limit below infinity is still raised by the infinite values.
  at <- 0L
  testthat::local_mocked_bindings(nomo_validity_boot_stat = function(...) {
    at <<- at + 1L
    stand_in(if (at == 7L) Inf else at / 50)
  })
  out <- nomo_validity_bootstrap_ci(
    tibble::tibble(method = "HTMT2"), list(data = data, model = model, ordered = character()),
    "listwise", settings_of(level = .8)
  )
  expect_equal(out$intervals$ci_upper, stats::quantile(c((1:20)[-7] / 50, Inf), .9, names = FALSE))
  expect_gt(out$intervals$ci_upper, stats::quantile((1:20)[-7] / 50, .9, names = FALSE))

  # lavaan gives two ordered items whose table is balanced a correlation of 0.
  data$a1 <- rep(0:1, each = 20L)
  data$a2 <- rep(0:1, 20L)
  expect_identical(
    unclass(lavaan::lavCor(data, ordered = names(data)))[["a1", "a2"]], 0
  )
})


test_that("an infinite upper limit is shown as one, and is not below the reference", {
  row <- tibble::tibble(estimate = .4, ci_lower = .1, ci_upper = Inf, ci_n_success = 20L)
  text <- nomo_validity_interval_text(row, settings_of(), .85)
  expect_identical(text, paste(
    "Its 95% percentile bootstrap interval is [0.10, Inf]. It has no finite upper limit,",
    "because a correlation within a construct was zero in too many resamples, so the upper",
    "limit is not below the reference (0.85)."
  ))

  boot <- htmt_ci_result()
  boot$htmt2$ci_upper[[1L]] <- Inf
  tab <- nomo_table(boot, "discriminant")
  at <- which(tab$HTMT2_ci_upper == Inf)
  pair <- paste(tab$construct_1[[at]], tab$construct_2[[at]], sep = " vs. ")
  shown <- squash(printed(boot))
  expect_match(shown, paste0(
    "The upper limit of the HTMT2 interval is below the reference (0.85) for 2 of 3 pairs, ",
    "and not for ", pair, ". The upper limit of the HTMT interval is below the reference ",
    "(0.85) for 3 of 3 pairs."
  ), fixed = TRUE)
  withr::local_options(width = 120)
  expect_match(printed(summary(boot)), "\\[0\\.[0-9]{2}, Inf\\]")

  apa <- nomo_apa_table(boot)
  expect_match(apa$body[["HTMT2 [95% CI]"]], ", \u221e]", fixed = TRUE, all = FALSE)
  expect_match(squash(apa$notes$general), "\u221e = no finite upper limit, because", fixed = TRUE)
  expect_identical(nomo_apa_tex("[0.10, \u221e]"), "[0.10, $\\infty$]")
  expect_false(grepl("\u221e", squash(nomo_apa_table(htmt_ci_result())$notes$general), fixed = TRUE))

  shown <- nomo_report_display_table(nomo_report_component_table(boot, "validity", "discriminant"))
  expect_identical(sum(shown[["HTMT2 95% CI upper"]] == "\u221e"), 1L)
  expect_false(any(shown[["HTMT 95% CI upper"]] == "\u221e"))

  # The bar goes to the edge of the panel, whose limits stay finite.
  p <- plot(boot, type = "discriminant")
  expect_identical(nrow(p$layers[[2L]]$data), 3L)
  expect_true(all(is.finite(p$coordinates$limits$x)))
  expect_match(squash(p$labels$caption), "A bar that runs to the edge has no finite upper limit.",
               fixed = TRUE)
  expect_false(grepl("runs to the edge",
                     squash(plot(htmt_ci_result(), type = "discriminant")$labels$caption)))

  # When there is no HTMT2 its column goes, and the note is about HTMT alone.
  none <- boot
  none$htmt2$estimate <- NA_real_
  none$htmt2$ci_n_success <- 15L
  apa <- nomo_apa_table(none)
  expect_identical(names(apa$body), c("Construct", "*r* [95% CI]", "HTMT [95% CI]"))
  notes <- squash(apa$notes$general)
  expect_match(notes, "The 95% CI of HTMT is a percentile bootstrap interval, from 20 draws.",
               fixed = TRUE)
  expect_false(grepl("\u221e|HTMT2", notes))

  # An interval without a finite limit was still computed, and is cited.
  boot$discriminant$ci_upper <- Inf
  expect_true("htmt_bootstrap_ci" %in% nomo_methods(boot)$id)
})


test_that("a resample in which two indicators were never observed together has no value", {
  skip_on_cran()
  # a1 and b1 share cases 29 to 33 only.
  data <- htmt_ci_overlap()[1:60, ]
  data$a1[1:28] <- NA
  data$b1[34:60] <- NA
  blocks <- nomo_validity_htmt_blocks("A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3")$sets
  stat <- function(rows, missing) {
    nomo_validity_boot_stat(rows, data, blocks, missing, NULL, c("HTMT2", "HTMT"), FALSE, 2L)
  }
  apart <- c(1:28, 34:60)
  # lavaan gives the correlation as 0, which would make HTMT2 0 as well.
  r <- suppressWarnings(lavaan::lavCor(data[apart, ], missing = "fiml"))
  expect_identical(r[["a1", "b1"]], 0)
  for (missing in c("pairwise", "fiml")) {
    failed <- stat(apart, missing)
    expect_identical(failed$values, c(NA_real_, NA_real_))
    expect_identical(failed$error, "two indicators were never observed together")
    expect_true(all(stat(1:60, missing)$values > 0))
  }
})


test_that("a resample keeps lavaan's reason for a failure or a warning, and prints nothing", {
  skip_on_cran()
  data <- as.data.frame(lapply(htmt_ci_overlap(), function(v) as.integer(cut(v, 3L))))
  blocks <- nomo_validity_htmt_blocks("A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3")$sets
  stat <- function(data, missing = "listwise", ordered = names(data)) {
    nomo_validity_boot_stat(seq_len(nrow(data)), data, blocks, missing, ordered,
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
  # On one too narrow for it, it goes as well, and the table still fits.
  withr::local_options(width = 50)
  narrow <- utils::capture.output(print(summary(boot)))
  expect_lte(max(nchar(narrow)), 50L)
  expect_match(squash(narrow), "Not shown for width: 95% CI, HTMT2 95% CI, HTMT, HTMT 95% CI.",
               fixed = TRUE)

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
  # The note counts the draws the intervals rest on, not those requested.
  fewer <- boot
  fewer$htmt$ci_n_success[[2L]] <- 17L
  expect_match(squash(nomo_apa_table(fewer)$notes$general),
               "is a percentile bootstrap interval, from at least 17 usable draws of 20.",
               fixed = TRUE)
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
  expect_match(squash(printed(suppressWarnings(nomo_validity(fit, htmt = "htmt2")))),
               "HTMT2 [0-9.]+ is above the review reference 0.85")
  expect_match(shown, "The upper limit of the HTMT2 interval is not below the reference (0.85) for A vs. B.",
               fixed = TRUE)
  expect_false(grepl("0 of 1", shown, fixed = TRUE))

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
  # And in the report, where a heading without one would read as 95%.
  shown <- names(nomo_report_display_table(
    nomo_report_component_table(high, "validity", "discriminant")
  ))
  expect_true(all(c("Latent r 95% CI lower", "HTMT2 90% CI lower", "HTMT2 90% CI upper",
                    "HTMT 90% CI lower", "HTMT2 CI successful draws") %in% shown))
})


test_that("print() names up to three pairs whose limit is not below the reference", {
  sentence <- function(below) {
    nomo_validity_limits_text(paste0("P", seq_along(below)), below, .85)
  }
  expect_identical(sentence(TRUE), "below the reference (0.85) for P1")
  expect_identical(sentence(FALSE), "not below the reference (0.85) for P1")
  expect_identical(sentence(rep(TRUE, 6)), "below the reference (0.85) for 6 of 6 pairs")
  expect_identical(sentence(rep(FALSE, 6)), "not below the reference (0.85) for any of the 6 pairs")
  expect_identical(sentence(c(FALSE, FALSE, FALSE, TRUE)),
                   "below the reference (0.85) for 1 of 4 pairs, and not for P1, P2, and P3")
  expect_identical(sentence(rep(c(TRUE, FALSE), c(2, 4))),
                   "below the reference (0.85) for 2 of 6 pairs, and not for the other 4")

  # With more, the reader is sent to the table that has each pair.
  status <- htmt_ci_result()$ci_status
  tab <- tibble::tibble(construct_1 = "A", construct_2 = LETTERS[2:7],
                        HTMT2_ci_upper = c(.6, .7, .9, 1, .95, .9), HTMT_ci_upper = NA_real_)
  shown <- squash(utils::capture.output(nomo_validity_present_intervals(status, tab, .85)))
  expect_match(shown, "for 2 of 6 pairs, and not for the other 4.", fixed = TRUE)
  expect_match(shown, "its interval. See nomo_table(x, \"discriminant\") for each pair's limits.",
               fixed = TRUE)
  expect_false(grepl("each pair's limits", squash(printed(htmt_ci_result())), fixed = TRUE))
})


test_that("a pair with a ratio but no interval is named", {
  boot <- htmt_ci_result()
  at <- which(boot$htmt2$construct_1 == "visual" & boot$htmt2$construct_2 == "speed")
  expect_length(at, 1L)
  boot$htmt2[at, c("ci_lower", "ci_upper")] <- NA_real_
  boot$htmt2$ci_n_success[[at]] <- 8L
  shown <- squash(printed(boot))
  expect_match(shown, "The upper limit of the HTMT2 interval is below the reference (0.85) for 2 of 2 pairs.",
               fixed = TRUE)
  expect_match(shown, paste(
    "No HTMT2 interval is given for visual vs. speed: fewer than half of the resamples",
    "gave a value."
  ), fixed = TRUE)
  expect_false(grepl("No HTMT interval", shown, fixed = TRUE))
  missing_note <- "A ratio without an interval had a value in fewer than half of the draws."
  expect_match(squash(nomo_apa_table(boot)$notes$general), missing_note, fixed = TRUE)
  expect_false(grepl(missing_note, squash(nomo_apa_table(htmt_ci_result())$notes$general),
                     fixed = TRUE))

  # More than three are counted.
  tab <- tibble::tibble(construct_1 = "A", construct_2 = LETTERS[2:7], HTMT2 = .5,
                        HTMT2_ci_upper = c(.6, .7, NA, NA, NA, NA))
  shown <- squash(utils::capture.output(nomo_validity_present_intervals(boot$ci_status, tab, .85)))
  expect_match(shown, "No HTMT2 interval is given for 4 of 6 pairs:", fixed = TRUE)
})


test_that("the HTMT reference prints with the decimals it was given", {
  expect_identical(nomo_present_stat(c(.85, .545, .9), "htmt", given = TRUE),
                   c("0.850", "0.545", "0.900"))
  expect_identical(nomo_present_stat(.85, "htmt", given = TRUE), "0.85")
  row <- tibble::tibble(estimate = .5, ci_lower = .21, ci_upper = .5492, ci_n_success = 20L)
  expect_match(nomo_validity_interval_text(row, settings_of(), .545),
               "the upper limit (0.549) is not below the reference (0.545).", fixed = TRUE)
  expect_identical(nomo_validity_limits_text("A vs. B", FALSE, .875),
                   "not below the reference (0.875) for A vs. B")

  out <- nomo_validity(htmt_ci_fit(), htmt = "htmt2", guidance = list(htmt_reference = .545))
  expect_match(printed(out), "HTMT reference: 0.545", fixed = TRUE)
  expect_match(out$discriminant$interpretation, "review reference (0.545)", fixed = TRUE,
               all = FALSE)
  expect_match(squash(nomo_apa_table(out)$notes$general),
               "The review reference for the ratios is 0.545.", fixed = TRUE)
  expect_match(plot(out, type = "discriminant")$labels$subtitle, "review reference (0.545)",
               fixed = TRUE)
  # A latent correlation is read against the same reference, as a correlation.
  rows <- out$decision_log[out$decision_log$metric == "latent_correlation", ]
  expect_match(rows$reference, "configured review reference = .545,", fixed = TRUE)
  alone <- suppressWarnings(nomo_validity(htmt_ci_fit(), htmt = "none",
                                          guidance = list(htmt_reference = .415)))
  expect_match(squash(printed(alone)), "could exceed .415", fixed = TRUE)
  expect_match(alone$latent_correlations$interpretation, "review reference (.415)", fixed = TRUE,
               all = FALSE)
  expect_match(plot(alone, type = "discriminant")$labels$subtitle, "review reference (.415)",
               fixed = TRUE)
  expect_identical(nomo_present_stat(.85, "r", given = TRUE), ".85")
  expect_identical(nomo_present_stat(.415, "r"), ".42")
})


test_that("a limit near the reference does not print as it in the report", {
  boot <- htmt_ci_result()
  boot$htmt2$ci_upper[1:2] <- c(.8512, .8488)
  shown <- nomo_report_display_table(nomo_report_component_table(boot, "validity", "discriminant"))
  expect_true(all(c("0.851", "0.849") %in% shown[["HTMT2 95% CI upper"]]))
  expect_match(shown[["HTMT 95% CI upper"]], "^0[.][0-9]{2}$")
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
  expect_match(text, "interval is [0.60, 0.8496]; the upper limit (0.8496) is below the reference (0.85).",
               fixed = TRUE)
  expect_false(grepl("lies above|lies below", text))
  # Nor does it print as the reference in the tables.
  boot <- htmt_ci_result()
  boot$htmt2$ci_upper[[1L]] <- .8480
  withr::local_options(width = 120)
  expect_match(printed(summary(boot)), ", 0.848]", fixed = TRUE)
  expect_match(nomo_apa_table(boot)$body[["HTMT2 [95% CI]"]], ", 0.848]", fixed = TRUE, all = FALSE)
})


test_that("the interpretation says when an interval lies below its estimate, and what that means", {
  # A correlation of about .02 within the first construct: resampling raises
  # its absolute value and lowers the ratio.
  loadings <- c(.6, .6, .6, .7, .7, .7)
  constructs <- rep(1:2, each = 3L)
  sigma <- outer(loadings, loadings) * ifelse(outer(constructs, constructs, "=="), 1, .5)
  sigma[1, 3] <- sigma[3, 1] <- .02
  diag(sigma) <- 1
  data <- withr::with_seed(15, as.data.frame(matrix(stats::rnorm(1200), 200) %*% chol(sigma)))
  names(data) <- c("a1", "a2", "a3", "b1", "b2", "b3")
  fit <- suppressWarnings(nomo_cfa("A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3", data))
  out <- suppressWarnings(nomo_validity(fit, htmt = "htmt2", ci = "bootstrap", ci_boot = 100,
                                        ci_seed = 4))
  expect_gt(out$htmt2$estimate, out$htmt2$ci_upper)
  expect_match(out$discriminant$interpretation, paste(
    "The interval lies below the estimate, as can happen when a correlation within one of the",
    "constructs is near zero: resampling raises its absolute value, which lowers the ratio.",
    "The upper limit may then be too low."
  ), fixed = TRUE)
})


test_that("a level adjusted for the number of pairs has two decimals", {
  out <- nomo_validity(htmt_ci_fit(), ci = "bootstrap", ci_boot = 20, ci_seed = 7,
                       ci_level = 1 - .10 / 3)
  expect_match(squash(printed(out)), "HTMT intervals: 96.67% percentile bootstrap", fixed = TRUE)
  expect_match(out$discriminant$interpretation[[1L]], "Its 96.67% percentile bootstrap interval",
               fixed = TRUE)
  expect_identical(names(nomo_apa_table(out)$body)[3:4], c("HTMT2 [96.67% CI]", "HTMT [96.67% CI]"))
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
  # HTMT2 can be exactly zero, and its interval can err towards separation.
  expect_match(text, "cannot fall below zero", fixed = TRUE)
  expect_match(text, "the interval can lie too low", fixed = TRUE)
  expect_match(nomo_test_rd_text("nomologR-package", "Progress bars"),
               "nomo_validity", fixed = TRUE)
})


test_that("pairs with a ratio get intervals although other items were never answered together (#207)", {
  skip_on_cran()
  boot <- suppressWarnings(
    nomo_validity(apart_fit(), ci = "bootstrap", ci_boot = 20, ci_seed = 1)
  )
  rows <- boot$discriminant
  expect_identical(is.na(rows$ci_upper), rep(c(TRUE, FALSE, FALSE), 2L))
  expect_identical(rows$ci_n_success, rep(c(0L, 20L, 20L), 2L))
  expect_identical(boot$htmt2$ci_upper, rows$ci_upper[1:3])
  expect_match(rows$interpretation[[1L]], "No bootstrap interval is given, for the same reason.",
               fixed = TRUE)
  expect_match(rows$interpretation[[2L]], "percentile bootstrap interval is [", fixed = TRUE)
  # Every value has its interval. No resample failed or is said to have warned.
  expect_true(boot$ci_status$available)
  expect_identical(boot$ci_status$min_successful_draws, 20L)
  expect_identical(boot$ci_status$reason,
                   "No interval is given for A vs. B: there is no HTMT2 or HTMT value to give one for.")
  # The limits are those of semTools::htmt() on the same resamples, from the items
  # of the two constructs alone, as the estimate is.
  data <- apart_data()
  draws <- withr::with_seed(1, lapply(1:20, function(i) sample.int(400L, replace = TRUE)))
  values <- vapply(draws, function(at) own_htmt(c("A", "C"), data[at, ], "fiml"), numeric(1))
  expect_equal(c(rows$ci_lower[[2L]], rows$ci_upper[[2L]]),
               stats::quantile(values, c(.025, .975), names = FALSE), tolerance = 1e-8)

  shown <- squash(printed(boot))
  expect_match(shown, "are below the reference (0.85) for 2 of 2 pairs.", fixed = TRUE)
  expect_false(grepl("fewer than half", shown, fixed = TRUE))
  expect_false(grepl("fewer than half", squash(nomo_apa_table(boot)$notes$general), fixed = TRUE))

  # No pair with a value, no bootstrap.
  none <- suppressWarnings(nomo_validity(
    apart_fit(model = "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3"),
    ci = "bootstrap", ci_boot = 20, ci_seed = 1
  ))
  expect_false(none$ci_status$available)
  expect_match(none$ci_status$reason, "to give an interval for. No pair of constructs has a value",
               fixed = TRUE)
})


test_that("a resample fails only for items that a ratio with an estimate rests on (#207)", {
  skip_on_cran()
  stat <- function(apart = NULL, data = apart_data()) {
    nomo_validity_boot_stat(1:400, data, nomo_validity_htmt_blocks(apart_model, apart)$sets,
                            "pairwise", NULL, "HTMT", FALSE, 3L)
  }
  expect_identical(stat()$error, "two indicators were never observed together")
  apart <- tibble::tibble(construct_1 = "A", construct_2 = "B")
  given <- stat(apart)
  expect_identical(given$error, "")
  expect_identical(given$warning, "")
  expect_identical(is.na(given$values), c(TRUE, FALSE, FALSE))
  # One pair can fail, and leaves the other its value.
  data <- apart_data()
  data$a2 <- 1
  given <- stat(apart, data)
  expect_identical(is.na(given$values), c(TRUE, TRUE, FALSE))
  expect_match(given$error, "no variance", fixed = TRUE)

  # Over all resamples: c1 and c2 are never together, so C has no ratio, and c2
  # has no variance in a third of the resamples. A with B does not need it.
  data <- apart_data("c1", "c2")
  data$c2 <- c(1, rep(0, 199), rep(NA, 200))
  inputs <- list(
    data = data, model = apart_model, ordered = character(),
    items = list(A = paste0("a", 1:3), B = paste0("b", 1:3), C = paste0("c", 1:3))
  )
  found <- nomo_validity_htmt_apart(inputs, "pairwise")
  expect_identical(found$pairs$construct_2, c("C", "C"))
  out <- nomo_validity_bootstrap_ci(
    tibble::tibble(method = rep("HTMT2", 3L)), inputs, "pairwise", settings_of(),
    estimated = c(TRUE, FALSE, FALSE), blocks = nomo_validity_htmt_blocks(apart_model, found$pairs)
  )
  expect_identical(out$intervals$ci_n_success, c(20L, 0L, 0L))
  expect_identical(out$status$reason, "")
})


test_that("lavaan's warning of few joint cases is still reported (#207)", {
  skip_on_cran()
  # a1 and b1 share 20 of 400 cases, and every two items some.
  some <- apart_data(character(), character())
  some[1:190, "a1"] <- NA
  some[211:400, "b1"] <- NA
  boot <- suppressWarnings(nomo_validity(
    nomo_cfa(apart_model, data = some, missing = "fiml"), ci = "bootstrap", ci_boot = 20,
    ci_seed = 1
  ))
  expect_true(all(is.finite(boot$discriminant$ci_upper)))
  expect_match(boot$ci_status$reason,
               "gave a warning and were kept (most often: due to missing values", fixed = TRUE)
  expect_match(boot$ci_status$reason, "less than 10% coverage", fixed = TRUE)
  expect_true("bootstrap_ci" %in% boot$decision_log$metric)
})


test_that("intervals of strongly related constructs are not too low in such a design (#207)", {
  skip_on_cran()
  data <- strong_data()
  boot <- suppressWarnings(nomo_validity(
    nomo_cfa(apart_model, data = data, missing = "fiml"), htmt = "htmt2", ci = "bootstrap",
    ci_boot = 20, ci_seed = 1
  ))
  draws <- withr::with_seed(1, lapply(1:20, function(i) sample.int(400L, replace = TRUE)))
  values <- vapply(draws, function(at) own_htmt(c("B", "C"), data[at, ], "fiml"), numeric(1))
  row <- boot$htmt2[boot$htmt2$construct_1 == "C" & boot$htmt2$construct_2 == "B", ]
  expect_equal(c(row$ci_lower, row$ci_upper),
               stats::quantile(values, c(.025, .975), names = FALSE), tolerance = 1e-8)
  complete <- semTools::htmt(apart_model, data = strong_data(complete = TRUE))[["C", "B"]]
  expect_gt(row$ci_upper, complete)
  expect_lt(row$ci_lower, complete)
})


test_that("an infinite estimate has its interval, and the APA note defines each sign once (#207)", {
  skip_on_cran()
  boot <- nomo_validity(zero_fit(), ci = "bootstrap", ci_boot = 20, ci_seed = 1)
  apa <- nomo_apa_table(boot)
  expect_match(apa$body[["HTMT2 [95% CI]"]][[2L]], "^\u221e \\[")
  notes <- squash(apa$notes$general)
  expect_match(notes, "A ratio of \u221e is infinite", fixed = TRUE)
  expect_false(grepl("no finite upper limit", notes, fixed = TRUE))
  # An undefined one has a dash without an interval, which the note explains.
  expect_identical(apa$body[["HTMT2 [95% CI]"]][[1L]], "\u2014")
  expect_match(notes, "\u2014 = undefined (zero divided by zero) or not computed.", fixed = TRUE)

  # Neither interval is counted or read as evidence of separation.
  text <- boot$discriminant$interpretation[[1L]]
  expect_match(text, "It does not stand in for the estimate: resampling only raises", fixed = TRUE)
  expect_false(grepl("below the reference", text, fixed = TRUE))
  for (shown in list(boot, summary(boot))) {
    shown <- squash(printed(shown))
    expect_match(shown, "The upper limit of the HTMT2 interval is below the reference (0.85) for B vs. C.",
                 fixed = TRUE)
    expect_match(shown, paste(
      "HTMT2 is infinite or undefined for A vs. B and A vs. C, so its interval there is no",
      "evidence of separation."
    ), fixed = TRUE)
  }
  # With no other pair, the limits are not counted at all.
  alone <- boot$discriminant[1L, ]
  alone$HTMT2 <- NaN
  alone$HTMT2_ci_upper <- .3
  shown <- squash(utils::capture.output(
    nomo_validity_present_intervals(boot$ci_status, alone, .85)
  ))
  expect_false(grepl("below the reference", shown, fixed = TRUE))
})
