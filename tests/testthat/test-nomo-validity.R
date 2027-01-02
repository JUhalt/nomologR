test_that("nomo_validity matches direct semTools AVE, HTMT2, and HTMT", {
  set.seed(5201)
  n <- 1000
  f1 <- rnorm(n)
  f2 <- .35 * f1 + sqrt(1 - .35^2) * rnorm(n)
  dat <- data.frame(
    A1 = .82 * f1 + rnorm(n, sd = .55),
    A2 = .78 * f1 + rnorm(n, sd = .60),
    A3 = .75 * f1 + rnorm(n, sd = .62),
    A4 = .80 * f1 + rnorm(n, sd = .58),
    B1 = .82 * f2 + rnorm(n, sd = .55),
    B2 = .78 * f2 + rnorm(n, sd = .60),
    B3 = .75 * f2 + rnorm(n, sd = .62),
    B4 = .80 * f2 + rnorm(n, sd = .58)
  )
  model <- '
    F1 =~ A1 + A2 + A3 + A4
    F2 =~ B1 + B2 + B3 + B4
  '
  fit <- lavaan::cfa(model, data = dat)

  out <- nomo_validity(fit, htmt = "both")
  direct_ave <- semTools::AVE(fit, obs.var = TRUE, return.df = TRUE)
  direct_htmt2 <- semTools::htmt(
    model = model,
    data = dat,
    missing = "default",
    absolute = TRUE,
    htmt2 = TRUE
  )
  direct_htmt <- semTools::htmt(
    model = model,
    data = dat,
    missing = "default",
    absolute = TRUE,
    htmt2 = FALSE
  )

  expect_s3_class(out, "nomo_validity")
  expect_equal(out$ave_engine, direct_ave)
  expect_equal(out$htmt2_matrix, direct_htmt2, tolerance = 1e-8)
  expect_equal(out$htmt_matrix, direct_htmt, tolerance = 1e-8)
  expect_equal(nrow(out$standardized_loadings), 8L)
  expect_equal(nrow(out$latent_correlations), 1L)
  expect_true(any(out$references$topic == "HTMT2"))
})


test_that("nomo_validity accepts nomo_cfa and keeps AVE conceptually separate", {
  model <- '
    F1 =~ x1 + x2 + x3
    F2 =~ x4 + x5 + x6
  '
  wrapped <- nomo_cfa(model, data = lavaan::HolzingerSwineford1939)
  out <- nomo_validity(wrapped, htmt = "none")

  expect_identical(out$source, "nomo_cfa")
  expect_true(nrow(out$ave) >= 2L)
  expect_true(any(out$decision_log$metric == "evidence_strategy"))
  expect_true(all(out$htmt_status$reason == "Not requested."))
})


test_that("each construct pair is one row, with its correlation and HTMT together (#89)", {
  cfa <- nomo_cfa(
    "F1 =~ x1 + x2 + x3\nF2 =~ x4 + x5 + x6\nF3 =~ x7 + x8 + x9",
    data = lavaan::HolzingerSwineford1939
  )
  out <- nomo_validity(cfa)
  tab <- summary(out)$discriminant

  # Three constructs have three pairs, listed in model order.
  expect_identical(nrow(tab), 3L)
  expect_identical(paste(tab$construct_1, tab$construct_2),
                   c("F1 F2", "F1 F3", "F2 F3"))
  expect_true(all(is.finite(tab$latent_r)))
  expect_true(all(is.finite(tab$HTMT2)))
  expect_true(all(tab$signal %in% c("info", "review")))

  # Reorienting a pair keeps each value with its pair.
  lat <- out$latent_correlations
  h2 <- out$htmt2
  for (i in seq_len(nrow(tab))) {
    pair <- c(tab$construct_1[[i]], tab$construct_2[[i]])
    in_pair <- function(d) d$construct_1 %in% pair & d$construct_2 %in% pair
    expect_equal(tab$latent_r[[i]], lat$correlation[in_pair(lat)])
    expect_equal(tab$HTMT2[[i]], h2$estimate[in_pair(h2)])
  }

  printed <- utils::capture.output(print(out))
  expect_true(any(grepl("(3 pairs)", printed, fixed = TRUE)))

  p <- plot(out, type = "discriminant")
  expect_identical(levels(p$data$pair), rev(c("F1 vs. F2", "F1 vs. F3", "F2 vs. F3")))
})


test_that("weak convergent structure is reviewed without automatic item deletion", {
  set.seed(5202)
  n <- 1000
  f <- rnorm(n)
  dat <- data.frame(
    i1 = .35 * f + rnorm(n),
    i2 = .38 * f + rnorm(n),
    i3 = .33 * f + rnorm(n),
    i4 = .36 * f + rnorm(n)
  )
  fit <- lavaan::cfa('F =~ i1 + i2 + i3 + i4', data = dat)
  out <- nomo_validity(fit, htmt = "none")

  expect_true(any(out$ave$attention == "review"))
  expect_true(any(out$standardized_loadings$attention == "REVIEW"))
  expect_false(any(grepl("automatically delete", out$decision_log$decision, ignore.case = TRUE)))
})


test_that("nearly redundant factors trigger HTMT-family review rather than a validity verdict", {
  set.seed(5203)
  n <- 1800
  f1 <- rnorm(n)
  f2 <- .95 * f1 + sqrt(1 - .95^2) * rnorm(n)
  dat <- data.frame(
    A1 = .88 * f1 + rnorm(n, sd = .45),
    A2 = .85 * f1 + rnorm(n, sd = .48),
    A3 = .86 * f1 + rnorm(n, sd = .47),
    B1 = .88 * f2 + rnorm(n, sd = .45),
    B2 = .85 * f2 + rnorm(n, sd = .48),
    B3 = .86 * f2 + rnorm(n, sd = .47)
  )
  model <- '
    F1 =~ A1 + A2 + A3
    F2 =~ B1 + B2 + B3
  '
  fit <- lavaan::cfa(model, data = dat)
  out <- nomo_validity(fit, htmt = "both")

  expect_true(any(out$discriminant$estimate > out$htmt_reference))
  expect_true(any(out$discriminant$attention == "review"))
  expect_false(any(grepl("validity (passed|failed)|valid|invalid", out$discriminant$interpretation, ignore.case = TRUE)))
})


test_that("legacy Fornell-Larcker evidence is opt-in and labeled supporting", {
  model <- '
    F1 =~ x1 + x2 + x3
    F2 =~ x4 + x5 + x6
  '
  fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)

  default <- nomo_validity(fit, htmt = "none")
  legacy <- nomo_validity(fit, htmt = "none", fornell_larcker = TRUE)

  expect_null(default$fornell_larcker)
  expect_true(is.matrix(legacy$fornell_larcker))
  expect_true(nrow(legacy$fornell_larcker_pairs) >= 1L)
  expect_true(any(legacy$decision_log$metric == "Fornell-Larcker"))
  expect_true(any(grepl("legacy|supporting", legacy$decision_log$observation, ignore.case = TRUE)))
})


test_that("cross-loaded indicators remain inspectable but HTMT is not forced", {
  set.seed(5204)
  n <- 1400
  f1 <- rnorm(n)
  f2 <- .30 * f1 + sqrt(1 - .30^2) * rnorm(n)
  dat <- data.frame(
    A1 = .82 * f1 + rnorm(n, sd = .55),
    A2 = .80 * f1 + rnorm(n, sd = .58),
    X  = .50 * f1 + .45 * f2 + rnorm(n, sd = .60),
    B1 = .82 * f2 + rnorm(n, sd = .55),
    B2 = .80 * f2 + rnorm(n, sd = .58)
  )
  model <- '
    F1 =~ A1 + A2 + X
    F2 =~ X + B1 + B2
  '
  fit <- lavaan::cfa(model, data = dat)
  expect_true(lavaan::lavInspect(fit, "converged"))

  out <- suppressWarnings(nomo_validity(fit, htmt = "both"))

  expect_true("X" %in% out$cross_loaded_items)
  expect_true(all(!out$htmt_status$available))
  expect_true(any(grepl("cross-loaded", out$htmt_status$reason)))
  expect_true(any(out$decision_log$metric == "cross_loading"))

  # Every factor here has the cross-loaded indicator, so semTools returns AVE
  # as NA for both. The object still prints, summarizes, and tabulates (#145).
  expect_identical(out$ave$construct, c("F1", "F2"))
  expect_true(all(is.na(out$ave$estimate)))
  expect_identical(out$ave$attention, c("unavailable", "unavailable"))
  local_reproducible_output(width = 80)
  expect_no_error(capture.output(print(out)))
  expect_no_error(capture.output(print(summary(out))))
  convergent <- nomo_table(out, "convergent")
  expect_identical(convergent$construct, c("F1", "F2"))
  expect_true(all(is.na(convergent$AVE)))
  expect_identical(nrow(nomo_table(out, "discriminant")), 1L)
  seen <- character()
  legacy <- withCallingHandlers(
    nomo_validity(fit, fornell_larcker = TRUE),
    warning = function(w) {
      seen <<- c(seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("block", seen, fixed = TRUE)))
  expect_true(all(legacy$fornell_larcker_pairs$attention == "unavailable"))

  # The expected NA is not reported as an inadmissible value.
  ave_log <- out$decision_log[out$decision_log$metric == "AVE", ]
  expect_identical(ave_log$severity, c("info", "info"))
  expect_match(ave_log$observation, "not computed for a factor with a cross-loaded indicator",
               fixed = TRUE)
  expect_match(ave_log$recommendation, "do not change indicator membership", fixed = TRUE)
})


test_that("only the factors that share a cross-loaded indicator lose their AVE", {
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3 + x9\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9",
    data = lavaan::HolzingerSwineford1939
  )
  out <- nomo_validity(fit)
  ave <- out$ave
  expect_identical(ave$attention[ave$construct != "textual"], c("unavailable", "unavailable"))
  expect_identical(ave$attention[ave$construct == "textual"], "info")
  log <- out$decision_log[out$decision_log$metric == "AVE", ]
  expect_false(any(log$severity == "concern"))
})


test_that("a convergent table is built when no AVE table could be made", {
  fit <- lavaan::cfa("A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3 + b4 + b5",
                     data = nomo_demo_continuous)
  out <- nomo_validity(fit, htmt = "none")
  out$ave <- tibble::tibble()
  convergent <- nomo_validity_convergent_table(out)
  expect_identical(convergent$construct, c("A", "B"))
  expect_true(all(is.na(convergent$AVE)))
})


test_that("HTMT follows the CFA's missing-data handling by default and records its cases", {
  skip_on_cran()
  model <- nomo_model(list(A = paste0("a", 1:5), B = paste0("b", 1:5)))
  fiml <- nomo_cfa(model, data = nomo_demo_continuous, missing = "fiml")

  # The default uses the cases the FIML CFA used, as htmt_missing = "fiml" does.
  default <- nomo_validity(fiml)
  explicit <- nomo_validity(fiml, htmt_missing = "fiml")
  expect_equal(default$htmt2$estimate, explicit$htmt2$estimate)
  expect_equal(default$htmt$estimate, explicit$htmt$estimate)
  expect_identical(default$htmt_status$missing, c("fiml", "fiml"))
  expect_identical(default$htmt_status$n, c(500L, 500L))
  entry <- default$decision_log[default$decision_log$metric == "htmt_missing_data", ]
  expect_identical(entry$severity, "info")
  expect_identical(entry$value, 500)
  expect_match(entry$observation, "the fitted model's own missing-data handling", fixed = TRUE)
  expect_match(entry$recommendation, "use the same missing-data handling", fixed = TRUE)
  # "direct" names the same full-information handling as the FIML CFA's.
  direct <- nomo_validity(fiml, htmt_missing = "direct", htmt = "htmt2")
  entry <- direct$decision_log[direct$decision_log$metric == "htmt_missing_data", ]
  expect_identical(entry$severity, "info")
  expect_match(entry$observation, "(as requested, the fitted model's own", fixed = TRUE)

  # A pairwise CFA rests on pairwise counts too: HTMT under the same handling
  # is not flagged, whether by default or on request (#145).
  pairwise_cfa <- nomo_cfa(model, data = nomo_demo_continuous, missing = "pairwise")
  for (requested in c("default", "pairwise")) {
    same <- nomo_validity(pairwise_cfa, htmt_missing = requested, htmt = "htmt2")
    expect_identical(same$htmt_status$missing, "pairwise")
    expect_identical(same$htmt_status$n, 473L)
    entry <- same$decision_log[same$decision_log$metric == "htmt_missing_data", ]
    expect_identical(entry$severity, "info")
    expect_match(entry$observation, "the smallest number of cases for any pair", fixed = TRUE)
    expect_match(entry$recommendation, "use the same missing-data handling", fixed = TRUE)
    expect_no_match(entry$recommendation, "set `htmt_missing`", fixed = TRUE)
  }
  # Listwise deletion on request after a pairwise CFA drops cases, for review.
  dropped <- nomo_validity(pairwise_cfa, htmt_missing = "listwise", htmt = "htmt2")
  entry <- dropped$decision_log[dropped$decision_log$metric == "htmt_missing_data", ]
  expect_identical(entry$severity, "review")
  expect_match(entry$recommendation, "rests on fewer cases than the CFA", fixed = TRUE)

  # Listwise deletion on request drops cases the CFA used, and the log says so.
  listwise <- nomo_validity(fiml, htmt_missing = "listwise")
  expect_identical(listwise$htmt_status$n, c(473L, 473L))
  expect_false(isTRUE(all.equal(listwise$htmt2$estimate, default$htmt2$estimate)))
  entry <- listwise$decision_log[listwise$decision_log$metric == "htmt_missing_data", ]
  expect_identical(entry$severity, "review")
  expect_match(entry$observation, "(as requested): n = 473, the complete cases, of the 500",
               fixed = TRUE)
  expect_match(entry$recommendation, "rests on fewer cases than the CFA", fixed = TRUE)

  # A listwise CFA keeps listwise deletion, on the same cases.
  plain_cfa <- nomo_cfa(model, data = nomo_demo_continuous)
  plain <- nomo_validity(plain_cfa)
  expect_identical(plain$htmt_status$missing, c("listwise", "listwise"))
  expect_identical(plain$htmt_status$n, c(473L, 473L))
  expect_equal(plain$htmt2$estimate, listwise$htmt2$estimate)
  # A different handling on as many cases as the CFA is not flagged.
  other <- nomo_validity(plain_cfa, htmt_missing = "fiml", htmt = "htmt2")
  entry <- other$decision_log[other$decision_log$metric == "htmt_missing_data", ]
  expect_identical(entry$severity, "info")
  expect_match(entry$observation, "(as requested): n = 473", fixed = TRUE)
  expect_match(entry$recommendation, "rest on the same cases", fixed = TRUE)
  pairwise <- nomo_validity(fiml, htmt_missing = "pairwise", htmt = "htmt2")
  expect_match(
    pairwise$decision_log$observation[pairwise$decision_log$metric == "htmt_missing_data"],
    "the smallest number of cases for any pair", fixed = TRUE
  )

  # Not computed: no handling or count is recorded, and nothing is logged.
  none <- nomo_validity(fiml, htmt = "none")
  expect_true(all(is.na(none$htmt_status$n)))
  expect_false("htmt_missing_data" %in% none$decision_log$metric)
})


test_that("ordinal validity evidence matches semTools engines", {
  set.seed(5205)
  n <- 1200
  f1 <- rnorm(n)
  f2 <- .30 * f1 + sqrt(1 - .30^2) * rnorm(n)
  z <- data.frame(
    A1 = .85 * f1 + rnorm(n, sd = .55),
    A2 = .80 * f1 + rnorm(n, sd = .60),
    A3 = .78 * f1 + rnorm(n, sd = .62),
    B1 = .85 * f2 + rnorm(n, sd = .55),
    B2 = .80 * f2 + rnorm(n, sd = .60),
    B3 = .78 * f2 + rnorm(n, sd = .62)
  )
  dat <- as.data.frame(lapply(z, function(x) {
    ordered(cut(x, breaks = c(-Inf, -.75, 0, .75, Inf), labels = FALSE))
  }))
  model <- '
    F1 =~ A1 + A2 + A3
    F2 =~ B1 + B2 + B3
  '
  fit <- lavaan::cfa(model, data = dat, ordered = names(dat))
  out <- nomo_validity(fit, htmt = "htmt2")

  direct_ave <- semTools::AVE(fit, obs.var = TRUE, return.df = TRUE)
  direct_htmt2 <- semTools::htmt(
    model = model,
    data = dat,
    missing = "default",
    ordered = names(dat),
    absolute = TRUE,
    htmt2 = TRUE
  )

  expect_equal(out$ave_engine, direct_ave)
  expect_equal(out$htmt2_matrix, direct_htmt2, tolerance = 1e-8)
  expect_setequal(out$ordered, names(dat))

  # The original HTMT is computed from the same polychoric correlations.
  original <- nomo_validity(fit, htmt = "htmt")
  direct_htmt <- semTools::htmt(
    model = model,
    data = dat,
    missing = "default",
    ordered = names(dat),
    absolute = TRUE,
    htmt2 = FALSE
  )
  expect_equal(original$htmt_matrix, direct_htmt, tolerance = 1e-8)
  expect_null(original$htmt2_matrix)
})


test_that("multi-group validity does not silently pool HTMT", {
  model <- '
    visual  =~ x1 + x2 + x3
    textual =~ x4 + x5 + x6
  '
  fit <- lavaan::cfa(
    model,
    data = lavaan::HolzingerSwineford1939,
    group = "school"
  )
  out <- nomo_validity(fit, htmt = "both")

  expect_equal(out$ngroups, 2L)
  expect_true(nrow(out$ave) >= 4L)
  expect_true(all(!out$htmt_status$available))
  expect_true(any(grepl("not silently pooled", out$htmt_status$reason)))
  # Latent correlations name their groups as the AVE table does, not by number.
  expect_setequal(out$latent_correlations$block, c("Pasteur", "Grant-White"))
  expect_setequal(out$latent_correlations$block, out$ave$block)
})


test_that("validity argument checks are explicit", {
  expect_error(nomo_validity(NULL, ave_obs_var = NA), "ave_obs_var")
  expect_error(nomo_validity(NULL, htmt = "wrong"), "`htmt` must be one of", fixed = TRUE)
  expect_error(nomo_validity(NULL, htmt_missing = ""), "htmt_missing")
  expect_error(nomo_validity(NULL, htmt_missing = "magic"), "must be one of")
  expect_error(nomo_validity(NULL, fornell_larcker = NA), "fornell_larcker")
})


test_that("single-factor AVE retains the CFA construct name", {
  set.seed(5211)
  n <- 850
  f <- rnorm(n)
  dat <- data.frame(
    W1 = .45 * f + rnorm(n),
    W2 = .48 * f + rnorm(n),
    W3 = .43 * f + rnorm(n),
    W4 = .46 * f + rnorm(n)
  )
  fit <- lavaan::cfa('Weak =~ W1 + W2 + W3 + W4', data = dat)
  out <- nomo_validity(fit, htmt = "none")

  expect_identical(out$ave$construct, "Weak")
})


# Edge cases and failure paths ------------------------------------------------
#
# Moved from test-regressions.R (#36). These tests were consolidated during
# pre-v0.1 hardening and exercise defensive branches, sometimes through
# internal helpers directly.

test_that("closeout: validity AVE and HTMT engine failure paths are retained as evidence", {
  skip_on_cran()

  cfa <- make_m9_report_run()$results$cfa

  testthat::local_mocked_bindings(
    AVE = function(...) stop("synthetic AVE failure"),
    .package = "semTools"
  )
  expect_error(
    nomo_validity(cfa, htmt = "none"),
    "AVE estimation failed"
  )

  testthat::local_mocked_bindings(
    AVE = function(...) {
      warning("synthetic AVE warning")
      c(WellBeing = 1.20)
    },
    .package = "semTools"
  )
  out <- nomo_validity(cfa, htmt = "none")
  expect_identical(out$ave$attention[[1L]], "concern")
  expect_true(length(out$ave_warnings) >= 1L)
})


test_that("closeout: validity HTMT failures and inadmissible values are explicit", {
  skip_on_cran()

  dat <- lavaan::HolzingerSwineford1939
  fit <- lavaan::cfa(
    "
      visual =~ x1 + x2 + x3
      textual =~ x4 + x5 + x6
    ",
    data = dat
  )
  expect_true(lavaan::lavInspect(fit, "converged"))

  testthat::local_mocked_bindings(
    htmt = function(...) stop("synthetic HTMT failure"),
    .package = "semTools"
  )
  failed <- nomo_validity(fit, htmt = "both")
  expect_true(all(failed$htmt_status$requested))
  expect_true(all(!failed$htmt_status$available))

  bad_mat <- matrix(
    c(1, -.20, -.20, 1),
    2, 2,
    dimnames = list(c("visual", "textual"), c("visual", "textual"))
  )
  testthat::local_mocked_bindings(
    htmt = function(...) bad_mat,
    .package = "semTools"
  )
  bad <- nomo_validity(fit, htmt = "both")
  expect_true(any(bad$discriminant$attention == "concern"))
  expect_true(any(grepl(
    "unavailable or inadmissible",
    bad$discriminant$interpretation,
    fixed = TRUE
  )))
})


test_that("closeout: validity grouped Fornell-Larcker and post-check concern paths are explicit", {
  skip_on_cran()
  dat <- lavaan::HolzingerSwineford1939
  fit <- lavaan::cfa(
    "
      visual =~ x1 + x2 + x3
      textual =~ x4 + x5 + x6
    ",
    data = dat,
    group = "school"
  )
  expect_true(lavaan::lavInspect(fit, "converged"))

  grouped <- nomo_validity(
    fit,
    htmt = "none",
    fornell_larcker = TRUE
  )
  expect_match(
    grouped$fornell_larcker_reason,
    "restricted to a single-group",
    fixed = TRUE
  )

  base_cfa <- make_m9_report_run()$results$cfa
  original_measurement_fit <- nomologR:::nomo_measurement_fit
  testthat::local_mocked_bindings(
    nomo_measurement_fit = function(...) {
      z <- original_measurement_fit(...)
      z$post_check <- FALSE
      z
    },
    .package = "nomologR"
  )
  strained <- nomo_validity(base_cfa, htmt = "none")
  expect_true(any(
    strained$decision_log$metric == "lavaan_post_check" &
      strained$decision_log$severity == "concern"
  ))
})


test_that("closeout B: validity handles an empty standardized-loading evidence table", {
  skip_on_cran()

  cfa <- make_m9_report_run()$results$cfa

  testthat::local_mocked_bindings(
    nomo_validity_standardized_loadings = function(...) tibble::tibble(),
    .package = "nomologR"
  )

  out <- nomo_validity(cfa, htmt = "none")
  expect_equal(nrow(out$standardized_loadings), 0L)
  expect_false(any(out$decision_log$metric == "standardized_loading"))
})

test_that("a single construct has no pairs, and its output raises no warnings", {
  v <- nomo_validity(nomo_cfa("A =~ a1 + a2 + a3 + a4", data = nomo_demo_continuous))
  expect_identical(nrow(nomologR:::nomo_validity_discriminant_table(v)), 0L)
  # The output is captured, so the suite does not print it (R-0b sweep).
  expect_no_warning_off_cran(utils::capture.output(print(v)))
  expect_no_warning_off_cran(utils::capture.output(print(summary(v))))
  expect_no_warning_off_cran(
    evidence <- nomologR:::nomo_run_key_evidence(list(results = list(validity = v)))
  )
  expect_match(evidence, "separation flags none", fixed = TRUE)
})


# Pre-RC findings (#145) and the shared output style (#144) ---------------------

validity_redundant_fit <- function() {
  set.seed(13)
  n <- 400
  f1 <- rnorm(n)
  f2 <- .97 * f1 + sqrt(1 - .97^2) * rnorm(n)
  dat <- data.frame(
    p1 = .8 * f1 + rnorm(n, sd = .6), p2 = .8 * f1 + rnorm(n, sd = .6),
    p3 = .8 * f1 + rnorm(n, sd = .6), q1 = .8 * f2 + rnorm(n, sd = .6),
    q2 = .8 * f2 + rnorm(n, sd = .6), q3 = .8 * f2 + rnorm(n, sd = .6)
  )
  lavaan::cfa("P =~ p1 + p2 + p3\nQ =~ q1 + q2 + q3", data = dat)
}


test_that("a latent correlation near 1 is flagged when HTMT is absent (#145)", {
  out <- nomo_validity(validity_redundant_fit(), htmt = "none")
  latent <- out$latent_correlations
  expect_identical(latent$attention, "review")
  expect_identical(latent$reference, out$htmt_reference)
  expect_match(latent$interpretation, "could exceed the configured review reference (.85)",
               fixed = TRUE)
  entry <- out$decision_log[out$decision_log$metric == "latent_correlation", ]
  expect_identical(entry$severity, "review")
  expect_identical(entry$object, "P vs Q")
  expect_match(entry$reference, "farthest from zero", fixed = TRUE)
  expect_identical(summary(out)$discriminant$signal, "review")

  local_reproducible_output(width = 80)
  printed <- capture.output(print(out))
  expect_true("Separation flags: 0 concern, 1 review (1 pair)" %in% printed)
  expect_match(printed, "^  - P vs. Q \\(Review\\): Latent r \\.9[0-9], 95% CI", all = FALSE)
  expect_match(printed, "HTMT-family values were not requested", all = FALSE)

  # Several groups: HTMT is not computed, and the latent correlations still
  # give each pair a flag.
  grouped <- nomo_validity(lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
    data = lavaan::HolzingerSwineford1939, group = "school"
  ))
  expect_identical(grouped$latent_correlations$attention, c("info", "info"))
  expect_setequal(
    grouped$decision_log$object[grouped$decision_log$metric == "latent_correlation"],
    c("visual vs textual (Pasteur)", "visual vs textual (Grant-White)")
  )
  expect_identical(summary(grouped)$discriminant$signal, c("info", "info"))
})


test_that("latent correlations beyond 1, without intervals, or missing are read correctly (#145)", {
  attention <- nomologR:::nomo_validity_latent_attention
  tab <- tibble::tibble(
    construct_1 = c("A", "A", "B", "C", "A"), construct_2 = c("B", "C", "C", "D", "D"),
    block = "overall", correlation = c(1.02, .90, -.40, NA, .70),
    ci_lower = c(.98, NA, -.55, NA, .62), ci_upper = c(1.06, NA, -.25, NA, 1.04)
  )
  out <- attention(tab, .85)
  expect_identical(out$attention, c("concern", "review", "info", "unavailable", "review"))
  expect_match(out$interpretation[[1L]], "beyond 1 in absolute value", fixed = TRUE)
  expect_match(out$interpretation[[2L]], "the estimate is .90", fixed = TRUE)
  expect_match(out$interpretation[[3L]], "r = -.40, 95% CI [-.55, -.25]) stays within",
               fixed = TRUE)
  expect_identical(out$interpretation[[4L]], "The latent correlation could not be computed.")
  expect_match(out$interpretation[[5L]], "The interval runs past 1", fixed = TRUE)

  # A saved object from before latent correlations carried a flag still gets one.
  val <- nomo_validity(validity_redundant_fit(), htmt = "none")
  val$latent_correlations$attention <- NULL
  expect_identical(nomologR:::nomo_validity_discriminant_table(val)$signal, "review")

  # With neither HTMT nor a latent correlation, a pair is not evaluated.
  val$latent_correlations$correlation <- NA_real_
  local_reproducible_output(width = 80)
  printed <- capture.output(print(val))
  expect_true("Separation flags: not evaluated (1 pair)" %in% printed)

  # A latent interval past 1 is explained in the summary.
  val <- nomo_validity(validity_redundant_fit(), htmt = "none")
  s <- summary(val)
  s$discriminant$latent_r_ci_upper <- 1.03
  expect_match(paste(capture.output(print(s)), collapse = " "), "runs past 1", fixed = TRUE)
})


test_that("flag counts name what they count, and constructs are counted once (#145)", {
  local_reproducible_output(width = 80)
  cfa <- nomo_cfa(nomo_model(list(A = paste0("a", 1:5), B = paste0("b", 1:5))),
                  data = nomo_demo_continuous)
  printed <- capture.output(print(nomo_validity(cfa)))
  expect_true("Convergent flags: 0 concern, 2 review (2 constructs)" %in% printed)
  expect_true("Separation flags: none (1 pair)" %in% printed)
  expect_false(any(grepl("Construct separation: none", printed, fixed = TRUE)))
  expect_match(printed, "^  - B \\(Review\\): AVE \\.43 is below the review reference \\.50; 1 of 5",
               all = FALSE)
  expect_match(printed, "^AVE = average variance extracted", all = FALSE)
  expect_identical(printed[[length(printed)]], "See summary(x) for the evidence for each construct and pair.")

  grouped <- capture.output(print(nomo_validity(lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
    data = lavaan::HolzingerSwineford1939, group = "school"
  ))))
  # The cases are those of both groups (#145, clarity-08).
  expect_match(grouped, "^Cases: 301 \\| Constructs: 2 \\| Groups: 2", all = FALSE)
  expect_match(grouped, "(2 constructs in 2 groups)", fixed = TRUE, all = FALSE)
  expect_match(grouped, "visual in Pasteur (Review)", fixed = TRUE, all = FALSE)
  expect_match(grouped, "nomo_invariance() compares", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("later invariance workflow", grouped, fixed = TRUE)))

  one_construct <- nomo_validity(nomo_cfa("A =~ a1 + a2 + a3 + a4",
                                          data = nomo_demo_continuous))
  one <- capture.output(print(one_construct))
  expect_true("Separation flags: not applicable (one construct)" %in% one)
  # Without a pair, the table has no rows and its usual columns, as NEWS says;
  # it had no columns (#145).
  pairs <- nomo_table(one_construct, "discriminant")
  expect_identical(nrow(pairs), 0L)
  expect_identical(names(pairs), c(
    "construct_1", "construct_2", "block", "latent_r", "latent_r_ci_lower",
    "latent_r_ci_upper", "HTMT2", "HTMT", "signal"
  ))
})


test_that("an HTMT that cannot exist is not applicable, not a flag (#145)", {
  single <- nomo_validity(lavaan::cfa("A =~ a1 + a2 + a3 + a4 + a5\nS =~ b1",
                                      data = nomo_demo_continuous))
  expect_false(any(single$htmt_status$available))
  expect_match(single$htmt_status$reason[[1L]], "one indicator (S)", fixed = TRUE)
  expect_identical(nrow(single$discriminant), 0L)
  expect_false(single$htmt_applicable)
  log <- single$decision_log
  expect_identical(log$severity[log$metric %in% c("HTMT2", "HTMT")], c("info", "info"))
  expect_false(any(log$severity == "concern"))
  local_reproducible_output(width = 80)
  printed <- capture.output(print(single))
  expect_match(printed, "HTMT-family values are not defined for this model", all = FALSE)
  expect_match(capture.output(print(summary(single))), "HTMT-family values not defined",
               fixed = TRUE, all = FALSE)

  one <- nomo_validity(nomo_cfa("A =~ a1 + a2 + a3 + a4", data = nomo_demo_continuous))
  expect_identical(one$decision_log$severity[one$decision_log$metric %in% c("HTMT2", "HTMT")],
                   c("info", "info"))
  expect_match(one$htmt_status$reason[[1L]], "this model has one", fixed = TRUE)

  # With two other constructs, HTMT is computed for their pair alone.
  three <- nomo_validity(lavaan::cfa("A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3\nS =~ b4",
                                     data = nomo_demo_continuous))
  expect_true(all(three$htmt_status$available))
  expect_identical(nrow(three$htmt2), 1L)
  entry <- three$decision_log[three$decision_log$metric == "htmt_single_indicator", ]
  expect_identical(entry$severity, "info")
  expect_identical(entry$object, "S")
  expect_identical(nrow(summary(three)$discriminant), 3L)
  expect_true(all(summary(three)$convergent$block == "overall"))
})


test_that("a theta-parameterized ordinal fit says that AVE depends on it (#145)", {
  skip_on_cran()
  model <- "A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3 + b4 + b5"
  delta <- lavaan::cfa(model, data = nomo_demo_ordinal, ordered = TRUE)
  theta <- lavaan::cfa(model, data = nomo_demo_ordinal, ordered = TRUE,
                       parameterization = "theta")
  expect_false("parameterization" %in% nomo_validity(delta, htmt = "none")$decision_log$metric)
  out <- nomo_validity(theta, htmt = "none")
  entry <- out$decision_log[out$decision_log$metric == "parameterization", ]
  expect_identical(entry$severity, "review")
  # The mean squared standardized loading is the delta fit's AVE.
  delta_ave <- nomo_validity(delta, htmt = "none")$ave$estimate
  expect_match(entry$observation,
               sprintf("is %s for A, %s for B.",
                       nomologR:::nomo_present_stat(delta_ave[[1L]], "reliability", reference = .5),
                       nomologR:::nomo_present_stat(delta_ave[[2L]], "reliability", reference = .5)),
               fixed = TRUE)
})


test_that("validity errors and guidance name what to fix (#145)", {
  structural <- lavaan::sem("A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3\nB ~ A",
                            data = nomo_demo_continuous)
  expect_error(nomo_validity(structural), "Measurement evidence is computed from CFA", fixed = TRUE)
  expect_error(nomologR:::nomo_measurement_fit(structural, arg = "model"),
               "`model` contains latent structural regressions", fixed = TRUE)
  guidance <- nomo_defaults()
  guidance$auto_delete <- TRUE
  expect_error(nomo_validity(structural, guidance = guidance), "guidance$auto_delete",
               fixed = TRUE)
})


test_that("validity shows constructs in model order and references by their formatter (#145)", {
  cfa <- nomo_cfa("visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9",
                  data = lavaan::HolzingerSwineford1939)
  val <- nomo_validity(cfa)
  expect_identical(summary(val)$convergent$construct, c("visual", "textual", "speed"))
  log <- val$decision_log
  expect_identical(unique(log$reference[log$metric == "AVE"]), "configured review reference = .50")
  expect_identical(unique(log$reference[log$metric == "HTMT2"]),
                   "configured review reference = 0.85")
  # HTMT pairs are named in model order in the log, as the latent correlations are.
  expect_setequal(log$object[log$metric == "HTMT2"],
                  c("visual vs textual", "visual vs speed", "textual vs speed"))
})


test_that("validity plots keep a legend whenever a point is flagged (#145)", {
  skip_on_cran()
  cfa <- nomo_cfa(nomo_model(list(A = paste0("a", 1:5), B = paste0("b", 1:5))),
                  data = nomo_demo_continuous)
  val <- nomo_validity(cfa)
  # Both AVEs are flagged for review: the legend stays and explains the shape.
  p <- plot(val, type = "ave")
  expect_identical(ggplot2::get_guide_data(p, "shape")$.label, "Review")
  expect_match(p$labels$subtitle, "review reference (.50)", fixed = TRUE)
  expect_identical(p$scales$get_scales("x")$labels(c(0, .5, 1)), c("0", ".50", "1.00"))
  # Nothing flagged: no legend.
  val$ave$attention[] <- "info"
  expect_null(ggplot2::get_guide_data(plot(val, type = "ave"), "shape"))

  redundant <- nomo_validity(validity_redundant_fit())
  p <- plot(redundant, type = "discriminant")
  expect_identical(ggplot2::get_guide_data(p, "shape")$.label, "Review")
  expect_identical(levels(p$data$pair), "P vs. Q")
  expect_match(p$labels$subtitle, "(0.85)", fixed = TRUE)
})


test_that("the summary shows the Fornell-Larcker pairs when they were requested (#145)", {
  local_reproducible_output(width = 80)
  out <- nomo_validity(validity_redundant_fit(), fornell_larcker = TRUE)
  printed <- capture.output(print(summary(out)))
  expect_true("Fornell-Larcker comparison (legacy, supporting only)" %in% printed)
  expect_match(printed, "^  P +Q +\\.9[0-9] +\\.8[0-9] +Review$", all = FALSE)
  expect_match(printed, "Root AVE -- Square root of AVE", fixed = TRUE, all = FALSE)
  expect_true(all(nchar(printed) <= 80L))
})


test_that("each flagged construct and pair gets one sentence in print (#145)", {
  local_reproducible_output(width = 80)
  redundant <- nomo_validity(validity_redundant_fit())
  printed <- capture.output(print(redundant))
  expect_match(printed, "^  - P vs. Q \\(Review\\): HTMT2 0\\.9[0-9] is above the review reference 0\\.85; latent r",
               all = FALSE)

  cfa <- nomo_cfa(nomo_model(list(A = paste0("a", 1:5), B = paste0("b", 1:5))),
                  data = nomo_demo_continuous)
  val <- nomo_validity(cfa)
  # An AVE outside 0 to 1, and one that is not admissible at all.
  val$ave$estimate <- c(NA, 1.2)
  val$ave$attention <- c("concern", "concern")
  # A latent correlation beyond 1, and one flagged without an interval.
  odd <- val
  odd$latent_correlations$correlation <- 1.02
  odd$latent_correlations$attention <- "concern"
  printed <- gsub("\\s+", " ", paste(capture.output(print(odd)), collapse = " "))
  expect_match(printed, "A (Concern): The AVE is not admissible.", fixed = TRUE)
  expect_match(printed, "B (Concern): AVE 1.20 is outside 0 to 1; 1 of 5", fixed = TRUE)
  expect_match(printed, "A vs. B (Concern): Latent r 1.02 is beyond 1.", fixed = TRUE)

  # A latent correlation sets the flag only where no HTMT value exists.
  no_interval <- val
  no_interval$htmt2 <- tibble::tibble()
  no_interval$htmt <- tibble::tibble()
  no_interval$latent_correlations$correlation <- .90
  no_interval$latent_correlations$ci_lower <- NA_real_
  no_interval$latent_correlations$ci_upper <- NA_real_
  no_interval$latent_correlations$attention <- "review"
  printed <- gsub("\\s+", " ", paste(capture.output(print(no_interval)), collapse = " "))
  expect_match(printed, "A vs. B (Review): Latent r .90 exceeds .85.", fixed = TRUE)

  # Several levels are counted as levels.
  levels <- val
  levels$nlevels <- 2L
  expect_match(capture.output(print(levels)),
               "^Cases: [0-9]+( of [0-9]+ used)? \\| Constructs: 2 \\| Levels: 2", all = FALSE)
})


# Two factors whose population correlation is .80, with n = 120: HTMT2 (0.84)
# is within the .85 reference, while the latent correlation's interval reaches
# .93 (#145).
validity_moderate_fit <- function() {
  set.seed(2)
  n <- 120
  f1 <- rnorm(n)
  f2 <- .80 * f1 + sqrt(1 - .80^2) * rnorm(n)
  dat <- data.frame(
    p1 = .8 * f1 + rnorm(n, sd = .6), p2 = .8 * f1 + rnorm(n, sd = .6),
    p3 = .8 * f1 + rnorm(n, sd = .6), q1 = .8 * f2 + rnorm(n, sd = .6),
    q2 = .8 * f2 + rnorm(n, sd = .6), q3 = .8 * f2 + rnorm(n, sd = .6)
  )
  lavaan::cfa("P =~ p1 + p2 + p3\nQ =~ q1 + q2 + q3", data = dat)
}


test_that("a latent correlation sets a pair's flag only where no HTMT value exists (#145)", {
  skip_on_cran()
  fit <- validity_moderate_fit()
  val <- nomo_validity(fit)
  tab <- nomo_table(val, "discriminant")
  expect_lt(tab$HTMT2, .85)
  expect_gt(tab$latent_r_ci_upper, .85)
  # The latent correlation keeps its own reading, but HTMT2 sets the pair's
  # flag, as the fix plan has it, and every output agrees.
  expect_identical(val$latent_correlations$attention, "review")
  expect_identical(tab$signal, "info")
  entry <- val$decision_log[val$decision_log$metric == "latent_correlation", ]
  expect_identical(entry$severity, "info")
  expect_match(entry$observation,
               "HTMT2 (0.84) is within the reference, and the HTMT-family value sets this pair's flag.",
               fixed = TRUE)
  expect_match(entry$recommendation, "the pair's flag follows the HTMT-family value", fixed = TRUE)

  local_reproducible_output(width = 80)
  printed <- capture.output(print(val))
  expect_true(any(grepl("Separation flags: none (1 pair)", printed, fixed = TRUE)))
  expect_false("Flagged" %in% printed)
  summarized <- capture.output(print(summary(val)))
  expect_false("Flagged" %in% summarized)
  expect_match(
    gsub("\\s+", " ", paste(summarized, collapse = " ")),
    "P vs. Q is not flagged: its HTMT-family value is within the reference, although its latent correlation could exceed it.",
    fixed = TRUE
  )
  expect_true(all(nchar(summarized) <= 80L))
  p <- plot(val, type = "discriminant")
  expect_identical(as.character(p$data$flag), "none")
  expect_null(ggplot2::get_guide_data(p, "shape"))

  # Several pairs share one sentence.
  s <- summary(val)
  s$latent_beside <- c("P vs. Q", "P vs. R")
  expect_match(
    gsub("\\s+", " ", paste(capture.output(print(s)), collapse = " ")),
    "P vs. Q, P vs. R are not flagged: their HTMT-family values are within the reference, although their latent correlations could exceed it.",
    fixed = TRUE
  )

  # Without HTMT, the latent correlation sets the flag, and the plot draws it
  # with its interval rather than stopping.
  none <- nomo_validity(fit, htmt = "none")
  expect_identical(nomo_table(none, "discriminant")$signal, "review")
  entry <- none$decision_log[none$decision_log$metric == "latent_correlation", ]
  expect_identical(entry$severity, "review")
  expect_length(summary(none)$latent_beside, 0L)
  p <- plot(none, type = "discriminant")
  expect_identical(as.character(p$data$flag), "review")
  expect_identical(ggplot2::get_guide_data(p, "shape")$.label, "Review")
  expect_identical(p$labels$title, "Construct separation: latent r")
  expect_identical(p$labels$x, "Latent r")
  subtitle <- gsub("\\s+", " ", p$labels$subtitle)
  expect_match(subtitle, "review reference (.85). Bars = 95% confidence interval of latent r",
               fixed = TRUE)
  expect_equal(nrow(p$layers[[2L]]$data), 1L)
  expect_identical(p$scales$get_scales("x")$labels(c(0, .5, 1)), c("0", ".50", "1.00"))

  # Beside HTMT2 above the reference, the latent correlation agrees and is
  # recorded as information.
  redundant <- nomo_validity(validity_redundant_fit())
  entry <- redundant$decision_log[redundant$decision_log$metric == "latent_correlation", ]
  expect_identical(entry$severity, "info")
  expect_match(entry$observation, "is above the reference as well", fixed = TRUE)
  expect_identical(nomo_table(redundant, "discriminant")$signal, "review")
})


test_that("a pair's flag follows HTMT, then the latent correlation, and a latent r beyond 1 is a concern (#145)", {
  flag <- nomologR:::nomo_validity_separation_flag
  expect_identical(
    flag(c(.90, NA, NA, .50, NA, .50), c(NA, .90, NA, NA, NA, .40),
         c("info", "info", "review", "concern", "unavailable", "review"), .85),
    c("review", "review", "review", "concern", "unavailable", "info")
  )

  cfa <- nomo_cfa(nomo_model(list(A = paste0("a", 1:5), B = paste0("b", 1:5))),
                  data = nomo_demo_continuous)
  odd <- nomo_validity(cfa)
  odd$latent_correlations$correlation <- 1.02
  odd$latent_correlations$attention <- "concern"
  expect_identical(nomo_table(odd, "discriminant")$signal, "concern")
  expect_identical(as.character(plot(odd, type = "discriminant")$data$flag), "concern")
})


test_that("the discriminant plot mixes HTMT and latent r, reads both signs, and names what it leaves out (#145)", {
  fit <- lavaan::cfa("A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3\nS =~ b5",
                     data = nomo_demo_continuous)
  val <- nomo_validity(fit)
  p <- plot(val, type = "discriminant")
  expect_identical(p$labels$title, "Construct separation: HTMT2 and latent r")
  expect_identical(p$labels$x, "HTMT2 or latent r")
  expect_identical(levels(p$data$pair),
                   rev(c("A vs. B", "A vs. S (latent r)", "B vs. S (latent r)")))
  expect_identical(
    as.character(p$data$flag),
    as.character(nomologR:::nomo_plot_status(nomo_table(val, "discriminant")$signal))
  )
  expect_match(p$labels$subtitle, "review reference (0.85)", fixed = TRUE)
  expect_identical(p$layers[[1L]]$data$xintercept, .85)

  # A negative latent correlation is read by its size, on both sides.
  negative <- val
  first <- negative$latent_correlations$construct_2 == "S"
  negative$latent_correlations$correlation[first] <- -negative$latent_correlations$correlation[first]
  bounds <- negative$latent_correlations[first, c("ci_lower", "ci_upper")]
  negative$latent_correlations$ci_lower[first] <- -bounds$ci_upper
  negative$latent_correlations$ci_upper[first] <- -bounds$ci_lower
  expect_identical(plot(negative, type = "discriminant")$layers[[1L]]$data$xintercept,
                   c(-.85, .85))

  # A pair with no value at all is named in the caption.
  gap <- val
  gap$latent_correlations$correlation[gap$latent_correlations$construct_1 == "B"] <- NA_real_
  caption <- gsub("\\s+", " ", plot(gap, type = "discriminant")$labels$caption)
  expect_match(caption, "Not drawn: B vs. S, with no value computed.", fixed = TRUE)

  # Nothing to draw, or no pairs at all, stops with a reason.
  none <- nomo_validity(fit, htmt = "none")
  none$latent_correlations$correlation <- NA_real_
  expect_error(plot(none, type = "discriminant"),
               "No HTMT-family value or latent correlation is available to plot", fixed = TRUE)
  one <- nomo_validity(lavaan::cfa("A =~ a1 + a2 + a3 + a4", data = nomo_demo_continuous))
  expect_error(plot(one, type = "discriminant"), "No construct pairs are available to plot",
               fixed = TRUE)
})


test_that("a flagged loading's log row states it beside its reference (#144, #145)", {
  cfa <- nomo_cfa(nomo_model(list(A = paste0("a", 1:5), B = paste0("b", 1:5))),
                  data = nomo_demo_continuous)
  val <- nomo_validity(cfa)
  entry <- val$decision_log[val$decision_log$metric == "standardized_loading", ]
  expect_identical(entry$object, "b5")
  expect_identical(
    entry$observation,
    paste("Standardized loading 0.34 is below the review reference 0.50 in absolute value;",
          "inspect item content, precision, and model specification.")
  )

  original <- nomologR:::nomo_validity_standardized_loadings
  testthat::local_mocked_bindings(
    nomo_validity_standardized_loadings = function(...) {
      z <- original(...)
      odd <- match(c("a1", "a2", "a3"), z$item)
      z$loading[odd] <- c(1.04, NA, -.4996)
      z$attention[odd] <- c("STRONG REVIEW", "REVIEW", "REVIEW")
      z$explanation[odd[[2L]]] <- "A finite standardized loading was not available."
      # A flagged loading below 1 keeps the CFA's explanation (usefulness-02),
      # here the one the CFA gives a loading of -0.4996.
      z$explanation[odd[[3L]]] <- nomologR:::nomo_cfa_loadings(
        data.frame(lhs = "A", op = "=~", rhs = "a3", est.std = -.4996), nomo_defaults()
      )$explanation
      z
    },
    .package = "nomologR"
  )
  odd <- nomo_validity(cfa, htmt = "none")
  log <- odd$decision_log[odd$decision_log$metric == "standardized_loading", ]
  expect_identical(log$severity[log$object == "a1"], "concern")
  expect_match(log$observation[log$object == "a1"],
               "Standardized loading 1.04 exceeds 1 in absolute value", fixed = TRUE)
  expect_identical(log$observation[log$object == "a2"],
                   "A finite standardized loading was not available.")
  # A negative loading is compared by its size, with the decimals that tell it
  # from the reference.
  expect_match(log$observation[log$object == "a3"],
               "Standardized loading -0.4996 is below the review reference 0.50", fixed = TRUE)
})


test_that("a correlation the model fixes is not shown as separation evidence (#145)", {
  skip_on_cran()
  local_reproducible_output(width = 80)
  squash <- function(x) gsub("\\s+", " ", paste(x, collapse = " "))
  shown <- function(x) squash(capture.output(print(x)))
  pair_names <- function(tab) paste(tab$construct_1, tab$construct_2)

  # A bifactor model fixes all six factor correlations at 0, and its
  # cross-loaded indicators leave no HTMT: nothing is left to evaluate.
  dat <- withr::with_seed(2026, {
    n <- 500
    g <- rnorm(n)
    s <- matrix(rnorm(n * 3), n, 3)
    as.data.frame(sapply(1:9, function(i) {
      .6 * g + .45 * s[, ceiling(i / 3)] + rnorm(n, sd = .65)
    }))
  })
  names(dat) <- paste0("x", 1:9)
  factors <- list(A = c("x1", "x2", "x3"), B = c("x4", "x5", "x6"), C = c("x7", "x8", "x9"))
  bifactor <- nomo_validity(nomo_cfa(nomo_model(factors, structure = "bifactor"), data = dat,
                                     modification_indices = FALSE))
  # The stored table lists each correlation at its fixed value, as the CFA's does.
  expect_identical(nrow(bifactor$latent_correlations), 6L)
  expect_true(all(bifactor$latent_correlations$correlation == 0))

  pairs <- nomo_table(bifactor, "discriminant")
  expect_identical(nrow(pairs), 0L)
  expect_identical(names(pairs), c(
    "construct_1", "construct_2", "block", "latent_r", "latent_r_ci_lower",
    "latent_r_ci_upper", "HTMT2", "HTMT", "signal"
  ))
  expect_identical(summary(bifactor)$discriminant, pairs)

  printed <- capture.output(print(bifactor))
  expect_true(
    "Separation flags: not evaluated (the model fixes every factor correlation)" %in% printed
  )
  expect_false(grepl("carry the construct-separation evidence", squash(printed), fixed = TRUE))
  expect_match(
    squash(printed),
    paste("HTMT-family values could not be computed (see x$htmt_status), and the model",
          "fixes every factor correlation, so there is no construct-separation evidence",
          "to show."),
    fixed = TRUE
  )
  summarized <- shown(summary(bifactor))
  expect_match(
    summarized,
    paste("Every factor correlation is fixed at 0 by the model, so not estimated: G with A,",
          "G with B, G with C, A with B, A with C, and B with C."),
    fixed = TRUE
  )
  expect_false(grepl("[.00, .00]", summarized, fixed = TRUE))
  expect_false(grepl("Construct 1", summarized, fixed = TRUE))
  expect_false(grepl("No pairwise construct-separation summary", summarized, fixed = TRUE))
  expect_error(
    nomo_apa_table(bifactor),
    paste("No factor correlation is estimated in this model: the model fixes each one, and",
          "no heterotrait-monotrait ratio was computed, so there are no construct pairs",
          "to table."),
    fixed = TRUE
  )
  expect_error(plot(bifactor, type = "discriminant"),
               "No construct pairs are available to plot", fixed = TRUE)

  # The decision log records each as the constraint it is, never as evidence
  # about the pair and never as a flag.
  logged <- bifactor$decision_log[bifactor$decision_log$metric == "latent_correlation", ]
  expect_identical(nrow(logged), 6L)
  expect_true(all(logged$severity == "info"))
  expect_true(all(logged$observation == paste(
    "The model fixes this latent correlation at 0, so it is not an estimate and is no",
    "evidence that the two constructs are separate."
  )))
  expect_true(all(startsWith(logged$recommendation, "Report it as a constraint of the model.")))

  # A saved object without its fit has no parameter table to read, so nothing
  # is taken to be fixed.
  unfitted <- bifactor
  unfitted$fit <- NULL
  expect_identical(nrow(nomologR:::nomo_validity_fixed_pairs(unfitted)), 0L)
  expect_identical(nrow(nomo_table(unfitted, "discriminant")), 6L)

  # One pair fixed among estimated ones. HTMT comes from the data, so the pair
  # keeps its row and its ratios, and only its latent correlation is left out.
  hs <- lavaan::HolzingerSwineford1939
  three <- "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9"
  one_cfa <- nomo_cfa(paste(three, "visual ~~ 0*textual", sep = "\n"), hs,
                      modification_indices = FALSE)
  one <- nomo_validity(one_cfa)
  pairs <- nomo_table(one, "discriminant")
  expect_identical(pair_names(pairs), c("visual textual", "visual speed", "textual speed"))
  expect_identical(is.finite(pairs$latent_r), c(FALSE, TRUE, TRUE))
  expect_identical(is.finite(pairs$latent_r_ci_lower), c(FALSE, TRUE, TRUE))
  expect_identical(is.finite(pairs$latent_r_ci_upper), c(FALSE, TRUE, TRUE))
  expect_true(all(is.finite(pairs$HTMT2)))
  expect_identical(pairs$signal, c("info", "info", "info"))
  expect_true("Separation flags: none (3 pairs)" %in% capture.output(print(one)))
  expect_match(shown(summary(one)),
               "Fixed at 0 by the model, so not estimated: visual with textual.", fixed = TRUE)
  apa <- nomo_apa_table(one)
  expect_identical(apa$body[["*r* [95% CI]"]][[1L]], "\u2014")
  expect_match(
    squash(apa$notes$general),
    paste("Correlations the model fixes are not shown: visual with textual. \u2014 = fixed",
          "by the model or not computed."),
    fixed = TRUE
  )

  # Without HTMT the fixed pair has nothing to show, and the pair count, the
  # plot, and the APA table follow.
  no_htmt <- nomo_validity(one_cfa, htmt = "none")
  pairs <- nomo_table(no_htmt, "discriminant")
  expect_identical(pair_names(pairs), c("visual speed", "textual speed"))
  printed <- capture.output(print(no_htmt))
  expect_true("Separation flags: none (2 pairs)" %in% printed)
  expect_match(squash(printed),
               "so the latent correlations carry the construct-separation evidence.",
               fixed = TRUE)
  expect_identical(nrow(plot(no_htmt, type = "discriminant")$data), 2L)
  apa <- nomo_apa_table(no_htmt)
  expect_identical(apa$body$Construct, c("visual with speed", "textual with speed"))
  expect_match(squash(apa$notes$general),
               "Correlations the model fixes are not shown: visual with textual.", fixed = TRUE)
  expect_false(grepl("\u2014 =", squash(apa$notes$general), fixed = TRUE))
  fixed_row <- no_htmt$decision_log[no_htmt$decision_log$object == "visual vs textual", ]
  expect_identical(fixed_row$metric, "latent_correlation")
  expect_identical(fixed_row$severity, "info")

  # A value fixed away from 0 is a constraint too.
  fixed_high <- nomo_validity(
    nomo_cfa(paste(three, "visual ~~ 0.3*textual", sep = "\n"), hs,
             modification_indices = FALSE),
    htmt = "none"
  )
  expect_identical(pair_names(nomo_table(fixed_high, "discriminant")),
                   c("visual speed", "textual speed"))
  expect_match(shown(summary(fixed_high)),
               "Fixed by the model, so not estimated: visual with textual.", fixed = TRUE)
  fixed_row <- fixed_high$decision_log[fixed_high$decision_log$object == "visual vs textual", ]
  expect_identical(fixed_row$severity, "info")
  expect_match(fixed_row$observation, "The model fixes this latent correlation, so it is not",
               fixed = TRUE)

  # An ordinary correlated-factor model fixes nothing and reads as before.
  ordinary <- nomo_validity(nomo_cfa(three, hs, modification_indices = FALSE))
  expect_identical(nrow(nomologR:::nomo_validity_fixed_pairs(ordinary)), 0L)
  pairs <- nomo_table(ordinary, "discriminant")
  expect_equal(pairs$latent_r, ordinary$latent_correlations$correlation)
  expect_true(all(is.finite(pairs$latent_r_ci_lower)))
  expect_true("Separation flags: none (3 pairs)" %in% capture.output(print(ordinary)))
  expect_false(grepl("by the model", shown(summary(ordinary)), fixed = TRUE))
  expect_false(grepl("the model fixes", squash(nomo_apa_table(ordinary)$notes$general),
                     fixed = TRUE))
})


test_that("a correlation fixed in some groups or levels is left out only there (#145)", {
  skip_on_cran()
  local_reproducible_output(width = 80)
  squash <- function(x) gsub("\\s+", " ", paste(x, collapse = " "))
  shown <- function(x) squash(capture.output(print(x)))
  log_row <- function(x, object) {
    x$decision_log[x$decision_log$metric == "latent_correlation" &
                     x$decision_log$object == object, ]
  }
  three <- "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9"
  fit_groups <- function(constraint) {
    lavaan::cfa(paste(three, constraint, sep = "\n"), lavaan::HolzingerSwineford1939,
                group = "school", std.lv = TRUE)
  }

  # Fixed at 0 in Grant-White and estimated in Pasteur: the Pasteur value is
  # an estimate, shown and read against the reference as before.
  partial <- nomo_validity(fit_groups("visual ~~ c(NA, 0)*textual"), htmt = "none")
  stored <- partial$latent_correlations
  pasteur <- stored$construct_1 == "visual" & stored$construct_2 == "textual" &
    stored$block == "Pasteur"
  expect_true(stored$correlation[pasteur] > .3)
  pairs <- nomo_table(partial, "discriminant")
  expect_identical(nrow(pairs), 5L)
  kept <- pairs[pairs$construct_1 == "visual" & pairs$construct_2 == "textual", ]
  expect_identical(kept$block, "Pasteur")
  expect_equal(kept$latent_r, stored$correlation[pasteur])
  expect_equal(kept$latent_r_ci_lower, stored$ci_lower[pasteur])
  expect_true("Separation flags: none (3 pairs in 2 groups)" %in%
                capture.output(print(partial)))
  expect_match(shown(summary(partial)),
               "Fixed at 0 by the model, so not estimated: visual with textual (Grant-White).",
               fixed = TRUE)
  apa <- nomo_apa_table(partial)
  expect_identical(apa$body$Group[apa$body$Construct == "visual with textual"], "Pasteur")
  expect_match(squash(apa$notes$general),
               "Correlations the model fixes are not shown: visual with textual (Grant-White).",
               fixed = TRUE)
  estimated <- log_row(partial, "visual vs textual (Pasteur)")
  expect_match(estimated$observation, "^The latent correlation \\(r = \\.48, 95% CI")
  expect_false(startsWith(estimated$recommendation, "Report it as a constraint"))
  constraint <- log_row(partial, "visual vs textual (Grant-White)")
  expect_identical(constraint$severity, "info")
  expect_match(constraint$observation, "The model fixes this latent correlation at 0",
               fixed = TRUE)

  # Fixed in every group, the pair is named once, without a group.
  both <- nomo_validity(fit_groups("visual ~~ 0*textual"), htmt = "none")
  expect_identical(nrow(nomo_table(both, "discriminant")), 4L)
  expect_true("Separation flags: none (2 pairs in 2 groups)" %in%
                capture.output(print(both)))
  expect_match(shown(summary(both)),
               "Fixed at 0 by the model, so not estimated: visual with textual.", fixed = TRUE)
  expect_identical(nomologR:::nomo_validity_fixed_pairs(both)$label, "visual with textual")

  # The factors of the two levels share their names. Each row's block names
  # its level, as the AVE table's blocks do, so the within and between
  # correlations are told apart (#145); the row the model fixes is named with
  # its level.
  levels <- nomo_validity(lavaan::cfa(
    paste(
      "level: 1", "f =~ y1 + y2 + y3", "g =~ y4 + y5 + y6", "f ~~ 0*g",
      "level: 2", "f =~ y1 + y2 + y3", "g =~ y4 + y5 + y6",
      sep = "\n"
    ),
    data = lavaan::Demo.twolevel, cluster = "cluster", std.lv = TRUE
  ), htmt = "none")
  stored <- levels$latent_correlations
  expect_identical(stored$correlation[[1L]], 0)
  expect_identical(stored$block, c("within", "cluster"))
  expect_setequal(stored$block, levels$ave$block)
  pairs <- nomo_table(levels, "discriminant")
  expect_identical(nrow(pairs), 1L)
  expect_equal(pairs$latent_r, stored$correlation[[2L]])
  expect_identical(pairs$block, "cluster")
  expect_match(shown(summary(levels)),
               "Fixed at 0 by the model, so not estimated: f with g (within).", fixed = TRUE)
  logged <- levels$decision_log[levels$decision_log$metric == "latent_correlation", ]
  expect_identical(startsWith(logged$observation, "The model fixes this latent correlation"),
                   c(TRUE, FALSE))
  expect_identical(logged$object, c("f vs g (within)", "f vs g (cluster)"))

  # With both groups and levels, lavaan stores each group's label rather than
  # its number; the block was NA and the fixed pair read "(NA, within)" (#145).
  # The block names the group and the level, as the AVE table's does.
  # The grouping column has a name of its own, since lavaan warns when a
  # factor's name is also a column's. Half the clusters per group leave some
  # cluster-level variances negative; that warning alone is muffled, since the
  # labels are what is tested here.
  twolevel <- lavaan::Demo.twolevel
  twolevel$half <- ifelse(twolevel$cluster %% 2 == 0, "even", "odd")
  block <- function(label, fixed) {
    c(paste("group:", label), "level: 1", "f =~ y1 + y2 + y3", "g =~ y4 + y5 + y6",
      if (fixed) "f ~~ 0*g", "level: 2", "f =~ y1 + y2 + y3", "g =~ y4 + y5 + y6")
  }
  negative_variances <- function(w) {
    if (grepl("variances are negative", conditionMessage(w), fixed = TRUE)) {
      invokeRestart("muffleWarning")
    }
  }
  grouped <- withCallingHandlers(nomo_validity(lavaan::cfa(
    paste(c(block("even", TRUE), block("odd", FALSE)), collapse = "\n"),
    data = twolevel, cluster = "cluster", group = "half", std.lv = TRUE
  ), htmt = "none"), warning = negative_variances)
  stored <- grouped$latent_correlations
  expect_false(anyNA(stored$block))
  expect_identical(stored$block, c("even:within", "even:cluster", "odd:within", "odd:cluster"))
  expect_setequal(stored$block, grouped$ave$block)
  pairs <- nomo_table(grouped, "discriminant")
  expect_setequal(pairs$block, c("even:cluster", "odd:within", "odd:cluster"))
  expect_match(shown(summary(grouped)),
               "Fixed at 0 by the model, so not estimated: f with g (even, within).", fixed = TRUE)
  expect_false(grepl("NA,", shown(summary(grouped)), fixed = TRUE))
  expect_identical(nomologR:::nomo_lavaan_group_label(c(2, 1), c("a", "b")), c("b", "a"))
})


# Items never answered by the same person, and infinite ratios (#207) -----------

test_that("two items that no case has both of leave their pair of constructs without HTMT (#207)", {
  skip_on_cran()
  # The fault: lavaan gives their correlation as 0, and HTMT2 is then 0 too.
  r <- suppressWarnings(lavaan::lavCor(apart_data(), missing = "fiml"))
  expect_identical(r[["a1", "b1"]], 0)
  direct <- function(missing, htmt2) {
    suppressWarnings(semTools::htmt(apart_model, data = apart_data(), missing = missing,
                                    htmt2 = htmt2))
  }
  expect_identical(direct("fiml", TRUE)[["A", "B"]], 0)

  # A pairwise CFA uses the 0 too, and its latent correlation is no safe guide.
  pairwise_note <- paste(
    "The CFA used pairwise deletion, in which lavaan takes an unknown correlation as 0 as",
    "well, so the latent correlation can be off. For continuous items, fit the CFA with",
    "`missing = \"fiml\"` instead."
  )
  expect_identical(
    lavaan::lavInspect(apart_fit(missing = "pairwise")$fit, "sampstat")$cov[["a1", "b1"]], 0
  )
  for (missing in c("fiml", "pairwise")) {
    val <- apart_validity(apart_fit(missing = missing))
    for (method in c("HTMT2", "HTMT")) {
      field <- tolower(method)
      tab <- val[[field]]
      given <- val[[paste0(field, "_matrix")]]
      # Each other pair has the value its own items give, both triangles.
      expected <- direct(missing, method == "HTMT2")
      expected[cbind(c("A", "B"), c("B", "A"))] <- NA
      if (missing == "fiml") {
        for (first in c("A", "B")) {
          expected[first, "C"] <- expected["C", first] <-
            own_htmt(c(first, "C"), apart_data(), missing, method == "HTMT2")
        }
      }
      expect_identical(class(given), class(expected))
      expect_identical(dimnames(given), dimnames(expected))
      expect_equal(unclass(given), unclass(expected), tolerance = 1e-12)
      expect_identical(tab$estimate[tab$construct_1 == "B"], NA_real_)
      rows <- val$discriminant[val$discriminant$method == method, ]
      expect_identical(rows$estimate, tab$estimate)
      expect_identical(rows$attention, c("review", "info", "info"))
      expect_identical(rows$interpretation[[1L]], paste0(
        "No ", method, " value is given, because items a1 and b1 were never answered by the ",
        "same person, so their correlation is unknown. ", method, " needs every correlation ",
        "between the two constructs' items and within each construct. Read the latent ",
        "correlation instead, where the model estimates one.",
        if (missing == "pairwise") paste0(" ", pairwise_note)
      ))
    }
    expect_true(all(val$htmt_status$available))
    # The pairwise count is the smallest behind a value that is given, not 0.
    expect_identical(val$htmt_status$n, rep(if (missing == "fiml") 400L else 200L, 2L))
  }
  expect_match(val$decision_log$observation[val$decision_log$metric == "htmt_missing_data"],
               "for any pair of indicators behind a value that is given", fixed = TRUE)

  # One row of the log for the pair, and its latent correlation as evidence.
  log <- val$decision_log[val$decision_log$object == "A vs B", ]
  expect_identical(log$metric, c("latent_correlation", "htmt_no_joint_cases"))
  expect_identical(log$severity, c("info", "review"))
  expect_identical(log$value[[2L]], 1)
  expect_identical(log$observation[[2L]], paste(
    "No HTMT2 or HTMT value is given for this pair, because items a1 and b1 were never",
    "answered by the same person, so their correlation is unknown.", pairwise_note,
    "The ratio of every other pair of constructs was computed from the items of its own two",
    "constructs, which no unknown correlation affects."
  ))
  expect_match(log$rationale[[2L]], "no case has both of, exactly 0.", fixed = TRUE)
  expect_match(gsub("\\s+", " ", paste(capture.output(print(val)), collapse = " ")),
               paste("The flag rests on the latent correlation.", pairwise_note), fixed = TRUE)
  expect_match(log$recommendation[[2L]], "Report that this pair has no HTMT-family value",
               fixed = TRUE)
  expect_match(gsub("\\s+", " ", paste(nomo_apa_table(val)$notes$general, collapse = " ")), paste(
    "The confirmatory factor analysis used pairwise deletion, which takes such a correlation as",
    "0, so *r* for A with B can be off."
  ), fixed = TRUE)

  # The table's flag is the latent correlation's.
  tab <- nomo_table(val, "discriminant")
  expect_identical(is.na(tab$HTMT2), c(TRUE, FALSE, FALSE))
  expect_identical(is.na(tab$HTMT), c(TRUE, FALSE, FALSE))
  expect_identical(tab$signal, rep("info", 3L))
  expect_identical(
    nomo_table(apart_validity(apart_fit(), guidance = list(htmt_reference = .6)),
               "discriminant")$signal,
    c("review", "info", "info")
  )
})


test_that("print, summary, the APA table, and the plot say why a pair has no ratio (#207)", {
  skip_on_cran()
  local_reproducible_output(width = 80)
  val <- apart_validity(apart_fit())
  note <- paste(
    "No HTMT2 or HTMT value is given for A vs. B, because items a1 and b1 were never answered",
    "by the same person, so their correlation is unknown. The flag rests on the latent",
    "correlation."
  )
  printed <- gsub("\\s+", " ", paste(capture.output(print(val)), collapse = " "))
  expect_match(printed, note, fixed = TRUE)
  expect_match(printed, "Separation flags: none (3 pairs)", fixed = TRUE)
  summarized <- capture.output(print(summary(val)))
  expect_match(gsub("\\s+", " ", paste(summarized, collapse = " ")), note, fixed = TRUE)
  expect_match(summarized, "^  A +B +\\.[0-9]+ +\\[.*\\] +-- +--$", all = FALSE)
  expect_false("HTMT-family values not computed" %in% summarized)
  # The pair has no flag in the table, so it is not listed as flagged either.
  expect_false("Flagged" %in% summarized)
  expect_identical(
    val$decision_log$severity[val$decision_log$metric == "htmt_no_joint_cases"], "review"
  )

  apa <- nomo_apa_table(val)
  expect_identical(apa$body$HTMT2[[1L]], "\u2014")
  notes <- gsub("\\s+", " ", paste(apa$notes$general, collapse = " "))
  expect_match(notes, paste(
    "No ratio is given for A with B, because it would need the correlation of indicators",
    "that no case has both of."
  ), fixed = TRUE)
  expect_match(notes, "\u2014 = not computed.", fixed = TRUE)

  p <- plot(val, type = "discriminant")
  expect_identical(levels(p$data$pair), rev(c("A vs. B (latent r)", "A vs. C", "B vs. C")))
  # The axis too, from the bottom, although only the first pair has an interval.
  expect_identical(
    ggplot2::ggplot_build(p)$layout$panel_params[[1L]]$y$get_labels(), levels(p$data$pair)
  )
  expect_match(gsub("\\s+", " ", p$labels$caption), paste(
    "A vs. B has no HTMT2 or HTMT: some of its items were never answered by the same person."
  ), fixed = TRUE)

  # A result saved before this was checked prints as it did.
  val$htmt_apart <- NULL
  expect_no_match(capture.output(print(val)), "never answered", fixed = TRUE)
})


test_that("two items of one construct never answered together affect all of its pairs (#207)", {
  skip_on_cran()
  # The fault: HTMT2 was infinite.
  expect_identical(
    suppressWarnings(semTools::htmt(apart_model, data = apart_data("a1", "a2"),
                                    missing = "fiml"))[["A", "B"]],
    Inf
  )
  val <- apart_validity(apart_fit("a1", "a2"))
  tab <- nomo_table(val, "discriminant")
  expect_identical(is.na(tab$HTMT2), c(TRUE, TRUE, FALSE))
  expect_identical(is.na(tab$HTMT), c(TRUE, TRUE, FALSE))
  expect_identical(tab$signal, rep("info", 3L))
  row <- val$decision_log[val$decision_log$metric == "htmt_no_joint_cases", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$object, "A vs B, A vs C")
  expect_match(row$observation,
               "for these 2 pairs of constructs, because items a1 and a2 were never", fixed = TRUE)
  expect_match(row$recommendation, "these pairs have no HTMT-family value", fixed = TRUE)
  expect_match(
    gsub("\\s+", " ", paste(capture.output(print(val)), collapse = " ")),
    paste("for A vs. B and A vs. C, because items a1 and a2 were never answered by the same",
          "person, so their correlation is unknown. Their flags rest on the latent correlations."),
    fixed = TRUE
  )
  expect_match(
    gsub("\\s+", " ", paste(nomo_apa_table(val)$notes$general, collapse = " ")),
    paste("No ratio is given for A with B and A with C, because each would need the correlation",
          "of indicators that no case has both of."),
    fixed = TRUE
  )
  expect_match(gsub("\\s+", " ", plot(val, type = "discriminant")$labels$caption),
               "A vs. B and A vs. C have no HTMT2 or HTMT: some of their items", fixed = TRUE)
})


test_that("full information gives the other pairs the values of their own items (#207)", {
  skip_on_cran()
  data <- strong_data()
  val <- apart_validity(suppressWarnings(nomo_cfa(apart_model, data = data, missing = "fiml")))
  own <- vapply(c("A", "B"), function(f) own_htmt(c(f, "C"), data, "fiml"), numeric(1))
  expect_equal(val$htmt2_matrix["C", c("A", "B")], own, tolerance = 1e-12)
  # As with complete data, both are above the reference.
  complete <- semTools::htmt(apart_model, data = strong_data(complete = TRUE))
  expect_lt(max(abs(own - complete["C", c("A", "B")])), .02)
  expect_identical(val$discriminant$attention[1:3], rep("review", 3L))
  # The fault: with all items at once, the 0 for a1 and b1 lowers the others.
  together <- suppressWarnings(semTools::htmt(apart_model, data = data, missing = "fiml"))
  expect_lt(together[["B", "C"]], own[["B"]] - .03)

  # Pairwise deletion fills in the same 0, and lavaan then refuses the matrix.
  expect_error(suppressWarnings(semTools::htmt(apart_model, data = data, missing = "pairwise")),
               "not positive-definite", fixed = TRUE)
  paired <- apart_validity(val$fit, htmt = "htmt2", htmt_missing = "pairwise")
  expect_true(paired$htmt_status$available)
  expect_equal(paired$htmt2_matrix[["B", "C"]], own_htmt(c("B", "C"), data, "pairwise"),
               tolerance = 1e-12)
})


test_that("under full information the unknown correlation need not be 0, and is not used (#207)", {
  skip_on_cran()
  # Two items that are not the first column: lavaan makes up another value.
  r <- suppressWarnings(lavaan::lavCor(apart_data("a2", "b2"), missing = "fiml"))
  expect_gt(abs(r[["a2", "b2"]]), .1)
  val <- apart_validity(apart_fit("a2", "b2"))
  expect_identical(is.na(val$htmt2$estimate), c(TRUE, FALSE, FALSE))
  log <- val$decision_log[val$decision_log$metric == "htmt_no_joint_cases", ]
  expect_match(log$observation, "because items a2 and b2 were never answered", fixed = TRUE)
  expect_match(log$rationale, "0 or another arbitrary value.", fixed = TRUE)
})


test_that("a pair on one form only is computed without lavaan's note of empty cases (#207)", {
  skip_on_cran()
  # C is only on the second form, with A; B is only on the first, with A.
  data <- apart_data(paste0("c", 1:3), paste0("b", 1:3))
  data[1:100, paste0("a", 1:3)] <- NA
  fit <- suppressWarnings(nomo_cfa("A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3\nC =~ c1 + c2 + c3",
                                   data = data, missing = "fiml"))
  warned <- testthat::capture_warnings(val <- nomo_validity(fit))
  expect_no_match(warned, "cases are empty|coverage")
  # Cases 1 to 100 have items of B alone, which A with C does not use.
  expect_equal(val$htmt2_matrix[["A", "C"]],
               own_htmt(c("A", "C"), data[101:400, ], "fiml"), tolerance = 1e-12)
  expect_identical(val$latent_unlinked$construct_1, "B")
  expect_identical(val$latent_unlinked$construct_2, "C")
})


test_that("when every pair is affected, the method is unavailable and says why (#207)", {
  skip_on_cran()
  local_reproducible_output(width = 80)
  two <- "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3"
  val <- apart_validity(apart_fit(model = two))
  expect_identical(val$htmt_status$available, c(FALSE, FALSE))
  expect_identical(val$htmt_status$n, c(NA_integer_, NA_integer_))
  expect_identical(unique(val$htmt_status$reason), paste(
    "No pair of constructs has a value, because items a1 and b1 were never answered by the",
    "same person, so their correlation is unknown."
  ))
  # The rows stay, and the log has one row for both methods.
  expect_identical(val$discriminant$estimate, c(NA_real_, NA_real_))
  expect_identical(val$discriminant$attention, c("review", "review"))
  expect_identical(intersect(c("HTMT2", "HTMT"), val$decision_log$metric), character())
  expect_identical(sum(val$decision_log$metric == "htmt_no_joint_cases"), 1L)
  expect_false("htmt_missing_data" %in% val$decision_log$metric)
  expect_false(any(c("htmt", "htmt2") %in% nomo_methods(val)$id))

  printed <- gsub("\\s+", " ", paste(capture.output(print(val)), collapse = " "))
  expect_match(printed, "No HTMT2 or HTMT value is given for A vs. B, because", fixed = TRUE)
  expect_no_match(printed, "could not be computed", fixed = TRUE)
  # The columns stay, as the note explains their "--", and it is given once.
  summarized <- capture.output(print(summary(val)))
  expect_match(summarized, "HTMT2 +HTMT$", all = FALSE)
  expect_match(summarized, " -- +--$", all = FALSE)
  expect_false("HTMT-family values not computed" %in% summarized)
  # Only the requested one.
  one <- capture.output(print(summary(apart_validity(apart_fit(model = two), htmt = "htmt"))))
  expect_match(one, "95% CI  HTMT$", all = FALSE)

  apa <- nomo_apa_table(val)
  expect_identical(names(apa$body), c("Construct", "*r* [95% CI]"))
  notes <- paste(apa$notes$general, collapse = " ")
  expect_match(notes, "No ratio is given for A with B", fixed = TRUE)
  expect_no_match(notes, "were not computed for this model", fixed = TRUE)
  expect_identical(plot(val, type = "discriminant")$labels$title,
                   "Construct separation: latent r")
})


test_that("a latent correlation that no one's answers inform is not evidence either (#207)", {
  skip_on_cran()
  local_reproducible_output(width = 80)
  # A is on one form and B on the other, so lavaan leaves their correlation at 0.
  fit <- apart_fit(paste0("a", 1:3), paste0("b", 1:3), missing = "pairwise")
  val <- apart_validity(fit)
  expect_lt(abs(lavaan::lavInspect(fit$fit, "cor.lv")[["A", "B"]]), 1e-5)
  latent <- val$latent_correlations[1L, ]
  expect_identical(c(latent$correlation, latent$ci_lower, latent$ci_upper), rep(NA_real_, 3L))
  expect_identical(latent$attention, "unavailable")
  expect_match(latent$interpretation, "No case has items of both constructs", fixed = TRUE)
  expect_false(anyNA(val$latent_correlations$correlation[2:3]))
  expect_match(val$discriminant$interpretation[[1L]], paste(
    "because 9 pairs of items were never answered by the same person, so their correlations",
    "are unknown: a1 and b1; a1 and b2; a1 and b3; and 6 more."
  ), fixed = TRUE)
  said <- paste(
    "For A vs. B, no one answered items of both constructs, so the latent correlation is",
    "unknown, and the value lavaan gives for it is no evidence."
  )
  expect_match(val$discriminant$interpretation[[1L]], said, fixed = TRUE)
  expect_no_match(val$discriminant$interpretation[[1L]], "Read the latent correlation instead",
                  fixed = TRUE)
  log <- val$decision_log[val$decision_log$object == "A vs B", ]
  expect_identical(log$metric, "htmt_no_joint_cases")
  expect_match(log$observation, said, fixed = TRUE)
  expect_match(log$recommendation, "These data cannot show whether the constructs are distinct",
               fixed = TRUE)
  expect_no_match(log$recommendation, "Use the latent correlation", fixed = TRUE)

  tab <- nomo_table(val, "discriminant")
  expect_identical(tab$latent_r[[1L]], NA_real_)
  expect_identical(tab$signal, c("unavailable", "info", "info"))
  printed <- gsub("\\s+", " ", paste(capture.output(print(val)), collapse = " "))
  expect_match(printed, paste("There is no construct-separation evidence for this pair.", said),
               fixed = TRUE)
  # "none" is not an answer for the pair without evidence.
  expect_match(printed, "Separation flags: none (2 of 3 pairs evaluated)", fixed = TRUE)
  expect_match(nomologR:::nomo_run_key_evidence(list(results = list(validity = val))),
               "separation flags none (2 of 3 pairs evaluated)", fixed = TRUE)
  expect_false("Flagged" %in% capture.output(print(summary(val))))
  notes <- paste(nomo_apa_table(val)$notes$general, collapse = " ")
  expect_match(notes, "No *r* is given for A with B, because no case has indicators of both",
               fixed = TRUE)
  expect_no_match(notes, "can be off", fixed = TRUE)
  expect_match(gsub("\\s+", " ", plot(val, type = "discriminant")$labels$caption),
               "Not drawn: A vs. B, with no value computed.", fixed = TRUE)

  # With these two constructs alone, nothing is left to evaluate or to cite.
  only <- apart_validity(apart_fit(paste0("a", 1:3), paste0("b", 1:3),
                                   model = "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3"))
  expect_match(capture.output(print(only)), "Separation flags: not evaluated (1 pair)",
               fixed = TRUE, all = FALSE)
  expect_match(nomologR:::nomo_run_key_evidence(list(results = list(validity = only))),
               "separation flags not evaluated$")
  expect_false("latent_correlation_ci" %in% nomo_methods(only)$id)
  expect_error(plot(only, type = "discriminant"), "No HTMT-family value or latent correlation",
               fixed = TRUE)
})


test_that("an uninformed latent correlation is left out whatever HTMT covers (#207)", {
  skip_on_cran()
  local_reproducible_output(width = 80)
  flat <- function(x) gsub("\\s+", " ", paste(capture.output(print(x)), collapse = " "))
  # S has one indicator, so HTMT has no row for it, and no case has it and A.
  model <- "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3\nS =~ c1"
  val <- apart_validity(apart_fit(paste0("a", 1:3), "c1", model = model), fornell_larcker = TRUE)
  tab <- nomo_table(val, "discriminant")
  expect_identical(tab$signal, c("info", "unavailable", "info"))
  expect_identical(is.na(tab$latent_r), c(FALSE, TRUE, FALSE))
  said <- "For A vs. S, no one answered items of both constructs, so the latent correlation is"
  for (shown in list(val, summary(val))) {
    expect_match(flat(shown), said, fixed = TRUE)
    expect_match(flat(shown), "Separation flags: none (2 of 3 pairs evaluated)", fixed = TRUE)
  }
  log <- val$decision_log[val$decision_log$object == "A vs S", ]
  expect_identical(log$metric, "latent_no_joint_cases")
  expect_identical(log$severity, "review")
  expect_identical(log$value, 1)
  expect_match(log$observation, said, fixed = TRUE)
  # S has no AVE, so the legacy comparison does not have it.
  expect_identical(rownames(val$fornell_larcker), c("A", "B"))

  # Not requested, and the legacy comparison of A and B.
  forms <- apart_fit(paste0("a", 1:3), paste0("b", 1:3))
  val <- apart_validity(forms, htmt = "none", fornell_larcker = TRUE)
  expect_identical(nomo_table(val, "discriminant")$signal, c("unavailable", "info", "info"))
  expect_match(flat(val), paste(
    "so the latent correlations carry the construct-separation evidence. For A vs. B, no one"
  ), fixed = TRUE)
  expect_identical(val$fornell_larcker[["A", "B"]], NA_real_)
  expect_identical(val$fornell_larcker[["B", "A"]], NA_real_)
  expect_identical(unname(val$fornell_larcker_pairs$attention), c("unavailable", "info", "info"))
  only <- apart_validity(apart_fit(paste0("a", 1:3), paste0("b", 1:3),
                                   model = "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3"), htmt = "none")
  expect_match(flat(only), paste(
    "HTMT-family values were not requested, and there is no construct-separation evidence to",
    "show. For A vs. B, no one"
  ), fixed = TRUE)

  # HTMT is not defined with one construct of several indicators.
  pair <- apart_validity(apart_fit(paste0("a", 1:3), "c1", model = "A =~ a1 + a2 + a3\nS =~ c1"))
  expect_match(flat(pair), "HTMT-family values are not defined for this model:", fixed = TRUE)
  expect_match(flat(pair), "For A vs. S, no one answered items of both", fixed = TRUE)
  expect_match(flat(pair), "Separation flags: not evaluated (1 pair)", fixed = TRUE)

  # One the model fixes is a constraint, whatever the data are.
  fixed <- apart_validity(
    apart_fit(paste0("a", 1:3), paste0("b", 1:3), model = paste0(apart_model, "\nA ~~ 0*B")),
    htmt = "none"
  )
  expect_identical(fixed$latent_correlations$correlation[[
    which(fixed$latent_correlations$construct_2 == "B")
  ]], 0)
  expect_identical(nrow(fixed$latent_unlinked), 0L)
})


test_that("the constructs that no case links are found in each group, and only from data (#207)", {
  skip_on_cran()
  # B is missing for all of group x that has A; group y has both.
  data <- apart_data(character(), character())
  data$group <- rep(c("x", "y"), each = 200L)
  data[1:100, paste0("a", 1:3)] <- NA
  data[101:200, paste0("b", 1:3)] <- NA
  fit <- suppressWarnings(lavaan::cfa(apart_model, data = data, group = "group",
                                      missing = "pairwise", std.lv = TRUE))
  val <- apart_validity(fit)
  latent <- val$latent_correlations
  missing <- is.na(latent$correlation)
  expect_identical(latent$block[missing], "x")
  expect_identical(c(latent$construct_1[missing], latent$construct_2[missing]), c("A", "B"))
  expect_identical(val$decision_log$object[val$decision_log$metric == "latent_no_joint_cases"],
                   "A vs B (x)")
  printed <- gsub("\\s+", " ", paste(capture.output(print(val)), collapse = " "))
  expect_match(printed, "For A vs. B in x, no one answered items of both", fixed = TRUE)
  expect_match(printed, "none (2 of 3 pairs evaluated in 2 groups)", fixed = TRUE)
  expect_match(paste(nomo_apa_table(val)$notes$general, collapse = " "),
               "No *r* is given for A with B in x, because", fixed = TRUE)

  # A covariance matrix has no cases to look at.
  matrix_fit <- lavaan::cfa(apart_model, sample.nobs = 400L,
                            sample.cov = stats::cov(apart_data(character(), character())))
  expect_identical(nrow(nomo_validity(matrix_fit)$latent_unlinked), 0L)
  expect_identical(nomologR:::nomo_validity_unlinked_text(c("A vs. B", "A vs. C")), paste(
    "For A vs. B and A vs. C, no one answered items of both constructs, so the latent",
    "correlations are unknown, and the values lavaan gives for them are no evidence."
  ))
})


test_that("listwise deletion has every item in every case, and nothing changes (#207)", {
  data <- apart_data()
  inputs <- list(data = data, items = list(A = paste0("a", 1:3), B = paste0("b", 1:3),
                                           C = paste0("c", 1:3)))
  # As in a listwise fit that is given the incomplete rows: no pair is affected.
  found <- nomologR:::nomo_validity_htmt_apart(inputs, "listwise")
  expect_identical(nrow(found$pairs), 0L)
  expect_true(all(found$used))
  found <- nomologR:::nomo_validity_htmt_apart(inputs, "pairwise")
  expect_identical(found$pairs$construct_1, "A")
  expect_identical(found$pairs$construct_2, "B")
  expect_identical(found$pairs$items, list("a1 and b1"))
  # Without a pair to give a value for, nothing is computed.
  expect_length(nomologR:::nomo_validity_htmt_blocks(
    "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3", found$pairs
  )$sets, 0L)
  # The correlations of A with B are not used; those within each are, for C.
  expect_false(any(found$used[paste0("a", 1:3), paste0("b", 1:3)]))
  expect_true(all(found$used[paste0("a", 1:3), paste0("a", 1:3)]))

  # Cases with both items: 20 of 400 leave a listwise analysis, as before.
  some <- apart_data(character(), character())
  some[1:190, "a1"] <- NA
  some[211:400, "b1"] <- NA
  val <- nomo_validity(nomo_cfa(apart_model, data = some), htmt = "htmt2")
  expect_identical(val$htmt2_matrix, semTools::htmt(apart_model, data = some))
  expect_identical(val$htmt_status$n, 20L)
  expect_null(val$htmt_apart)
  # A few joint cases are enough for a value under the other handlings.
  val <- apart_validity(nomo_cfa(apart_model, data = some, missing = "pairwise"), htmt = "htmt2")
  expect_identical(val$htmt_status$n, 20L)
  expect_false(anyNA(val$htmt2$estimate))
})


test_that("ordered items never answered together get no HTMT (#207)", {
  skip_on_cran()
  data <- as.data.frame(lapply(apart_data(), function(v) {
    as.integer(cut(v, c(-Inf, -.7, 0, .7, Inf)))
  }))
  fit <- suppressWarnings(lavaan::cfa(apart_model, data = data, ordered = names(data),
                                      missing = "pairwise", estimator = "ULSMV"))
  val <- apart_validity(fit, ci = "bootstrap", ci_boot = 20, ci_seed = 1)
  expect_identical(val$discriminant$attention, rep(c("review", "info", "info"), 2L))
  expect_identical(is.na(val$discriminant$ci_upper), rep(c(TRUE, FALSE, FALSE), 2L))
  expect_identical(val$htmt_status$missing, c("pairwise", "pairwise"))
})


test_that("single-indicator constructs and a fixed correlation keep their own notes (#207)", {
  skip_on_cran()
  model <- "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3\nC =~ c1 + c2\nS =~ c3\nA ~~ 0*B"
  val <- apart_validity(apart_fit(model = model))
  single <- val$decision_log$observation[val$decision_log$metric == "htmt_single_indicator"]
  expect_match(single, "no within-construct correlations.$")
  # The model fixes the correlation of the pair without a ratio, which then has
  # no evidence at all.
  tab <- nomo_table(val, "discriminant")
  expect_identical(tab$signal[tab$construct_1 == "A" & tab$construct_2 == "B"], "unavailable")
  expect_match(gsub("\\s+", " ", paste(capture.output(print(val)), collapse = " ")),
               "There is no construct-separation evidence for this pair.", fixed = TRUE)

  # With A, B, and S only, no pair has a value, for two different reasons.
  val <- apart_validity(apart_fit(model = "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3\nS =~ c1"))
  expect_match(val$htmt_status$reason[[1L]],
               "^No pair of constructs with at least two indicators each has a value, because items")
  expect_true("htmt_single_indicator" %in% val$decision_log$metric)
  for (shown in list(val, summary(val))) {
    expect_match(gsub("\\s+", " ", paste(capture.output(print(shown)), collapse = " ")), paste(
      "Pairs with S have none either, because it is not defined for a construct with one indicator."
    ), fixed = TRUE)
  }

  # Some affected pairs have a latent correlation, and others none.
  val <- apart_validity(apart_fit("a1", "a2", model = paste0(apart_model, "\nA ~~ 0*B")))
  expect_match(gsub("\\s+", " ", paste(capture.output(print(val)), collapse = " ")), paste(
    "Their flags rest on the latent correlations where there are any; a pair without one has no",
    "construct-separation evidence."
  ), fixed = TRUE)
  val <- apart_validity(
    apart_fit("a1", "a2", model = paste0(apart_model, "\nA ~~ 0*B\nA ~~ 0*C"))
  )
  expect_match(gsub("\\s+", " ", paste(capture.output(print(val)), collapse = " ")),
               "There is no construct-separation evidence for these pairs.", fixed = TRUE)
  # The model fixes the one correlation there is, and HTMT sets the flag.
  alone <- nomo_table(nomo_validity(nomo_cfa(
    "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3\nA ~~ 0*B", data = strong_data(complete = TRUE)
  )), "discriminant")
  expect_identical(alone$latent_r, NA_real_)
  expect_identical(alone$signal, "review")
})


test_that("an infinite or undefined HTMT2 is flagged and shown wherever it was left out (#207)", {
  skip_on_cran()
  local_reproducible_output(width = 80)
  val <- nomo_validity(zero_fit())
  tab <- nomo_table(val, "discriminant")
  expect_identical(tab$HTMT2[1:2], c(NaN, Inf))
  expect_true(all(is.finite(c(tab$HTMT2[[3L]], tab$HTMT))))
  # HTMT does not stand in for either, and the flag is the one in `discriminant`.
  expect_identical(tab$signal, c("concern", "concern", "info"))
  expect_identical(val$discriminant$attention[1:3], c("concern", "concern", "info"))
  expect_match(val$discriminant$interpretation[[1L]], paste(
    "HTMT2 is undefined, because correlations both within a construct and between the two",
    "constructs are zero. This is no evidence that the two constructs are separate."
  ), fixed = TRUE)
  # Overlap is not what a zero within a construct points to.
  log <- val$decision_log[val$decision_log$metric == "HTMT2", ]
  expect_match(log$recommendation[log$severity == "concern"],
               "^Find out why items of one construct do not correlate")
  expect_match(val$discriminant$interpretation[[2L]], paste(
    "HTMT2 is infinite (Inf), because a correlation within a construct is zero. This is no",
    "evidence that the two constructs are separate."
  ), fixed = TRUE)

  printed <- gsub("\\s+", " ", paste(capture.output(print(val)), collapse = " "))
  expect_match(printed, "Separation flags: 2 concern, 0 review (3 pairs)", fixed = TRUE)
  expect_match(printed, paste(
    "A vs. B (Concern): HTMT2 is undefined, because correlations both within a construct and",
    "between the two constructs are zero."
  ), fixed = TRUE)
  expect_match(printed, paste(
    "A vs. C (Concern): HTMT2 is infinite (Inf), because a correlation within a construct is zero."
  ), fixed = TRUE)
  summarized <- capture.output(print(summary(val)))
  expect_match(summarized, "^  A +B .* -- +[0-9.]+  Concern$", all = FALSE)
  expect_match(summarized, "^  A +C .* Inf +[0-9.]+  Concern$", all = FALSE)
  # A column of undefined values is kept, for its flag to refer to.
  undefined <- summary(val)
  undefined$discriminant <- undefined$discriminant[1L, ]
  expect_match(capture.output(print(undefined)), "95% CI  HTMT2  HTMT  Flag$", all = FALSE)

  apa <- nomo_apa_table(val)
  expect_identical(apa$body$HTMT2[1:2], c("\u2014", "\u221e"))
  notes <- gsub("\\s+", " ", paste(apa$notes$general, collapse = " "))
  expect_match(notes, "A ratio of \u221e is infinite, because a correlation within a construct is zero",
               fixed = TRUE)
  expect_match(notes, "\u2014 = undefined (zero divided by zero) or not computed.", fixed = TRUE)

  # Drawn at the edge of the panel, labeled, and explained; the undefined one is
  # named in the caption.
  p <- plot(val, type = "discriminant")
  expect_identical(levels(p$data$pair), c("B vs. C", "A vs. C (HTMT2 = Inf)"))
  expect_identical(as.character(p$data$flag), c("concern", "none"))
  expect_true(all(is.finite(p$coordinates$limits$x)))
  expect_identical(p$coordinates$clip, "off")
  caption <- gsub("\\s+", " ", p$labels$caption)
  expect_match(caption, "A point at the right edge: HTMT2 is infinite (Inf), because", fixed = TRUE)
  expect_match(caption, "Not drawn: A vs. B, whose HTMT2 is undefined.", fixed = TRUE)
  expect_no_error(ggplot2::ggplot_build(p))
  # With that pair alone there is nothing to draw, and the error says why.
  alone <- nomo_validity(nomo_cfa("A =~ a1 + a2 + a3 + a4\nB =~ b1 + b2 + b3", zero_data()))
  expect_error(plot(alone, type = "discriminant"),
               "HTMT2 is undefined for A vs. B (zero divided by zero)", fixed = TRUE)

  # A latent correlation beside either is information: the ratio sets the flag.
  low <- nomo_validity(zero_fit(), guidance = list(htmt_reference = .05), htmt = "htmt2")
  log <- low$decision_log[low$decision_log$metric == "latent_correlation", ]
  expect_identical(unique(log$severity), "info")
  expect_match(log$observation[log$object == "A vs B"],
               "HTMT2 is undefined, and the HTMT-family value sets this pair's flag.", fixed = TRUE)
  expect_match(log$observation[log$object == "A vs C"],
               "HTMT2 (Inf) is above the reference as well, and", fixed = TRUE)
})


test_that("a ratio's text, flag, and format tell infinite, undefined, and missing apart (#207)", {
  text <- nomologR:::nomo_validity_not_finite_text
  expect_identical(text("HTMT2", Inf),
                   "is infinite (Inf), because a correlation within a construct is zero")
  expect_identical(text("HTMT", Inf),
                   "is infinite (Inf), because every correlation within a construct is zero")
  flag <- nomologR:::nomo_validity_separation_flag
  expect_identical(
    flag(c(Inf, NaN, NA, NA), c(.4, .4, Inf, NA), rep("info", 4L), .85),
    c("concern", "concern", "concern", "info")
  )
  expect_identical(nomologR:::nomo_present_stat(c(Inf, .5, NA, NaN), "htmt", reference = .85),
                   c("Inf", "0.50", "--", "--"))
  expect_identical(nomologR:::nomo_present_stat(Inf, "r"), "--")
  expect_identical(nomologR:::nomo_validity_up_to_three(letters[1:3]), "a, b, c")
  expect_identical(nomologR:::nomo_validity_up_to_three(letters[1:5]), "a, b, c, and 2 more")
  expect_identical(nomologR:::nomo_validity_name_pairs(letters[1:5]), "a, b, c, and 2 more")
})


test_that("a correlation that is zero up to rounding makes HTMT2 infinite (#207)", {
  skip_on_cran()
  # Whether lavaan gives an exact zero or 1e-17 depends on the machine.
  r <- matrix(.5, 6L, 6L, dimnames = rep(list(c("a1", "a2", "a3", "b1", "b2", "b3")), 2L))
  diag(r) <- 1
  r["a1", "a2"] <- r["a2", "a1"] <- -2e-17
  testthat::local_mocked_bindings(lavCor = function(...) r, .package = "lavaan")
  blocks <- nomologR:::nomo_validity_htmt_blocks("A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3")
  ratios <- nomologR:::nomo_validity_htmt_ratios(
    as.data.frame(r), blocks$sets[[1L]], "listwise", NULL, c("HTMT2", "HTMT")
  )
  expect_identical(ratios$HTMT2[["B", "A"]], Inf)
  expect_true(is.finite(ratios$HTMT[["B", "A"]]))
  expect_gt(semTools::htmt("A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3", sample.cov = r)[["B", "A"]], 100)
})
