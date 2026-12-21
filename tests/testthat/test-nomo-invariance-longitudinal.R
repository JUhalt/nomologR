# Longitudinal measurement invariance (#129) -----------------------------------------

long_model <- "Wellbeing =~ w1 + w2 + w3 + w4"
long_occasions <- c("t1", "t2", "t3")

long_default <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      cache <<- nomo_invariance_longitudinal(
        long_model, nomo_demo_longitudinal, occasions = long_occasions
      )
    }
    cache
  }
})


test_that("the drifting w3 intercept shows up at the scalar level", {
  skip_on_cran()
  long <- long_default()
  expect_s3_class(long, c("nomo_invariance_longitudinal", "nomo_invariance"))
  expect_identical(long$occasions, long_occasions)
  expect_identical(long$completed_levels, c("configural", "metric", "scalar", "strict"))
  expect_identical(long$long_items$w3, c("w3_t1", "w3_t2", "w3_t3"))
  expect_identical(long$long_factors$Wellbeing, c("Wellbeing_t1", "Wellbeing_t2", "Wellbeing_t3"))
  expect_match(long$longitudinal_model, "Wellbeing_t2 =~ w1_t2 + w2_t2 + w3_t2 + w4_t2", fixed = TRUE)

  # Every pair of occasions carries a residual covariance for each item.
  pe <- lavaan::parameterEstimates(long$fits$configural)
  auto <- pe[pe$op == "~~" & pe$lhs != pe$rhs & grepl("^w", pe$lhs), , drop = FALSE]
  expect_identical(nrow(auto), 12L)
  expect_identical(long$fit_evidence$df[[1L]], 39)

  fit <- long$fit_evidence
  expect_lt(fit$lrt_p[fit$level == "scalar"], .001)
  expect_lt(fit$delta_cfi[fit$level == "scalar"], -.02)

  strain <- nomo_table(long, "local_strain")
  top <- strain[order(-strain$score_x2), , drop = FALSE]
  # Across three occasions each test frees one occasion from the value the
  # others share, and the label names that occasion (#145).
  expect_identical(top$constraint_display[[1L]], "Intercept: w3 (t3 vs. others)")
  expect_true("Loading: Wellbeing -> w4 (t3 vs. others)" %in% strain$constraint_display)
  expect_false(any(grepl("t1 vs.", strain$constraint_display, fixed = TRUE)))

  # Holding the drifting intercept equal inflates the latent change.
  means <- nomo_table(long, "latent_means")
  expect_identical(unique(means$level), c("scalar", "strict"))
  expect_identical(means$occasion[1:2], c("t2", "t3"))
  expect_identical(means$reference_occasion[[1L]], "t1")
  expect_gt(means$estimate[[2L]], .60)

  log <- long$decision_log
  expect_identical(log$metric[1:2], c("occasions", "residual_autocorrelation"))
  expect_match(log$observation[[1L]], "3 occasions")
  expect_match(log$observation[[2L]], "every other occasion")
  expect_identical(log$metric[[nrow(log)]], "latent_change")
  expect_match(log$observation[[nrow(log)]], "Wellbeing at t3")

  expect_identical(
    nomo_methods_used(long),
    c("longitudinal_invariance", "invariance_hierarchy", "invariance_delta_fit",
      "score_diagnostics")
  )
  expect_true("longitudinal_invariance" %in% nomo_methods(long)$id)
  apa <- nomo_apa_table(long)
  expect_identical(apa$title, "Measurement Invariance Across Occasions")
  expect_match(apa$notes$general, "Occasions: t1, t2, t3", fixed = TRUE)
  expect_s3_class(plot(long), "ggplot")

  # Each level has its own panel, so close scores at two levels, such as the
  # w1 intercept's at scalar and strict, are not drawn on one spot; and the
  # score axis starts at zero (#89).
  strain_plot <- plot(long, type = "local_strain")
  expect_s3_class(strain_plot$facet, "FacetWrap")
  expect_identical(levels(droplevels(strain_plot$data$level)),
                   c("metric", "scalar", "strict"))
  expect_null(strain_plot$labels$shape)
  expect_identical(ggplot2::layer_scales(strain_plot)$x$range$range[[1L]], 0)
})


test_that("releasing the w3 intercept recovers the population change", {
  skip_on_cran()
  release <- nomo_partial(
    level = "scalar", syntax = "w3 ~ 1",
    rationale = "The score diagnostics point to the w3 intercept."
  )
  long <- nomo_invariance_longitudinal(
    nomo_model(list(Wellbeing = paste0("w", 1:4))), nomo_demo_longitudinal,
    occasions = long_occasions, levels = c("configural", "metric", "scalar"),
    partial = release
  )
  fit <- long$fit_evidence
  # The release frees w3's intercept at t2 and t3.
  expect_identical(fit$df[fit$level == "scalar"] - fit$df[fit$level == "metric"], 4)
  expect_gt(fit$lrt_p[fit$level == "scalar"], .05)
  means <- long$latent_means
  expect_identical(means$level, c("scalar", "scalar"))
  # Population change: .30 and .50 in t1 standard deviations.
  expect_true(means$ci_lower[[1L]] < .30 && .30 < means$ci_upper[[1L]])
  expect_true(means$ci_lower[[2L]] < .50 && .50 < means$ci_upper[[2L]])
  expect_true("researcher_requested_release" %in% long$decision_log$metric)
  expect_true("partial_invariance" %in% nomo_methods_used(long))
  # The summary does not say that the released intercept is held equal (#89).
  local_reproducible_output(width = 80)
  expect_match(capture.output(print(summary(long))),
               "Held equal: loadings from metric; intercepts from scalar, except w3 ~ 1.",
               fixed = TRUE, all = FALSE)
})


test_that("the lags, the column pattern, and the identification are options", {
  skip_on_cran()
  renamed <- nomo_demo_longitudinal
  names(renamed) <- sub("^(w[0-9])_(t[0-9])$", "\\2.\\1", names(renamed))
  long <- nomo_invariance_longitudinal(
    long_model, renamed, occasions = long_occasions, columns = "{occasion}.{item}",
    auto = 1, levels = c("configural", "metric")
  )
  expect_identical(long$long_items$w1, c("t1.w1", "t2.w1", "t3.w1"))
  # Adjacent occasions only: the t1-t3 covariances are gone.
  expect_identical(long$fit_evidence$df[[1L]], 43)
  expect_match(long$decision_log$observation[[2L]], "up to 1 apart")
  expect_identical(nrow(long$latent_means), 0L)
  expect_false("latent_change" %in% long$decision_log$metric)

  ul <- nomo_invariance_longitudinal(
    long_model, nomo_demo_longitudinal, occasions = long_occasions,
    levels = c("configural", "metric", "scalar"), ID.fac = "UL", localize = FALSE
  )
  expect_identical(ul$completed_levels, c("configural", "metric", "scalar"))
  expect_identical(nrow(ul$latent_means), 0L)
})


test_that("ordered items are expanded to every occasion", {
  skip_on_cran()
  cut_items <- as.data.frame(lapply(nomo_demo_longitudinal, function(x) {
    as.integer(cut(x, c(-Inf, 3, 3.75, 4.5, 5.25, Inf)))
  }))
  long <- nomo_invariance_longitudinal(
    long_model, cut_items, occasions = long_occasions,
    ordered = c("w1", "w2", "w3", "w4"), levels = c("configural", "thresholds")
  )
  expect_identical(length(long$ordered), 12L)
  expect_identical(long$indicator_type, "ordered_polytomous")
  expect_identical(long$estimator, "WLSMV")
  expect_identical(long$ID.cat, "Wu.Estabrook.2016")
  expect_true(all(long$fit_evidence$converged))
  expect_true(all(c("categorical_invariance", "longitudinal_invariance") %in%
                    nomo_methods_used(long)))
})


test_that("items stored as ordered factors are ordered on every occasion (#145)", {
  skip_on_cran()
  cut_items <- as.data.frame(lapply(nomo_demo_longitudinal, function(x) {
    ordered(as.integer(cut(x, c(-Inf, 3, 3.75, 4.5, 5.25, Inf))))
  }))
  # One column of w4 is stored as integers: the item is still ordered on
  # every occasion, as `ordered` would make it.
  cut_items$w4_t3 <- as.integer(as.character(cut_items$w4_t3))
  long <- nomo_invariance_longitudinal(
    long_model, cut_items, occasions = long_occasions, ordered = "w1",
    levels = c("configural", "thresholds"), localize = FALSE
  )
  expect_identical(long$ordered_detected, c("w2", "w3", "w4"))
  expect_identical(length(long$ordered), 12L)
  expect_true("w4_t3" %in% long$ordered)
  expect_identical(long$indicator_type, "ordered_polytomous")
  expect_identical(long$estimator, "WLSMV")
  row <- long$decision_log[long$decision_log$metric == "ordered_detected", ]
  expect_identical(row$object, "w2, w3, w4")
  expect_identical(row$severity, "review")
})


test_that("an error that detected ordered items cause names the items (#145)", {
  cut_items <- as.data.frame(lapply(nomo_demo_longitudinal, function(x) {
    ordered(as.integer(cut(x, c(-Inf, 3, 3.75, 4.5, 5.25, Inf))))
  }))
  expect_error(
    nomo_invariance_longitudinal(
      long_model, cut_items, occasions = long_occasions, ordered = "w1",
      levels = c("configural", "metric", "scalar")
    ),
    paste("ordered prefix of configural -> thresholds -> metric -> scalar -> strict.",
          "w2, w3, and w4 are stored as ordered factors and modeled as ordered;"),
    fixed = TRUE
  )
})


test_that("a release names items as in the one-occasion model (#145)", {
  # The column name matched nothing, so the scalar model had stayed fully
  # constrained while the output reported the release.
  expect_error(
    nomo_invariance_longitudinal(
      long_model, nomo_demo_longitudinal, occasions = long_occasions,
      levels = c("configural", "metric", "scalar"),
      partial = nomo_partial("scalar", "w3_t2 ~ 1", "Column name.")
    ),
    "Release `w3_t2 ~ 1` does not name.*name items and factors as in the one-occasion `model`"
  )

  skip_on_cran()
  # A loading release frees w2's loading on the later occasions.
  loading <- nomo_invariance_longitudinal(
    long_model, nomo_demo_longitudinal, occasions = long_occasions,
    levels = c("configural", "metric"), localize = FALSE,
    partial = nomo_partial("metric", "Wellbeing =~ w2", "Prespecified.")
  )
  expect_identical(diff(loading$fit_evidence$df), 4)
})


test_that("latent change fixed by releasing every intercept is not reported (#145)", {
  skip_on_cran()
  long <- nomo_invariance_longitudinal(
    long_model, nomo_demo_longitudinal, occasions = long_occasions,
    levels = c("configural", "metric", "scalar"), localize = FALSE,
    partial = nomo_partial("scalar", paste0("w", 1:4, " ~ 1"), "Every intercept drifts.")
  )
  expect_identical(nrow(long$latent_means), 0L)
  expect_false("latent_change" %in% long$decision_log$metric)
  fixed <- long$decision_log[long$decision_log$metric == "latent_means_fixed", ]
  expect_match(fixed$observation, "fixed at 0 on every occasion.", fixed = TRUE)
})


test_that("ID.cat values other than Wu-Estabrook are refused (#145)", {
  expect_error(
    nomo_invariance_longitudinal(long_model, nomo_demo_longitudinal, long_occasions,
                                 ID.cat = "millsap", ID.fac = "UL"),
    "`ID.cat` must be \"Wu.Estabrook.2016\"", fixed = TRUE
  )
})


test_that("the results print and summarize within 80 columns", {
  skip_on_cran()
  long <- long_default()
  local_reproducible_output(width = 80)
  printed <- capture.output(print(long))
  expect_true(all(nchar(printed) <= 80))
  expect_match(printed[[1L]], "<nomo_invariance_longitudinal> Measurement invariance across occasions")
  expect_true(any(grepl("Occasions: t1, t2, t3", printed)))
  summarized <- capture.output(print(summary(long)))
  expect_true(all(nchar(summarized) <= 80))
  expect_match(summarized[[1L]], "<nomo_invariance_longitudinal summary>")
  expect_true(any(grepl("Latent change from t1", summarized)))
  expect_true(any(grepl("Intercept: w3 (t3 vs. others)", summarized, fixed = TRUE)))
  expect_true(any(grepl("frees one occasion's", summarized, fixed = TRUE)))
  # Every occasion has the same people: one count, no group sizes (#145).
  expect_true(any(grepl("Cases: 500 | Estimator: ML", printed, fixed = TRUE)))
  expect_null(long$group_n)
  expect_identical(long$n_used, 500L)
  # With a strict level, the fit table still has room for RMSEA and SRMR, and
  # the constraints each level adds are named beneath it (#89).
  expect_true(any(grepl("^  Level +Chi-square +df +p +CFI +RMSEA +SRMR$", summarized)))
  expect_false(any(grepl("Not shown for width", summarized, fixed = TRUE)))
  expect_true(any(grepl("Held equal: loadings from metric; intercepts from scalar;",
                        summarized, fixed = TRUE)))
  expect_true(any(grepl("^  Level +Occasion +Factor +Change ", summarized)))
})


test_that("an occasion label falls back when a name is not in the map", {
  pt <- data.frame(lhs = "F", op = "~~", rhs = "F", group = 1L, stringsAsFactors = FALSE)
  map <- tibble::tibble(name = "w1_t1", generic = "w1", occasion = "t1")
  label <- nomo_invariance_parameter_label(pt, 1L, character(), map)
  expect_identical(label, list(base = "Residual variance: F", group = ""))
})


test_that("arguments and models are checked", {
  d <- nomo_demo_longitudinal
  expect_error(nomo_invariance_longitudinal(1, d, long_occasions), "one non-empty")
  expect_error(nomo_invariance_longitudinal(long_model, d[0, ], long_occasions), "non-empty data frame")
  expect_error(nomo_invariance_longitudinal(long_model, d, "t1"), "two or more distinct")
  expect_error(nomo_invariance_longitudinal(long_model, d, c("t1", "t1")), "two or more distinct")
  expect_error(nomo_invariance_longitudinal(long_model, d, c("t1", NA)), "two or more distinct")
  expect_error(nomo_invariance_longitudinal(long_model, d, list("t1", "t2")), "two or more distinct")
  expect_error(
    nomo_invariance_longitudinal(long_model, d, long_occasions, columns = "{item}"),
    "\\{occasion\\}"
  )
  expect_error(nomo_invariance_longitudinal(long_model, d, long_occasions, auto = 0), "`auto`")
  expect_error(nomo_invariance_longitudinal(long_model, d, long_occasions, auto = 1.5), "`auto`")
  expect_error(nomo_invariance_longitudinal(long_model, d, long_occasions, auto = "some"), "`auto`")
  expect_error(
    nomo_invariance_longitudinal("F =~ w1 + w2\nG =~ w3 + w4\nF ~ G", d, long_occasions),
    "for one occasion"
  )
  expect_error(
    nomo_invariance_longitudinal("F =~ w1 + w2\nw1 ~~ w2", d, long_occasions),
    "for one occasion"
  )
  expect_error(
    nomo_invariance_longitudinal("F =~ 1*w1 + w2 + w3", d, long_occasions),
    "cannot fix or label"
  )
  expect_error(
    nomo_invariance_longitudinal("F =~ a*w1 + w2 + w3", d, long_occasions),
    "cannot fix or label"
  )
  expect_error(
    nomo_invariance_longitudinal(long_model, d, long_occasions, ordered = 1),
    "`ordered` must be NULL"
  )
  expect_error(
    nomo_invariance_longitudinal(long_model, d, long_occasions, ordered = "w9"),
    "not in `model`: w9"
  )
  expect_error(
    nomo_invariance_longitudinal(
      "F =~ w1 + w11", d, c("1", "11"), columns = "{item}{occasion}"
    ),
    "its own name"
  )
  expect_error(
    nomo_invariance_longitudinal("w1 =~ w2 + w3 + w4", d, long_occasions),
    "Rename the factors"
  )
  expect_error(
    nomo_invariance_longitudinal(long_model, d, c("t1", "t2", "t4")),
    "w1_t4"
  )
})


test_that("a \"*\" in a comment is not taken for a fixed loading (#145)", {
  skip_on_cran()
  commented <- nomo_invariance_longitudinal(
    "# wellbeing * scale
Wellbeing =~ w1 + w2 + w3 + w4 # four * items",
    nomo_demo_longitudinal, c("t1", "t2"), levels = "configural", localize = FALSE
  )
  expect_identical(commented$completed_levels, "configural")
})


test_that("a guidance list asking to delete or respecify is refused across occasions (#145)", {
  guidance <- nomo_defaults()
  guidance$auto_delete <- TRUE
  expect_error(
    nomo_invariance_longitudinal(long_model, nomo_demo_longitudinal, c("t1", "t2"),
                                 levels = "configural", guidance = guidance),
    "`guidance$auto_delete` cannot be `TRUE`", fixed = TRUE
  )
})


test_that("across occasions, a misfitting configural model is flagged and a fitting one is not (usefulness-05)", {
  skip_on_cran()
  clean <- nomo_invariance_longitudinal(long_model, nomo_demo_longitudinal, c("t1", "t2", "t3"),
                                        levels = c("configural", "metric"), localize = FALSE)
  expect_false(any(clean$decision_log$metric %in% "configural_fit"))
  expect_false(any(clean$decision_log$severity %in% c("review", "concern")))

  # w1 and w2 share a source of variance at each occasion that the one-factor
  # model leaves out.
  d <- nomo_demo_longitudinal
  shared <- withr::with_seed(11, matrix(stats::rnorm(2 * nrow(d), sd = 1.2), ncol = 2))
  d$w1_t1 <- d$w1_t1 + shared[, 1]
  d$w2_t1 <- d$w2_t1 + shared[, 1]
  d$w1_t2 <- d$w1_t2 + shared[, 2]
  d$w2_t2 <- d$w2_t2 + shared[, 2]
  strained <- nomo_invariance_longitudinal(long_model, d, c("t1", "t2"), levels = "configural",
                                           localize = FALSE)
  row <- strained$decision_log[strained$decision_log$metric == "configural_fit", , drop = FALSE]
  expect_identical(row$severity, "review")
  expect_match(row$observation, "The configural model's fit is beyond the review references:",
               fixed = TRUE)
  expect_identical(row$recommendation, paste(
    "Fit the model at each occasion with nomo_cfa() to see where it misfits, before",
    "reading the changes in fit at later levels."
  ))
  expect_false(any(strained$decision_log$severity %in% "concern"))
})
