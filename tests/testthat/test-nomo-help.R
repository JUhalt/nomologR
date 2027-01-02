# The help pages say what the code does (#145, 1.0.1 documentation audit) ------
#
# These tests hold the help text to the code: the settings of nomo_defaults(),
# the workflow on ?nomologR, the decision-log columns, the flag rules, the
# argument limits, and the plot pages and their examples.

help_rd_flat <- function(topic) {
  rd <- nomo_test_rd(topic)
  gsub("\\s+", " ", paste(as.character(rd, deparse = TRUE), collapse = ""))
}

help_source_file <- function(...) {
  path <- testthat::test_path("..", "..", ...)
  skip_if_not(file.exists(path), paste(file.path(...), "is not available"))
  path
}


test_that("?nomo_defaults lists every setting with its default", {
  value <- nomo_test_rd_text("nomo_defaults", "\\value")
  settings <- nomo_defaults()
  for (name in names(settings)) {
    expect_true(grepl(sprintf("\\item{\\code{%s}", name), value, fixed = TRUE) ||
                  grepl(sprintf("\\code{%s}}{", name), value, fixed = TRUE),
                label = name)
  }
  # Each numeric setting's entry starts with its default, as the code sets it.
  shown <- function(v) if (v < 1) sub("^0", "", sprintf("%.2f", v)) else format(v)
  for (name in names(settings)) {
    v <- settings[[name]]
    if (!is.numeric(v)) next
    entry <- sprintf("\\item{\\code{%s}}{%s, ", name, shown(v))
    expect_true(grepl(entry, value, fixed = TRUE), label = paste(name, shown(v)))
  }
  fit <- settings$fit_reference
  for (index in names(fit)) {
    expect_true(grepl(sprintf("\\code{%s} %s", index, shown(fit[[index]])), value, fixed = TRUE),
                label = index)
  }
})


test_that("?nomo_defaults names the settings that change what nomo_factors() computes", {
  value <- nomo_test_rd_text("nomo_defaults", "\\value")
  expect_match(value, "Most settings change only which evidence is flagged.", fixed = TRUE)
  expect_match(value, paste(
    "\\code{factor_parallel_iterations}, \\code{factor_parallel_quantile},",
    "\\code{factor_cd_population}, \\code{factor_cd_samples}, and",
    "\\code{factor_cd_alpha} change how"
  ), fixed = TRUE)
  expect_match(value, "No setting changes an estimate of a fitted model.", fixed = TRUE)
  expect_no_match(value, "changes no estimate", fixed = TRUE)

  # Hull's parallel analysis is given the quantile, as both pages say.
  hull <- paste("Hull uses the same quantile in the parallel analysis that sets the",
                "most factors it considers.")
  expect_match(value, hull, fixed = TRUE)
  expect_match(nomo_test_rd_text("nomo_factors", "\\arguments"), hull, fixed = TRUE)
  expect_no_match(value, "percentile Hull", fixed = TRUE)
  # The check below replaces a function of EFAtools, which is not done on CRAN.
  skip_on_cran()
  skip_if_not_installed("EFAtools")
  seen <- NULL
  local_mocked_bindings(
    efa_hull = function(...) {
      seen <<- list(...)
      stop("Hull was not run.")
    },
    .package = "EFAtools"
  )
  out <- nomologR:::nomo_factors_hull(diag(6), n_obs = 100, n_iter = 10, quantile = .90,
                                      seed = 1)
  expect_identical(seen$percent, 90)
  expect_identical(seen$n_datasets, 10)
  expect_false(out$available)
})


test_that("?nomologR lists every exported function by workflow stage", {
  workflow <- nomo_test_rd_text("nomologR-package", "Workflow")
  for (name in getNamespaceExports("nomologR")) {
    expect_true(grepl(sprintf("\\link[=%s]{%s()}", name, name), workflow, fixed = TRUE) ||
                  grepl(sprintf("\\link{%s}", name), workflow, fixed = TRUE),
                label = name)
  }
  expect_true(grepl("vignette(\"nomologR\")", workflow, fixed = TRUE))
  for (article in c("exploratory-workflow", "measurement-model-evidence", "hierarchical-models",
                    "measurement-invariance", "scoring", "nomological-network",
                    "guided-workflow", "reproducible-report", "content-review",
                    "research-basis", "teaching")) {
    expect_true(grepl(sprintf("vignette(\"%s\")", article), workflow, fixed = TRUE),
                label = article)
  }
  # Each article it names exists.
  dir <- testthat::test_path("..", "..", "vignettes")
  if (dir.exists(dir)) {
    named <- regmatches(workflow, gregexpr("vignette\\(\"[a-zA-Z-]+\"\\)", workflow))[[1L]]
    named <- unique(sub("^vignette\\(\"(.*)\"\\)$", "\\1", named))
    expect_true(all(file.exists(file.path(dir, paste0(named, ".Rmd")))))
  }
  # Some stages read no review reference (the references of scoring are fixed,
  # and nomo_hypotheses() takes no settings), so the settings are not said to
  # serve every stage.
  expect_match(workflow, "holds the review references the analyses read.", fixed = TRUE)
  expect_false("guidance" %in% names(formals(nomo_hypotheses)))
})


test_that("every exported function's page names the others of its stage", {
  topics <- c(
    "nomo_screen", "nomo_factors", "nomo_efa", "nomo_stability", "nomo_model", "nomo_split",
    "nomo_cfa", "nomo_compare", "nomo_esem", "nomo_missing", "nomo_method_variance",
    "nomo_power_rmsea", "nomo_power_simulate", "nomo_fit_cutoffs", "nomo_bayes_cfa", "nomo_reliability", "nomo_validity",
    "nomo_hierarchical", "nomo_retest", "nomo_scores", "nomo_invariance",
    "nomo_invariance_longitudinal", "nomo_partial", "nomo_hypotheses", "nomo_expectations",
    "nomo_network", "nomo_single_indicator", "nomo_run", "nomo_revise", "nomo_report",
    "nomo_table", "nomo_apa_table", "nomo_defaults", "nomo_methods"
  )
  for (topic in topics) {
    expect_match(nomo_test_rd_text(topic, "\\seealso"), "Other ", fixed = TRUE, label = topic)
  }
  expect_match(nomo_test_rd_text("nomo_cfa", "\\seealso"),
               "Other confirmatory measurement model:", fixed = TRUE)
  expect_match(nomo_test_rd_text("nomo_screen", "\\seealso"), "nomo_efa", fixed = TRUE)
})


test_that("?nomologR is listed in the help index and the reference index", {
  # A page marked internal is left out of help(package = "nomologR").
  expect_false(grepl("\\keyword{internal}", help_rd_flat("nomologR-package"), fixed = TRUE))
  pkgdown <- readLines(help_source_file("_pkgdown.yml"), warn = FALSE)
  listed <- trimws(sub("^\\s*-\\s*", "", grep("^\\s+- [A-Za-z.]", pkgdown, value = TRUE)))
  expect_true("nomologR-package" %in% listed)
  for (topic in c("plot.nomo_missing", "plot.nomo_power", "plot.nomo_scores")) {
    expect_true(topic %in% listed, label = topic)
  }
})


test_that("?nomologR defines the ten columns of a component decision log", {
  text <- nomo_test_rd_text("nomologR-package", "Decision logs")
  columns <- names(nomologR:::nomo_log_new())
  expect_length(columns, 10L)
  items <- nomo_test_rd_items(text)
  defined <- sub("^\\\\code\\{([a-z_]+)\\}:.*$", "\\1", items)
  expect_identical(defined, columns)
  expect_true(grepl("no model selected automatically", text, fixed = TRUE))
  expect_true(grepl("\"configured review reference = .50\" in the AVE rows", text, fixed = TRUE))
  expect_true(grepl("the groups, levels, or setting the row compares", text, fixed = TRUE))
})


test_that("decision logs hold what ?nomologR says they hold", {
  skip_on_cran()
  one <- "Agency =~ ag1 + ag2 + ag3 + ag4"
  two <- paste(one, "Persistence =~ pe1 + pe2 + pe3 + pe4", sep = "\n")
  cfa <- nomo_cfa(two, nomo_demo_network, modification_indices = FALSE)
  scr <- nomo_screen(nomo_demo_continuous)
  rel <- nomo_reliability(cfa)
  val <- nomo_validity(cfa)
  for (log in list(scr$decision_log, cfa$decision_log, rel$decision_log, val$decision_log)) {
    expect_identical(names(log), names(nomologR:::nomo_log_new()))
    expect_true(all(log$decision == ""))
    expect_true(is.numeric(log$value))
  }
  # Only the reliability, validity, and comparison logs have a rationale.
  expect_true(all(scr$decision_log$rationale == ""))
  expect_true(all(cfa$decision_log$rationale == ""))
  expect_true(any(nzchar(rel$decision_log$rationale)))
  expect_true(any(nzchar(val$decision_log$rationale)))
  # The validity reference names the configured value it was read against, in
  # the form the page quotes for the AVE rows.
  ave_rows <- val$decision_log$metric == "AVE"
  expect_true(any(ave_rows))
  expect_true(all(val$decision_log$reference[ave_rows] == "configured review reference = .50"))

  equal <- nomo_cfa("Agency =~ l*ag1 + l*ag2 + l*ag3 + l*ag4", nomo_demo_network,
                    modification_indices = FALSE)
  congeneric <- nomo_cfa(one, nomo_demo_network, modification_indices = FALSE)
  cmp <- nomo_compare(congeneric = congeneric, tau_equivalent = equal,
                      rationale = "Do the items load equally?", evidence = FALSE)
  log <- cmp$decision_log
  own <- log$metric == "researcher_rationale"
  expect_identical(log$decision[own], "no model selected automatically")
  expect_identical(log$rationale[own], "Do the items load equally?")
  expect_true(all(log$decision[!own] == ""))

  # A release's rationale is quoted in the recommendation of its row.
  inv <- nomo_invariance(
    one, data = nomo_demo_network, group = "group", levels = c("configural", "metric"),
    partial = nomo_partial("metric", "Agency =~ ag3", "Its wording differs by mode."),
    localize = FALSE
  )
  quoted <- grepl("Rationale: Its wording differs by mode.", inv$decision_log$recommendation,
                  fixed = TRUE)
  expect_identical(sum(quoted), 1L)
  expect_identical(inv$decision_log$rationale[quoted], "")
  # Its `reference` can name the levels the row compares.
  expect_true("configural -> metric" %in% inv$decision_log$reference)
})


test_that("the EFA and CFA pages state their flag rules and the settings they read", {
  efa <- nomo_test_rd_text("nomo_efa", "\\value")
  for (setting in c("efa_loading_reference", "efa_crossloading_reference",
                    "efa_communality_reference", "weak_primary", "cross_loading",
                    "low_communality")) {
    expect_true(grepl(setting, efa, fixed = TRUE), label = setting)
  }
  expect_true(grepl("with two or three \\code{\"STRONG REVIEW\"}", efa, fixed = TRUE))
  cfa <- nomo_test_rd_text("nomo_cfa", "\\value")
  expect_true(grepl("guidance$cfa_loading_reference", cfa, fixed = TRUE))
  expect_true(grepl("exceeds 1", cfa, fixed = TRUE))
  expect_true(grepl("\\code{guidance$fit_reference} is \\code{\"review\"}", cfa, fixed = TRUE))

  # The rules as stated: one mark is REVIEW, two are STRONG REVIEW.
  summary <- nomologR:::nomo_efa_item_summary(
    pattern = matrix(c(0.70, 0.35, 0.30, 0.05, 0.10, 0.32), ncol = 2,
                     dimnames = list(c("x", "y", "z"), c("F1", "F2"))),
    communality = c(0.50, 0.50, 0.20), uniqueness = c(0.50, 0.50, 0.80),
    complexity = c(1, 1, 1), guidance = nomo_defaults()
  )
  expect_identical(summary$attention, c("KEEP", "REVIEW", "STRONG REVIEW"))
  loadings <- nomologR:::nomo_cfa_loadings(
    data.frame(lhs = "F", op = "=~", rhs = c("a", "b", "c", "d"),
               est.std = c(0.70, 0.40, 1.05, NA)),
    guidance = nomo_defaults()
  )
  expect_identical(loadings$attention, c("KEEP", "REVIEW", "STRONG REVIEW", "REVIEW"))
})


test_that("?nomo_validity names the flag values of each table", {
  value <- nomo_test_rd_text("nomo_validity", "\\value")
  expect_true(grepl(paste(
    "In \\code{ave} and \\code{latent_correlations}, \\code{attention} is also",
    "\\code{\"unavailable\"}"
  ), value, fixed = TRUE))
})


test_that("argument limits the code enforces are stated with the argument", {
  arguments <- function(topic) nomo_test_rd_text(topic, "\\arguments")
  expect_match(arguments("nomo_factors"), "a whole number of at least 10", fixed = TRUE)
  expect_match(arguments("nomo_reliability"), "a whole number of at least 20", fixed = TRUE)
  expect_match(arguments("nomo_validity"), "a whole number of at least 20", fixed = TRUE)
  expect_match(arguments("nomo_power_simulate"), "Replications per sample size, at least 2",
               fixed = TRUE)
  expect_error(nomo_factors(nomo_demo_continuous, n_iter = 9), "at least 10")
  expect_error(nomo_power_simulate("A =~ 0.7*a1 + 0.7*a2 + 0.7*a3", n = 50, reps = 1),
               "at least 2")
})


test_that("help text reads on its own, without the issue tracker", {
  # A line of help text that begins "1." is a numbered list in Rd (#145,
  # helppages-5), and an issue number cannot be followed offline.
  details <- nomo_test_rd_text("nomo_power_simulate", "\\details")
  expect_true(grepl("when any is not 1. The \\code{analysis} model", details, fixed = TRUE))
  for (topic in c("nomo_screen", "nomo_reliability", "nomo_methods", "nomo_scores")) {
    text <- help_rd_flat(topic)
    expect_false(grepl("issue #|issue tracker|tracked in issues|nomo_guidance", text),
                 label = topic)
  }
  expect_match(nomo_test_rd_text("nomo_run", "\\arguments"),
               "decision request shows what was observed", fixed = TRUE)
  expect_match(nomo_test_rd_text("nomo_run", "\\arguments"), paste(
    "the note after a decision request is left out; and the messages of a",
    "blocked or complete run are shorter."
  ), fixed = TRUE)
  expect_match(nomo_test_rd_text("nomo_invariance_longitudinal", "\\value"),
               "\\code{groups} repeats the occasion labels", fixed = TRUE)
})


test_that("every plot method has a help page that shows each type", {
  methods <- c("cfa", "compare", "efa", "factors", "hierarchical", "invariance",
               "missing", "network", "power", "reliability", "scores", "screen", "validity")
  for (cls in methods) {
    topic <- paste0("plot.nomo_", cls)
    expect_false(is.null(utils::getS3method("plot", paste0("nomo_", cls), optional = TRUE)),
                 label = topic)
    types <- eval(formals(utils::getS3method("plot", paste0("nomo_", cls)))$type)
    examples <- nomo_test_rd_text(topic, "\\examples")
    for (type in types) {
      expect_true(grepl(sprintf("type = \"%s\"", type), examples, fixed = TRUE),
                  label = paste(topic, type))
    }
    expect_true(grepl("\\item{type}", nomo_test_rd_text(topic, "\\arguments"), fixed = TRUE),
                label = topic)
  }
  # Each score reference is credited to the work that states it (lit-15).
  expect_match(nomo_test_rd_text("plot.nomo_scores", "\\value"),
               "Gorsuch (1983, p. 260) judged a validity of about .80 adequate", fixed = TRUE)
  expect_match(nomo_test_rd_text("plot.nomo_scores", "\\value"),
               "Grice (2001) gives above .90", fixed = TRUE)
})


test_that("DESCRIPTION asks for the testthat the tests use", {
  # An installed DESCRIPTION wraps its fields, which can split a requirement.
  description <- gsub("\\s+", " ",
                      read.dcf(help_source_file("DESCRIPTION"), fields = "Suggests")[[1L]])
  expect_match(description, "testthat (>= 3.1.7)", fixed = TRUE)
  # local_mocked_bindings() needs testthat 3.1.7, so no test checks for it.
  files <- list.files(testthat::test_path(), pattern = "^test.*[.]R$", full.names = TRUE)
  guarded <- vapply(files, function(f) {
    any(grepl("exists(\"local_mocked_bindings\"", readLines(f, warn = FALSE), fixed = TRUE))
  }, logical(1))
  expect_false(any(guarded))
})
