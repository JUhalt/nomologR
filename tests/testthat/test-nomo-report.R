test_that("nomo_report validates workflow and output arguments", {
  run <- make_m9_minimal_run()

  expect_error(
    nomo_report(list()),
    "nomo_run"
  )

  expect_error(
    nomo_report(run, file = file.path(tempdir(), "report.pdf")),
    "HTML"
  )

  # `file` is required, so the checks that come after it need a path. None of
  # these calls gets as far as writing it.
  file <- tempfile(fileext = ".html")

  expect_error(
    nomo_report(run, file = file, title = ""),
    "title"
  )

  expect_error(
    nomo_report(run, file = file, max_table_rows = 0),
    "positive integer"
  )

  expect_error(
    nomo_report(run, file = file, include_plots = NA),
    "include_plots"
  )

  expect_false(file.exists(file))
})


test_that("nomo_report() has no default path and writes only where asked", {
  run <- make_m9_minimal_run()

  # No default: the formal is empty, where it used to be a file name in the
  # working directory.
  expect_identical(deparse(formals(nomo_report)$file), "")
  # `file` is the only argument that names a path, so no other argument can
  # write anywhere by default, and an existing file is not replaced by default.
  defaults <- formals(nomo_report)
  expect_identical(
    names(defaults),
    c("x", "file", "title", "include_plots", "include_session",
      "max_table_rows", "overwrite", "quiet", "apa_tables")
  )
  expect_identical(
    names(defaults)[vapply(defaults, is.character, logical(1))],
    "title"
  )
  expect_false(defaults$overwrite)

  scratch <- tempfile("nomo-report-wd-")
  dir.create(scratch)
  report_without_file <- function() {
    old <- setwd(scratch)
    on.exit(setwd(old), add = TRUE)
    nomo_report(run, include_plots = FALSE, include_session = FALSE)
  }

  # The error names the argument and suggests a path, and nothing is written
  # to the working directory.
  expect_error(report_without_file(), "`file` is required", fixed = TRUE)
  expect_error(report_without_file(), "no default path", fixed = TRUE)
  expect_error(report_without_file(), "file = \"report.html\"", fixed = TRUE)
  expect_length(list.files(scratch), 0L)
  unlink(scratch, recursive = TRUE)

  # A path given by position is still a path given.
  expect_error(nomo_report(run, file.path(tempdir(), "report.pdf")), "HTML or Word")
  # An object that is not a workflow is reported before the missing path.
  expect_error(nomo_report(list()), "nomo_run")
})


test_that("report helpers expose data, calls, and stage tables", {
  run <- make_m9_minimal_run()

  chars <- nomologR:::nomo_report_data_characteristics(run)
  expect_s3_class(chars, "data.frame")
  expect_equal(chars$n_cases, 5L)
  expect_equal(chars$candidate_items, 2L)

  calls <- nomologR:::nomo_report_calls(run)
  expect_length(calls, 1L)
  expect_match(nomologR:::nomo_report_call_code(run), "nomo_run")

  stages <- nomologR:::nomo_report_run_table(run, "stages")
  expect_equal(nrow(stages), 8L)
})


test_that("component table extraction covers M1 through M5 workflow results", {
  skip_on_cran()
  run <- make_m9_report_run()

  screen <- run$results$screen$WellBeing
  factors <- run$results$factors$WellBeing
  efa <- run$results$efa$WellBeing
  cfa <- run$results$cfa
  rel <- run$results$reliability
  val <- run$results$validity

  expect_gt(nrow(nomologR:::nomo_report_component_table(
    screen, "screen", "primary"
  )), 0L)

  expect_gt(nrow(nomologR:::nomo_report_component_table(
    factors, "factors", "primary"
  )), 0L)

  expect_gt(nrow(nomologR:::nomo_report_component_table(
    efa, "efa", "primary"
  )), 0L)

  expect_gt(nrow(nomologR:::nomo_report_component_table(
    cfa, "cfa", "primary"
  )), 0L)

  expect_gt(nrow(nomologR:::nomo_report_component_table(
    rel, "reliability", "primary"
  )), 0L)

  expect_gt(nrow(nomologR:::nomo_report_component_table(
    val, "validity", "primary"
  )), 0L)
})


test_that("matrix and list columns are converted to report-ready tables", {
  mat <- matrix(
    c(.8, .2, .1, .7),
    nrow = 2L,
    dimnames = list(c("i1", "i2"), c("F1", "F2"))
  )

  tab <- nomologR:::nomo_report_matrix_table(mat, "item")
  expect_equal(tab$item, c("i1", "i2"))

  list_tab <- tibble::tibble(
    id = 1:2,
    values = list(c("a", "b"), "c")
  )

  flat <- nomologR:::nomo_report_flatten_table(list_tab)
  expect_false(is.list(flat$values))
  expect_equal(flat$values[[1L]], "a; b")
})


test_that("report tables read as words, with the shared flags and a dash for blanks (#89, #144)", {
  labels <- nomologR:::nomo_report_column_labels
  expect_identical(
    labels(c("omega_ci_lower", "delta_cfi", "pct_missing", "p_value", "df", "n_items",
             "median_interitem_r", "sepc.all", "attention")),
    c("Omega CI lower", "Change in CFI", "% missing", "p", "df", "Number of items",
      "Median inter-item r", "Standardized EPC (all)", "Flag")
  )
  # Names that are not the package's own are left as written: a capital letter
  # (a factor), a single word with a digit (an item), or a protected name.
  expect_identical(labels(c("F1", "AVE", "ag1", "anxiety"), protected = "anxiety"),
                   c("F1", "AVE", "ag1", "anxiety"))

  tab <- tibble::tibble(
    item = c("ag1", "ag2", "ag3"),
    attention = c("KEEP", "REVIEW", "STRONG REVIEW"),
    loading = c(.8, NA, .3),
    note = c("", NA, "low"),
    converged = c(TRUE, FALSE, NA)
  )
  shown <- nomologR:::nomo_report_display_table(tab)
  dash <- nomologR:::nomo_report_blank
  expect_identical(names(shown), c("Item", "Flag", "Loading", "Note", "Converged"))
  # Flags in sentence case, as in a printed table; no flag is a blank cell.
  expect_identical(shown$Flag, c("", "Review", "Concern"))
  expect_identical(shown$Note, c(dash, dash, "low"))
  expect_identical(shown$Converged, c("yes", "no", dash))
  # Numbers are rounded for display by their kind, with the dash for missing.
  expect_identical(shown$Loading, c("0.80", dash, "0.30"))
  expect_identical(attr(shown, "role"), c("text", "status", "numeric", "text", "text"))
})


test_that("evidence trace keeps recommendations attached to source evidence", {
  skip_on_cran()
  run <- make_m9_report_run()
  trace <- nomologR:::nomo_report_evidence_trace(run)

  expect_gt(nrow(trace), 0L)
  expect_true(all(grepl("^E[0-9]{4}$", trace$evidence_id)))
  expect_true(all(c(
    "pipeline_component",
    "pipeline_scope",
    "metric",
    "observation",
    "recommendation"
  ) %in% names(trace)))

  flagged <- nomologR:::nomo_report_flagged_trace(run)
  if (nrow(flagged)) {
    expect_true(all(tolower(flagged$severity) %in% c("review", "concern")))
  }
})


test_that("component summaries and plot failures are non-destructive", {
  skip_on_cran()
  run <- make_m9_report_run()

  txt <- nomologR:::nomo_report_component_summary_text(
    run$results$cfa
  )
  expect_match(txt, "confirmatory", ignore.case = TRUE)

  p <- nomologR:::nomo_report_safe_plot(
    run$results$cfa,
    "fit"
  )
  expect_true(p$ok)
  expect_s3_class(p$plot, "ggplot")

  bad <- nomologR:::nomo_report_safe_plot(NULL, "fit")
  expect_false(bad$ok)
})


test_that("package version and citation tables are report-ready", {
  versions <- nomologR:::nomo_report_package_versions()
  expect_true(all(c("package", "version") %in% names(versions)))
  expect_true("nomologR" %in% versions$package)

  cites <- nomologR:::nomo_report_citations()
  expect_true(all(
    c("package", "installed_version", "citation") %in% names(cites)
  ))
  expect_true("nomologR" %in% cites$package)
})


test_that("deviation helper identifies explicit partial and post-hoc evidence", {
  run <- make_m9_minimal_run()

  run$results$invariance <- structure(
    list(
      fit_evidence = tibble::tibble(),
      ordered_categories = tibble::tibble(),
      partial = list(
        releases = tibble::tibble(
          level = "metric",
          syntax = "F =~ x2",
          rationale = "Researcher-specified release."
        )
      ),
      local_strain = tibble::tibble(),
      decision_log = tibble::tibble()
    ),
    class = c("nomo_invariance", "list")
  )

  run$results$network <- list(
    hypothesis_evidence = tibble::tibble(
      relation = "A -> B",
      confirmatory_status = "posthoc",
      concordance = "concordant"
    )
  )

  devs <- nomologR:::nomo_report_deviations(run)
  expect_equal(nrow(devs), 2L)
  expect_true(any(grepl("partial", devs$type)))
  expect_true(any(grepl("post hoc", devs$type)))
})


test_that("existing report is protected unless overwrite is explicit", {
  run <- make_m9_minimal_run()
  file <- withr::local_tempfile(fileext = ".html")
  writeLines("existing", file)

  expect_error(
    nomo_report(run, file = file),
    "already exists"
  )
})


test_that("report template preparation injects a safe dynamic title", {
  template <- withr::local_tempfile(fileext = ".Rmd")
  input <- withr::local_tempfile(fileext = ".Rmd")

  writeLines(
    c(
      "---",
      'title: "__NOMO_REPORT_TITLE__"',
      "---"
    ),
    template
  )

  nomologR:::nomo_report_prepare_template(
    template,
    input,
    'A "quoted" report title'
  )

  out <- paste(readLines(input, warn = FALSE), collapse = "\n")
  # Punctuation is written as character references, which pandoc reads back.
  expect_match(out, 'title: "A &#34;quoted&#34; report title"', fixed = TRUE)
  expect_false(grepl("__NOMO_REPORT_TITLE__", out, fixed = TRUE))
})

# ---- recovered from hygiene consolidation: test-nomo-report.R ----
# ---- consolidated from test-nomo-report-coverage.R ----

test_that("report helper edge cases remain explicit and non-destructive", {
  expect_equal(
    nrow(nomologR:::nomo_report_matrix_table(NULL)),
    0L
  )
  expect_equal(
    nrow(nomologR:::nomo_report_matrix_table(1:3)),
    0L
  )

  no_rownames <- matrix(1:4, nrow = 2L)
  rownames(no_rownames) <- NULL
  tab <- nomologR:::nomo_report_matrix_table(no_rownames)
  expect_equal(ncol(tab), 2L)

  expect_equal(
    nrow(nomologR:::nomo_report_flatten_table(NULL)),
    0L
  )
  expect_equal(
    nrow(nomologR:::nomo_report_flatten_table("not a table")),
    0L
  )

  list_tab <- tibble::tibble(
    id = 1:2,
    values = list(NULL, character())
  )
  flat <- nomologR:::nomo_report_flatten_table(list_tab)
  expect_equal(flat$values, c("", ""))
})


test_that("report validation catches malformed run objects and paths", {
  run <- make_m9_minimal_run()

  malformed <- run
  malformed$source_data <- NULL
  expect_error(
    nomologR:::nomo_report_validate_run(malformed),
    "source_data"
  )

  expect_error(
    nomologR:::nomo_report_validate_scalar_logical(c(TRUE, FALSE), "flag"),
    "TRUE"
  )
  expect_error(
    nomologR:::nomo_report_validate_scalar_logical("yes", "flag"),
    "TRUE"
  )

  expect_error(
    nomologR:::nomo_report_validate_file(character(), FALSE),
    "non-empty"
  )
  expect_error(
    nomologR:::nomo_report_validate_file(NA_character_, FALSE),
    "non-empty"
  )
  expect_error(
    nomologR:::nomo_report_validate_file("   ", FALSE),
    "non-empty"
  )

  file <- withr::local_tempfile(fileext = ".html")
  writeLines("existing", file)
  expect_true(
    nomologR:::nomo_report_validate_file(file, TRUE)
  )
})


test_that("component-list helper handles absent, unnamed, and workflow results", {
  run <- make_m9_minimal_run()

  expect_length(
    nomologR:::nomo_report_component_list(run, "unknown"),
    0L
  )

  run$results$cfa <- NULL
  expect_length(
    nomologR:::nomo_report_component_list(run, "cfa"),
    0L
  )

  run$results$screen <- list(
    structure(list(item_summary = tibble::tibble()), class = "dummy"),
    structure(list(item_summary = tibble::tibble()), class = "dummy")
  )
  unnamed <- nomologR:::nomo_report_component_list(run, "screen")
  expect_equal(names(unnamed), c("scope_1", "scope_2"))

  run$results$cfa <- list(fit_evidence = tibble::tibble(metric = "CFI"))
  workflow <- nomologR:::nomo_report_component_list(run, "cfa")
  expect_equal(names(workflow), "workflow")
})


test_that("component summary helper preserves fallback behavior", {
  expect_equal(
    nomologR:::nomo_report_component_summary_text(NULL),
    "No component result is available."
  )

  # Register synthetic S3 methods explicitly. Defining methods only inside a
  # test_that() frame is not sufficient for reliable S3 dispatch from package
  # namespace code.
  registerS3method(
    "summary",
    "nomo_report_summary_boom",
    function(object, ...) stop("summary failed"),
    envir = asNamespace("base")
  )
  registerS3method(
    "print",
    "nomo_report_summary_boom",
    function(x, ...) {
      cat("fallback print")
      invisible(x)
    },
    envir = asNamespace("base")
  )

  obj <- structure(list(), class = "nomo_report_summary_boom")
  expect_match(
    nomologR:::nomo_report_component_summary_text(obj),
    "fallback print"
  )

  registerS3method(
    "summary",
    "nomo_report_double_boom",
    function(object, ...) stop("summary failed"),
    envir = asNamespace("base")
  )
  registerS3method(
    "print",
    "nomo_report_double_boom",
    function(x, ...) stop("print failed"),
    envir = asNamespace("base")
  )

  obj2 <- structure(list(), class = "nomo_report_double_boom")
  expect_match(
    nomologR:::nomo_report_component_summary_text(obj2),
    "Summary unavailable"
  )
})


test_that("data characteristics cover split roles, missingness, and empty item overlap", {
  dat <- data.frame(
    i1 = c(1, 2, NA, 4, 5, 6, 7, 8, 9, 10),
    i2 = 10:1,
    extra = letters[1:10]
  )

  run <- make_m9_minimal_run()
  run$scales <- list(S = c("i1", "i2"))
  run$source_data <- nomo_split(
    dat,
    validation_prop = .40,
    seed = 99L
  )
  run$sample_design <- "calibration_validation"

  chars <- nomologR:::nomo_report_data_characteristics(run)
  expect_equal(nrow(chars), 2L)
  expect_equal(
    chars$role,
    c("calibration / exploratory", "validation / confirmatory")
  )
  expect_equal(sum(chars$n_cases), 10L)
  expect_true(sum(chars$candidate_item_missing_cells) >= 1L)

  run$scales <- list(S = c("not_present"))
  no_overlap <- nomologR:::nomo_report_data_characteristics(run)
  expect_true(all(no_overlap$candidate_items == 0L))
  expect_true(all(is.na(no_overlap$candidate_item_missing_pct)))

  run$source_data <- "invalid source data"
  expect_equal(
    nrow(nomologR:::nomo_report_data_characteristics(run)),
    0L
  )
})


test_that("call history and run-table helpers fail closed", {
  run <- make_m9_minimal_run()

  # Without a history, the run's own call is the history.
  run$call_history <- NULL
  expect_length(nomologR:::nomo_report_calls(run), 1L)

  run$call <- NULL
  expect_length(nomologR:::nomo_report_calls(run), 0L)

  expect_equal(
    nrow(nomologR:::nomo_report_run_table(run, "not_a_real_table")),
    0L
  )
})


test_that("component-table helper covers alternate M1 through M5 report views", {
  skip_on_cran()
  run <- make_m9_report_run()

  screen <- run$results$screen$WellBeing
  factors <- run$results$factors$WellBeing
  efa <- run$results$efa$WellBeing
  cfa <- run$results$cfa
  rel <- run$results$reliability
  val <- run$results$validity

  expect_s3_class(
    nomologR:::nomo_report_component_table(screen, "screen", "relationships"),
    "data.frame"
  )
  expect_s3_class(
    nomologR:::nomo_report_component_table(screen, "screen", "cases"),
    "data.frame"
  )
  expect_s3_class(
    nomologR:::nomo_report_component_table(screen, "screen", "decision_log"),
    "data.frame"
  )

  for (type in c("criteria", "adequacy", "concordance", "decision_log")) {
    expect_s3_class(
      nomologR:::nomo_report_component_table(factors, "factors", type),
      "data.frame"
    )
  }

  for (type in c(
    "pattern", "factor_correlations", "residuals", "decision_log"
  )) {
    expect_s3_class(
      nomologR:::nomo_report_component_table(efa, "efa", type),
      "data.frame"
    )
  }

  for (type in c(
    "loadings", "factor_correlations", "heywood", "residuals",
    "modification_indices", "decision_log"
  )) {
    expect_s3_class(
      nomologR:::nomo_report_component_table(cfa, "cfa", type),
      "data.frame"
    )
  }

  for (type in c("alpha_status", "ci_status", "decision_log")) {
    expect_s3_class(
      nomologR:::nomo_report_component_table(rel, "reliability", type),
      "data.frame"
    )
  }

  for (type in c("discriminant", "htmt_status", "decision_log")) {
    expect_s3_class(
      nomologR:::nomo_report_component_table(val, "validity", type),
      "data.frame"
    )
  }

  expect_equal(
    nrow(nomologR:::nomo_report_component_table(cfa, "unknown", "primary")),
    0L
  )
  expect_equal(
    nrow(nomologR:::nomo_report_component_table(NULL, "cfa", "primary")),
    0L
  )
})


test_that("the adequacy table says its Bartlett value is a p value (#145)", {
  skip_on_cran()
  factors <- make_m9_report_run()$results$factors$WellBeing
  adequacy <- nomologR:::nomo_report_component_table(factors, "factors", "adequacy")
  expect_identical(adequacy$metric, c("KMO", "Bartlett's test, p"))
  shown <- nomologR:::nomo_report_display_table(adequacy)
  expect_identical(shown$Value[[2L]], "< .001")
  # The stored table keeps its own name for the row.
  expect_identical(nomo_table(factors, "adequacy")$metric[[2L]], "Bartlett")
})


test_that("optional M7 and M6 branches are reportable through common helpers", {
  skip_on_cran()
  run <- make_m9_full_report_run()
  expect_identical(run$status, "complete")

  inv <- run$results$invariance
  net <- run$results$network

  for (type in c(
    "primary", "categories", "partial", "local_strain", "decision_log"
  )) {
    expect_s3_class(
      nomologR:::nomo_report_component_table(inv, "invariance", type),
      "data.frame"
    )
  }

  for (type in c(
    "primary", "fit", "measurement", "relations", "replication",
    "decision_log"
  )) {
    expect_s3_class(
      nomologR:::nomo_report_component_table(net, "network", type),
      "data.frame"
    )
  }

  expect_equal(
    names(nomologR:::nomo_report_component_list(run, "invariance")),
    "workflow"
  )
  expect_equal(
    names(nomologR:::nomo_report_component_list(run, "network")),
    "workflow"
  )
})


test_that("empty evidence traces and revision decisions remain auditable", {
  run <- make_m9_minimal_run()
  run$results$screen <- list()
  run$results$factors <- list()
  run$results$efa <- list()

  trace <- nomologR:::nomo_report_evidence_trace(run)
  expect_equal(nrow(trace), 0L)
  expect_true("evidence_id" %in% names(trace))

  flagged <- nomologR:::nomo_report_flagged_trace(run)
  expect_equal(nrow(flagged), 0L)

  run$decision_log <- tibble::tibble(
    id = "measurement_model",
    stage = "measurement_review",
    scope = "measurement_model",
    observation = "",
    reason = "",
    options = "",
    consequence = "",
    decision = "revise",
    rationale = "Theory requires a substantively revised model.",
    source = "researcher_decision"
  )

  devs <- nomologR:::nomo_report_deviations(run)
  expect_equal(nrow(devs), 1L)
  expect_equal(devs$type, "workflow deviation/revision decision")
  expect_equal(devs$detail, "revise")
})


test_that("safe plotting covers default and error paths", {
  skip_on_cran()
  run <- make_m9_report_run()

  default_plot <- nomologR:::nomo_report_safe_plot(
    run$results$reliability
  )
  expect_true(default_plot$ok)

  bad <- nomologR:::nomo_report_safe_plot(list())
  expect_false(bad$ok)
  expect_true(nzchar(bad$message))
})


test_that("citation sanitization removes angle-bracket URL artifacts", {
  txt <- paste(
    "Uhalt J (2026). nomologR.",
    "<https://github.com/JUhalt/nomologR>",
    "See also <https://example.org/path>."
  )

  clean <- nomologR:::nomo_report_sanitize_citation_text(txt)

  expect_false(grepl("<https://", clean, fixed = TRUE))
  expect_false(grepl(">%", clean, fixed = TRUE))
  expect_match(
    clean,
    "https://github.com/JUhalt/nomologR",
    fixed = TRUE
  )
  expect_match(clean, "https://example.org/path", fixed = TRUE)
  expect_identical(
    nomologR:::nomo_report_sanitize_citation_text("_\\texttt{semTools}: Useful tools_"),
    "_semTools: Useful tools_"
  )

  expect_equal(
    nomologR:::nomo_report_sanitize_citation_text(character()),
    character()
  )
})


test_that("the citations table gives each reference without R's header or BibTeX (#89)", {
  entries <- c(
    utils::bibentry("Manual", title = "examplepkg: An Example", author = "Ann Author",
                    year = "2026", note = "R package version 1.2.3",
                    url = "https://example.org/examplepkg"),
    utils::bibentry("Article", title = "An example article", author = "Ann Author",
                    journal = "Journal of Examples", year = "2025", volume = "4", pages = "1--9")
  )
  cites <- nomologR:::nomo_report_citations(
    packages = "examplepkg",
    namespace_available = function(pkg) TRUE,
    citation_fun = function(pkg) entries,
    version_fun = function(pkg) "1.2.3"
  )
  text <- cites$citation[[1L]]
  expect_match(text, "examplepkg: An Example", fixed = TRUE)
  expect_match(text, "An example article", fixed = TRUE)
  expect_match(text, "https://example.org/examplepkg", fixed = TRUE)
  expect_false(grepl("@Manual|@Article|BibTeX|To cite", text))
  expect_false(grepl("\n", text, fixed = TRUE))
})


test_that("template preparation rejects missing or duplicate title markers", {
  missing <- withr::local_tempfile(fileext = ".Rmd")
  duplicate <- withr::local_tempfile(fileext = ".Rmd")
  out <- withr::local_tempfile(fileext = ".Rmd")

  writeLines(c("---", 'title: "ordinary"', "---"), missing)
  expect_error(
    nomologR:::nomo_report_prepare_template(missing, out, "Title"),
    "exactly one title marker"
  )

  writeLines(
    c(
      "---",
      'title: "__NOMO_REPORT_TITLE__"',
      'title: "__NOMO_REPORT_TITLE__"',
      "---"
    ),
    duplicate
  )
  expect_error(
    nomologR:::nomo_report_prepare_template(duplicate, out, "Title"),
    "exactly one title marker"
  )
})

# ---- consolidated from test-nomo-report-render.R ----
test_that("nomo_report renders a polished self-contained HTML archive when Pandoc is available", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  skip_if_not(rmarkdown::pandoc_available())

  run <- make_m9_minimal_run()
  file <- tempfile(fileext = ".html")

  out <- nomo_report(
    run,
    file = file,
    title = "M9 render fixture",
    include_plots = FALSE,
    include_session = FALSE,
    quiet = TRUE
  )

  expect_true(file.exists(out))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")

  expect_match(
    html,
    'id="researcher-inputs-and-data-characteristics"',
    fixed = TRUE
  )
  expect_match(html, 'id="decision-log"', fixed = TRUE)
  expect_match(html, 'id="methods-and-citations"', fixed = TRUE)
  expect_match(html, 'id="methods-used-in-this-workflow"', fixed = TRUE)
  expect_match(html, 'id="method-references"', fixed = TRUE)
  expect_match(html, 'id="software"', fixed = TRUE)
  expect_match(html, 'id="full-evidence-trace"', fixed = TRUE)
  expect_match(html, "Report boundary", fixed = TRUE)

  # The custom report title should replace the generic template title.
  expect_match(html, "<title>M9 render fixture</title>", fixed = TRUE)
  expect_false(grepl(
    "<title>nomologR reproducible analysis report</title>",
    html,
    fixed = TRUE
  ))

  # Tables must be actual HTML, not escaped literal code output.
  expect_match(
    html,
    '<table class="table table-striped table-condensed nomo-table">',
    fixed = TRUE
  )
  expect_match(html, '<div class="table-responsive">', fixed = TRUE)
  expect_false(grepl(
    '&lt;table class=&quot;table table-striped table-condensed nomo-table&quot;&gt;',
    html,
    fixed = TRUE
  ))

  # The report is intended to be archiveable without a MathJax network request.
  expect_false(grepl("MathJax.js", html, fixed = TRUE))

  # The run paused before the optional stages, so the report does not say
  # they were requested and left incomplete (#145).
  expect_match(html, "Measurement invariance was not reached in this workflow.",
               fixed = TRUE)
  expect_match(html, "The nomological-network stage was not reached in this workflow.",
               fixed = TRUE)
  expect_false(grepl("invariance was not completed", html, fixed = TRUE))
  # The measurement stages after the pause are described alike; the EFA, at
  # which the run paused for a decision, was reached and is not completed.
  for (what in c("CFA", "Reliability evidence", "Convergent/discriminant evidence")) {
    expect_match(html, paste(what, "was not reached in this workflow."), fixed = TRUE)
    expect_false(grepl(paste(what, "was not completed"), html, fixed = TRUE))
  }
  expect_match(html, "EFA was not completed in this workflow.", fixed = TRUE)
})


test_that("a stage with no result was not reached, or was not completed (#145)", {
  stages <- tibble::tibble(stage = c("efa", "cfa"), status = c("failed", "not_started"))
  note <- nomologR:::nomo_report_stage_note
  expect_identical(note(stages, "cfa", "CFA"), "CFA was not reached in this workflow.")
  expect_identical(note(stages, "efa", "EFA"), "EFA was not completed in this workflow.")
  # Without a stages table to read, nothing says the stage was never started.
  expect_identical(note(nomologR:::nomo_report_empty_table(), "cfa", "CFA"),
                   "CFA was not completed in this workflow.")
})


test_that("nomo_report can overwrite intentionally", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  skip_if_not(rmarkdown::pandoc_available())

  run <- make_m9_minimal_run()
  file <- tempfile(fileext = ".html")
  writeLines("old", file)

  out <- nomo_report(
    run,
    file = file,
    include_plots = FALSE,
    include_session = FALSE,
    overwrite = TRUE,
    quiet = TRUE
  )

  expect_true(file.exists(out))
  expect_gt(file.info(out)$size, 1000)
})


test_that("nomo_report creates nested output directories", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  skip_if_not(rmarkdown::pandoc_available())

  run <- make_m9_minimal_run()
  root <- tempfile("nomo-report-dir-")
  file <- file.path(root, "nested", "audit.html")

  expect_false(dir.exists(dirname(file)))

  out <- nomo_report(
    run,
    file = file,
    include_plots = FALSE,
    include_session = FALSE,
    quiet = TRUE
  )

  expect_true(file.exists(out))
  expect_true(dir.exists(dirname(file)))
})


test_that("full optional-branch report renders invariance and network evidence", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  skip_if_not(rmarkdown::pandoc_available())

  run <- make_m9_full_report_run()
  file <- tempfile(fileext = ".html")

  out <- nomo_report(
    run,
    file = file,
    title = "Full M9 branch fixture",
    include_plots = FALSE,
    include_session = TRUE,
    quiet = TRUE
  )

  expect_true(file.exists(out))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")

  expect_match(html, 'id="measurement-invariance"', fixed = TRUE)
  expect_match(html, 'id="nomological-network"', fixed = TRUE)

  # Pandoc may wrap visible heading text across physical HTML lines. Stable
  # heading IDs are the rendering contract we care about.
  expect_match(
    html,
    'id="local-equality-constraint-strain"',
    fixed = TRUE
  )
  expect_match(
    html,
    'id="theory-specified-relation-evidence"',
    fixed = TRUE
  )
  expect_match(html, 'id="session-information"', fixed = TRUE)

  expect_false(grepl("MathJax.js", html, fixed = TRUE))
  # Self-contained HTML can contain percent-encoded characters inside
# bundled third-party JavaScript and CSS. Strip those assets before
# checking report-visible HTML for encoded arrows.
report_html <- gsub(
  "(?is)<script\\b[^>]*>.*?</script>",
  "",
  html,
  perl = TRUE
)

report_html <- gsub(
  "(?is)<style\\b[^>]*>.*?</style>",
  "",
  report_html,
  perl = TRUE
)

expect_false(
  grepl("%3E", report_html, fixed = TRUE)
)
})


# Edge cases and failure paths ------------------------------------------------
#
# Moved from test-regressions.R (#36). These tests were consolidated during
# pre-v0.1 hardening and exercise defensive branches, sometimes through
# internal helpers directly.

test_that("closeout: report table helpers return schema-correct empty fallbacks", {
  skip_on_cran()
  m <- matrix(1:4, 2, 2)
  flat <- nomologR:::nomo_report_flatten_table(m)
  expect_s3_class(flat, "data.frame")

  run <- make_m9_full_report_run()
  stages <- c(
    "screen", "factors", "efa", "cfa",
    "reliability", "validity", "invariance", "network"
  )

  for (stage in stages) {
    comps <- nomologR:::nomo_report_component_list(run, stage)
    if (length(comps)) {
      empty <- nomologR:::nomo_report_component_table(
        comps[[1L]],
        stage = stage,
        type = "not_a_real_table"
      )
      expect_equal(nrow(empty), 0L)
    }
  }
})


test_that("closeout: report deviations cover sparse post-hoc and workflow-decision schemas", {
  run <- make_m9_minimal_run()
  run$results$network <- list(
    hypothesis_evidence = tibble::tibble(
      confirmatory_status = "post_hoc_exploratory"
    )
  )
  run$decision_log <- tibble::tibble(
    id = "post_decision",
    decision = "revise"
  )

  dev <- nomologR:::nomo_report_deviations(run)
  expect_true(any(dev$type == "post hoc nomological relation"))
  expect_true(any(dev$type == "workflow deviation/revision decision"))
})


test_that("closeout: report package-version and citation helpers expose package metadata", {
  versions <- nomologR:::nomo_report_package_versions()
  expect_s3_class(versions, "data.frame")
  expect_true(all(c("package", "version") %in% names(versions)))
  expect_true("nomologR" %in% versions$package)

  cites <- nomologR:::nomo_report_citations()
  expect_s3_class(cites, "data.frame")
  expect_true(all(c("package", "installed_version", "citation") %in% names(cites)))
  expect_true("nomologR" %in% cites$package)
})


test_that("closeout: report development-template fallback and missing-template guard are explicit", {

  dev_root <- withr::local_tempdir(pattern = "nomo-report-dev-")

  dev_template <- file.path(
    dev_root,
    "inst",
    "rmarkdown",
    "nomo-report.Rmd"
  )

  dir.create(
    dirname(dev_template),
    recursive = TRUE,
    showWarnings = FALSE
  )

  writeLines(
    'title: "__NOMO_REPORT_TITLE__"',
    dev_template
  )

  path <- nomologR:::nomo_report_template_path(
    installed = "",
    development = dev_template
  )

  expect_identical(path, dev_template)
  expect_true(file.exists(path))

  missing_template <- file.path(
    tempfile("nomo-report-missing-"),
    "inst",
    "rmarkdown",
    "nomo-report.Rmd"
  )

  expect_error(
    nomologR:::nomo_report_template_path(
      installed = "",
      development = missing_template
    ),
    "Could not locate"
  )
})


test_that("closeout: report template preparation fails closed when copy is impossible", {
  src <- withr::local_tempfile(fileext = ".Rmd")
  writeLines('title: "__NOMO_REPORT_TITLE__"', src)
  impossible <- file.path(tempfile(), "child", "report.Rmd")
  expect_error(
    suppressWarnings(
      nomologR:::nomo_report_prepare_template(src, impossible, "Title")
    ),
    "Could not prepare"
  )
})


test_that("closeout: report rendering dependency and output-directory guards are explicit", {
  skip_on_cran()

  run <- make_m9_report_run()

  # The directory is checked after rmarkdown, knitr and pandoc are, so they
  # are reported as present: the check is reached where one of them is missing
  # and stops before anything is rendered.
  testthat::local_mocked_bindings(
    nomo_report_namespace_available = function(pkg) TRUE,
    nomo_report_pandoc_available = function() TRUE,
    .package = "nomologR"
  )

  bad_parent <- withr::local_tempfile()
  writeLines("not a directory", bad_parent)
  out <- file.path(bad_parent, "report.html")
  expect_error(
    nomo_report(run, file = out, overwrite = TRUE, quiet = TRUE),
    "Could not create report output directory"
  )
})


test_that("closeout B: report deviation extraction handles sparse partial and workflow-decision schemas", {
  x <- make_m9_minimal_run()
  x$results$invariance <- structure(list(), class = "synthetic_invariance")
  x$results$network <- NULL
  x$decision_log <- tibble::tibble()

  testthat::local_mocked_bindings(
    nomo_table = function(object, type, ...) {
      if (identical(type, "partial")) {
        return(tibble::tibble(syntax = "x1 ~ 1"))
      }
      tibble::tibble()
    },
    .package = "nomologR"
  )

  partial <- nomologR:::nomo_report_deviations(x)
  expect_identical(partial$scope[[1L]], "")
  expect_identical(partial$rationale[[1L]], "")
  expect_identical(partial$detail[[1L]], "syntax: x1 ~ 1")

  x2 <- make_m9_minimal_run()
  x2$results$invariance <- NULL
  x2$results$network <- NULL
  x2$decision_log <- tibble::tibble(id = "posthoc_deviation")

  workflow <- nomologR:::nomo_report_deviations(x2)
  expect_equal(nrow(workflow), 1L)
  expect_identical(workflow$detail[[1L]], "")
  expect_identical(workflow$rationale[[1L]], "")
})


test_that("closeout B: report package metadata helpers can represent unavailable packages and citation failures", {
  # nomo_report_pandoc_available() asks rmarkdown, a suggested package.
  skip_if_not_installed("rmarkdown")
  missing <- nomologR:::nomo_report_package_versions(
    packages = "definitely_not_a_real_nomologr_package",
    namespace_available = function(pkg) FALSE
  )
  expect_identical(missing$version[[1L]], "not installed")

  missing_citation <- nomologR:::nomo_report_citations(
    packages = "definitely_not_a_real_nomologr_package",
    namespace_available = function(pkg) FALSE
  )
  expect_identical(
    missing_citation$installed_version[[1L]],
    "not installed"
  )

  failed_citation <- nomologR:::nomo_report_citations(
    packages = "nomologR",
    namespace_available = function(pkg) TRUE,
    citation_fun = function(pkg) stop("synthetic citation failure"),
    version_fun = function(pkg) "0.0.0"
  )
  expect_match(
    failed_citation$citation[[1L]],
    "Citation unavailable: synthetic citation failure",
    fixed = TRUE
  )

  expect_true(nomologR:::nomo_report_namespace_available("base"))
  expect_type(nomologR:::nomo_report_pandoc_available(), "logical")
})


test_that("closeout B: report dependency guards distinguish rmarkdown, knitr, and Pandoc", {
  skip_on_cran()

  run <- make_m9_report_run()

  testthat::local_mocked_bindings(
    nomo_report_namespace_available = function(pkg) FALSE,
    .package = "nomologR"
  )
  expect_error(
    nomo_report(
      run,
      file = tempfile(fileext = ".html"),
      overwrite = TRUE
    ),
    "requires the suggested package `rmarkdown`"
  )

  testthat::local_mocked_bindings(
    nomo_report_namespace_available = function(pkg) {
      !identical(pkg, "knitr")
    },
    .package = "nomologR"
  )
  expect_error(
    nomo_report(
      run,
      file = tempfile(fileext = ".html"),
      overwrite = TRUE
    ),
    "requires the suggested package `knitr`"
  )

  testthat::local_mocked_bindings(
    nomo_report_namespace_available = function(pkg) TRUE,
    nomo_report_pandoc_available = function() FALSE,
    .package = "nomologR"
  )
  expect_error(
    nomo_report(
      run,
      file = tempfile(fileext = ".html"),
      overwrite = TRUE
    ),
    "Pandoc is required"
  )
})


test_that("nomo_report isolates knitr state only while knitting (#40)", {
  skip_if_not_installed("knitr")

  saved_chunk <- knitr::opts_chunk$get()
  saved_options <- options(
    knitr.in.progress = NULL,
    knitr.duplicate.label = NULL
  )
  on.exit(
    {
      options(saved_options)
      knitr::opts_chunk$restore(saved_chunk)
    },
    add = TRUE
  )

  # The state is isolated for the length of the function that asks for it, as
  # nomo_report() does, and comes back when that function exits: the helper
  # registers the restore in its caller's frame and hands nothing back to run.
  rendering <- function(fail = FALSE) {
    isolated <- nomologR:::nomo_report_isolate_knitr()
    if (fail) stop("the render stopped part-way")
    list(
      isolated = isolated,
      duplicate_label = getOption("knitr.duplicate.label"),
      dev = knitr::opts_chunk$get("dev"),
      comment = knitr::opts_chunk$get("comment"),
      fig_width = knitr::opts_chunk$get("fig.width")
    )
  }

  # Outside a knit there is no shared state to protect, so nothing is touched.
  knitr::opts_chunk$set(comment = "#>")
  outside <- rendering()
  expect_false(outside$isolated)
  expect_null(outside$duplicate_label)
  expect_identical(outside$comment, "#>")
  expect_null(getOption("knitr.duplicate.label"))
  expect_identical(knitr::opts_chunk$get("comment"), "#>")

  # Inside a knit the report is rendered with knitr's defaults, which its own
  # template then sets for itself, so the caller's chunk options cannot reach
  # it and duplicate chunk labels across the two documents are allowed.
  knitr::opts_chunk$restore()
  options(knitr.in.progress = TRUE)
  knitr::opts_chunk$set(dev = "svg", fig.width = 3.1, comment = "#>")

  inside <- rendering()
  expect_true(inside$isolated)
  expect_identical(inside$duplicate_label, "allow")
  expect_null(inside$dev)
  expect_identical(inside$comment, "##")
  expect_equal(inside$fig_width, 7)

  # The caller's state is back once the function has returned, including an
  # unset duplicate-label option.
  caller_state_is_back <- function() {
    expect_null(getOption("knitr.duplicate.label"))
    expect_identical(knitr::opts_chunk$get("dev"), "svg")
    expect_equal(knitr::opts_chunk$get("fig.width"), 3.1)
    expect_identical(knitr::opts_chunk$get("comment"), "#>")
  }
  caller_state_is_back()

  # It comes back when the function stops with an error too.
  expect_error(rendering(fail = TRUE), "the render stopped part-way", fixed = TRUE)
  caller_state_is_back()

  # An option the caller had set is put back as it was, not unset.
  options(knitr.duplicate.label = "deny")
  expect_identical(rendering()$duplicate_label, "allow")
  expect_identical(getOption("knitr.duplicate.label"), "deny")
})


test_that("no function restores an option that another function changed", {
  # options() is changed in two places of R/. Each restores it where it changes
  # it: with on.exit() on the next line, or through withr, which registers the
  # restore itself. An installed package keeps no R sources, so the check runs
  # from the source tree only.
  source_dir <- testthat::test_path("..", "..", "R")
  skip_if_not(file.exists(file.path(source_dir, "nomo_report.R")))
  for (file in list.files(source_dir, pattern = "[.]R$", full.names = TRUE)) {
    code <- sub("#.*$", "", readLines(file, warn = FALSE, encoding = "UTF-8"))
    bare <- grep("(^|[^_.[:alnum:]:])options[(]", code)
    saved <- grep("<- options[(]", code)
    # A bare call is either the save, followed at once by its on.exit(), or
    # the restore inside that on.exit().
    for (at in saved) {
      expect_match(code[[at + 1L]], "on.exit(options(", fixed = TRUE,
                   label = paste0(basename(file), ":", at + 1L))
    }
    expect_setequal(bare, c(saved, saved + 1L))
  }
})


test_that("nomo_report renders from inside a knitted document (#40)", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  skip_if_not(rmarkdown::pandoc_available())

  run <- make_m9_report_run()

  dir <- tempfile("nomo-nested-report-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)

  # A calling document with no workaround of any kind: it reuses a chunk label
  # the report template also uses, and sets chunk options that would replace
  # the report's figures with an image format its template never asked for.
  #
  # The calling document sets `dev = "svg"` but never draws a figure of its
  # own, deliberately. What is under test is what reaches the report, and
  # svg() is not operational everywhere: on a macOS runner without cairo it
  # falls back to PNG for the file while still writing the .svg name into
  # the markdown, so a figure here would fail pandoc for a reason that has
  # nothing to do with nomo_report().
  outer <- file.path(dir, "outer.Rmd")
  writeLines(
    r"(---
title: "Thesis chapter"
output: html_document
---

```{r setup, include = FALSE}
knitr::opts_chunk$set(dev = "svg", fig.width = 3.1, comment = "#>")
duplicate_label_before <- getOption("knitr.duplicate.label")
```

```{r report}
inner_file <- nomo_report(
  run,
  file = file.path(report_dir, "nested.html"),
  include_session = FALSE,
  quiet = TRUE
)

caller_state <- list(
  dev = knitr::opts_chunk$get("dev"),
  fig_width = knitr::opts_chunk$get("fig.width"),
  comment = knitr::opts_chunk$get("comment"),
  duplicate_label_restored = identical(
    getOption("knitr.duplicate.label"),
    duplicate_label_before
  )
)
```
)",
    outer
  )

  # The calling document's code uses base R and what it is given here, so its
  # environment need not reach the global one.
  envir <- new.env(parent = baseenv())
  envir$run <- run
  envir$report_dir <- dir
  envir$nomo_report <- nomo_report

  # On a macOS runner without XQuartz, R warns while this document is rendered
  # that it cannot load R_X11.so. The render needs no X11, so that warning
  # alone is muffled; any other warning still reaches the test.
  outer_html <- withCallingHandlers(
    rmarkdown::render(
      outer,
      output_dir = dir,
      intermediates_dir = dir,
      envir = envir,
      quiet = TRUE
    ),
    warning = function(w) {
      if (grepl("R_X11", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )

  # The nested render succeeds and keeps its own figures.
  expect_true(file.exists(envir$inner_file))
  inner <- paste(readLines(envir$inner_file, warn = FALSE), collapse = "\n")
  png_figures <- gregexpr("data:image/png;base64", inner, fixed = TRUE)[[1]]
  expect_gt(sum(png_figures > 0L), 0L)
  expect_false(grepl("Plot unavailable", inner, fixed = TRUE))

  # Pandoc wraps long heading lines, so compare on normalized whitespace.
  inner_text <- gsub("\\s+", " ", inner)
  expect_true(grepl("Methods and citations", inner_text, fixed = TRUE))

  # Rendering the report leaves the calling document's state as it found it.
  expect_identical(envir$caller_state$dev, "svg")
  expect_equal(envir$caller_state$fig_width, 3.1)
  expect_identical(envir$caller_state$comment, "#>")
  expect_true(envir$caller_state$duplicate_label_restored)
  expect_true(file.exists(outer_html))
})


# Word output (#35) ------------------------------------------------------------

test_that("the output format follows the file extension", {
  # A Word format comes from rmarkdown, a suggested package.
  skip_if_not_installed("rmarkdown")
  expect_null(nomologR:::nomo_report_output_format("report.html"))
  expect_null(nomologR:::nomo_report_output_format("report.HTM"))

  word <- nomologR:::nomo_report_output_format("report.docx")
  expect_s3_class(word, "rmarkdown_output_format")
  expect_identical(word$pandoc$to, "docx")
  # Its tables take APA's rules from the package's reference document (#145).
  at <- match("--reference-doc", word$pandoc$args)
  expect_false(is.na(at))
  expect_identical(normalizePath(word$pandoc$args[[at + 1L]], winslash = "/"),
                   normalizePath(nomologR:::nomo_apa_reference_docx(), winslash = "/"))
})


test_that("an unsupported extension names both supported formats", {
  run <- make_m9_minimal_run()
  file <- file.path(tempdir(), "report.pdf")
  expect_error(nomo_report(run, file = file), "HTML or Word")
  expect_error(nomo_report(run, file = file), ".docx", fixed = TRUE)
})


test_that("a Word report keeps every table and the interpretation contract", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  skip_if_not(rmarkdown::pandoc_available())

  run <- make_m9_report_run()
  dir <- tempfile("nomo-word-report-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)

  docx <- nomo_report(run, file = file.path(dir, "report.docx"),
                      include_session = FALSE, quiet = TRUE)
  html <- nomo_report(run, file = file.path(dir, "report.html"),
                      include_session = FALSE, quiet = TRUE)
  expect_true(file.exists(docx))

  unz <- file.path(dir, "unz")
  utils::unzip(docx, exdir = unz)
  xml <- paste(readLines(file.path(unz, "word", "document.xml"), warn = FALSE,
                         encoding = "UTF-8"), collapse = "\n")
  text <- gsub("<[^>]+>", "", xml)

  # Pandoc drops raw HTML when writing Word, so a template that wrote HTML
  # tables would produce a report with none. Count the data tables in the HTML
  # report, leaving out the embedded scripts, which contain "<table" strings.
  body <- paste(readLines(html, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  body <- gsub("(?s)<script[^>]*>.*?</script>", "", body, perl = TRUE)
  n_html <- lengths(regmatches(body, gregexpr("<table", body, fixed = TRUE)))
  n_word <- lengths(regmatches(xml, gregexpr("<w:tbl>", xml, fixed = TRUE)))
  expect_gt(n_word, 0L)
  expect_identical(n_word, n_html)

  # The contract is the report's statement of what it does not do; losing it in
  # Word would remove the package's core disclaimer from the document.
  expect_true(grepl("Interpretation contract", text, fixed = TRUE))
  expect_true(grepl("Methods and citations", text, fixed = TRUE))

  # Nothing HTML-specific reaches the Word text.
  expect_false(grepl("&amp;amp;", xml, fixed = TRUE))
  expect_false(grepl("&lt;div", xml, fixed = TRUE))
  expect_false(grepl("&lt;details", xml, fixed = TRUE))
})


test_that("each scale keeps its heading after the plot before it (#89)", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  skip_if_not(rmarkdown::pandoc_available())

  # Two scales, paused before EFA: the item audit and factor retention each
  # draw a plot per scale, and careless responding follows the last one.
  set.seed(8901L)
  n <- 240L
  f <- rnorm(n)
  g <- .4 * f + sqrt(1 - .4^2) * rnorm(n)
  dat <- data.frame(
    a1 = .80 * f + rnorm(n, sd = .60), a2 = .75 * f + rnorm(n, sd = .65),
    a3 = .70 * f + rnorm(n, sd = .70), b1 = .80 * g + rnorm(n, sd = .60),
    b2 = .75 * g + rnorm(n, sd = .65), b3 = .70 * g + rnorm(n, sd = .70)
  )
  run <- nomo_run(
    dat,
    scales = list(Alpha = c("a1", "a2", "a3"), Beta = c("b1", "b2", "b3")),
    settings = list(
      factors = list(criterion_set = "minimal", n_iter = 10L, seed = 2026L),
      screen = list(effort = TRUE)
    )
  )

  dir <- tempfile("nomo-headings-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)

  html_file <- nomo_report(run, file = file.path(dir, "report.html"),
                           include_session = FALSE, quiet = TRUE)
  html <- paste(readLines(html_file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  # Pandoc numbers repeated heading IDs, so the second section's scale
  # headings carry a "-1" suffix.
  # grepl() rather than expect_match(), whose failure message would print the
  # whole self-contained report.
  for (id in c("scale-alpha", "scale-beta", "scale-alpha-1", "scale-beta-1",
               "careless-responding")) {
    expect_true(grepl(sprintf('id="%s"', id), html, fixed = TRUE), label = id)
  }
  expect_false(grepl("## Scale:", html, fixed = TRUE))
  expect_false(grepl("## Careless", html, fixed = TRUE))
  # Table headings read as words, and a blank cell is a dash that pandoc does
  # not take for a list item, which would break the table (#89).
  expect_true(grepl(">\\s*Corrected item-rest r\\s*<", html))
  expect_false(grepl("<td[^>]*>\\s*NA\\s*</td>", html))
  expect_true(grepl(paste0("<td[^>]*>\\s*", nomologR:::nomo_report_blank, "\\s*</td>"), html))
  expect_false(grepl("<td[^>]*>\\s*<ul>", html))

  docx <- nomo_report(run, file = file.path(dir, "report.docx"),
                      include_session = FALSE, quiet = TRUE)
  unz <- file.path(dir, "unz")
  utils::unzip(docx, exdir = unz)
  xml <- paste(readLines(file.path(unz, "word", "document.xml"), warn = FALSE,
                         encoding = "UTF-8"), collapse = "\n")
  text <- gsub("<[^>]+>", "", xml)
  expect_false(grepl("## Scale:", text, fixed = TRUE))
  paragraphs <- strsplit(xml, "</w:p>", fixed = TRUE)[[1]]
  beta <- paragraphs[grepl("Scale: Beta", paragraphs, fixed = TRUE)]
  expect_gt(length(beta), 0L)
  expect_true(all(grepl('w:val="Heading2"', beta, fixed = TRUE)))
})


test_that("the HTML report is unchanged by Word support", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  skip_if_not(rmarkdown::pandoc_available())

  run <- make_m9_report_run()
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file), add = TRUE)
  nomo_report(run, file = file, include_session = FALSE, quiet = TRUE)
  html <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

  expect_match(html, '<div class="table-responsive">', fixed = TRUE)
  expect_match(html, 'class="nomo-banner"', fixed = TRUE)
  expect_match(html, "<details>", fixed = TRUE)
  expect_match(html, "Show full evidence trace", fixed = TRUE)
})


# Content defects and the shared style (#144, #145) ----------------------------

test_that("component summaries are printed at 80 columns whatever the console (#144)", {
  skip_on_cran()
  run <- make_m9_report_run()
  old <- options(width = 200L)
  on.exit(options(old), add = TRUE)
  txt <- nomologR:::nomo_report_component_summary_text(run$results$cfa)
  expect_true(all(nchar(strsplit(txt, "\n", fixed = TRUE)[[1L]], type = "width") <= 80L))
  expect_equal(getOption("width"), 200L)
})


test_that("session information is printed at 80 columns whatever the console (#145)", {
  # sessionInfo() wraps its package lists to the console's width, so the same
  # session read differently from a narrow and a wide console.
  at <- function(width) {
    withr::with_options(list(width = width), {
      txt <- nomologR:::nomo_report_session_text()
      expect_equal(getOption("width"), width)
      txt
    })
  }
  expect_identical(at(30L), at(200L))
  expect_identical(at(200L), withr::with_options(
    list(width = 80L), paste(utils::capture.output(utils::sessionInfo()), collapse = "\n")
  ))
})


test_that("report cells are escaped so pandoc shows them as written (#145)", {
  escape <- nomologR:::nomo_report_escape
  syntax <- "F =~ a*i1 + a*i2\ni1 ~~ i2"

  # Character references, which pandoc reads as the characters they stand for
  # and never as markup: `~~` is not a subscript, `*` not emphasis, and a quote
  # is not made typographic.
  expect_identical(escape(syntax, "html"),
                   "F =&#126; a&#42;i1 + a&#42;i2<br>i1 &#126;&#126; i2")
  # A Word table cell holds one line; "; " keeps the lavaan syntax valid.
  expect_identical(escape(syntax, "markdown"),
                   "F =&#126; a&#42;i1 + a&#42;i2; i1 &#126;&#126; i2")
  expect_identical(escape('method = "sum", it\'s', "html"),
                   "method = &#34;sum&#34;, it&#39;s")
  # The characters HTML and pandoc's TeX math would read; "\[" would open math.
  expect_identical(escape("C:\\Users <b>x</b> & [a]", "markdown"),
                   "C:&#92;Users &#60;b&#62;x&#60;/b&#62; &#38; &#91;a&#93;")
  # Dashes, an ellipsis, and a leading list marker stay as typed.
  expect_identical(escape("x -- y ... z", "html"), "x &#45;&#45; y &#46;&#46;&#46; z")
  expect_identical(escape(c("- a", "+ b", "1. c", "-0.5"), "html"),
                   c("&#45; a", "&#43; b", "1&#46; c", "-0.5"))
  # So does every other marker pandoc numbers a list by: a parenthesis, a
  # letter, a roman numeral, or "#". In an HTML table a rationale that began
  # "1) ..." became a numbered list that swallowed the rows after it.
  expect_identical(
    escape(c("1) x", "(a) x", "(1) x", "i. x", "#. x", "IV) x", "  2) x"), "html"),
    c("1&#41; x", "&#40;a&#41; x", "&#40;1&#41; x", "i&#46; x", "&#35;&#46; x",
      "IV&#41; x", "  2&#41; x")
  )
  # A marker alone in its cell starts a list too, since the table's own markup
  # follows it on the line.
  expect_identical(escape(c("+", "-", "1.", "a)", "(b)"), "html"),
                   c("&#43;", "&#45;", "1&#46;", "a&#41;", "&#40;b&#41;"))
  # Text that only looks like a marker is left alone.
  expect_identical(escape(c("(Intercept)", "e.g. x", "(n = 5) x", "1.5 x", "a.b"), "html"),
                   c("(Intercept)", "e.g. x", "(n = 5) x", "1.5 x", "a.b"))
  # Leading colons would open a fenced div; colons elsewhere are text.
  expect_identical(escape(c(":::", " ::: x", "a: b"), "html"),
                   c("&#58;&#58;&#58;", " &#58;&#58;&#58; x", "a: b"))
  # R names in backticks stay code, as the console writes them.
  expect_identical(escape("Scale `Agency` has x_y", "html"), "Scale `Agency` has x&#95;y")
  expect_identical(escape("`a_b` then c|d", "markdown"), "`a_b` then c&#124;d")
  # In a Word table cell a code span holding a bar, such as a lavaan threshold,
  # is escaped like other text: the bar would end the cell.
  expect_identical(escape("free `x1 | t1`", "markdown", cell = TRUE),
                   "free &#96;x1 &#124; t1&#96;")
  expect_identical(escape("free `x1 | t1`", "markdown"), "free `x1 | t1`")
  expect_identical(escape("free `x1 | t1`", "html", cell = TRUE), "free `x1 | t1`")
  # Two such spans in one cell stay two spans: the text between them is not
  # taken for code, and a span without a bar stays code.
  expect_identical(
    escape("Released `ag3 | t1` and `ag3 | t2` here", "markdown", cell = TRUE),
    "Released &#96;ag3 &#124; t1&#96; and &#96;ag3 &#124; t2&#96; here"
  )
  expect_identical(
    escape("Released `ag3 | t1` and `ag3_r` here", "markdown", cell = TRUE),
    "Released &#96;ag3 &#124; t1&#96; and `ag3_r` here"
  )
  expect_identical(escape(c(NA, ""), "html"), c(NA, ""))
})


test_that("report tables write escaped cells, keep trusted markdown, and note what they leave out", {
  skip_if_not_installed("knitr")
  tab <- tibble::tibble(
    id = c("cfa_model", "sample_design", "x"),
    decision = c("F =~ a*i1 + a*i2\ni1 ~~ i2", "same_sample", "x"),
    rationale = c("", NA, ""),
    severity = c("info", "review", "concern")
  )

  html <- nomologR:::nomo_report_table(tab)
  expect_match(html$markup, "F =&#126; a&#42;i1 + a&#42;i2<br>i1 &#126;&#126; i2", fixed = TRUE)
  expect_match(html$markup, 'class="table table-striped table-condensed nomo-table"', fixed = TRUE)
  # A column with no value in any row is left out, and the note names it; the
  # flag column stays even where it is blank.
  expect_false(grepl("Rationale", html$markup, fixed = TRUE))
  expect_identical(html$notes, "Columns with no value in any row are left out: Rationale.")
  expect_identical(html$labels, c("ID", "Decision", "Flag"))
  expect_true(all(c("Review", "Concern", "same_sample") %in% html$cells))

  word <- nomologR:::nomo_report_table(tab, word = TRUE, max_rows = 2)
  expect_match(word$markup, "|F =&#126; a&#42;i1 + a&#42;i2; i1 &#126;&#126; i2", fixed = TRUE)
  expect_identical(
    word$notes[[2L]],
    "Showing 2 of 3 rows. The underlying nomo_run object retains all rows."
  )
  # A threshold in backticks keeps its bar without ending the Word table cell.
  threshold <- nomologR:::nomo_report_table(
    tibble::tibble(level = "scalar", syntax = "`ag3 | t1`"), word = TRUE
  )
  expect_match(threshold$markup, "|&#96;ag3 &#124; t1&#96;", fixed = TRUE)
  expect_false(grepl("ag3 | t1", threshold$markup, fixed = TRUE))
  # Two thresholds in one cell: each keeps its backticks and its spaces.
  two <- nomologR:::nomo_report_table(
    tibble::tibble(id = "partial", rationale = "Released `ag3 | t1` and `ag3 | t2` as planned."),
    word = TRUE
  )
  expect_match(
    two$markup,
    "|Released &#96;ag3 &#124; t1&#96; and &#96;ag3 &#124; t2&#96; as planned.",
    fixed = TRUE
  )

  # Numbers are right-aligned.
  numbers <- nomologR:::nomo_report_table(tibble::tibble(item = "a", p_value = 0))
  expect_match(numbers$markup, 'text-align:right;">\\s*&#60; .001', perl = TRUE)

  # Trusted markdown, such as R's citations, keeps its italics.
  cite <- tibble::tibble(citation = "Rosseel Y (2012). _lavaan_ <x> & *48*|1.")
  kept <- nomologR:::nomo_report_table(cite, markdown = TRUE)
  expect_match(kept$markup, "_lavaan_ &lt;x&gt; &amp; *48*|1.", fixed = TRUE)
  kept_word <- nomologR:::nomo_report_table(cite, word = TRUE, markdown = TRUE)
  # kable writes the bar as a character reference, so it cannot end the cell.
  expect_match(kept_word$markup, "_lavaan_ <x> & *48*&#124;1.", fixed = TRUE)

  expect_null(nomologR:::nomo_report_table(tibble::tibble()))
  expect_null(nomologR:::nomo_report_table(tibble::tibble(a = character())))
})


test_that("report numbers follow the console's kinds: p, percentages, counts, and statistics (#144, #145)", {
  shown <- nomologR:::nomo_report_display_table(tibble::tibble(
    item = c("a2", "a3"),
    n = c(500L, 500L),
    n_used = c(800, 799),
    pct_missing = c(0.03, 0.1234),
    percent_unique = c(56.24, 3),
    mode_prop = c(0.0112, 0.5),
    mean = c(4.1134, 4),
    p_value = c(0, 1),
    lrt_p = c(0.0432, NA),
    df = c(41, 33.471),
    cfi = c(0.9957, 0.9),
    rmsea = c(0.0198, 0.08),
    latent_r = c(0.4574, -0.002),
    omega = c(0.849, 0.7),
    loading = c(0.822, 1.04),
    HTMT2 = c(0.4527, 1.01),
    chi_square = c(53.909, 3),
    complexity = c(1, 1),
    residual = c(0.0021, -0.0162),
    abs_residual = c(0.0021, 0.0162),
    residual_variance = c(0.3149, -0.0162),
    delta_cfi = c(0.0004, -0.0123),
    delta_rmsea = c(0.0101, 0)
  ))
  dash <- nomologR:::nomo_report_blank
  # A proportion stored under `pct` is shown as the percentage its heading says.
  expect_identical(names(shown)[[4L]], "% missing")
  expect_identical(shown[["% missing"]], c("3.0", "12.3"))
  expect_identical(shown[["Percent unique"]], c("56.2", "3.0"))
  # p values in APA style, never 0 or 1.000.
  expect_identical(shown$p, c("< .001", "> .999"))
  expect_identical(shown[["LRT p"]], c(".043", dash))
  # Counts and degrees of freedom are whole numbers.
  expect_identical(shown$N, c("500", "500"))
  expect_identical(shown[["N used"]], c("800", "799"))
  expect_identical(shown$df, c("41", "33.47"))
  # An estimate keeps its precision when it happens to be whole, so a quantity
  # reads the same in every table of the report.
  expect_identical(shown$Complexity, c("1.00", "1.00"))
  # Leading zeros by bound, one precision per quantity.
  expect_identical(shown[["Mode proportion"]], c(".01", ".50"))
  expect_identical(shown$Mean, c("4.11", "4.00"))
  expect_identical(shown$CFI, c("1.00", ".90"))
  expect_identical(shown$RMSEA, c("0.02", "0.08"))
  expect_identical(shown[["Latent r"]], c(".46", ".00"))
  expect_identical(shown$Omega, c(".85", ".70"))
  expect_identical(shown$Loading, c("0.82", "1.04"))
  expect_identical(shown$HTMT2, c("0.45", "1.01"))
  expect_identical(shown[["Chi-square"]], c("53.91", "3.00"))
  # A residual correlation has the three decimals the EFA print gives it; two
  # would show nearly every one as zero. A residual variance is an estimate.
  expect_identical(shown$Residual, c(".002", "-.016"))
  expect_identical(shown[["Absolute residual"]], c(".002", ".016"))
  expect_identical(shown[["Residual variance"]], c("0.31", "-0.02"))
  # A change from the preceding model carries its sign, and none when it
  # rounds to zero.
  expect_identical(shown[["Change in CFI"]], c(".000", "-.012"))
  expect_identical(shown[["Change in RMSEA"]], c("+0.010", "0.000"))

  # A table of metric and value rows takes each row's kind from its metric, and
  # a value just off its reference shows the decimals that tell them apart.
  fit <- nomologR:::nomo_report_display_table(tibble::tibble(
    metric = c("chi_square", "df", "p_value", "CFI", "TLI", "KMO", "Bartlett", "pairs"),
    value = c(53.909, 41, 0.0853, 0.9957, 0.9496, 0.8206, 1e-200, 13),
    reference = c(NA, NA, NA, 0.95, 0.95, NA, NA, NA)
  ))
  expect_identical(fit$Value, c("53.91", "41", ".085", "1.00", "0.9496", ".82", "< .001", "13"))
  expect_identical(fit$Reference, c(dash, dash, dash, ".95", "0.95", dash, dash, dash))

  expect_identical(
    nomologR:::nomo_report_number_kind(c("aic", "power", "lambda", "estimate", "", "omega_ci_n_success")),
    c("ic", "power", "loading", "estimate", "estimate", "count")
  )
  # Decision-log metrics: the item-rest correlation is a correlation, and the
  # row saying it was not computed, or its N, is not.
  expect_identical(
    nomologR:::nomo_report_number_kind(c("corrected_item_rest", "item_rest_not_computed", "item_rest_n")),
    c("r", "estimate", "count")
  )
})


test_that("an estimate and the reference estimate beside it have one precision (#144)", {
  # The table exists to show small differences, so both estimates have three
  # decimals, as print.nomo_missing() gives them: not 0.710 beside 0.71.
  compared <- nomologR:::nomo_report_display_table(tibble::tibble(
    parameter = c("F =~ a", "F =~ b", "F ~~ G"),
    estimate = c(0.738, 0.70, 0.7104),
    reference = c(0.743, 0.70, 0.7096),
    difference_in_se = c(-0.284, 0.001, 0.316)
  ))
  expect_identical(compared$Estimate, c("0.738", "0.700", "0.710"))
  expect_identical(compared$Reference, c("0.743", "0.700", "0.710"))
  # The difference carries its sign, as the missing-data print and the log's
  # own sentence ("+0.32 SE") give it, and none when it rounds to zero.
  expect_identical(compared[["Difference in SE"]], c("-0.28", "0.00", "+0.32"))

  # The reliability comparison, whose reference is `reference_estimate`, with
  # the leading-zero rule of the coefficient its metric names.
  reliability <- nomologR:::nomo_report_display_table(tibble::tibble(
    construct = "A", metric = "omega",
    strategy = c("Listwise deletion", "Pairwise deletion", "FIML"),
    estimate = c(0.8481, 0.8512, 0.8490), reference_estimate = 0.8490,
    difference = c(-0.0009, 0.0022, NA)
  ))
  expect_identical(reliability$Estimate, c(".848", ".851", ".849"))
  expect_identical(reliability[["Reference estimate"]], c(".849", ".849", ".849"))
  expect_identical(reliability$Difference, c("-.001", "+.002", nomologR:::nomo_report_blank))

  # An estimate with no reference estimate beside it keeps its kind's precision.
  alone <- nomologR:::nomo_report_display_table(
    tibble::tibble(parameter = "F =~ a", estimate = 0.738, reference_group = "A")
  )
  expect_identical(alone$Estimate, "0.74")
})


test_that("a log metric whose name misleads has its kind listed (#145)", {
  kind <- nomologR:::nomo_report_metric_kind
  # The number of cases the HTMT ratios used is a count, not a ratio.
  expect_identical(kind(c("htmt_missing_data", "htmt_single_indicator", "HTMT", "HTMT2")),
                   c("count", "count", "htmt", "htmt"))
  # Proportions of responses or cases, which the row's sentence gives in percent.
  expect_true(all(kind(c("missingness", "all_missing", "missing_mechanism",
                         "response_concentration", "floor_concentration",
                         "ceiling_concentration")) == "pct_sign"))
  # Any other metric is read from its words, as a column name is.
  expect_identical(kind(c("omega", "pairwise_n", "kmo", NA)),
                   c("reliability", "count", "proportion", "estimate"))

  trace <- nomologR:::nomo_report_display_table(tibble::tibble(
    object = c("validity", "ag2", "pe1", "model", "ag4", "model"),
    metric = c("htmt_missing_data", "missingness", "missingness", "missing_mechanism",
               "ceiling_concentration", "cases_used"),
    value = c(800, 0.03, 0.01125, 0.04125, 0.925, 767),
    severity = c("info", "info", "info", "info", "review", "review")
  ))
  # 9 of 800 is 1.1%, as the item summary shows it under "% missing".
  expect_identical(trace$Value, c("800", "3.0%", "1.1%", "4.1%", "92.5%", "767"))
})


test_that("report cells follow print() where a column's name cannot say how (#145)", {
  skip_on_cran()
  dash <- nomologR:::nomo_report_blank
  # Network hypotheses: a standardized correlation has no leading zero and a
  # path keeps it; a value just off a bound of its region shows the decimals
  # that tell them apart; and the region reads as the console writes it.
  h <- nomo_hypotheses(
    "A -> B" = positive(min = .20),
    "A <-> C" = negligible(within = c(-.15, .15)),
    "A -> D" = positive()
  )
  tab <- tibble::tibble(
    id = c("H1", "H2", "H3"),
    theoretical_region = c("[0.2, +Inf)", "[-0.15, 0.15]", "(0, +Inf)"),
    scale = "standardized", estimate = c(0.1996, 0.00773, 0.38931),
    se = c(0.035, 0.0444, 0.0329), ci_lower = c(0.13, -0.0794, 0.3248),
    ci_upper = c(0.27, 0.0948, 0.4538), equivalence_ci_lower = c(NA, -0.0654, NA),
    equivalence_ci_upper = c(NA, 0.0808, NA)
  )
  shown <- nomologR:::nomo_report_display_table(
    nomologR:::nomo_report_network_hypotheses(tab, list(hypotheses = h))
  )
  expect_identical(shown[["Theoretical region"]], c(">= 0.20", "[-.15, .15]", "> 0"))
  expect_identical(shown$Estimate, c("0.1996", ".01", "0.39"))
  # The headings carry the intervals' levels (95%, and 1 - 2 alpha).
  expect_identical(shown[["95% CI lower"]], c("0.13", "-.08", "0.32"))
  expect_identical(shown[["Equivalence 90% CI upper"]], c(dash, ".08", dash))
  expect_identical(shown$SE, c("0.04", "0.04", "0.03"))
  expect_identical(nrow(nomologR:::nomo_report_network_hypotheses(tab[0, ], list())), 0L)
  # The report's network section goes through it.
  net <- make_m9_full_report_run()$results$network
  primary <- nomologR:::nomo_report_component_table(net, "network", "primary")
  expect_identical(primary$theoretical_region, ">= 0.10")

  # Scores: a validity just below the .90 reference, or a discrepancy just short
  # of .05, shows the decimals that tell it from the reference.
  scores <- nomologR:::nomo_report_scores(list(
    weighting = "unit", method = "sum", scores = data.frame(A = 1:3),
    diagnostics = tibble::tibble(
      factor = c("A", "B"), n_items = c(4L, 4L), validity = c(0.903, 0.95),
      univocality = c(0.4, 0.4), correlational_accuracy = c(-0.0496, 0.02)
    ),
    parallel_test = list(available = FALSE, note = ""), notes = tibble::tibble()
  ))
  shown <- nomologR:::nomo_report_display_table(scores$diagnostics_table)
  expect_identical(shown$Validity, c(".903", ".95"))
  expect_identical(shown[["Correlational accuracy"]], c("-.0496", ".02"))
  # The result's own table is passed on as it is; only the report's copy
  # carries the references.
  expect_null(attr(scores$diagnostics, "nomo_report_references"))
  expect_identical(nomologR:::nomo_report_display_table(scores$diagnostics)$Validity,
                   c(".90", ".95"))

  # A stage configured with no setting of its own runs with its defaults.
  run <- make_m9_report_run()
  run$settings$missing <- list()
  settings <- nomologR:::nomo_report_run_table(run, "settings")
  expect_identical(settings$values[settings$stage == "missing"], "defaults")

  # A logical value a log stored as text reads as a logical column does.
  trace <- nomologR:::nomo_report_display_table(tibble::tibble(
    metric = c("convergence", "note"), value = c(1, 2),
    reference = c("TRUE", "Not TRUE here")
  ))
  expect_identical(trace$Reference, c("yes", "Not TRUE here"))
})


test_that("only a log's reference reads TRUE and FALSE as yes and no (#145)", {
  # An item labeled TRUE, or a rationale that reads FALSE, is the researcher's
  # text, not a logical value, and is shown as written.
  shown <- nomologR:::nomo_report_display_table(tibble::tibble(
    item = c("TRUE", "x"), rationale = c("FALSE", "y"), reference = c("FALSE", "TRUE")
  ))
  expect_identical(shown$Item, c("TRUE", "x"))
  expect_identical(shown$Rationale, c("FALSE", "y"))
  expect_identical(shown$Reference, c("no", "yes"))
})


test_that("a network estimate reads alike wherever the report shows it (#145)", {
  # The theory-concordance rows of the evidence trace, primary and validation
  # sample alike, show each estimate in its kind and the region as the
  # network's hypotheses table writes it; other rows keep their metric's kind.
  h <- nomo_hypotheses(
    "A -> B" = positive(min = .20),
    "A <-> C" = negligible(within = c(-.15, .15)),
    "A -> D" = positive()
  )
  log <- tibble::tibble(
    stage = c("network", "network", "network", "network_validation", "network"),
    object = c("A -> B", "A <-> C", "A -> D", "A <-> C", "primary"),
    metric = c(rep("theory_concordance", 4L), "cases_used"),
    value = c(0.456, 0.151, 0.39, 0.12, 800),
    reference = c("[0.2, +Inf)", "[-0.15, 0.15]", "(0, +Inf)", "[-0.15, 0.15]", ""),
    severity = c("info", "concern", "info", "info", "info"),
    observation = "", recommendation = ""
  )
  run <- list(results = list(network = structure(
    list(decision_log = log, hypotheses = h), class = "nomo_network"
  )))
  trace <- nomologR:::nomo_report_evidence_trace(run)
  shown <- nomologR:::nomo_report_display_table(trace)
  expect_identical(shown$Value, c("0.46", ".151", "0.39", ".12", "800"))
  expect_identical(shown$Reference,
                   c(">= 0.20", "[-.15, .15]", "> 0", "[-.15, .15]", nomologR:::nomo_report_blank))
  # The flagged rows keep their kinds.
  flagged <- nomologR:::nomo_report_display_table(nomologR:::nomo_report_flagged_trace(run))
  expect_identical(flagged$Value, ".151")
  expect_identical(flagged$Reference, "[-.15, .15]")
  # A run without hypotheses keeps the log as stored.
  run$results$network$hypotheses <- NULL
  stored <- nomologR:::nomo_report_evidence_trace(run)
  expect_identical(stored$reference, log$reference)
  expect_null(attr(stored, "nomo_report_kinds"))

  # The replication table gives each sample's estimate in its hypothesis's
  # kind, as print() does; the shift between them keeps its leading zero.
  replication <- tibble::tibble(
    id = c("H1", "H2"), relation = c("A -> B", "A <-> C"),
    primary_estimate = c(0.456, 0.151), validation_estimate = c(0.41, 0.12),
    estimate_shift = c(-0.046, -0.031)
  )
  shown <- nomologR:::nomo_report_display_table(
    nomologR:::nomo_report_network_replication(replication, list(hypotheses = h))
  )
  expect_identical(shown[["Primary estimate"]], c("0.46", ".15"))
  expect_identical(shown[["Validation estimate"]], c("0.41", ".12"))
  expect_identical(shown[["Estimate shift"]], c("-0.05", "-0.03"))
  expect_identical(nrow(nomologR:::nomo_report_network_replication(replication[0, ], list())), 0L)

  # The missing-data differences: a loading and a path keep the leading zero,
  # and a factor correlation and a standardized association drop it, as the
  # missing-data print() and the network's table show them.
  m <- list(
    pattern = list(n_incomplete = 15L, n_cases = 500L, pct_incomplete = 0.03),
    strategies = tibble::tibble(
      strategy = c("listwise", "ml"), label = c("Listwise deletion", "FIML"),
      lavaan_missing = c("listwise", "ml"), requires = c("MCAR", "MAR"),
      role = c("comparison", "reference"), available = TRUE,
      n_used = c(485, 500), converged = TRUE, admissible = TRUE
    ),
    estimates = tibble::tibble(
      type = c("loading", "factor_correlation", "hypothesis", "hypothesis"),
      parameter = c("A =~ a1", "A ~~ B", "H1", "H2"),
      strategy = "listwise", role = "comparison",
      estimate = c(0.712, 0.451, 0.456, 0.151),
      reference_estimate = c(0.708, 0.449, 0.450, 0.149),
      difference_in_se = c(0.4, 0.3, 0.2, 0.1), beyond_half_se = FALSE
    ),
    reference = "ml", fit = tibble::tibble(), reliability = NULL,
    decision_log = tibble::tibble(),
    fits = list(listwise = NULL, ml = list(hypothesis_evidence = tibble::tibble(
      id = c("H1", "H2"), scale = "standardized",
      relation_type = c("directed", "association")
    )))
  )
  differences <- nomologR:::nomo_report_display_table(nomologR:::nomo_report_missing(m)$differences)
  expect_identical(differences$Estimate, c("0.712", ".451", "0.456", ".151"))
  expect_identical(differences$Reference, c("0.708", ".449", "0.450", ".149"))
  # Without the refitted network a hypothesis keeps the leading zero.
  m$fits <- NULL
  differences <- nomologR:::nomo_report_display_table(nomologR:::nomo_report_missing(m)$differences)
  expect_identical(differences$Estimate, c("0.712", ".451", "0.456", "0.151"))
})


test_that("an interval's headings carry its confidence level (#145)", {
  skip_on_cran()
  run <- make_m9_report_run()
  labels <- function(obj, stage, type) {
    names(nomologR:::nomo_report_display_table(
      nomologR:::nomo_report_component_table(obj, stage, type)
    ))
  }
  # A reliability interval at the level it was bootstrapped at, read from
  # the object, so a 90% interval is not taken for a 95% one.
  rel <- run$results$reliability
  rel$ci <- "bootstrap"
  rel$ci_level <- 0.90
  expect_true(all(c("Omega 90% CI lower", "Omega 90% CI upper", "Alpha 90% CI lower",
                    "Alpha 90% CI upper") %in% labels(rel, "reliability", "primary")))
  rel$ci_level <- NULL
  expect_true("Omega CI lower" %in% labels(rel, "reliability", "primary"))
  # With no interval asked for, the empty bound columns the report names as
  # left out carry no level (ci_level keeps its default of .95).
  none <- run$results$reliability
  expect_identical(none$ci, "none")
  expect_equal(none$ci_level, 0.95)
  expect_null(nomologR:::nomo_report_ci_levels(none, "reliability", "coefficients"))
  shown <- labels(none, "reliability", "primary")
  expect_true(all(c("Omega CI lower", "Alpha CI upper") %in% shown))
  expect_false(any(grepl("95% CI", shown, fixed = TRUE)))
  expect_true(all(c("95% CI lower", "95% CI upper") %in%
                    labels(run$results$cfa, "cfa", "loadings")))
  expect_null(nomologR:::nomo_report_ci_levels(run$results$cfa, "cfa", "fit"))

  # The network's estimate intervals are 95%, its equivalence intervals
  # 1 - 2 alpha.
  net <- make_m9_full_report_run()$results$network
  shown <- labels(net, "network", "primary")
  expect_true(all(c("95% CI lower", "Equivalence 90% CI upper") %in% shown))
  pairs <- nomologR:::nomo_report_ci_levels(NULL, "validity", "discriminant")
  expect_identical(pairs, c(latent_r_ci_lower = 0.95, latent_r_ci_upper = 0.95))
})


test_that("a flagged value is told apart from the reference its row names (#144)", {
  # In a decision log the reference is text. A value flagged for falling on
  # one side of it must not print as the reference does.
  log <- nomologR:::nomo_report_display_table(tibble::tibble(
    metric = c("omega", "AVE", "omega", "corrected_item_rest", "fit_cfi", "kmo",
               "theory_concordance", "ceiling_concentration", "identification",
               "omega", "omega"),
    value = c(0.698, 0.4996, 0.7004, 0.298, 0.9496, 0.598, 0.1521, 0.9004, 0, 0.698, 0.62),
    reference = c(
      "configured review reference = .70", "configured review reference = .50",
      "configured review reference = .70", "Review reference .30; not a retention rule",
      "Configured review reference: .950",
      ".60 and .50 are review and concern references, not universal laws",
      "[-0.15, 0.15]",
      "Review reference 90.0% of responses in one category; not a deletion rule",
      "A k-factor model of p items has ((p - k)^2 - (p + k)) / 2 degrees of freedom",
      NA, "configured review reference = .70"
    ),
    severity = c("review", "review", "info", "review", "review", "review", "concern",
                 "review", "review", "review", "concern")
  ))
  expect_identical(
    log$Value,
    c(".698", ".4996", ".70", ".298", ".9496", ".598", "0.152", "90.04%", "0",
      ".70", ".62")
  )
  # The reference text is shown as the log wrote it.
  expect_identical(log$Reference[[1L]], "configured review reference = .70")

  # Without a flag column no row is flagged, so nothing is read from the text.
  unflagged <- nomologR:::nomo_report_display_table(tibble::tibble(
    metric = "omega", value = 0.698, reference = "configured review reference = .70"
  ))
  expect_identical(unflagged$Value, ".70")

  numbers <- nomologR:::nomo_report_reference_numbers
  expect_identical(numbers("configured review reference = .70"), list(0.70))
  expect_identical(numbers(c("[-0.15, 0.15]", NA, "Curran (2016); no stated cut score")),
                   list(c(-0.15, 0.15), numeric(), 2016))
  # A hyphen between two numbers is a range, and a digit in a name is no number.
  expect_identical(numbers("moderate .50-.75; MAP (TR2), HTMT2, x^2"), list(c(0.50, 0.75)))

  # A limit given in words is the number it names (#145): the missing-data
  # log's difference of 0.503 standard errors is not shown as its reference's
  # half.
  expect_identical(numbers(c("Half a reference standard error", "behalf of")),
                   list(0.5, numeric()))
  # Another half is no limit: the careless-responding reference counts items.
  expect_identical(numbers("a run of 6 or more, half the items (Curran, 2016)"),
                   list(c(6, 2016)))
  missing_log <- nomologR:::nomo_report_display_table(tibble::tibble(
    metric = c("estimate_difference", "estimates_agree"), value = c(0.503, 0.497),
    reference = nomologR:::nomo_missing_half_se_reference,
    severity = c("review", "info")
  ))
  expect_identical(missing_log$Value, c("0.503", "0.50"))
})


test_that("report status and origin cells use the shared words (#144)", {
  skip_if_not_installed("knitr")
  shown <- nomologR:::nomo_report_display_table(tibble::tibble(
    stage = c("efa", "network"),
    status = c("awaiting_decision", NA),
    origin = c("a_priori", "post_hoc"),
    measurement_attention = c("unavailable", NA)
  ))
  expect_identical(shown$Status, c("Awaiting decision", ""))
  expect_identical(shown$Origin, c("A priori", "Post hoc"))
  expect_identical(shown[["Measurement flag"]], c("Not computed", ""))
  # The network's stored statuses take the labels its print() gives them.
  network <- nomologR:::nomo_report_display_table(tibble::tibble(
    id = c("H1", "H2"),
    concordance = c("concordant", "not_evaluable"),
    replication_status = c("not_replicated", NA)
  ))
  expect_identical(network$Concordance, c("Concordant", "Not evaluable"))
  expect_identical(network[["Replication status"]], c("Not replicated", ""))
  expect_identical(attr(network, "role"), c("text", "status", "status"))
  # A status column is kept when it is blank in every row.
  kept <- nomologR:::nomo_report_table(tibble::tibble(stage = "efa", severity = "info"))
  expect_identical(kept$labels, c("Stage", "Flag"))
})


test_that("the scale definitions table has one heading per column (#145)", {
  expect_identical(
    nomologR:::nomo_report_column_labels(c("scale", "n_items", "items")),
    c("Scale", "Number of items", "Items")
  )
})


test_that("N in a heading is a number of cases, and other counts are named in words (#144)", {
  labels <- nomologR:::nomo_report_column_labels
  expect_identical(
    labels(c("n", "n_observed", "n_missing", "n_used", "item_rest_n")),
    c("N", "N observed", "N missing", "N used", "Item-rest N")
  )
  expect_identical(
    labels(c("n_cases", "n_columns", "n_unique", "mode_n", "n_factors",
             "n_interitem_estimable", "negative_interitem_n", "n_loading_review")),
    c("Cases", "Columns", "Unique values", "Responses at the mode", "Number of factors",
      "Inter-item correlations estimated", "Negative pairs", "Loadings flagged")
  )
  # Any other count is a "Number of".
  expect_identical(labels(c("n_groups", "n_pairs")), c("Number of groups", "Number of pairs"))
  # The key at the end of the report can then say what N is.
  abbr <- nomologR:::nomo_report_abbreviations(labels = "N observed")
  expect_identical(abbr$meaning, "number of cases")
  # A count named in words is still a whole number.
  shown <- nomologR:::nomo_report_display_table(
    tibble::tibble(item = "a", n_unique = 5, mode_n = 84, n_factors = 1)
  )
  expect_identical(shown[["Unique values"]], "5")
  expect_identical(shown[["Responses at the mode"]], "84")
  expect_identical(shown[["Number of factors"]], "1")
})


test_that("deviation rows read as words, and a row without a decision shows what it observed (#144)", {
  run <- make_m9_minimal_run()
  run$results$network <- list(hypothesis_evidence = tibble::tibble(
    relation = "A -> B",
    confirmatory_status = "post_hoc_exploratory",
    concordance = "not_evaluable"
  ))
  run$decision_log <- tibble::tibble(
    id = c("revision", "revision_comparison"),
    stage = "workflow",
    scope = "measurement_model",
    observation = c("Revision 1.", "Chi-square difference = 0.01, df = 1, p = .916"),
    decision = c("revised measurement model: F =~ a", ""),
    rationale = "Shared wording."
  )
  devs <- nomologR:::nomo_report_deviations(run)
  expect_identical(devs$detail, c(
    "post hoc exploratory; concordance: Not evaluable",
    "revised measurement model: F =~ a",
    "Chi-square difference = 0.01, df = 1, p = .916"
  ))
  expect_identical(devs$rationale, c("", "Shared wording.", "Shared wording."))
})


test_that("a scale named Post... is not reported as a deviation (#145)", {
  run <- make_m9_minimal_run()
  run$decision_log <- tibble::tibble(
    id = c("scale_definition:PostpartumDepression", "factor_count:PartialScale",
           "revision", "post_decision:Agency"),
    stage = c("design", "efa", "workflow", "workflow"),
    scope = c("PostpartumDepression", "PartialScale", "measurement_model", "Agency"),
    decision = c("pp1, pp2", "1", "revised measurement model: F =~ a", "keep"),
    rationale = ""
  )
  devs <- nomologR:::nomo_report_deviations(run)
  # The package's own prefixes still count; the researcher's names do not.
  expect_identical(devs$detail, c("revised measurement model: F =~ a", "keep"))
  expect_identical(devs$scope, c("measurement_model", "Agency"))
})


test_that("the missing-data section says when the reference was not fitted (#145)", {
  strategies <- function(available) {
    tibble::tibble(
      strategy = c("listwise", "ml"), label = c("Listwise deletion", "FIML"),
      lavaan_missing = c("listwise", NA), requires = c("MCAR", "MAR"),
      role = c("comparison", "reference"), available = available,
      n_used = c(800, NA), converged = c(TRUE, NA), admissible = c(TRUE, NA)
    )
  }
  m <- list(
    pattern = list(n_incomplete = 0L, n_cases = 800L, pct_incomplete = 0),
    strategies = strategies(c(TRUE, FALSE)),
    estimates = tibble::tibble(parameter = character(), strategy = character(),
                               role = character(), estimate = numeric(),
                               reference_estimate = numeric(),
                               difference_in_se = numeric()),
    reference = "ml", fit = tibble::tibble(), reliability = NULL,
    decision_log = tibble::tibble()
  )
  complete <- nomologR:::nomo_report_missing(m)
  expect_match(complete$summary, "None of the 800 cases is missing", fixed = TRUE)
  expect_match(complete$summary, "the reference strategy (FIML) was not fitted", fixed = TRUE)
  expect_false(grepl("The reference is FIML", complete$summary, fixed = TRUE))
  expect_identical(complete$differences_empty,
                   "The reference strategy was not fitted, so there are no differences to show.")

  m$pattern <- list(n_incomplete = 15L, n_cases = 500L, pct_incomplete = 0.03)
  failed <- nomologR:::nomo_report_missing(m)
  expect_match(failed$summary, "15 of 500 cases (3.0%) are missing", fixed = TRUE)
  expect_match(failed$summary, "The reference strategy (FIML) could not be fitted.", fixed = TRUE)

  m$strategies <- strategies(c(TRUE, TRUE))
  fitted <- nomologR:::nomo_report_missing(m)
  expect_match(fitted$summary, "The reference is FIML.", fixed = TRUE)
  expect_identical(fitted$differences_empty, "No comparison strategy was fitted.")

  # A strategy is named as the Strategies table names it, not by its lavaan
  # code, in the fit and reliability tables too.
  expect_null(fitted$reliability)
  m$fit <- tibble::tibble(strategy = c("listwise", "ml"), CFI = c(.99, 1))
  m$reliability <- tibble::tibble(construct = "A", metric = "omega",
                                  strategy = "ml", estimate = .85)
  named <- nomologR:::nomo_report_missing(m)
  expect_identical(named$fit$strategy, c("Listwise deletion", "FIML"))
  expect_identical(named$reliability$strategy, "FIML")
})


test_that("the scores summary writes the parallel-model test in APA form (#144)", {
  scores <- list(
    weighting = "unit", method = "sum",
    scores = tibble::tibble(a = 1:3), diagnostics = tibble::tibble(factor = "A"),
    notes = tibble::tibble(),
    parallel_test = list(available = TRUE, chisq_diff = 41.934, df_diff = 16,
                         p_value = 0.0004, note = "")
  )
  text <- nomologR:::nomo_report_scores(scores)$summary
  expect_match(text, "fitted model: Delta chi-square(16) = 41.93, p < .001.", fixed = TRUE)
  scores$parallel_test <- list(available = FALSE, note = "Not tested: one item.")
  expect_match(nomologR:::nomo_report_scores(scores)$summary, "Not tested: one item.", fixed = TRUE)
  # Factor-score methods weight the items by the model.
  scores$weighting <- "model"
  scores$method <- "regression"
  expect_match(nomologR:::nomo_report_scores(scores)$summary,
               "Model-weighted scores (method: regression)", fixed = TRUE)

  # Scores the model weights are named as such, with no parallel-model test.
  cfa <- nomo_cfa("A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3 + b4 + b5",
                  nomo_demo_continuous)
  model <- nomologR:::nomo_report_scores(nomo_scores(cfa, method = "regression"))$summary
  expect_match(model, "Model-weighted scores (method: regression) for ", fixed = TRUE)
  expect_no_match(model, "parallel model", fixed = TRUE)
})


test_that("the careless-responding section keeps the rows saying why an index has no value (#145)", {
  # No `scales`, and missing values: no per-scale means, and a Mahalanobis
  # distance only for the complete cases.
  screen <- nomo_screen(nomo_demo_continuous, effort = TRUE)
  expect_true(all(c("mahalanobis", "per_scale_indices") %in% screen$decision_log$metric))
  log <- nomologR:::nomo_report_effort(screen)$log
  expect_true(all(c("mahalanobis", "per_scale_indices", "long_string") %in% log$metric))
  # Item rows are not careless-responding evidence.
  expect_true(all(log$object == "cases"))
})


test_that("review and concern rows are listed concern first (#144)", {
  log <- tibble::tibble(
    object = c("a", "b", "c", "d"),
    severity = c("review", "info", "concern", "review")
  )
  flagged <- nomologR:::nomo_report_flagged_rows(log)
  expect_identical(flagged$object, c("c", "a", "d"))
  expect_identical(nrow(nomologR:::nomo_report_flagged_rows(tibble::tibble())), 0L)
  no_severity <- tibble::tibble(object = "a")
  expect_identical(nomologR:::nomo_report_flagged_rows(no_severity), no_severity)
})


test_that("the call history is R code with straight quotes (#145)", {
  run <- make_m9_minimal_run()
  code <- nomologR:::nomo_report_call_code(run)
  expect_identical(code, 'nomo_run(data = dat, scales = list(S = c("i1", "i2")))')

  run$call_history <- list(run$call, quote(nomo_run(resume = run, mode = "research")))
  two <- nomologR:::nomo_report_call_code(run)
  expect_match(two, "^# Step 1\nnomo_run\\(data = dat")
  expect_match(two, '\n\n# Step 2\nnomo_run(resume = run, mode = "research")', fixed = TRUE)

  run$call_history <- NULL
  run$call <- NULL
  expect_identical(nomologR:::nomo_report_call_code(run), "")
})


test_that("the report title is written so the render shows it as given (#145)", {
  yaml <- nomologR:::nomo_report_title_yaml('50% \\ done `r 1+1` <b>x</b> "C:\\Users"')
  # No backtick for knitr, no quote or backslash for YAML, no markup for pandoc.
  expect_false(grepl("[`\\\\<]", substring(yaml, 2L, nchar(yaml) - 1L)))
  expect_identical(
    yaml,
    '"50&#37; &#92; done &#96;r 1&#43;1&#96; &#60;b&#62;x&#60;&#47;b&#62; &#34;C&#58;&#92;Users&#34;"'
  )
  expect_identical(nomologR:::nomo_report_title_yaml("Plain title"), '"Plain title"')
})


test_that("software citations give each DOI once, as a working address (#145)", {
  clean <- nomologR:::nomo_report_sanitize_citation_text(c(
    "Rosseel Y (2012). _JSS_, *48*(2). doi:10.18637/jss.v048.i02 https://doi.org/10.18637/jss.v048.i02.",
    "Steiner M (2020). JOSS. doi:10.21105/joss.02521 https://doi.org/10.21105/joss.02521. https://doi.org/10.21105/joss.02521.",
    "Only a DOI (2020). doi:10.1/abc."
  ))
  expect_identical(clean, c(
    "Rosseel Y (2012). _JSS_, *48*(2). https://doi.org/10.18637/jss.v048.i02.",
    "Steiner M (2020). JOSS. https://doi.org/10.21105/joss.02521.",
    "Only a DOI (2020). https://doi.org/10.1/abc."
  ))
})


test_that("every abbreviation the report shows is defined once at its end (#144)", {
  abbr <- nomologR:::nomo_report_abbreviations(
    labels = c("Factor", "Loading", "SE", "p", "CI lower", "Number of items"),
    text = c("CFI", "FIML and MCAR", "ag1", "p < .001", "N = 40")
  )
  expect_identical(abbr$abbreviation, c("CFI", "CI", "FIML", "MCAR", "SE", "p"))
  expect_identical(abbr$meaning[abbr$abbreviation == "p"], "p value")
  expect_identical(nrow(nomologR:::nomo_report_abbreviations()), 0L)
  # The abbreviations a content review or a network status brings with it.
  carried <- nomologR:::nomo_report_abbreviations(text = c(
    "Anderson-Gerbing Psa/Csv with Howard-Melloy exact inference",
    "I-CVI >= .88; Lynn, 1986", "target IOC", "Not confirmable without SESOI"
  ))
  expect_identical(carried$abbreviation, c("Csv", "CVI", "IOC", "Psa", "SESOI"))
  # Those multiple imputation brings (#195).
  imputed <- nomologR:::nomo_report_abbreviations(text = c(
    "D2, from the scaled statistics", "pooled with D4", "1 + (limit / CV)^2 / 2"
  ))
  expect_identical(imputed$abbreviation, c("CV", "D2", "D4"))
  # Every estimator the methods table or a CFA summary can name, worded as
  # nomo_cfa() words it, and revised MAP as the registry defines it (#145).
  estimators <- nomologR:::nomo_report_abbreviations(text = c(
    "ULS, GLS, WLS, DWLS, and ULSMV", "MLM or MLMV or MLMVS or MLF", "WLSM; TR4"
  ))
  expect_identical(estimators$abbreviation, c(
    "DWLS", "GLS", "MLF", "MLM", "MLMV", "MLMVS", "TR4", "ULS", "ULSMV", "WLS", "WLSM"
  ))
  expect_identical(nomologR:::nomo_report_glossary[["DWLS"]],
                   "diagonally weighted least squares")
  tr4 <- nomologR:::nomo_report_glossary[["TR4"]]
  expect_match(tr4, "trace of the fourth power of the partial-correlation matrix", fixed = TRUE)
  expect_false(grepl("averag", tr4, fixed = TRUE))

  note <- nomologR:::nomo_report_reading_note()
  expect_match(note, nomologR:::nomo_report_blank, fixed = TRUE)
  expect_match(note, "blank for no flag", fixed = TRUE)
  expect_match(note, "never an instruction to delete", fixed = TRUE)
})


test_that("a rendered report keeps model syntax, quotes, and the title as written (#145)", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  skip_if_not(rmarkdown::pandoc_available())

  run <- make_m9_minimal_run()
  run$decision_log <- dplyr::bind_rows(run$decision_log, tibble::tibble(
    id = "cfa_model", stage = "cfa", scope = "measurement_model",
    observation = "Model supplied.", reason = "", options = "", consequence = "",
    decision = "F =~ a*i1 + a*i2\ni1 ~~ i2",
    rationale = "Equal loadings, and a residual covariance from item wording.",
    source = "researcher_decision"
  ))
  # Rationales that pandoc would read as blocks or split: a numbered and a
  # lettered list, a lone "+", and two thresholds in backticks.
  numbered <- "1) Wording overlap. 2) Seen in MI."
  lettered <- "(a) Wording overlap with i2; (b) prior theory."
  thresholds <- "Released `i1 | t1` and `i1 | t2` as planned."
  run$decision_log <- dplyr::bind_rows(run$decision_log, tibble::tibble(
    id = c("revision", "revision_reason", "expected_sign", "partial_release"),
    stage = "workflow", scope = "measurement_model",
    observation = "Recorded.", reason = "", options = "", consequence = "",
    decision = c("revise", "keep", "+", "release"),
    rationale = c(numbered, lettered, ":::", thresholds),
    source = "researcher_decision"
  ))
  title <- 'Scale "A" -- C:\\Users\\data & <b>x</b>'
  dir <- tempfile("nomo-escape-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)

  html_file <- nomo_report(run, file = file.path(dir, "report.html"), title = title,
                           include_plots = FALSE, include_session = FALSE, quiet = TRUE)
  html <- paste(readLines(html_file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  html <- gsub("(?s)<script[^>]*>.*?</script>", "", html, perl = TRUE)
  # grepl() rather than expect_match(), whose failure message would print the
  # whole self-contained report.
  expect_true(grepl("F =~ a*i1 + a*i2<br>i1 ~~ i2", html, fixed = TRUE))
  expect_false(grepl("<sub></sub>", html, fixed = TRUE))
  expect_false(grepl("a<em>i1", html, fixed = TRUE))
  # No cell became a list: the report has no numbered list at all, and its
  # only bullets are the table of contents, which is not inside a table. Each
  # rationale is in the Workflow decisions table and, for the revision rows,
  # the Deviations table, as typed.
  expect_false(grepl("<ol", html, fixed = TRUE))
  cells <- regmatches(html, gregexpr("(?s)<td[^>]*>.*?</td>", html, perl = TRUE))[[1L]]
  expect_false(any(grepl("<(ul|ol|li|div|p|blockquote)[ >]", cells)))
  shown <- trimws(gsub("<td[^>]*>|</td>", "", cells))
  expect_identical(sum(shown == numbered), 2L)
  expect_identical(sum(shown == lettered), 2L)
  expect_identical(sum(shown == "+"), 1L)
  expect_identical(sum(shown == ":::"), 1L)
  expect_identical(
    sum(shown == "Released <code>i1 | t1</code> and <code>i1 | t2</code> as planned."),
    2L
  )
  # The call is code with straight quotes, not a table cell with curly ones.
  expect_true(grepl(
    "<pre><code>nomo_run(data = dat, scales = list(S = c(&quot;i1&quot;, &quot;i2&quot;)))",
    html, fixed = TRUE
  ))
  expect_false(grepl(paste0("c(", intToUtf8(0x201c), "i1"), html, fixed = TRUE))
  expect_true(grepl(
    "<title>Scale &quot;A&quot; -- C:\\Users\\data &amp; &lt;b&gt;x&lt;/b&gt;</title>",
    html, fixed = TRUE
  ))
  expect_true(grepl('id="abbreviations"', html, fixed = TRUE))
  # The facts under the title, each on its line, with the status in sentence
  # case and the design in words (#144).
  expect_true(grepl(
    "<strong>Workflow status:</strong> Paused<br /> <strong>Sample design:</strong> same sample",
    gsub("\\s+", " ", html), fixed = TRUE
  ))

  docx <- nomo_report(run, file = file.path(dir, "report.docx"), title = title,
                      include_plots = FALSE, include_session = FALSE, quiet = TRUE)
  unz <- file.path(dir, "unz")
  utils::unzip(docx, exdir = unz)
  xml <- paste(readLines(file.path(unz, "word", "document.xml"), warn = FALSE,
                         encoding = "UTF-8"), collapse = "")
  text <- gsub("<[^>]+>", "", xml)
  expect_true(grepl("F =~ a*i1 + a*i2; i1 ~~ i2", text, fixed = TRUE))
  # Two thresholds in one Word cell keep their backticks and their spaces.
  expect_true(grepl(thresholds, text, fixed = TRUE))
  expect_true(grepl(numbered, text, fixed = TRUE))
  expect_true(grepl(lettered, text, fixed = TRUE))
  expect_true(grepl("scales = list(S = c(&quot;i1&quot;, &quot;i2&quot;))", text, fixed = TRUE))
  expect_true(grepl("Scale &quot;A&quot; -- C:\\Users\\data &amp; &lt;b&gt;x&lt;/b&gt;", text,
                    fixed = TRUE))
})


# CRAN policy: files written, session state, and the render environment --------

report_listing <- function(dir) {
  sort(list.files(dir, all.files = TRUE, recursive = TRUE, include.dirs = TRUE))
}

report_scratch_dirs <- function() {
  list.files(tempdir(), pattern = "^nomologR-report-")
}

report_can_render <- function() {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  skip_if_not(rmarkdown::pandoc_available())
}

# Two renders with figures, an HTML report to an absolute path and a Word
# report to a relative one, with what was on disk and in the session before
# and after. The tests below read the record, so the renders happen once.
report_footprint <- local({
  cache <- NULL

  function() {
    if (!is.null(cache)) return(cache)

    run <- make_m9_report_run()
    root <- tempfile("nomo-report-footprint-")
    out <- file.path(root, "out")
    work <- file.path(root, "work")
    dir.create(out, recursive = TRUE)
    dir.create(work)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    template_dir <- dirname(nomologR:::nomo_report_template_path())

    # A graphics device of the caller's, with par() settings of its own.
    grDevices::pdf(NULL)
    device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(device), add = TRUE)
    graphics::par(mar = c(1, 2, 3, 4))

    state <- function() {
      list(
        wd = getwd(),
        options = options(),
        device = grDevices::dev.cur(),
        par = graphics::par(no.readonly = TRUE),
        global = ls(globalenv(), all.names = TRUE),
        wd_files = report_listing(getwd()),
        template_files = report_listing(template_dir),
        scratch = report_scratch_dirs()
      )
    }
    before <- state()

    html <- nomo_report(run, file = file.path(out, "report.html"),
                        include_session = FALSE, quiet = TRUE)
    out_files <- report_listing(out)
    html_text <- paste(readLines(html, warn = FALSE), collapse = "\n")

    render_in_work <- function() {
      old <- setwd(work)
      on.exit(setwd(old), add = TRUE)
      nomo_report(run, file = "relative.docx", include_session = FALSE, quiet = TRUE)
    }
    docx <- render_in_work()

    cache <<- list(
      before = before, after = state(),
      html = html, docx = docx,
      out = normalizePath(out, winslash = "/"),
      work = normalizePath(work, winslash = "/"),
      out_files = out_files, work_files = report_listing(work),
      figures = lengths(regmatches(
        html_text, gregexpr("data:image/png;base64", html_text, fixed = TRUE)
      ))
    )
    cache
  }
})


test_that("a render writes the report and nothing else outside tempdir() (CRAN)", {
  report_can_render()
  seen <- report_footprint()

  # The render drew figures, which knitr writes to disk before pandoc embeds
  # them; none is left beside the report, and neither is an intermediate file.
  expect_gt(seen$figures, 0L)
  expect_identical(seen$out_files, "report.html")
  expect_identical(seen$html, file.path(seen$out, "report.html"))
  # A relative path is written in the working directory, and only it.
  expect_identical(seen$work_files, "relative.docx")
  expect_identical(seen$docx, file.path(seen$work, "relative.docx"))

  # Nothing was written to the session's working directory or to the package
  # directory that holds the template, and the scratch directory under
  # tempdir() was removed.
  expect_identical(seen$after$wd_files, seen$before$wd_files)
  expect_identical(seen$after$template_files, seen$before$template_files)
  expect_identical(seen$after$scratch, seen$before$scratch)
})


test_that("a render leaves the working directory, options, and graphics state as found (CRAN)", {
  report_can_render()
  seen <- report_footprint()

  expect_identical(seen$after$wd, seen$before$wd)
  # Every option set before the render has the value it had.
  expect_identical(seen$after$options[names(seen$before$options)], seen$before$options)
  # The caller's device is still the active one, with its par() settings.
  expect_identical(seen$after$device, seen$before$device)
  expect_identical(seen$after$par, seen$before$par)
  expect_identical(seen$after$par$mar, c(1, 2, 3, 4))
})


test_that("a render assigns nothing in the global environment (CRAN)", {
  report_can_render()
  seen <- report_footprint()
  expect_identical(seen$after$global, seen$before$global)
})


test_that("the template is rendered in an environment that does not expose the workspace (CRAN)", {
  env <- nomologR:::nomo_report_render_env()
  expect_identical(parent.env(env), baseenv())
  expect_length(ls(env, all.names = TRUE), 0L)
  # Each render has an environment of its own.
  expect_false(identical(env, nomologR:::nomo_report_render_env()))
})


test_that("the report template uses only base R and functions whose package it names (CRAN)", {
  # The template runs in a child of the base environment, so a name that is
  # neither defined in the template nor in base R would fail only in the
  # section of the report that uses it. This reads every chunk and every
  # inline expression.
  lines <- readLines(nomologR:::nomo_report_template_path(), warn = FALSE,
                     encoding = "UTF-8")
  fences <- grep("^```", lines)
  starts <- fences[grepl("^```\\{r[ ,}]", lines[fences])]
  ends <- vapply(starts, function(s) min(fences[fences > s]), numeric(1))
  expect_gt(length(starts), 20L)
  chunk_lines <- unlist(Map(seq, starts, ends))
  code <- lines[setdiff(chunk_lines, c(starts, ends))]
  prose <- lines[-chunk_lines]
  inline <- unlist(regmatches(prose, gregexpr("`r [^`]+`", prose)))
  expect_gt(length(inline), 3L)
  exprs <- c(
    as.list(parse(text = code, keep.source = FALSE)),
    lapply(substring(inline, 4L, nchar(inline) - 1L),
           function(z) parse(text = z, keep.source = FALSE)[[1L]])
  )

  # The parts of a call, without the empty arguments of x[i, , drop = FALSE]
  # and of function(x, y).
  children <- function(e) {
    parts <- as.list(e)
    keep <- vapply(seq_along(parts),
                   function(i) !identical(parts[[i]], quote(expr = )), logical(1))
    parts[keep]
  }
  used <- function(e) {
    if (is.name(e)) return(as.character(e))
    if (!is.call(e) && !is.pairlist(e)) return(character())
    if (is.call(e) && is.name(e[[1L]])) {
      head <- as.character(e[[1L]])
      # pkg::name is looked up in the package; x$name reads a field.
      if (head %in% c("::", ":::")) return(character())
      if (head %in% c("$", "@")) return(used(e[[2L]]))
    }
    unlist(lapply(children(e), used))
  }
  defined <- function(e) {
    if (!is.call(e) && !is.pairlist(e)) return(character())
    own <- character()
    if (is.call(e) && is.name(e[[1L]])) {
      head <- as.character(e[[1L]])
      if (head %in% c("<-", "=", "for") && is.name(e[[2L]])) own <- as.character(e[[2L]])
      if (head == "function") own <- names(e[[2L]])
    }
    c(own, unlist(lapply(children(e), defined)))
  }

  names_used <- unique(unlist(lapply(exprs, used)))
  # rmarkdown gives the template its `params`.
  names_defined <- c(unique(unlist(lapply(exprs, defined))), "params")
  free <- setdiff(names_used, names_defined)
  in_base <- vapply(free, exists, logical(1), envir = baseenv(), inherits = FALSE)
  expect_identical(sort(free[!in_base]), character())
  # The walker does see what the template uses and defines.
  expect_true(all(c("emit_table", "run", "cat", "paste") %in% names_used))
  expect_true(all(c("emit_table", "run", "word_output") %in% names_defined))
})


test_that("the finished report is copied to the path asked for, or the failure is reported", {
  rendered <- tempfile(fileext = ".html")
  target <- tempfile(fileext = ".html")
  on.exit(unlink(c(rendered, target)), add = TRUE)
  writeLines("report", rendered)

  out <- nomologR:::nomo_report_deliver(rendered, target)
  expect_identical(out, normalizePath(target, winslash = "/"))
  expect_identical(readLines(target), "report")

  # An existing file is replaced: nomo_report() has checked `overwrite` by then.
  writeLines("newer report", rendered)
  nomologR:::nomo_report_deliver(rendered, target)
  expect_identical(readLines(target), "newer report")

  expect_error(
    nomologR:::nomo_report_deliver(tempfile(fileext = ".html"), target),
    "Could not write the report file"
  )
})


test_that("a render that stops part-way leaves nothing behind (CRAN)", {
  report_can_render()

  run <- make_m9_report_run()
  out <- tempfile("nomo-report-stopped-")
  dir.create(out)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  scratch_before <- report_scratch_dirs()
  wd_before <- getwd()
  wd_files_before <- report_listing(wd_before)
  options_before <- options()

  # The template's last chunk stops, after every figure has been drawn and
  # written to disk.
  testthat::local_mocked_bindings(
    nomo_report_abbreviations = function(...) stop("synthetic render failure"),
    .package = "nomologR"
  )
  expect_error(
    suppressMessages(
      nomo_report(run, file = file.path(out, "report.html"),
                  include_session = FALSE, quiet = TRUE)
    ),
    "synthetic render failure"
  )

  # No report, no figure directory beside where it would have been, and no
  # scratch directory; the session is as it was.
  expect_length(report_listing(out), 0L)
  expect_identical(report_scratch_dirs(), scratch_before)
  expect_identical(getwd(), wd_before)
  expect_identical(report_listing(wd_before), wd_files_before)
  expect_identical(options()[names(options_before)], options_before)

  # The directories made for the report are removed with it (#145); one that
  # was there before is kept.
  expect_error(
    suppressMessages(
      nomo_report(run, file = file.path(out, "new", "deeper", "report.html"),
                  include_session = FALSE, quiet = TRUE)
    ),
    "synthetic render failure"
  )
  expect_true(dir.exists(out))
  expect_length(report_listing(out), 0L)
})


test_that("a directory made for a report is removed only while empty (#145)", {
  root <- tempfile("nomo-report-dirs-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  path <- file.path(root, "a", "b")
  new <- nomologR:::nomo_report_new_dirs(path)
  expect_identical(basename(new), c("b", "a"))
  expect_identical(new[[1L]], path)
  expect_identical(nomologR:::nomo_report_new_dirs(root), character())

  dir.create(path, recursive = TRUE)
  writeLines("kept", file.path(path, "report.html"))
  nomologR:::nomo_report_remove_empty_dirs(new)
  expect_true(file.exists(file.path(path, "report.html")))
  unlink(file.path(path, "report.html"))
  nomologR:::nomo_report_remove_empty_dirs(new)
  expect_false(dir.exists(file.path(root, "a")))
  expect_true(dir.exists(root))
})


test_that("a file where the report's directory would be is never removed (CRAN)", {
  root <- tempfile("nomo-report-file-dir-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  notes <- file.path(root, "notes.txt")
  writeLines("user data", notes)

  # The walk stops at the file, so it is not one of the directories to make.
  expect_identical(nomologR:::nomo_report_new_dirs(notes), character())
  below <- file.path(notes, "sub")
  expect_identical(nomologR:::nomo_report_new_dirs(below), below)

  # Removal touches only empty directories: a file, or a directory that was
  # never made, is left as it is.
  nomologR:::nomo_report_remove_empty_dirs(c(below, notes))
  expect_identical(readLines(notes), "user data")

  # Through nomo_report(): the directory cannot be made, the call stops, and
  # the user's file is still there with what it held.
  report_can_render()
  run <- make_m9_report_run()
  for (file in c(file.path(notes, "report.html"),
                 file.path(notes, "sub", "report.html"))) {
    expect_error(
      nomo_report(run, file = file, include_session = FALSE, quiet = TRUE),
      "Could not create report output directory"
    )
    expect_true(file.exists(notes))
    expect_false(dir.exists(notes))
    expect_identical(readLines(notes), "user data")
  }
  expect_identical(report_listing(root), "notes.txt")
})


test_that("the report shows an infinite HTMT2, and why a pair has none (#207)", {
  skip_on_cran()
  table_of <- function(x, type) {
    nomologR:::nomo_report_display_table(
      nomologR:::nomo_report_component_table(x, "validity", type)
    )
  }
  val <- nomo_validity(zero_fit())
  shown <- table_of(val, "discriminant")
  expect_identical(shown$HTMT2[1:2], c("\u2014", "\u221e"))
  expect_identical(shown$Flag, c("Concern", "Concern", ""))
  log <- table_of(val, "decision_log")
  expect_identical(log$Value[log$Object == "A vs C" & log$Metric == "HTMT2"], "\u221e")
  expect_match(nomologR:::nomo_report_component_summary_text(val),
               "HTMT2 is infinite \\(Inf\\), because a correlation within a\\s+construct is zero")

  val <- apart_validity(apart_fit())
  shown <- table_of(val, "discriminant")
  expect_identical(shown$HTMT2[[1L]], "\u2014")
  expect_identical(shown$HTMT[[1L]], "\u2014")
  log <- table_of(val, "decision_log")
  # A number of pairs of items, not a ratio.
  expect_identical(log$Value[log$Metric == "htmt_no_joint_cases"], "1")
  expect_match(nomologR:::nomo_report_component_summary_text(val),
               "items a1 and b1 were\\s+never answered by the same person")
})
