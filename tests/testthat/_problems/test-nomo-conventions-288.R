# Extracted from test-nomo-conventions.R:288

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "nomologR", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
conventions_text <- function() {
  nomo_test_rd_text("nomologR-package", "Conventions in returned tables")
}
rd_names <- function(text, name) grepl(sprintf("\\code{%s}", name), text, fixed = TRUE)

# test -------------------------------------------------------------------------
quiet <- c("expect_no_warning", "expect_silent", "expect_no_condition", "expect_no_message")
name_of <- function(x) {
    f <- x[[1L]]
    if (is.name(f)) return(as.character(f))
    if (is.call(f) && length(f) == 3L && is.name(f[[1L]]) &&
        as.character(f[[1L]]) %in% c("::", ":::")) {
      return(as.character(f[[3L]]))
    }
    ""
  }
asserts_quiet <- function(x) {
    if (!is.call(x)) return(FALSE)
    name <- name_of(x)
    if (name %in% quiet) return(TRUE)
    args <- as.list(x)[-1L]
    named <- if (is.null(names(args))) rep("", length(args)) else names(args)
    if (name %in% c("expect_warning", "expect_message", "expect_condition")) {
      regexp <- if ("regexp" %in% named) args[["regexp"]] else if (sum(named == "") >= 2L) {
        args[named == ""][[2L]]
      }
      if (identical(regexp, NA)) return(TRUE)
    }
    if (name == "withCallingHandlers" && "warning" %in% named &&
        any(c("stop", "fail", "abort") %in% all.names(args[["warning"]]))) {
      return(TRUE)
    }
    for (i in seq_along(args)) {
      if (!identical(args[[i]], quote(expr = )) && asserts_quiet(args[[i]])) return(TRUE)
    }
    FALSE
  }
on_cran <- function(exprs, file) {
    found <- character()
    for (e in exprs) {
      if (!is.call(e)) next
      if (!identical(name_of(e), "test_that")) {
        if (asserts_quiet(e)) found <- c(found, paste0(file, ": file level"))
        next
      }
      body <- e[[3L]]
      steps <- if (is.call(body) && identical(body[[1L]], as.name("{"))) {
        as.list(body)[-1L]
      } else {
        list(body)
      }
      for (step in steps) {
        if (is.call(step) && name_of(step) == "skip_on_cran") break
        if (asserts_quiet(step)) {
          found <- c(found, paste0(file, ": ", e[[2L]]))
          break
        }
      }
    }
    found
  }
probes <- parse(text = c(
    'test_that("a", { expect_no_warning(f()); skip_on_cran() })',
    'test_that("b", { x <- 1; testthat::expect_silent(f()) })',
    'test_that("c", { expect_warning(f(), NA) })',
    'test_that("d", { y <- list(expect_message(f(), regexp = NA)) })',
    'test_that("e", withCallingHandlers(f(), warning = function(w) stop(w)))',
    'test_that("f", { skip_on_cran(); expect_no_warning(f()) })',
    'test_that("g", { expect_warning(f(), "x"); y[, 1] })',
    'quiet_helper <- function() expect_silent(f())'
  ), keep.source = FALSE)
expect_identical(
    on_cran(as.list(probes), "probe"),
    paste0("probe: ", c("a", "b", "c", "d", "e", "file level"))
  )
files <- list.files(testthat::test_path(), pattern = "^test-.*[.]R$", full.names = TRUE)
expect_gt(length(files), 40L)
found <- character()
for (file in files) {
    found <- c(found, on_cran(as.list(parse(file, keep.source = FALSE)), basename(file)))
  }
expect_identical(found, character())
