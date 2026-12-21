# Extracted from test-nomo-help.R:306

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "nomologR", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
help_rd_flat <- function(topic) {
  rd <- nomo_test_rd(topic)
  gsub("\\s+", " ", paste(as.character(rd, deparse = TRUE), collapse = ""))
}
help_source_file <- function(...) {
  path <- testthat::test_path("..", "..", ...)
  skip_if_not(file.exists(path), paste(file.path(...), "is not available"))
  path
}

# test -------------------------------------------------------------------------
description <- read.dcf(help_source_file("DESCRIPTION"), fields = "Suggests")[[1L]]
expect_match(description, "testthat (>= 3.1.7)", fixed = TRUE)
files <- list.files(testthat::test_path(), pattern = "^test.*[.]R$", full.names = TRUE)
guarded <- vapply(files, function(f) {
    any(grepl("exists(\"local_mocked_bindings\"", readLines(f, warn = FALSE), fixed = TRUE))
  }, logical(1))
expect_false(any(guarded))
