# Extracted from test-nomo-methods.R:1051

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "nomologR", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
methods_run <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) return(cached)

    scales <- list(
      Agency = c("ag1", "ag2", "ag3", "ag4"),
      Persistence = c("pe1", "pe2", "pe3", "pe4"),
      SocialDesirability = c("sd1", "sd2", "sd3")
    )

    h <- nomo_hypotheses(
      "Agency -> Persistence" = positive(min = .20),
      "Agency <-> SocialDesirability" = negligible(within = c(-.15, .15))
    )

    cached <<- nomo_run(
      data = nomo_demo_network,
      scales = scales,
      mode = "research",
      decisions = list(
        factor_count = c(Agency = 1, Persistence = 1, SocialDesirability = 1),
        cfa_model = nomo_model(scales),
        measurement_model = "proceed"
      ),
      settings = list(
        # Ten null data sets: the methods credited do not depend on how many.
        # A full guided workflow, so the tests that use it skip on CRAN.
        factors = list(seed = 2026, n_iter = 10),
        invariance = list(
          group = "group",
          levels = c("configural", "metric", "scalar"),
          localize = TRUE
        ),
        network = list(hypotheses = h)
      )
    )
    cached
  }
})
methods_compare_models <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) return(cached)
    full <- "A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3 + b4 + b5"
    fixed <- "A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3 + b4 + 0*b5"
    items <- c(paste0("a", 1:5), paste0("b", 1:5))
    cached <<- list(
      ml = list(
        nomo_cfa(full, data = nomo_demo_continuous),
        nomo_cfa(fixed, data = nomo_demo_continuous)
      ),
      mlr = list(
        nomo_cfa(full, data = nomo_demo_continuous, estimator = "MLR"),
        nomo_cfa(fixed, data = nomo_demo_continuous, estimator = "MLR")
      ),
      wlsmv = list(
        nomo_cfa(full, data = nomo_demo_ordinal, ordered = items),
        nomo_cfa(fixed, data = nomo_demo_ordinal, ordered = items)
      )
    )
    cached
  }
})

# test -------------------------------------------------------------------------
man <- testthat::test_path("..", "..", "man")
rds <- if (dir.exists(man)) {
    files <- list.files(man, pattern = "[.]Rd$", full.names = TRUE)
    stats::setNames(lapply(files, tools::parse_Rd), basename(files))
  } else {
    tools::Rd_db("nomologR")
  }
expect_gt(length(rds), 20L)
deparsed <- function(parts) {
    gsub("\\s+", " ", paste(vapply(parts, function(p) {
      paste(as.character(structure(list(p), class = "Rd"), deparse = TRUE), collapse = "")
    }, character(1)), collapse = " "))
  }
pages <- lapply(rds, function(rd) {
    tags <- vapply(rd, attr, character(1), "Rd_tag")
    list(text = deparsed(rd[tags != "\\references"]),
         references = deparsed(rd[tags == "\\references"]))
  })
names(pages) <- sub("[.]Rd$", "", names(rds))
secondary <- do.call(rbind, lapply(names(pages), function(topic) {
    found <- nomo_test_secondary_citations(pages[[topic]]$text)
    if (nrow(found)) cbind(topic = topic, found) else NULL
  }))
expect_setequal(secondary$source[secondary$topic == "nomo_hierarchical"],
                  c("Grice (2001)", "Rodriguez (2016)"))
expect_setequal(secondary$source[secondary$topic == "nomo_scores"], "Grice (2001)")
expect_true("Gorsuch (1983)" %in% secondary$work)
for (i in seq_len(nrow(secondary))) {
    references <- pages[[secondary$topic[[i]]]]$references
    expect_true(nomo_test_listed(secondary$source[[i]], references),
                label = paste(secondary$topic[[i]], "lists", secondary$source[[i]]))
  }
