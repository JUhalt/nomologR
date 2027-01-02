# Fixtures ---------------------------------------------------------------------
#
# Genuine contentvalidR output from the v0.6.0 to v0.10.1 tags, from its
# 0.99.0 release candidate, and from its 1.0.0 and 1.4.0 releases, stored so the
# reader is tested against the real interface without contentvalidR installed
# (#46, #53). See fixtures/contentvalidR/README.md and MANIFEST.csv.

handoff_versions <- c("0.6.0", "0.7.0", "0.8.0", "0.9.0", "0.10.0", "0.10.1", "0.99.0",
                      "1.0.0", "1.4.0")

# Every stored version after `version`, so a version added to the end of
# handoff_versions joins each comparison with an earlier baseline.
handoff_versions_after <- function(version) {
  stopifnot(version %in% handoff_versions)
  handoff_versions[seq_along(handoff_versions) > match(version, handoff_versions)]
}

# The first producer version each fit is stored for. The nine-expert panel
# joined the fixtures at 0.7.0 and the none-reversed sort at 0.9.0. The three
# congruence fits start at 0.99.0, the first producer that hands off the index
# of item-objective congruence with one row per item, so they are stored from
# 0.99.0 on only. The two-sided Delphi starts at 1.4.0, the first producer with
# a two-sided consensus rule.
handoff_fit_from <- c(
  "walkthrough-sort" = "0.6.0",
  "expert-krippendorff" = "0.6.0",
  "delphi" = "0.6.0",
  "expert-nine" = "0.7.0",
  "walkthrough-sort-none-reversed" = "0.9.0",
  "congruence-targeted" = "0.99.0",
  "congruence-untargeted" = "0.99.0",
  "congruence-untargeted-default" = "0.99.0",
  "delphi-two-sided" = "1.4.0"
)

# The stored versions of one fit: every version from its first on.
handoff_fit_versions <- function(fit) {
  handoff_versions[numeric_version(handoff_versions) >= handoff_fit_from[[fit]]]
}

handoff_fixture <- function(fit, version) {
  readRDS(test_path(
    "fixtures", "contentvalidR", sprintf("handoff-%s-v%s.rds", fit, version)
  ))
}


# Response data with the reviewed items' names: two correlated factors, five
# response options.
handoff_responses <- function(items, n = 300, seed = 46) {
  set.seed(seed)
  f <- stats::rnorm(n)
  out <- lapply(items, function(i) {
    as.numeric(pmin(5, pmax(1, round(3 + f + stats::rnorm(n, sd = .9)))))
  })
  names(out) <- items
  as.data.frame(out)
}

walkthrough_items <- c(paste0("EF", 1:6), paste0("TF", 1:6))


# Reading every fixture ---------------------------------------------------------

test_that("the stored fixtures are the ones the version list and the manifest name", {
  # A file stored without its version in handoff_versions would be left out of
  # every test below without a failure, so the two are compared here.
  directory <- test_path("fixtures", "contentvalidR")
  stored <- sort(list.files(directory, pattern = "^handoff-.*[.]rds$"))
  named <- unlist(lapply(names(handoff_fit_from), function(fit) {
    sprintf("handoff-%s-v%s.rds", fit, handoff_fit_versions(fit))
  }))
  expect_identical(stored, sort(named))

  # A tarball stores a path portably only up to 100 bytes, and R CMD check
  # notes a longer one, so every stored file's path in the source package must
  # fit.
  in_package <- function(file) {
    file.path("nomologR", "tests", "testthat", "fixtures", "contentvalidR", file)
  }
  for (file in stored) {
    expect_lte(nchar(in_package(file), type = "bytes"), 100L, label = file)
  }

  # MANIFEST.csv records each stored file once, with the version its name
  # carries and the checksum of the bytes stored.
  manifest <- utils::read.csv(file.path(directory, "MANIFEST.csv"), colClasses = "character")
  rows <- manifest[grepl("[.]rds$", manifest$file), ]
  expect_identical(sort(rows$file), stored)
  expect_identical(sub("^handoff-.*-v([0-9.]+)[.]rds$", "\\1", rows$file),
                   rows$contentvalidR_version)
  expect_identical(unname(tools::md5sum(file.path(directory, rows$file))), rows$md5)
  # The generator is left out of the built package, so its checksum is
  # compared only where the source tree is at hand.
  generator <- file.path(directory, "make-handoff-fixtures.R")
  if (file.exists(generator)) {
    expect_identical(unname(tools::md5sum(generator)),
                     manifest$md5[manifest$file == "make-handoff-fixtures.R"])
  }
})


test_that("every stored handoff is read without contentvalidR", {
  # The congruence fit handed off with the default keep carries no item, so it
  # is refused, not read; its own test is below.
  for (fit in setdiff(names(handoff_fit_from), "congruence-untargeted-default")) {
    for (version in handoff_fit_versions(fit)) {
      raw <- handoff_fixture(fit, version)
      h <- nomologR:::nomo_handoff_read(raw)

      expect_s3_class(h, "nomo_handoff")
      expect_identical(h$provenance$schema_version, 1L)
      expect_identical(h$provenance$package_version, version)
      expect_identical(h$items, raw$item_evidence$item[raw$item_evidence$carried])
      # Keying fields first appear in 0.7.0; before that they are absent, not
      # an error.
      expect_identical(h$keying$recorded, version != "0.6.0")
    }
  }
})


test_that("every producer version agrees on the carry decisions of the original fits", {
  decision <- c("item", "scale", "carried", "status", "recommendation")
  for (fit in c("walkthrough-sort", "expert-krippendorff", "delphi")) {
    first <- nomologR:::nomo_handoff_read(handoff_fixture(fit, "0.6.0"))
    for (version in handoff_versions[-1L]) {
      later <- nomologR:::nomo_handoff_read(handoff_fixture(fit, version))
      expect_identical(later$items, first$items)
      expect_identical(later$scales, first$scales)
      expect_identical(later$evidence[, decision], first$evidence[, decision])
    }
    # The rule text is prose the schema leaves free to change: 0.8.0 rewrote
    # it in counts, citing Lynn (1986), and 0.99.0 rewrites it again. So it is
    # left out of the comparison, and every later version must hand off the
    # same evidence in every other column, each decision column included.
    expect_identical(
      nomologR:::nomo_handoff_read(handoff_fixture(fit, "0.7.0"))$evidence$rule,
      first$evidence$rule
    )
    without_rule <- function(version) {
      evidence <- nomologR:::nomo_handoff_read(handoff_fixture(fit, version))$evidence
      evidence[setdiff(names(evidence), "rule")]
    }
    for (version in handoff_versions_after("0.8.0")) {
      expect_identical(without_rule(version), without_rule("0.8.0"))
      expect_true(all(decision %in% names(without_rule(version))))
    }
  }
})


test_that("items a two-sided Delphi agreed against are held back in its words", {
  raw <- handoff_fixture("delphi-two-sided", "1.4.0")
  h <- nomologR:::nomo_handoff_read(raw)
  expect_identical(h$items, "T1")
  expect_identical(h$evidence$recommendation,
                   c("Consensus", "Consensus against", "No consensus", "No consensus"))
  # The new statistic passes through with its note.
  disagree <- h$statistics[h$statistics$statistic == "proportion disagreeing", ]
  expect_identical(disagree$item, paste0("T", 1:4))
  expect_equal(disagree$value, c(.10, .75, .20, .25))
  expect_true(all(is.na(disagree$criterion)) && all(nzchar(disagree$note)))

  out <- nomo_screen(handoff_responses(paste0("T", 1:4)), items = raw)
  expect_identical(out$items, "T1")
  held <- out$decision_log[out$decision_log$metric == "held_back_item", ]
  expect_identical(held$object, c("T2", "T3", "T4"))
  expect_match(held$observation[[1L]], "recommendation \"Consensus against\"", fixed = TRUE)
})


test_that("the screen follows the carry decision the object records, not its producer version", {
  # Seven of nine experts rate N7 relevant. Lynn (1986) requires seven of nine;
  # contentvalidR 0.7.0 compared the I-CVI with a rounded .78 and held N7 back,
  # and 0.8.0 compares counts and carries it.
  data <- handoff_responses(c("N9", "N8", "N7", "N6"))
  held_back <- function(version) {
    out <- nomo_screen(data, items = handoff_fixture("expert-nine", version))
    log <- out$decision_log
    list(items = out$items, held = log$object[log$metric == "held_back_item"])
  }
  expect_identical(held_back("0.7.0"), list(items = c("N9", "N8"), held = c("N7", "N6")))
  expect_identical(held_back("0.8.0"), list(items = c("N9", "N8", "N7"), held = "N6"))
  for (version in handoff_versions_after("0.8.0")) {
    expect_identical(held_back(version), held_back("0.8.0"))
  }
})


test_that("declared keying maps onto reverse and scale_range as agreed", {
  # 0.7.0 walkthrough: EF2 and TF2 reverse-worded on a 1-5 response scale.
  keyed <- nomologR:::nomo_handoff_read(handoff_fixture("walkthrough-sort", "0.7.0"))$keying
  expect_true(keyed$declared)
  expect_identical(keyed$reverse, c("EF2", "TF2"))
  expect_identical(keyed$scale_range, c(1, 5))

  # 0.7.0 expert panel: keying NA throughout means nobody said.
  unknown <- nomologR:::nomo_handoff_read(handoff_fixture("expert-krippendorff", "0.7.0"))$keying
  expect_true(unknown$recorded)
  expect_false(unknown$declared)
  expect_null(unknown$reverse)
  expect_null(unknown$scale_range)

  # "Checked, none reversed" is a different fact from "nobody said". This
  # fixture is the walkthrough sort with every item's keying recorded as 1.
  read <- nomologR:::nomo_handoff_read(
    handoff_fixture("walkthrough-sort-none-reversed", "0.9.0")
  )
  for (version in handoff_versions_after("0.9.0")) {
    expect_identical(
      nomologR:::nomo_handoff_read(
        handoff_fixture("walkthrough-sort-none-reversed", version)
      )$keying,
      read$keying
    )
  }
  none <- read$keying
  expect_true(none$declared)
  expect_identical(none$reverse, character(0))
  expect_identical(none$scale_range, c(1, 5))
  log <- nomologR:::nomo_handoff_log(read)
  expect_match(log$observation[log$metric == "keying"],
               "declared keying with no reverse-keyed item", fixed = TRUE)
})


test_that("a handoff without panel statistics is read, since not every review has them", {
  raw <- handoff_fixture("walkthrough-sort", "0.7.0")
  raw$panel_statistics <- NULL
  expect_null(nomologR:::nomo_handoff_read(raw)$panel)
  expect_s3_class(
    nomologR:::nomo_handoff_read(handoff_fixture("expert-krippendorff", "0.7.0"))$panel,
    "tbl_df"
  )
})


# Screening ---------------------------------------------------------------------

test_that("nomo_screen screens only carried items and quotes held-back ones verbatim", {
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  data <- handoff_responses(walkthrough_items)
  out <- nomo_screen(data, items = h)

  expect_identical(out$items, h$items)
  expect_false(any(c("EF5", "TF5") %in% out$item_summary$item))
  expect_s3_class(out$handoff, "nomo_handoff")

  log <- out$decision_log
  provenance <- log[log$metric == "content_review_provenance", ]
  expect_match(provenance$observation, "contentvalidR 0.7.0", fixed = TRUE)
  expect_match(provenance$observation, "not from these data", fixed = TRUE)
  expect_match(provenance$reference, "Howard & Melloy (2016)", fixed = TRUE)

  held <- log[log$metric == "held_back_item", ]
  expect_identical(held$object, c("EF5", "TF5"))
  expect_match(held$observation[[1L]],
               "status \"Review\", recommendation \"Review\"", fixed = TRUE)

  counts <- log[log$metric == "carry_decisions", ]
  expect_match(counts$observation, "10 of 12 reviewed items were carried and 2 held back",
               fixed = TRUE)
})


test_that("the handoff's scales and keying reach the careless-responding indices", {
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  out <- nomo_screen(handoff_responses(walkthrough_items), items = h, effort = TRUE)

  expect_identical(out$effort_settings$reverse, c("EF2", "TF2"))
  expect_identical(out$effort_settings$scale_range, c(1, 5))
  expect_identical(names(out$effort_settings$scales), c("EF", "TF"))
  keying <- out$decision_log[out$decision_log$metric == "keying", ]
  expect_match(keying$observation, "EF2, TF2, on a 1 to 5 response scale", fixed = TRUE)
})


test_that("a handoff without keying leaves keying undeclared, never forward", {
  h <- handoff_fixture("walkthrough-sort", "0.6.0")
  out <- nomo_screen(handoff_responses(walkthrough_items), items = h, effort = TRUE)

  expect_null(out$effort_settings$reverse)
  keying <- out$decision_log[out$decision_log$metric == "keying", ]
  expect_match(keying$observation, "predates keying fields", fixed = TRUE)
})


test_that("keying supplied in the call is the researcher's and is recorded as such", {
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  out <- nomo_screen(handoff_responses(walkthrough_items), items = h, effort = TRUE,
                     reverse = "EF2", scale_range = c(1, 5))

  expect_identical(out$effort_settings$reverse, "EF2")
  expect_true("keying_override" %in% out$decision_log$metric)
})


test_that("the keying rows say what was used, from the handoff or the call (#145)", {
  data <- handoff_responses(walkthrough_items)
  rows <- function(out, metric) {
    out$decision_log[out$decision_log$metric == metric, , drop = FALSE]
  }

  # Keying declared without a range, completed by the call's range: the items
  # are recoded, and nothing declared was set aside.
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  h$item_evidence$response_min <- NA_integer_
  h$item_evidence$response_max <- NA_integer_
  completed <- nomo_screen(data, items = h, effort = TRUE, scale_range = c(1, 5))
  expect_identical(completed$effort_settings$reverse, c("EF2", "TF2"))
  keying <- rows(completed, "keying")$observation
  expect_identical(keying,
                   "Content review declared reverse-keyed items EF2, TF2, without the response scale.")
  expect_match(rows(completed, "keying_completed")$observation,
               "`scale_range` (1 to 5) was supplied in the call.", fixed = TRUE)
  expect_false("keying_override" %in% completed$decision_log$metric)
  # Without the call's range, the same handoff cannot be recoded, and says so.
  alone <- nomo_screen(data, items = h)
  expect_match(rows(alone, "keying")$observation, "so they cannot be recoded here", fixed = TRUE)
  expect_false("keying_completed" %in% alone$decision_log$metric)

  # Keying given to match the handoff replaces nothing.
  full <- handoff_fixture("walkthrough-sort", "0.7.0")
  same <- nomo_screen(data, items = full, reverse = c("TF2", "EF2"), scale_range = c(1, 5))
  expect_false(any(c("keying_override", "keying_completed") %in% same$decision_log$metric))

  # A replaced `reverse` and a replaced range are each named with both values.
  replaced <- nomo_screen(data, items = full, reverse = "EF2", scale_range = c(0, 6))
  override <- rows(replaced, "keying_override")
  expect_match(override$observation,
               "`reverse` (EF2) was supplied in the call, so it was used in place of the reverse-keyed items the handoff declared (EF2, TF2).",
               fixed = TRUE)
  expect_match(override$observation,
               "`scale_range` (0 to 6) was supplied in the call, so it was used in place of the response scale the handoff declared (1 to 5).",
               fixed = TRUE)
  expect_identical(override$recommendation, "Record why the declared keying was set aside.")
  none <- nomo_screen(data, items = full, reverse = character(0))
  expect_match(rows(none, "keying_override")$observation, "`reverse` (none) was supplied",
               fixed = TRUE)
  # One declared item is "the reverse-keyed item" (#145).
  one <- list(
    origin = c(reverse = "override", scale_range = "handoff"),
    given = list(reverse = character(0), scale_range = c(1, 5)),
    recorded = list(reverse = "EF2", scale_range = c(1, 5))
  )
  expect_match(
    nomologR:::nomo_handoff_keying_rows(nomologR:::nomo_log_new(), one, "screen")$observation,
    "in place of the reverse-keyed item the handoff declared (EF2).", fixed = TRUE
  )
})


test_that("responses outside the handoff's response scale are a concern, never recoded (#145)", {
  # The handoff declares a 1 to 5 scale; these data are coded 0 to 4.
  h <- handoff_fixture("walkthrough-sort", "0.10.1")
  data <- handoff_responses(walkthrough_items) - 1
  out <- nomo_screen(data, items = h)
  rows <- out$decision_log[out$decision_log$metric == "out_of_range", ]
  expect_identical(rows$object, h$items)
  expect_true(all(rows$severity == "concern"))
  expect_match(rows$observation[rows$object == "EF2"],
               "outside the declared response scale of 1 to 5 (observed 0 to 4).", fixed = TRUE)
  expect_match(rows$recommendation[rows$object == "EF2"], "declared reverse-keyed", fixed = TRUE)
  expect_no_match(rows$recommendation[rows$object == "EF1"], "declared reverse-keyed",
                  fixed = TRUE)
  expect_true(all(summary(out)$item_review$attention == "concern"))
  # The indices would recode EF2 and TF2 on the wrong scale, so they are refused.
  expect_error(nomo_screen(data, items = h, effort = TRUE),
               "Outside it: EF2 (observed 0 to 4), TF2 (observed 0 to 4).", fixed = TRUE)
  # The researcher's range in the call is the one compared.
  expect_false("out_of_range" %in%
                 nomo_screen(data, items = h, scale_range = c(0, 4))$decision_log$metric)
})


test_that("construct membership is credited to content review only when it made one (#145)", {
  provenance <- function(out) {
    out$decision_log$observation[out$decision_log$metric == "content_review_provenance"]
  }
  # A review with no construct mapping supplied items only.
  delphi <- nomo_screen(handoff_responses(paste0("S", 1:5)),
                        items = handoff_fixture("delphi", "0.10.1"))
  expect_match(provenance(delphi), "^Items came from content review in contentvalidR 0\\.10\\.1")
  expect_false("scales_override" %in% delphi$decision_log$metric)

  h <- handoff_fixture("walkthrough-sort", "0.10.1")
  data <- handoff_responses(walkthrough_items)
  declared <- nomo_screen(data, items = h)
  expect_match(provenance(declared), "^Items and their construct membership came from")

  # Scales given in the call replace the review's, and a row says so.
  mine <- nomo_screen(data, items = h, scales = list(X = c("EF1", "EF2"), Y = c("TF1", "TF2")))
  expect_match(provenance(mine), "^Items came from content review")
  row <- mine$decision_log[mine$decision_log$metric == "scales_override", ]
  expect_identical(row$severity, "info")
  expect_match(row$observation,
               "used in place of the construct membership the handoff declared (EF and TF).",
               fixed = TRUE)
  expect_identical(row$recommendation, "Record why the declared construct membership was set aside.")

  # The handoff's own scales, in any order, replace nothing.
  echoed <- nomo_screen(data, items = h, scales = rev(lapply(h$scales, rev)))
  expect_false("scales_override" %in% echoed$decision_log$metric)
  expect_match(provenance(echoed), "^Items and their construct membership")
  expect_false(nomologR:::nomo_handoff_same_scales(list(EF = "EF1"), h$scales))
  expect_false(nomologR:::nomo_handoff_same_scales("EF1", h$scales))
  wrong_items <- h$scales
  wrong_items$EF <- wrong_items$EF[-1L]
  expect_false(nomologR:::nomo_handoff_same_scales(wrong_items, h$scales))
})


test_that("a held-back item's missing status or recommendation is not quoted as NA (#145)", {
  h <- handoff_fixture("walkthrough-sort", "0.10.1")
  ev <- h$item_evidence
  ev$recommendation[ev$item == "EF5"] <- NA_character_
  ev$status[ev$item == "TF5"] <- NA_character_
  ev$recommendation[ev$item == "TF5"] <- NA_character_
  h$item_evidence <- ev
  log <- nomo_screen(handoff_responses(walkthrough_items), items = h)$decision_log
  held <- log$observation[log$metric == "held_back_item"]
  expect_identical(held, c(
    "EF5 was held back by content review: status \"Review\".",
    "TF5 was held back by content review."
  ))
  expect_false(any(grepl("\"NA\"", log$observation, fixed = TRUE)))

  ev$status[ev$item == "TF5"] <- "Review"
  ev$recommendation[ev$item == "EF5"] <- "Revise"
  h$item_evidence <- ev
  log <- nomo_screen(handoff_responses(walkthrough_items), items = h)$decision_log
  expect_identical(log$observation[log$metric == "held_back_item"], c(
    "EF5 was held back by content review: status \"Review\", recommendation \"Revise\".",
    "TF5 was held back by content review: status \"Review\"."
  ))
})


test_that("a handoff that carries no items is refused with what content review decided (#145)", {
  h <- handoff_fixture("walkthrough-sort", "0.10.1")
  h$item_evidence$carried <- FALSE
  h$items <- character(0)
  h$scales <- stats::setNames(list(), character(0))
  data <- handoff_responses(walkthrough_items)
  message <- paste(
    "This handoff carries no items: content review held back all 12 reviewed",
    "items (status counts: Review 2, Supported 10) under the carry rule",
    "keep = \"Supported\"."
  )
  expect_error(nomo_screen(data, items = h), message, fixed = TRUE)
  # The statuses `keep` would have to name are the ones this handoff holds.
  expect_error(nomo_screen(data, items = h),
               "naming the statuses to carry in `keep` (here \"Supported\" or \"Review\"), and record why.",
               fixed = TRUE)
  expect_error(nomo_run(data, scales = h), message, fixed = TRUE)
  # A rule that names several statuses is written as it is typed.
  several <- h
  several$provenance$keep <- c("Supported", "Descriptive only")
  expect_error(nomo_screen(data, items = several),
               "under the carry rule keep = c(\"Supported\", \"Descriptive only\").", fixed = TRUE)

  # Without a recorded carry rule, or with no reviewed items, it still says so.
  h$provenance$keep <- NULL
  expect_error(nomologR:::nomo_handoff_read(h),
               "(status counts: Review 2, Supported 10). nomologR analyzes", fixed = TRUE)
  h$item_evidence <- h$item_evidence[0, , drop = FALSE]
  expect_error(nomologR:::nomo_handoff_read(h),
               "held back all 0 reviewed items (status counts: none recorded)", fixed = TRUE)
  expect_error(nomologR:::nomo_handoff_read(h),
               "naming the statuses to carry in `keep`, and record why.", fixed = TRUE)
})


# Congruence --------------------------------------------------------------------
#
# The three congruence fits start at contentvalidR 0.99.0 (handoff_fit_from),
# so each test below is defined once for every stored version from 0.99.0 on.
# Five experts rated items C1, C2 and C3 against objectives A, B and C;
# make-handoff-fixtures.R holds the ratings.

for (version in handoff_fit_versions("congruence-targeted")) {
  test_that(sprintf("a congruence handoff with a target mapping is read as decided (%s)", version), {
    raw <- handoff_fixture("congruence-targeted", version)
    h <- nomologR:::nomo_handoff_read(raw)

    # One row per item. C2 fell below the congruence criterion: held back.
    expect_identical(h$evidence$item, c("C1", "C2", "C3"))
    expect_identical(h$evidence$carried, c(TRUE, FALSE, TRUE))
    expect_identical(h$items, c("C1", "C3"))
    # The objective each item was written for is its construct.
    expect_identical(h$scales, list(A = "C1", C = "C3"))
    expect_identical(h$provenance$mode, "congruence")

    # The producer's words pass through as written.
    expect_identical(h$evidence$status, c("Supported", "Review", "Supported"))
    expect_identical(h$evidence$status, raw$item_evidence$status)
    expect_identical(h$evidence$recommendation, raw$item_evidence$recommendation)
    expect_false(anyNA(h$evidence$recommendation))

    # So do the statistics: the index, held to its criterion, and the two mean
    # ratings beside it, once for each item, with the note naming C2's tied
    # competitors.
    expect_identical(as.list(h$statistics), as.list(raw$item_statistics))
    labels <- c("target IOC", "target mean rating", "competitor mean rating")
    expect_setequal(h$statistics$statistic, labels)
    for (label in labels) {
      expect_identical(h$statistics$item[h$statistics$statistic == label], c("C1", "C2", "C3"))
    }
    tied <- h$statistics[h$statistics$item == "C2" &
                           h$statistics$statistic == "competitor mean rating", ]
    expect_true(nzchar(tied$note))

    # The screen analyzes the carried items and quotes the held-back one.
    out <- nomo_screen(handoff_responses(c("C1", "C2", "C3")), items = raw)
    expect_identical(out$items, c("C1", "C3"))
    log <- out$decision_log
    expect_match(log$observation[log$metric == "content_review_provenance"],
                 "^Items and their construct membership came from content review")
    expect_match(log$observation[log$metric == "carry_decisions"],
                 "2 of 3 reviewed items were carried and 1 held back. Status counts: Review 1, Supported 2.",
                 fixed = TRUE)
    held <- log[log$metric == "held_back_item", ]
    expect_identical(held$object, "C2")
    expect_identical(held$observation, sprintf(
      "C2 was held back by content review: status \"Review\", recommendation \"%s\".",
      raw$item_evidence$recommendation[[2L]]
    ))
  })
}


for (version in handoff_fit_versions("congruence-untargeted")) {
  test_that(sprintf("a congruence handoff without a target mapping carries described items (%s)", version), {
    raw <- handoff_fixture("congruence-untargeted", version)
    h <- nomologR:::nomo_handoff_read(raw)

    # One row per item, each carried because `keep` names its status.
    expect_identical(h$evidence$item, c("C1", "C2", "C3"))
    expect_identical(h$items, c("C1", "C2", "C3"))
    expect_identical(h$evidence$status[h$evidence$carried], rep("Descriptive only", 3L))
    expect_identical(h$provenance$keep, "Supported, Descriptive only")
    expect_null(h$scales)

    # Every carried item has the one statistic this fit hands off.
    expect_identical(as.list(h$statistics), as.list(raw$item_statistics))
    expect_identical(h$statistics$item[h$statistics$statistic == "highest IOC"], h$items)

    # Nothing was held back, and the log says under which rule.
    out <- nomo_screen(handoff_responses(h$items), items = raw)
    expect_identical(out$items, h$items)
    log <- out$decision_log
    expect_false("held_back_item" %in% log$metric)
    expect_match(log$observation[log$metric == "content_review_provenance"],
                 "carry rule: Supported, Descriptive only", fixed = TRUE)
    expect_match(log$observation[log$metric == "carry_decisions"],
                 "3 of 3 reviewed items were carried and 0 held back. Status counts: Descriptive only 3.",
                 fixed = TRUE)
    # No target mapping means no construct membership for a guided run.
    expect_error(nomo_run(handoff_responses(h$items), scales = raw),
                 "does not invent construct membership", fixed = TRUE)
  })
}


for (version in handoff_fit_versions("congruence-untargeted-default")) {
  test_that(sprintf("a congruence handoff that carries nothing under the default keep is refused (%s)", version), {
    # The same fit as above, handed off with content_handoff()'s default
    # keep = "Supported": no decision rule was applied, so no item is carried.
    raw <- handoff_fixture("congruence-untargeted-default", version)
    expect_identical(raw$items, character(0))
    expect_identical(raw$item_evidence$item, c("C1", "C2", "C3"))

    message <- paste(
      "This handoff carries no items: content review held back all 3 reviewed",
      "items (status counts: Descriptive only 3) under the carry rule",
      "keep = \"Supported\". nomologR analyzes only carried items, so there is",
      "nothing to screen. To analyze items the review did not carry, produce",
      "the handoff again with contentvalidR's content_handoff(), naming the",
      "statuses to carry in `keep` (here \"Descriptive only\"), and record why."
    )
    data <- handoff_responses(c("C1", "C2", "C3"))
    expect_identical(tryCatch(nomologR:::nomo_handoff_read(raw), error = conditionMessage),
                     message)
    expect_error(nomo_screen(data, items = raw), message, fixed = TRUE)
    expect_error(nomo_run(data, scales = raw), message, fixed = TRUE)
  })
}


test_that("a carried item missing from the data is refused, not dropped", {
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  data <- handoff_responses(setdiff(walkthrough_items, c("EF1", "TF6")))
  expect_error(nomo_screen(data, items = h), "carried items that are not columns of `data`: EF1, TF6",
               fixed = TRUE)
  data <- handoff_responses(setdiff(walkthrough_items, "EF1"))
  expect_error(nomo_screen(data, items = h), "carried an item that is not a column of `data`: EF1.",
               fixed = TRUE)
})


test_that("a review with no construct mapping can be screened", {
  h <- handoff_fixture("delphi", "0.7.0")
  out <- nomo_screen(handoff_responses(paste0("S", 1:5)), items = h)

  expect_identical(out$items, c("S1", "S2", "S3", "S5"))
  held <- out$decision_log[out$decision_log$metric == "held_back_item", ]
  expect_identical(held$object, "S4")
  expect_match(held$observation,
               "status \"Review\", recommendation \"No consensus\"", fixed = TRUE)
})


test_that("an item the panel agreed against is held back in contentvalidR's words", {
  # contentvalidR 1.4.0 adds this decision for its optional two-sided rule
  # (JUhalt/contentvalidR#143). The status is one nomologR already knows.
  h <- handoff_fixture("delphi", "0.7.0")
  h$item_evidence$recommendation[h$item_evidence$item == "S4"] <- "Consensus against"
  out <- nomo_screen(handoff_responses(paste0("S", 1:5)), items = h)

  expect_identical(out$items, c("S1", "S2", "S3", "S5"))
  expect_identical(
    out$decision_log$observation[out$decision_log$metric == "held_back_item"],
    "S4 was held back by content review: status \"Review\", recommendation \"Consensus against\"."
  )
})


# The guided workflow -----------------------------------------------------------

test_that("nomo_run takes its scales and their provenance from the handoff", {
  skip_on_cran()
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  run <- nomo_run(handoff_responses(walkthrough_items), scales = h,
                  settings = list(factors = list(seed = 46)))

  expect_identical(run$scales, h$scales)
  expect_s3_class(run$handoff, "nomo_handoff")

  log <- run$decision_log
  review <- log[log$id == "content_review", ]
  expect_identical(review$source, "content_review")
  expect_match(review$observation, "contentvalidR 0.7.0", fixed = TRUE)

  held <- log[startsWith(log$id, "held_back:"), ]
  expect_identical(held$scope, c("EF", "TF"))
  expect_true(all(held$source == "content_review"))

  definitions <- log[startsWith(log$id, "scale_definition:"), ]
  expect_true(all(definitions$source == "content_review"))
  expect_match(definitions$observation[[1L]], "carried from content review", fixed = TRUE)
})


test_that("nomo_run refuses a review with no construct mapping and says what to do", {
  h <- handoff_fixture("expert-krippendorff", "0.7.0")
  expect_error(
    nomo_run(handoff_responses(paste0("Item", 1:5)), scales = h),
    "does not invent construct membership", fixed = TRUE
  )
  expect_error(
    nomo_run(handoff_responses(paste0("Item", 1:5)), scales = h),
    "Carried items: Item1, Item2, Item3.", fixed = TRUE
  )
})


test_that("a run without a handoff is unchanged", {
  skip_on_cran()
  scales <- list(A = c("EF1", "EF2", "EF3"), B = c("TF1", "TF2", "TF3"))
  run <- nomo_run(handoff_responses(walkthrough_items), scales = scales,
                  settings = list(factors = list(seed = 46)))
  expect_null(run$handoff)
  expect_false("content_review" %in% run$decision_log$source)
})


# Refusals ----------------------------------------------------------------------

test_that("an unknown schema version is refused, naming both package versions", {
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  h$provenance$schema_version <- 2L
  expect_error(
    nomologR:::nomo_handoff_read(h),
    "schema version 2, written by contentvalidR 0.7.0", fixed = TRUE
  )
  expect_error(nomologR:::nomo_handoff_read(h), "reads schema version 1", fixed = TRUE)

  # Provenance that is not a list records neither a version nor a producer,
  # and a run or a screen refuses it the same way.
  h$provenance <- "contentvalidR 1.0"
  refusal <- "This handoff uses schema version (none), written by contentvalidR an unknown version."
  expect_error(nomo_run(scales = h), refusal, fixed = TRUE)
  expect_error(nomo_screen(handoff_responses(walkthrough_items), items = h), refusal,
               fixed = TRUE)
})


test_that("a schema version is read only as a single whole number (#145)", {
  version <- function(v) {
    h <- handoff_fixture("walkthrough-sort", "0.7.0")
    h$provenance$schema_version <- v
    h
  }
  # Each of these was truncated to version 1 and read.
  expect_error(nomologR:::nomo_handoff_read(version(1.9)), "uses schema version 1.9,",
               fixed = TRUE)
  expect_error(nomologR:::nomo_handoff_read(version("1.5")), "uses schema version 1.5,",
               fixed = TRUE)
  expect_error(nomologR:::nomo_handoff_read(version(1:2)), "uses schema version c(1, 2),",
               fixed = TRUE)
  expect_error(nomologR:::nomo_handoff_read(version(TRUE)), "uses schema version TRUE,",
               fixed = TRUE)
  expect_error(nomologR:::nomo_handoff_read(version(NULL)), "uses schema version (none),",
               fixed = TRUE)
  expect_error(nomologR:::nomo_handoff_read(version(1e12)), "This handoff uses schema version",
               fixed = TRUE)
  # One whole number is read, however it is stored.
  expect_identical(nomologR:::nomo_handoff_read(version(1))$provenance$schema_version, 1L)
  expect_identical(nomologR:::nomo_handoff_read(version("1"))$provenance$schema_version, 1L)
})


test_that("fields this release does not know are ignored", {
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  h$future_field <- "added in a later minor release"
  h$item_evidence$future_column <- "x"
  expect_identical(nomologR:::nomo_handoff_read(h)$items,
                   nomologR:::nomo_handoff_read(handoff_fixture("walkthrough-sort", "0.7.0"))$items)
})


test_that("objects content_handoff() could not have produced are refused as malformed", {
  base <- handoff_fixture("walkthrough-sort", "0.7.0")
  malformed <- function(h) {
    expect_error(nomologR:::nomo_handoff_read(h), "This handoff is malformed", fixed = TRUE)
  }

  h <- base; h$item_evidence$keying[1L] <- NA
  malformed(h)

  h <- base; h$item_evidence$response_min[1L] <- NA
  malformed(h)

  h <- base; h$item_evidence$response_max <- h$item_evidence$response_max + (seq_len(nrow(h$item_evidence)) == 1L)
  malformed(h)

  h <- base; h$items <- c(h$items, "EF5")
  malformed(h)

  h <- base; h$scales <- NULL
  malformed(h)

  h <- base; h$item_evidence$carried[1L] <- NA
  malformed(h)

  h <- base; h$item_evidence$rule <- NULL
  malformed(h)

  h <- base; h$item_statistics <- "not a table"
  malformed(h)

  h <- base; h$item_evidence <- "not a table"
  malformed(h)

  delphi <- handoff_fixture("delphi", "0.7.0")
  delphi$scales <- list(A = delphi$items)
  malformed(delphi)

  # Keying is 1 or -1. A word or another number was read as forward keyed,
  # so a declared reverse-keyed item was silently treated as forward (#145).
  h <- base
  h$item_evidence$keying <- ifelse(h$item_evidence$keying == -1L, "reverse", "forward")
  expect_error(nomologR:::nomo_handoff_read(h),
               "`keying` must be 1 (forward) or -1 (reverse) for each item", fixed = TRUE)
  h <- base; h$item_evidence$keying <- 0L
  malformed(h)

  # Something that is not a list is refused with the same explanation, not a
  # raw R error.
  expect_error(nomologR:::nomo_handoff_read(structure("x", class = "cv_handoff")),
               "This handoff is malformed: it is not a list", fixed = TRUE)
  expect_error(nomo_screen(handoff_responses(walkthrough_items),
                           items = structure("x", class = "cv_handoff")),
               "This handoff is malformed", fixed = TRUE)
})


# The handoff contentvalidR 0.10.1 wrote for a congruence fit without a target
# mapping, rebuilt from its output for that package's
# expert_congruence_example.csv (three items, three objectives, six experts):
# one row per item and objective, where every other handoff, and the same fit
# from contentvalidR 0.99.0 on, has one row per item. `keep` is the carry rule
# the handoff was made with.
handoff_congruence_per_objective <- function(keep) {
  items <- rep(c("I1", "I2", "I3"), each = 3L)
  carried <- "Descriptive only" %in% keep
  no_interval <- data.frame(
    statistic = character(0), value = numeric(0), criterion = numeric(0),
    round = integer(0), lower = numeric(0), upper = numeric(0),
    interval_method = character(0), interval_level = numeric(0), note = character(0),
    stringsAsFactors = FALSE
  )
  structure(
    list(
      items = if (carried) unique(items) else character(0),
      scales = NULL,
      item_evidence = data.frame(
        item = items, scale = NA_character_, carried = carried,
        status = "Descriptive only", recommendation = "Descriptive only",
        n_judges = 6L,
        rule = "no target-objective mapping was supplied; IOC is reported descriptively",
        round = 1L, keying = NA_integer_, response_min = NA_integer_,
        response_max = NA_integer_, stringsAsFactors = FALSE
      ),
      item_statistics = data.frame(
        item = items, statistic = "IOC",
        value = c(1, -4 / 6, -1, -4 / 6, 1, -5 / 6, -4 / 6, 3 / 6, 5 / 6),
        criterion = NA_real_, round = 1L, lower = NA_real_, upper = NA_real_,
        interval_method = NA_character_, interval_level = NA_real_, note = "",
        stringsAsFactors = FALSE
      ),
      provenance = list(
        schema_version = 1L, package = "contentvalidR", package_version = "0.10.1",
        workflow = "expert-panel", mode = "congruence", keep = keep,
        method = "Rovinelli-Hambleton item-objective congruence",
        citation = c("Rovinelli & Hambleton (1977)", "Turner & Carlson (2003)"),
        settings = list(), design = list(), created = as.Date("2026-10-09")
      ),
      panel_statistics = no_interval
    ),
    class = c("contentvalid_handoff", "cv_handoff", "list")
  )
}


test_that("an item listed more than once is refused, with both ways it can arise", {
  # One row per item: a second row could hold back an item that is screened.
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  extra <- h$item_evidence[h$item_evidence$item == "EF1", ]
  extra$carried <- FALSE
  h$item_evidence <- rbind(h$item_evidence, extra)
  expect_error(
    nomologR:::nomo_handoff_read(h),
    "This handoff does not have one row per reviewed item: `item_evidence` lists EF1 more than once.",
    fixed = TRUE
  )
  expect_error(nomologR:::nomo_handoff_read(h),
               "Otherwise the object may have been built by hand or edited afterwards",
               fixed = TRUE)

  # contentvalidR 0.10.1 wrote one row per objective for a congruence fit
  # without a target mapping, so content_handoff() can have produced such an
  # object: the refusal names the items and says to make the handoff again.
  per_objective <- handoff_congruence_per_objective(keep = c("Supported", "Descriptive only"))
  expect_identical(per_objective$items, c("I1", "I2", "I3"))
  expect_identical(nrow(per_objective$item_evidence), 9L)
  refusal <- paste(
    "This handoff does not have one row per reviewed item: `item_evidence` lists",
    "I1, I2, I3 more than once. A congruence handoff written by contentvalidR",
    "0.10.1 or earlier without a target mapping had one row per objective; such",
    "a handoff has to be made again from a new fit with contentvalidR 1.0 or",
    "later. Otherwise the object may have been built by hand or edited",
    "afterwards: produce it again with content_handoff()."
  )
  expect_identical(
    tryCatch(nomologR:::nomo_handoff_read(per_objective), error = conditionMessage),
    refusal
  )
  expect_no_match(refusal, "cannot", fixed = TRUE)
  data <- handoff_responses(c("I1", "I2", "I3"))
  expect_error(nomo_screen(data, items = per_objective), refusal, fixed = TRUE)
  expect_error(nomo_run(data, scales = per_objective), refusal, fixed = TRUE)

  # Made with the default keep, the same object carries nothing. It is still
  # the rows that are reported: naming a status in `keep`, as the refusal of an
  # empty handoff advises, would only lead here.
  none_carried <- handoff_congruence_per_objective(keep = "Supported")
  expect_identical(none_carried$items, character(0))
  expect_error(nomologR:::nomo_handoff_read(none_carried), refusal, fixed = TRUE)

  # The rows decide, never the producer's version.
  per_objective$provenance$package_version <- "1.0.0"
  expect_error(nomologR:::nomo_handoff_read(per_objective), refusal, fixed = TRUE)
})


test_that("an item placed in two scales is noted before it becomes a cross-loading", {
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  h$scales$EF <- c(h$scales$EF, "TF1")
  out <- nomo_screen(handoff_responses(walkthrough_items), items = h)
  shared <- out$decision_log[out$decision_log$metric == "shared_items", ]
  expect_identical(shared$severity, "review")
  expect_match(shared$observation, "Item TF1 belongs to more than one scale", fixed = TRUE)

  h$scales$EF <- c(h$scales$EF, "TF3")
  out <- nomo_screen(handoff_responses(walkthrough_items), items = h)
  shared <- out$decision_log[out$decision_log$metric == "shared_items", ]
  expect_match(shared$observation, "Items TF1, TF3 belong to more than one scale", fixed = TRUE)
  # The summary lists it with the items' flags, under a plain name.
  local_reproducible_output(width = 80)
  printed <- paste(capture.output(print(summary(out))), collapse = " ")
  expect_match(printed, "- Content review (Review): Items TF1, TF3 belong", fixed = TRUE)
})


# The report ---------------------------------------------------------------------

test_that("a run from a handoff reports its content review; other runs do not", {
  skip_on_cran()
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  run <- nomo_run(handoff_responses(walkthrough_items), scales = h,
                  settings = list(factors = list(seed = 46)))

  review <- nomologR:::nomo_report_content_review(run)
  expect_match(review$summary, "content review in contentvalidR 0.7.0", fixed = TRUE)
  expect_match(review$summary, "10 of 12 reviewed items were carried", fixed = TRUE)
  expect_match(review$summary, "EF2, TF2, on a 1 to 5 response scale", fixed = TRUE)
  expect_match(review$summary, "Howard & Melloy (2016)", fixed = TRUE)
  expect_identical(nrow(review$items), 12L)
  expect_identical(review$items$recommendation[review$items$item == "EF5"], "Review")

  scales <- list(A = c("EF1", "EF2", "EF3"), B = c("TF1", "TF2", "TF3"))
  plain <- nomo_run(handoff_responses(walkthrough_items), scales = scales,
                    settings = list(factors = list(seed = 46)))
  expect_null(nomologR:::nomo_report_content_review(plain))

  # Each keying state has its own sentence.
  undeclared <- nomo_run(handoff_responses(walkthrough_items),
                         scales = handoff_fixture("walkthrough-sort", "0.6.0"),
                         settings = list(factors = list(seed = 46)))
  expect_match(nomologR:::nomo_report_content_review(undeclared)$summary,
               "predates keying fields", fixed = TRUE)
  run$handoff$keying$declared <- FALSE
  expect_match(nomologR:::nomo_report_content_review(run)$summary,
               "Reverse keying was not declared.", fixed = TRUE)
  run$handoff$keying$declared <- TRUE
  run$handoff$keying$reverse <- character(0)
  expect_match(nomologR:::nomo_report_content_review(run)$summary,
               "no reverse-keyed item", fixed = TRUE)
  run$handoff$keying$reverse <- "EF2"
  run$handoff$keying$scale_range <- NULL
  expect_match(nomologR:::nomo_report_content_review(run)$summary,
               "with no response scale recorded", fixed = TRUE)
  # The noun agrees with the count, never "item(s)" (#145).
  expect_match(nomologR:::nomo_report_content_review(run)$summary,
               "Declared reverse-keyed item: EF2, with no response scale recorded.",
               fixed = TRUE)
  run$handoff$keying$reverse <- c("EF2", "TF2")
  expect_match(nomologR:::nomo_report_content_review(run)$summary,
               "Declared reverse-keyed items: EF2, TF2, with no response scale recorded.",
               fixed = TRUE)
})


test_that("the rendered report opens with the content review", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  skip_if_not(rmarkdown::pandoc_available())

  run <- nomo_run(handoff_responses(walkthrough_items),
                  scales = handoff_fixture("walkthrough-sort", "0.7.0"),
                  settings = list(factors = list(seed = 46)))
  file <- nomo_report(run, file = tempfile(fileext = ".html"),
                      include_plots = FALSE, include_session = FALSE, quiet = TRUE)
  # Pandoc wraps long lines, so whitespace is collapsed before matching.
  html <- gsub("[[:space:]]+", " ", paste(readLines(file, warn = FALSE), collapse = " "))

  expect_match(html, 'id="content-review"', fixed = TRUE)
  expect_match(html, "content review in contentvalidR 0.7.0", fixed = TRUE)
  expect_match(html, "Howard &amp; Melloy", fixed = TRUE)
})


test_that("the handoff and the keying the screen reports are the same, whatever the version", {
  # Keying declared with no range: nothing to recode against, and the screen's
  # own refusal is the backstop when reverse-keyed items would need recoding.
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  h$item_evidence$response_min <- NA_integer_
  h$item_evidence$response_max <- NA_integer_
  read <- nomologR:::nomo_handoff_read(h)
  expect_identical(read$keying$reverse, c("EF2", "TF2"))
  expect_null(read$keying$scale_range)
  expect_match(nomologR:::nomo_handoff_log(read)$observation[
    nomologR:::nomo_handoff_log(read)$metric == "keying"],
    "without the response scale", fixed = TRUE)
  expect_error(
    nomo_screen(handoff_responses(walkthrough_items), items = h, effort = TRUE),
    "scale_range"
  )
  # The item audit recodes nothing, so it still runs, and says the declared
  # keying went unused (#145).
  audit <- nomo_screen(handoff_responses(walkthrough_items), items = h)
  unused <- audit$decision_log[audit$decision_log$metric == "keying_not_used", ]
  expect_match(unused$observation, "Reverse-keyed items EF2, TF2 were declared without",
               fixed = TRUE)
})


test_that("declared keying explains a negative item-rest correlation, without recoding (#60)", {
  skip_on_cran()
  h <- handoff_fixture("walkthrough-sort", "0.7.0")
  # EF2 and TF2 are declared reverse-keyed; answered as written, they run
  # against their scales.
  data <- handoff_responses(walkthrough_items)
  data$EF2 <- 6 - data$EF2
  data$TF2 <- 6 - data$TF2

  # The declared range is compared with the data: these responses are inside
  # it, so nothing is out of range.
  expect_false("out_of_range" %in% nomo_screen(data, items = h)$decision_log$metric)

  entry <- function(log, item) {
    log[log$object == item & log$metric == "corrected_item_rest", , drop = FALSE]
  }
  scr <- nomo_screen(data, items = h)
  ef2 <- entry(scr$decision_log, "EF2")
  expect_lt(ef2$value, 0)
  expect_match(ef2$observation, "It is declared reverse-keyed", fixed = TRUE)
  expect_match(ef2$observation, "recoded on the declared 1 to 5 scale", fixed = TRUE)
  expect_match(ef2$recommendation, "nomologR never recodes data", fixed = TRUE)
  # The data and the returned correlation are as supplied.
  expect_identical(scr$item_summary$item, h$items)
  expect_lt(scr$relationship_summary$corrected_item_rest_r[
    scr$relationship_summary$item == "EF2"], 0)

  # The guided run's per-scale audits say the same.
  run <- nomo_run(data, scales = h)
  expect_match(entry(run$results$screen$EF$decision_log, "EF2")$observation,
               "It is declared reverse-keyed", fixed = TRUE)
  expect_match(entry(run$results$screen$TF$decision_log, "TF2")$observation,
               "It is declared reverse-keyed", fixed = TRUE)
})
