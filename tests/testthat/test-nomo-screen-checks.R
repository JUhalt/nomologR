# Checks the 1.0.1 audit asked the screen to add: missing-value codes left in
# the data, redundant item pairs, columns that are not items when
# `items = NULL`, and a suggestion to declare scales. Each fires on the
# audit's reproduction and stays silent on the packaged data used as intended.

screen_bfi <- function() {
  env <- new.env()
  utils::data("bfi", package = "psych", envir = env)
  env$bfi
}

screen_new_rows <- function(x) {
  metrics <- c("possible_missing_code", "declared_missing_values", "redundant_pair",
               "possible_non_items", "scales_not_declared")
  x$decision_log[x$decision_log$metric %in% metrics, , drop = FALSE]
}


test_that("the new checks stay silent on the packaged data used as intended", {
  skip_on_cran()
  silent <- list(
    continuous = nomo_screen(nomo_demo_continuous),
    ordinal = nomo_screen(nomo_demo_ordinal),
    longitudinal = nomo_screen(nomo_demo_longitudinal),
    network = nomo_screen(
      nomo_demo_network, items = c(paste0("ag", 1:4), paste0("pe", 1:4), paste0("sd", 1:3)),
      scales = list(ag = paste0("ag", 1:4), pe = paste0("pe", 1:4), sd = paste0("sd", 1:3))
    ),
    walkthrough = nomo_screen(
      nomo_demo_walkthrough,
      items = readRDS(system.file("extdata", "content-handoff-walkthrough.rds",
                                  package = "nomologR"))
    )
  )
  for (name in names(silent)) {
    expect_identical(nrow(screen_new_rows(silent[[name]])), 0L, label = name)
  }

  bfi <- screen_bfi()
  items <- names(bfi)[1:25]
  scales <- split(items, substr(items, 1, 1))
  intended <- nomo_screen(bfi, items = items, scales = scales,
                          reverse = c("A1", "C4", "C5", "E1", "E2", "O2", "O5"),
                          scale_range = c(1, 6))
  expect_identical(nrow(screen_new_rows(intended)), 0L)
  # The demographics passed as items have no isolated values either.
  demographics <- nomo_screen(bfi, items = c("gender", "education", "age"))
  expect_false(any(demographics$decision_log$metric %in% "possible_missing_code"))
})


test_that("missing-value codes are named when no response scale is given", {
  skip_on_cran()
  bfi <- screen_bfi()
  items <- names(bfi)[1:25]
  reverse <- c("A1", "C4", "C5", "E1", "E2", "O2", "O5")
  data <- bfi[1:400, ]
  data[reverse] <- 7 - data[reverse]
  data$E3[c(3, 10, 20)] <- -99
  data$O1[c(5, 6)] <- 999
  out <- nomo_screen(data, items = items, scales = split(items, substr(items, 1, 1)))

  codes <- out$decision_log[out$decision_log$metric == "possible_missing_code", ]
  expect_identical(codes$object, c("E3", "O1"))
  expect_identical(codes$severity, c("concern", "concern"))
  expect_identical(codes$value, c(3, 2))
  expect_identical(codes$observation[[1L]], paste(
    "`E3` has 3 responses of -99, far from its other responses (1 to 6).",
    "-99 is a common missing-value code, and here it is analyzed as a response.",
    "Supply `scale_range = c(min, max)` to check responses against the response scale."
  ))
  # Nothing is recoded.
  expect_identical(out$item_summary$min[out$item_summary$item == "E3"], -99)
  expect_identical(as.character(summary(out)$item_review$attention[
    summary(out)$item_review$item %in% c("E3", "O1")]), c("concern", "concern"))

  local_reproducible_output(width = 80)
  printed <- paste(trimws(capture.output(print(out))), collapse = " ")
  expect_match(printed, paste(
    "Concern: E3 and O1 have values that look like missing-value codes and are",
    "analyzed as responses; summary(x) names them. Supply",
    "`scale_range = c(min, max)` to check responses against the response scale."
  ), fixed = TRUE)
  expect_identical(
    as.character(nomologR:::nomo_screen_evidence_data(out, "E3")$severity[
      nomologR:::nomo_screen_evidence_data(out, "E3")$metric == "coding"]),
    "concern"
  )

  # Given the response scale, the comparison with it replaces the check.
  ranged <- nomo_screen(data, items = items, scale_range = c(1, 6))
  expect_false(any(ranged$decision_log$metric %in% "possible_missing_code"))
  expect_identical(ranged$decision_log$object[ranged$decision_log$metric == "out_of_range"],
                   c("E3", "O1"))
})


test_that("an isolated value that is not a common code is a review", {
  set.seed(90)
  answers <- function(n, top = 5) sample(seq_len(top), n, replace = TRUE)
  base <- rep(1:5, 20)
  one <- nomo_screen(data.frame(a = c(base, 77), b = answers(101), c = answers(101)))
  row <- one$decision_log[one$decision_log$metric == "possible_missing_code", ]
  expect_identical(row$object, "a")
  expect_identical(row$severity, "review")
  expect_match(row$observation, paste(
    "has 1 response of 77, far from its other responses (1 to 5). A value set",
    "apart like this is often a missing-value code, and here it is analyzed as a",
    "response."
  ), fixed = TRUE)
  local_reproducible_output(width = 80)
  printed <- paste(trimws(capture.output(print(one))), collapse = " ")
  expect_match(printed, "Review: a has values that look like missing-value codes", fixed = TRUE)

  two <- nomo_screen(data.frame(a = c(base, 77, 88, 88), b = answers(103)))
  row <- two$decision_log[two$decision_log$metric == "possible_missing_code", ]
  expect_match(row$observation, paste(
    "has 1 response of 77 and 2 responses of 88, far from its other responses",
    "(1 to 5). Values set apart like these are often missing-value codes, and",
    "here they are analyzed as responses."
  ), fixed = TRUE)

  # Two common codes, one at each end, are named together.
  both <- nomo_screen(data.frame(a = c(base, -99, 999, 999), b = answers(103)))
  row <- both$decision_log[both$decision_log$metric == "possible_missing_code", ]
  expect_identical(row$severity, "concern")
  expect_match(row$observation, paste(
    "has 1 response of -99 and 2 responses of 999, far from its other responses",
    "(1 to 5). -99 and 999 are common missing-value codes, and here they are",
    "analyzed as responses."
  ), fixed = TRUE)

  # A common code is set apart at half the span: -9 on a 1 to 7 scale.
  coded <- nomo_screen(data.frame(a = c(rep(1:7, 10), -9, -9), b = answers(72, 7)))
  row <- coded$decision_log[coded$decision_log$metric == "possible_missing_code", ]
  expect_identical(row$severity, "concern")
  expect_match(row$observation, "2 responses of -9, far from its other responses (1 to 7). -9 is",
               fixed = TRUE)

  # A value next to the others, such as 99 on a 0 to 100 scale, is a response.
  slider <- nomo_screen(data.frame(a = c(0:100, 99), b = answers(102, 100) - 1))
  expect_false(any(slider$decision_log$metric %in% "possible_missing_code"))
})


test_that("isolated values are set apart from either end, one group at a time", {
  both <- nomologR:::nomo_screen_isolated_values(c(-99, rep(1:5, 10), 999, 999))
  expect_identical(both$values, c(-99, 999))
  expect_identical(both$counts, c(1L, 2L))
  expect_identical(both$code, c(TRUE, TRUE))
  expect_identical(both$rest, c(1, 5))
  # Two codes next to each other go as one group.
  group <- nomologR:::nomo_screen_isolated_values(c(rep(1:5, 10), 98, 99, 99))
  expect_identical(group$values, c(98, 99))
  expect_identical(group$code, c(FALSE, TRUE))
  # Values that are most of the responses are not set apart, and fewer than
  # three distinct values give nothing to compare.
  expect_length(nomologR:::nomo_screen_isolated_values(c(rep(-99, 10), 1, 2, 3))$values, 0L)
  expect_length(nomologR:::nomo_screen_isolated_values(c(1, 2, 2))$values, 0L)
  expect_length(nomologR:::nomo_screen_isolated_values(numeric())$values, 0L)
  # The rest keeps three distinct values unless only codes are set apart.
  expect_length(nomologR:::nomo_screen_isolated_values(c(rep(0:1, 20), 7))$values, 0L)
  expect_identical(nomologR:::nomo_screen_isolated_values(c(rep(0:1, 20), -9))$values, -9)
  # Values that are not common codes hold at most 5% of the responses, counted
  # over every group set apart; common codes count toward no share.
  expect_identical(nomologR:::nomo_screen_isolated_values(c(rep(0, 4), rep(8:10, 32)))$values, 0)
  expect_length(nomologR:::nomo_screen_isolated_values(c(rep(0, 10), rep(8:10, 30)))$values, 0L)
  expect_identical(
    nomologR:::nomo_screen_isolated_values(c(rep(-50, 3), rep(5:7, 30), rep(30, 3)))$values, -50
  )
  expect_identical(
    nomologR:::nomo_screen_isolated_values(c(rep(-99, 3), rep(5:7, 30), rep(30, 3)))$values,
    c(-99, 30)
  )
})


test_that("a cluster of real responses at one end of the scale is not named", {
  set.seed(97)
  data <- data.frame(
    # 40% of the responses at 1 or 2 of a 1 to 10 item, the rest at 8 to 10.
    polarized = sample(c(rep(1, 49), rep(2, 71), rep(8:10, 60))),
    # 45% at 0 or 1 of a 0 to 10 item.
    split = sample(c(rep(0, 80), rep(1, 55), rep(8:10, 55))),
    # 10% zeros under a ceiling.
    ceiling = sample(c(rep(0, 30), rep(8:10, 90))),
    # 4% zeros under a ceiling: few enough to be named.
    rare = sample(c(rep(0, 12), rep(8:10, 96)))
  )
  rows <- nomo_screen(data)$decision_log
  rows <- rows[rows$metric == "possible_missing_code", ]
  expect_identical(rows$object, "rare")
  expect_identical(rows$severity, "review")
  expect_match(rows$observation, "`rare` has 12 responses of 0, far from its other responses",
               fixed = TRUE)
})


test_that("values a column's labels declare missing are named, not dropped", {
  # The attributes haven::labelled_spss() keeps; the class is left off, since
  # its arithmetic needs haven, which the package does not depend on.
  labelled <- function(x, ...) structure(as.double(x), ...)
  set.seed(96)
  base <- rep(1:5, 10)
  data <- data.frame(a = sample(base), b = sample(base))
  data$c <- labelled(c(base[-(1:2)], -99, -99), labels = c(Missing = -99), na_values = -99)
  out <- nomo_screen(data)
  row <- out$decision_log[out$decision_log$metric == "declared_missing_values", ]
  expect_identical(row$object, "c")
  expect_identical(row$severity, "concern")
  expect_identical(row$value, 2)
  expect_identical(row$observation, paste(
    "`c` has 2 responses of -99 that its labels declare missing (user-defined",
    "missing values, as read from SPSS). nomologR reads the raw values, so they",
    "can enter the analysis as responses."
  ))
  expect_match(row$recommendation, "haven::zap_missing()", fixed = TRUE)
  # The declared values are not named again as isolated values.
  expect_false(any(out$decision_log$metric %in% "possible_missing_code"))
  local_reproducible_output(width = 80)
  printed <- paste(trimws(capture.output(print(out))), collapse = " ")
  expect_match(printed, "Concern: c has values that look like missing-value codes", fixed = TRUE)
  expect_false(grepl("Supply `scale_range", printed, fixed = TRUE))

  # A declared range is read too, with or without the response scale.
  data$c <- labelled(c(base[-(1:3)], 97, 98, 99), na_range = c(97, 99))
  ranged <- nomo_screen(data, scale_range = c(1, 5))
  row <- ranged$decision_log[ranged$decision_log$metric == "declared_missing_values", ]
  expect_match(row$observation,
               "has 1 response of 97, 1 response of 98, and 1 response of 99 that its",
               fixed = TRUE)
})


test_that("redundant item pairs are named, both items of each", {
  skip_on_cran()
  bfi <- screen_bfi()
  items <- names(bfi)[1:25]
  data <- tibble::as_tibble(bfi[1:400, ])
  data$N1dup <- data$N1
  data$C4r <- 7 - data$C4
  data$N2near <- data$N2
  data$N2near[1:15] <- 7 - data$N2near[1:15]
  out <- nomo_screen(data, items = c(items, "N1dup", "C4r", "N2near"))
  rows <- out$decision_log[out$decision_log$metric == "redundant_pair", ]
  expect_identical(rows$object, c("N1", "N1dup", "C4", "C4r", "N2", "N2near"))
  expect_identical(rows$severity, rep(c("concern", "review"), c(4L, 2L)))
  expect_identical(rows$observation[[1L]], "`N1` and `N1dup` hold the same response in every row.")
  expect_identical(rows$observation[[1L]], rows$observation[[2L]])
  expect_match(rows$observation[[3L]], paste(
    "`C4` and `C4r` correlate r = -1.00 (n = 398), so one repeats the other",
    "reversed, as a recoded copy would."
  ), fixed = TRUE)
  expect_match(rows$observation[[5L]], paste(
    "`N2` and `N2near` correlate r = .94 (n = 398), at or above the review",
    "reference of .90 in absolute value: the two may ask the same thing."
  ), fixed = TRUE)
  expect_match(rows$recommendation[[1L]], "name only one of the two in `items`", fixed = TRUE)
  expect_match(rows$recommendation[[3L]],
               "An exact copy makes the correlation matrix singular, and factor analysis stops.",
               fixed = TRUE)

  review <- summary(out)$item_review
  expect_identical(as.character(review$attention[review$item %in% c("N1", "N1dup")]),
                   c("concern", "concern"))
  # The evidence map gains a column only when a pair was flagged.
  map <- nomologR:::nomo_screen_evidence_data(out, c("N1", "A1"))
  expect_true("Redundant pair" %in% levels(map$metric_label))
  expect_identical(as.character(map$severity[map$item == "N1" & map$metric == "redundant_pair"]),
                   "concern")
  plain <- nomologR:::nomo_screen_evidence_data(nomo_screen(nomo_demo_continuous), "a1")
  expect_false("Redundant pair" %in% levels(plain$metric_label))

  # Factor analysis then stops on the pair, named, without offering smoothing.
  expect_error(
    nomo_factors(data, items = c(items, "N1dup"), n_iter = 10),
    paste("N1 and N1dup correlate r = 1.00, above .99 in absolute value, so one",
          "nearly repeats the other."),
    fixed = TRUE
  )
  err <- tryCatch(nomo_efa(data, items = c(items, "N1dup"), factors = 5),
                  error = conditionMessage)
  expect_match(err, "N1 and N1dup correlate r = 1.00", fixed = TRUE)
  expect_false(grepl("smooth = TRUE", err, fixed = TRUE))
})


test_that("redundancy reads every storage, and a reversed near-copy is a review", {
  levels <- c("low", "mid", "high")
  answers <- ordered(rep(levels, 10), levels = levels)
  ordinal <- data.frame(a = answers, b = answers, c = rev(answers))
  out <- nomo_screen(ordinal)
  rows <- out$decision_log[out$decision_log$metric == "redundant_pair", ]
  expect_identical(rows$object, c("a", "b"))
  expect_identical(rows$observation[[1L]], "`a` and `b` hold the same response in every row.")

  set.seed(91)
  x <- stats::rnorm(200)
  near <- data.frame(x = x, y = -x + stats::rnorm(200, sd = 0.3), z = stats::rnorm(200))
  rows <- nomo_screen(near)$decision_log
  rows <- rows[rows$metric == "redundant_pair", ]
  expect_identical(rows$severity, c("review", "review"))
  expect_match(rows$observation[[1L]], ": one may be the other reversed.", fixed = TRUE)

  # Three identical columns: each pair holds the same responses.
  same <- sample(1:5, 200, replace = TRUE)
  three <- data.frame(a = same, b = same, c = same, d = sample(1:5, 200, replace = TRUE))
  rows <- nomo_screen(three)$decision_log
  rows <- rows[rows$metric == "redundant_pair", ]
  expect_identical(unique(rows$observation), c(
    "`a` and `b` hold the same response in every row.",
    "`a` and `c` hold the same response in every row.",
    "`b` and `c` hold the same response in every row."
  ))

  # A reversed copy repeats the item; a pair at .99 that is not exact leaves
  # the matrix nearly singular, and factor analysis still runs.
  x1 <- stats::rnorm(300)
  pair <- data.frame(x1 = x1, x1r = 6 - x1, x1b = x1 + stats::rnorm(300, sd = 0.07),
                     z = stats::rnorm(300))
  rows <- nomo_screen(pair)$decision_log
  rows <- rows[rows$metric == "redundant_pair", ]
  exact <- rows[rows$object == "x1r" & grepl("`x1` and `x1r`", rows$observation), ]
  expect_match(exact$observation, "so one repeats the other reversed, as a recoded copy would.",
               fixed = TRUE)
  expect_match(exact$recommendation, "An exact copy makes the correlation matrix singular",
               fixed = TRUE)
  near <- rows[rows$object == "x1b" & grepl("`x1` and `x1b`", rows$observation), ]
  expect_identical(near$severity, "concern")
  expect_match(near$observation, "so one nearly repeats the other.", fixed = TRUE)
  expect_match(near$recommendation,
               "A pair this close leaves the correlation matrix nearly singular.", fixed = TRUE)
  expect_false(grepl("factor analysis stops", near$recommendation, fixed = TRUE))
  expect_s3_class(nomo_factors(pair[c("x1", "x1b", "z")], n_iter = 10, seed = 1), "nomo_factors")
})


test_that("a pair is not read for redundancy on fewer than 30 cases", {
  # The README's screening example (n = 6) and the ?nomo_screen example (n = 4)
  # hold mirrored and matching items by construction.
  readme <- data.frame(item1 = c(1, 2, 3, 4, 5, 5), item2 = c(1, 2, 3, 4, 4, 5),
                       item3 = c(5, 4, 3, 2, 1, 1), item4 = c(1, 2, NA, 4, 5, 5))
  expect_false(any(nomo_screen(readme)$decision_log$metric %in% "redundant_pair"))
  help <- data.frame(item1 = c(1, 2, 3, 4, 5), item2 = c(1, 2, NA, 4, 5),
                     item3 = c(3, 3, 3, 3, 3))
  expect_false(any(nomo_screen(help)$decision_log$metric %in% "redundant_pair"))

  # Identical columns are read from 30 answered rows on.
  set.seed(99)
  x <- sample(1:5, 30, replace = TRUE)
  other <- sample(1:5, 30, replace = TRUE)
  short <- data.frame(a = c(x[-1], NA), b = c(x[-1], NA), c = other)
  expect_false(any(nomo_screen(short)$decision_log$metric %in% "redundant_pair"))
  full <- data.frame(a = x, b = x, c = other)
  expect_identical(
    nomo_screen(full)$decision_log$object[nomo_screen(full)$decision_log$metric == "redundant_pair"],
    c("a", "b")
  )
})


test_that("a singular matrix with no near-copy names the items that carry it", {
  set.seed(92)
  a <- stats::rnorm(300)
  b <- stats::rnorm(300)
  # A sum of two items: the sum and both items carry the zero eigenvalue.
  data <- data.frame(a = a, b = b, d = stats::rnorm(300), total = a + b)
  msg <- tryCatch(nomo_factors(data, n_iter = 10), error = conditionMessage)
  expect_match(msg, "Its smallest eigenvalue is carried mostly by total, ", fixed = TRUE)
  expect_match(msg, "check whether one of them is a sum, a copy, or a recode of the others.",
               fixed = TRUE)
  expect_match(msg, "rerun with `smooth = TRUE` so that the intervention", fixed = TRUE)
  expect_error(nomo_efa(data, factors = 1), "rerun with `smooth = TRUE`.", fixed = TRUE)
  # A sum of six items: the sum carries it alone.
  six <- as.data.frame(matrix(stats::rnorm(300 * 6), ncol = 6))
  six$total <- rowSums(six)
  expect_error(
    nomo_factors(six, n_iter = 10),
    paste("Its smallest eigenvalue is carried mostly by total; check whether it is a",
          "sum, a copy, or a recode of other items."),
    fixed = TRUE
  )

  pairs <- data.frame(a = a, a2 = a, b = b, b2 = -b, d = stats::rnorm(300))
  expect_error(
    nomo_factors(pairs, n_iter = 10),
    paste("These pairs correlate above .99 in absolute value, so one item of each",
          "nearly repeats the other: a and a2 (r = 1.00); b and b2 (r = -1.00)."),
    fixed = TRUE
  )
})


test_that("with items = NULL, columns that look like non-items are named", {
  skip_on_cran()
  bfi <- screen_bfi()
  out <- nomo_screen(bfi)
  row <- out$decision_log[out$decision_log$metric == "possible_non_items", ]
  expect_identical(row$severity, "review")
  expect_identical(row$value, 3)
  expect_identical(row$observation, paste(
    "Because `items = NULL`, all 28 columns of `data` were audited as items, and",
    "3 look like identifiers, demographics, or grouping variables rather than",
    "items: gender (its name; two values), education (its name), and age (its",
    "name; 64 whole-number values)."
  ))
  local_reproducible_output(width = 80)
  printed <- paste(trimws(capture.output(print(out))), collapse = " ")
  expect_match(printed, "Candidate items: 28 (all columns)", fixed = TRUE)
  expect_match(printed, "Review: Because `items = NULL`, all 28 columns", fixed = TRUE)
  expect_match(printed, "Give `items` to name the item columns.", fixed = TRUE)
  # The suggestion to declare scales has no status word, so it comes before
  # the flags, where it cannot read as part of one.
  expect_lt(regexpr("If these items belong to several scales", printed, fixed = TRUE),
            regexpr("Review: Because", printed, fixed = TRUE))
  summary_printed <- paste(trimws(capture.output(print(summary(out)))), collapse = " ")
  expect_match(summary_printed, "Items: 28 (all columns)", fixed = TRUE)
  expect_match(summary_printed, "- Item selection (Review): Because `items = NULL`", fixed = TRUE)
})


test_that("each kind of non-item column is named with its reason", {
  walk <- nomo_screen(nomo_demo_walkthrough)
  row <- walk$decision_log[walk$decision_log$metric == "possible_non_items", ]
  expect_match(row$observation, paste(
    "respondent (its name; a different whole number in every row) and cohort",
    "(its name; an unordered factor)."
  ), fixed = TRUE)

  set.seed(93)
  n <- 40
  item <- function() sample(1:5, n, replace = TRUE)
  data <- data.frame(
    q1 = item(), q2 = item(), q3 = item(), q4 = item(),
    RespondentID = sample(1000:9999, n),
    serial = sample(100:999, n),
    flag = sample(c(TRUE, FALSE), n, replace = TRUE),
    score = sample(0:30, n, replace = TRUE),
    note = sample(c("a", "b", "c"), n, replace = TRUE)
  )
  reasons <- nomologR:::nomo_screen_non_items(data)
  expect_identical(reasons, c(
    RespondentID = "its name; a different whole number in every row",
    serial = "a different whole number in every row",
    flag = "two values",
    score = sprintf("%d whole-number values", length(unique(data$score))),
    note = "text"
  ))

  # One such column is named in the singular.
  one <- nomo_screen(data.frame(x = 1:6, y = c(2, 1, 4, 3, 6, 5), t = letters[1:6]))
  row <- one$decision_log[one$decision_log$metric == "possible_non_items", ]
  expect_match(row$observation, paste(
    "and 1 looks like an identifier, a demographic, or a grouping variable rather",
    "than an item: t (text)."
  ), fixed = TRUE)

  # Items named in the call, or columns that all look like items, are not.
  expect_false(any(nomo_screen(nomo_demo_walkthrough, items = paste0("EF", 1:6))$decision_log$metric %in%
                     c("all_columns_selected", "possible_non_items")))
  continuous <- nomo_screen(nomo_demo_continuous)
  expect_true(any(continuous$decision_log$metric == "all_columns_selected"))
  expect_false(any(continuous$decision_log$metric == "possible_non_items"))
  local_reproducible_output(width = 80)
  printed <- capture.output(print(continuous))
  expect_false(any(grepl("Review:", printed, fixed = TRUE)))
})


test_that("nomo_factors() says when every column was analyzed, and names non-items", {
  set.seed(94)
  data <- nomo_demo_continuous
  data$id <- seq_len(nrow(data))
  data$age <- sample(18:70, nrow(data), replace = TRUE)
  out <- nomo_factors(data, n_iter = 10, seed = 1)
  log <- out$decision_log
  expect_identical(log$metric[1:2], c("all_columns_selected", "possible_non_items"))
  expect_identical(log$stage[1:2], c("factors", "factors"))
  expect_match(log$observation[[2L]], paste(
    "all 12 columns of `data` were analyzed as items, and 2 look like",
    "identifiers, demographics, or grouping variables rather than items: id (its",
    "name; a different whole number in every row) and age (its name)."
  ), fixed = TRUE)
  expect_match(log$recommendation[[2L]], "changes the correlation model and the factor count",
               fixed = TRUE)

  local_reproducible_output(width = 80)
  printed <- paste(trimws(capture.output(print(out))), collapse = " ")
  expect_match(printed, "Items: 12 (all columns)", fixed = TRUE)
  expect_match(printed, "Review: Because `items = NULL`, all 12 columns", fixed = TRUE)
  expect_match(printed, "Flags: 0 concern, 1 review", fixed = TRUE)
  summary_printed <- paste(trimws(capture.output(print(summary(out)))), collapse = " ")
  expect_match(summary_printed, "Items: 12 (all columns)", fixed = TRUE)
  expect_match(summary_printed, "- Review: Because `items = NULL`", fixed = TRUE)

  plain <- nomo_factors(nomo_demo_continuous, n_iter = 10, seed = 1)
  expect_identical(plain$decision_log$metric[[1L]], "all_columns_selected")
  expect_false(any(plain$decision_log$metric == "possible_non_items"))
  named <- nomo_factors(data, items = names(nomo_demo_continuous), n_iter = 10, seed = 1)
  expect_false(any(named$decision_log$metric %in% c("all_columns_selected", "possible_non_items")))
  printed <- paste(capture.output(print(named)), collapse = " ")
  expect_match(printed, "Items: 10 | ", fixed = TRUE)
})


test_that("a pooled screen of several scales suggests declaring them", {
  skip_on_cran()
  bfi <- screen_bfi()
  items <- names(bfi)[1:25]
  pooled <- nomo_screen(bfi, items = items)
  row <- pooled$decision_log[pooled$decision_log$metric == "scales_not_declared", ]
  expect_identical(row$severity, "info")
  expect_identical(row$observation, paste(
    "No scales were declared, and 25 of the 25 items in the correlation",
    "diagnostics have a negative inter-item correlation or a mean inter-item",
    "correlation below .10."
  ))
  hint <- paste("If these items belong to several scales, give `scales`; if some are",
                "reverse-keyed, give `reverse` and `scale_range`.")
  expect_identical(row$recommendation, hint)
  local_reproducible_output(width = 80)
  expect_match(paste(trimws(capture.output(print(pooled))), collapse = " "), hint, fixed = TRUE)
  expect_match(paste(trimws(capture.output(print(summary(pooled)))), collapse = " "), hint,
               fixed = TRUE)

  # With the keying declared, only the scales are suggested.
  keyed <- nomo_screen(bfi, items = items, reverse = c("A1", "C4", "C5", "E1", "E2", "O2", "O5"),
                       scale_range = c(1, 6))
  keyed_row <- keyed$decision_log[keyed$decision_log$metric == "scales_not_declared", ]
  expect_identical(keyed_row$recommendation,
                   "If these items belong to several scales, give `scales`.")
  expect_match(keyed_row$observation, "below .10, with the declared reverse-keyed items recoded.",
               fixed = TRUE)
  # With the scales declared, nothing is suggested.
  scaled <- nomo_screen(bfi, items = items, scales = split(items, substr(items, 1, 1)))
  expect_false(any(scaled$decision_log$metric == "scales_not_declared"))
})


test_that("declared keying is read as recoded before scales are suggested", {
  facet <- paste0("EF", 1:6)
  # One facet with its reverse-worded item not yet declared: the hint says so.
  bare <- nomo_screen(nomo_demo_walkthrough, items = facet)
  expect_identical(
    bare$decision_log$recommendation[bare$decision_log$metric == "scales_not_declared"],
    paste("If these items belong to several scales, give `scales`; if some are",
          "reverse-keyed, give `reverse` and `scale_range`.")
  )
  # Declared, as a guided run declares it for each scale, nothing is suggested.
  keyed <- nomo_screen(nomo_demo_walkthrough, items = facet, reverse = "EF2",
                       scale_range = c(1, 5))
  expect_false(any(keyed$decision_log$metric == "scales_not_declared"))
})


test_that("print and summary count flagged items the same way", {
  out <- nomo_screen(nomo_demo_walkthrough, items = grep("^(EF|TF)", names(nomo_demo_walkthrough),
                                                          value = TRUE))
  local_reproducible_output(width = 80)
  printed <- capture.output(print(out))
  summary_printed <- capture.output(print(summary(out)))
  flags <- function(lines) regmatches(lines, regexpr("Item flags: [^|]*", lines))
  expect_identical(trimws(flags(printed)), trimws(flags(summary_printed)))
  expect_identical(trimws(flags(printed)), "Item flags: 0 concern, 12 review")
  expect_true(any(grepl("Flagged entries: ", printed, fixed = TRUE)))
})


test_that("a negative item-rest value that rounds to zero is called near zero", {
  set.seed(95)
  f <- stats::rnorm(300)
  data <- data.frame(x1 = f + stats::rnorm(300), x2 = f + stats::rnorm(300),
                     x3 = f + stats::rnorm(300))
  rest <- data$x1 + data$x2 + data$x3
  noise <- stats::residuals(stats::lm(stats::rnorm(300) ~ rest))
  data$x4 <- as.numeric(scale(noise)) - 0.003 * as.numeric(scale(rest))
  out <- nomo_screen(data)
  row <- out$decision_log[out$decision_log$object == "x4" &
                            out$decision_log$metric == "corrected_item_rest", ]
  expect_lt(row$value, 0)
  expect_match(row$observation,
               "`x4` has a corrected item-rest correlation that is negative but near zero (r = .00",
               fixed = TRUE)
})


test_that("a reason shared by several items is written for each of them", {
  grouped <- nomologR:::nomo_screen_group_text(
    c("Its correlation with A1 is negative.", "Its correlation with A1 is negative.",
      "It leaves 1 declared response category unused.",
      "It leaves 1 declared response category unused.",
      "Some of its inter-item correlations are negative; see x$inter_item_correlations.",
      "Some of its inter-item correlations are negative; see x$inter_item_correlations.",
      "Its correlation with A1 is negative."),
    c("review", "review", "review", "review", "review", "review", "concern")
  )
  expect_identical(grouped, c(
    "Each item's correlation with A1 is negative.", "Each item's correlation with A1 is negative.",
    "Each item leaves 1 declared response category unused.",
    "Each item leaves 1 declared response category unused.",
    "Some of each item's inter-item correlations are negative; see x$inter_item_correlations.",
    "Some of each item's inter-item correlations are negative; see x$inter_item_correlations.",
    "Its correlation with A1 is negative."
  ))
})


test_that("the item types are documented as stored (helppages-6)", {
  value <- nomo_test_rd_text("nomo_screen", "\\value")
  for (type in c("empty", "binary", "ordered", "nominal", "numeric_discrete",
                 "numeric_continuous", "text", "other")) {
    expect_true(grepl(sprintf('\\code{"%s"}', type), value, fixed = TRUE), label = type)
  }
  out <- nomo_screen(data.frame(x1 = 1:5, x2 = 2, x3 = NA_real_, x4 = c(1, 3, 2, 5, 4)))
  types <- out$item_summary[, c("item", "item_type", "constant", "all_missing")]
  expect_identical(types$item_type[types$item == "x2"], "binary")
  expect_true(types$constant[types$item == "x2"])
  expect_identical(types$item_type[types$item == "x3"], "empty")
  expect_true(types$all_missing[types$item == "x3"])
  details <- nomo_test_rd_text("nomo_screen", "\\details")
  expect_match(details, "They are not item types.", fixed = TRUE)
})
