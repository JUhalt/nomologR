# Multiple imputation as a strategy of nomo_missing() (#195) -------------------
#
# The tests that impute need mice, lavaan.mi, and lavaan 0.7-4, and attach
# lavaan.mi themselves, as nomo_missing() asks the user to. They use few imputed
# data sets and share their runs, because each run fits a model to every one.
# Arguments, messages, and arithmetic are tested without them.

mi_engines <- function(env = parent.frame()) {
  skip_if_not_installed("mice")
  skip_if_not_installed("lavaan.mi", "0.1-1")
  skip_if(utils::packageVersion("lavaan") < "0.7-4")
  suppressPackageStartupMessages(withr::local_package("lavaan.mi", .local_envir = env))
}

# The Holzinger-Swineford data with values of the speed items missing at random:
# the lower a case's score on x1 and x4, the more often.
mi_data <- local({
  d <- lavaan::HolzingerSwineford1939
  withr::with_seed(195, {
    z <- as.numeric(scale(rowMeans(d[, c("x1", "x4")])))
    for (v in c("x7", "x8", "x9")) d[[v]][stats::runif(nrow(d)) < stats::plogis(-2 - .6 * z)] <- NA
  })
  d
})

# x9's known loading on visual is in the model, so that the model fits.
mi_model <- "visual =~ x1 + x2 + x3 + x9\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9"
mi_small <- "visual =~ x1 + x2 + x3\nspeed =~ x7 + x8 + x9"

# The same items as categories: four for each, and two for x8.
mi_ordered <- local({
  four <- function(x) {
    as.integer(cut(x, c(-Inf, stats::quantile(x, c(.25, .5, .75), na.rm = TRUE), Inf)))
  }
  o <- as.data.frame(lapply(mi_data[, c("x1", "x2", "x3", "x7", "x8", "x9")], four))
  o$x8 <- as.integer(mi_data$x8 > stats::median(mi_data$x8, na.rm = TRUE))
  o
})

# Each run once, whichever test asks for it first.
mi_run <- local({
  cache <- list()
  make <- list(
    continuous = function() {
      nomo_missing(nomo_cfa(mi_model, mi_data, missing = "ml"), mi_data,
                   strategies = c("listwise", "ml", "mi"), reliability = FALSE,
                   imputations = 5, auxiliary = "ageyr", seed = 2026)
    },
    robust = function() {
      nomo_missing(nomo_cfa(mi_small, mi_data, missing = "ml", estimator = "MLR"), mi_data,
                   strategies = c("ml", "mi"), imputations = 3, seed = 2026)
    },
    ordered = function() {
      nomo_missing(nomo_cfa(mi_small, mi_ordered, ordered = names(mi_ordered)), mi_ordered,
                   strategies = c("listwise", "pairwise", "mi"), reliability = FALSE,
                   imputations = 3, seed = 2026)
    }
  )
  function(name) {
    if (is.null(cache[[name]])) cache[[name]] <<- make[[name]]()
    cache[[name]]
  }
})

mi_fit <- local({
  fit <- NULL
  function() {
    if (is.null(fit)) fit <<- nomo_cfa(mi_small, mi_data, missing = "ml")
    fit
  }
})

mi_ask <- function(...) {
  nomo_missing(mi_fit(), mi_data, strategies = c("ml", "mi"), reliability = FALSE, ...)
}

mi_log <- function(x, metric, column = "observation") {
  log <- nomo_table(x, "decision_log")
  log[[column]][log$metric == metric]
}


# The request -------------------------------------------------------------------

test_that("nothing about multiple imputation appears unless it is asked for", {
  x <- nomo_missing(mi_fit(), mi_data, reliability = FALSE)
  expect_false(any(c("imputation", "imputation_variables") %in% names(x)))
  expect_identical(x$strategies$strategy, c("listwise", "ml"))
  shown <- paste(capture.output(print(x), print(summary(x))), collapse = "\n")
  expect_no_match(shown, "imputation", fixed = TRUE)
  expect_no_match(paste(unlist(nomo_table(x, "decision_log")), collapse = " "), "imputation",
                  fixed = TRUE)
  for (type in c("imputation", "imputation_variables")) {
    expect_error(nomo_table(x, type), "No multiple imputation was carried out.", fixed = TRUE)
  }
  report <- nomologR:::nomo_report_missing(x)
  expect_null(report$imputation)
  expect_null(report$fit_note)
  expect_no_match(report$summary, "imputation", fixed = TRUE)
  expect_false(any(grepl("imputation", nomo_methods(x)$id, fixed = TRUE)))
})


test_that("its settings are refused when it was not asked for", {
  fit <- mi_fit()
  expect_error(nomo_missing(fit, mi_data, seed = 1),
               "`seed` is only for multiple imputation. Add \"mi\" to `strategies`, or leave it out.",
               fixed = TRUE)
  expect_error(nomo_missing(fit, mi_data, imputations = 20, auxiliary = "ageyr"),
               "`imputations` and `auxiliary` are only for multiple imputation.", fixed = TRUE)
})


test_that("the number of imputations, the auxiliary variables, and the seed are checked first", {
  for (bad in list(1, 0, -5, 2.5, "20", c(20, 30), NA_real_, Inf)) {
    expect_error(mi_ask(imputations = bad), "`imputations` must be NULL, for the two-stage rule,",
                 fixed = TRUE)
  }
  expect_error(mi_ask(auxiliary = c("ageyr", "nope", "nada")),
               "`auxiliary` names column(s) `data` does not have: nope, nada.", fixed = TRUE)
  expect_error(mi_ask(auxiliary = c("ageyr", "x1", "x9")),
               "`auxiliary` names variable(s) of the model: x1, x9.", fixed = TRUE)
  for (bad in list(1, character(), NA_character_)) {
    expect_error(mi_ask(auxiliary = bad), "`auxiliary` must be NULL or the names of columns",
                 fixed = TRUE)
  }
  expect_error(mi_ask(seed = 1.5), "`seed` must be NULL or one whole number", fixed = TRUE)

  words <- mi_data
  words$note <- "text"
  expect_error(
    nomo_missing(mi_fit(), words, strategies = "mi", auxiliary = "note"),
    "`auxiliary` columns must be numeric, logical, or factors. Convert or leave out: note.",
    fixed = TRUE
  )
})


test_that("a network and an estimator it does not cover are refused", {
  network <- structure(list(), class = "nomo_network")
  expect_error(
    nomo_missing(network, mi_data, strategies = c("ml", "MI")),
    paste("is available for `nomo_cfa` objects, not for a `nomo_network`. Compare the",
          "measurement model, or leave out \"mi\" in `strategies`."), fixed = TRUE
  )
  # Its settings are refused too, and not ignored.
  expect_error(nomo_missing(network, mi_data, imputations = 20, seed = 1),
               "or leave out `imputations` and `seed`.", fixed = TRUE)
  expect_error(
    nomo_missing(nomo_cfa(mi_small, mi_data, estimator = "GLS"), mi_data, strategies = "mi"),
    "fitted with ML, MLR, MLM, or MLMV, not GLS.", fixed = TRUE
  )
  estimator <- nomologR:::nomo_missing_mi_estimator
  expect_identical(vapply(c("ML", "MLR", "MLM", "MLMV"), estimator, "", ordered = FALSE),
                   c(ML = "ML", MLR = "MLM", MLM = "MLM", MLMV = "MLMV"))
  expect_identical(estimator("DWLS", ordered = TRUE), "DWLS")
})


test_that("a missing package is named, and lavaan.mi has to be attached", {
  absent <- function(packages) function(package) !package %in% packages
  local_mocked_bindings(nomo_missing_mi_installed = absent(c("mice", "lavaan.mi")))
  expect_error(
    mi_ask(),
    paste("needs `mice` and `lavaan.mi` (0.1-1 or later). Install with",
          "install.packages(c(\"mice\", \"lavaan.mi\"))."),
    fixed = TRUE
  )
  local_mocked_bindings(nomo_missing_mi_installed = absent("lavaan.mi"))
  expect_error(mi_ask(),
               "needs `lavaan.mi` (0.1-1 or later). Install with install.packages(\"lavaan.mi\").",
               fixed = TRUE)
  local_mocked_bindings(nomo_missing_mi_installed = absent("mice"))
  expect_error(mi_ask(), "needs `mice`. Install with install.packages(\"mice\").", fixed = TRUE)
  # The guided workflow says so before its first stage.
  expect_error(
    nomo_run(nomo_demo_continuous, scales = list(A = paste0("a", 1:5)),
             settings = list(missing = list(strategies = "mi"))),
    "needs `mice`. Install with", fixed = TRUE
  )
  local_mocked_bindings(nomo_missing_mi_installed = absent(character()),
                        nomo_missing_mi_attached = function() FALSE)
  engine <- nomologR:::nomo_missing_mi_engine
  expect_error(engine(lavaan = package_version("0.7-4")), "Run library(lavaan.mi) first",
               fixed = TRUE)
  local_mocked_bindings(nomo_missing_mi_attached = function() TRUE)
  expect_true(engine(lavaan = package_version("0.7-4")))
})


test_that("a lavaan older than the strategy works with is named, with the remedy", {
  local_mocked_bindings(nomo_missing_mi_installed = function(package) TRUE,
                        nomo_missing_mi_attached = function() FALSE)
  # Said before the advice to attach lavaan.mi, which an update would undo.
  expect_error(
    nomologR:::nomo_missing_mi_engine(lavaan = package_version("0.6-21")),
    paste("Multiple imputation in `nomo_missing()` needs lavaan 0.7-4 or later; this is 0.6.21.",
          "Update it with install.packages(\"lavaan\"), then restart R."),
    fixed = TRUE
  )
})


test_that("the guided workflow checks the settings before its first stage", {
  run <- function(...) {
    nomo_run(nomo_demo_continuous, scales = list(A = paste0("a", 1:5)),
             settings = list(missing = list(...)))
  }
  expect_error(run(strategies = "mi", imputations = "lots"),
               "`settings$missing$imputations` must be NULL, for the two-stage rule,", fixed = TRUE)
  expect_error(run(strategies = c("ml", "mi"), auxiliary = "nope"),
               "`settings$missing$auxiliary` names column(s) `data` does not have: nope.",
               fixed = TRUE)
  expect_error(run(strategies = "mi", seed = 1.5), "`settings$missing$seed` must be NULL", fixed = TRUE)
  expect_error(
    run(imputations = 20, seed = 1),
    paste("`settings$missing$imputations` and `settings$missing$seed` are only for multiple",
          "imputation. Add \"mi\" to `settings$missing$strategies`, or leave them out."),
    fixed = TRUE
  )
  # Without the data, the names are taken as they are.
  local_mocked_bindings(nomo_missing_mi_engine = function() invisible(TRUE))
  asked <- list(missing = list(strategies = "mi", auxiliary = "nope", imputations = 30))
  expect_identical(nomologR:::nomo_run_validate_settings(asked, list())$missing, asked$missing)
})


test_that("the check for an attached lavaan.mi reads the search path", {
  attached <- nomologR:::nomo_missing_mi_attached
  installed <- nomologR:::nomo_missing_mi_installed
  expect_true(installed("stats"))
  expect_false(installed("nomologRnotapackage"))
  expect_identical(attached(), "package:lavaan.mi" %in% search())
  mi_engines()
  expect_true(attached() && installed("lavaan.mi"))
})


# The arithmetic ----------------------------------------------------------------

test_that("the two-stage rule is von Hippel's (2020)", {
  number <- nomologR:::nomo_missing_mi_number
  # A pilot of 20 that estimates .3: logit(.3) = -0.8473, plus 1.96 times
  # sqrt(2 / 20) = 0.6198, is -0.2275, whose inverse logit is .4434. The rule is
  # then 1 + 200 (.4434^2) = 40.3, rounded up.
  rule <- number(.3, 20)
  expect_equal(rule$upper, .4434, tolerance = 1e-4)
  expect_identical(rule$imputations, 41L)
  # The largest number it can ask for, and the smallest.
  expect_identical(number(1, 20), list(upper = 1, imputations = 201L))
  expect_identical(number(0, 20), list(upper = 0, imputations = 20L))
  # A smaller pilot leaves a wider interval and asks for more.
  expect_gt(number(.3, 10)$imputations, 41L)
})


test_that("Rubin's rules give each parameter its own variance between imputations", {
  estimates <- rbind(c(.5, .5, .5), c(.4, .6, .8))
  variances <- rbind(c(.01, .02, .03), c(.01, .02, .03))
  pooled <- nomologR:::nomo_missing_mi_rubin(estimates, variances)
  expect_equal(pooled$estimate, c(.5, .6))
  # Within .02 for both; between 0, and (4/3) times .04.
  expect_equal(pooled$se, sqrt(c(.02, .02 + 4 / 3 * .04)))
})


test_that("each variable gets the method for its type, and an empty case is left out", {
  data <- data.frame(
    one = c(1, 2, NA, 4, NA), two = c(1, 0, 1, NA, NA), four = c(1, 2, 3, 4, NA),
    whole = c(5L, 6L, 7L, 8L, 9L), yes = c(TRUE, NA, FALSE, TRUE, NA),
    kind = factor(c("a", "b", "c", NA, NA)), other = 1:5
  )
  spec <- list(variables = c("one", "two", "four"), ordered = c("two", "four"),
               auxiliary = c("yes", "kind"))
  d <- nomologR:::nomo_missing_mi_data(data, spec)
  expect_identical(names(d), c("one", "two", "four", "yes", "kind"))
  expect_identical(nrow(d), 4L)
  expect_true(is.ordered(d$two) && is.ordered(d$four) && is.factor(d$yes))
  methods <- nomologR:::nomo_missing_mi_methods
  expect_identical(methods(d), c(one = "norm", two = "logreg", four = "", yes = "logreg",
                                 kind = "polyreg"))
  expect_identical(
    methods(data.frame(four = factor(c(1:4, NA), ordered = TRUE))), c(four = "polr")
  )
  # An auxiliary variable keeps a case that has no item observed.
  spec$auxiliary <- "whole"
  kept <- nomologR:::nomo_missing_mi_data(data, spec)
  expect_identical(nrow(kept), 5L)
  expect_type(kept$whole, "double")
})


# mice's record of events ---------------------------------------------------------

test_that("mice's events are put in words, each once", {
  events <- data.frame(
    dep = c("", "", "x7", "x7", "x7", "x8", "x8"),
    meth = c("constant", "collinear", "norm", "norm", "norm", "norm", "norm"),
    out = c("k", "copy", "df set to 1. # observed cases: 269  # predictors: 306", "x1, x2",
            "x2, id3", "ridge penalty applied: predictors (nearly) multi-collinear",
            "id1, id2, id3, id4, id5, id6, id7")
  )
  expect_identical(nomologR:::nomo_missing_mi_dropped(events), c(k = "constant", copy = "collinear"))
  expect_identical(nomologR:::nomo_missing_mi_crowded(events), "x7")
  expect_identical(nomologR:::nomo_missing_mi_steps(events), c(
    "mice left these predictors out of some steps when imputing x7: x1, x2, id3",
    "mice left these predictors out of some steps when imputing x8: id1, id2, id3, id4, id5, and 2 more",
    "mice reported, when imputing x8, \"ridge penalty applied: predictors (nearly) multi-collinear\""
  ))
  for (read in c("dropped", "crowded", "steps")) {
    expect_null(getFromNamespace(paste0("nomo_missing_mi_", read), "nomologR")(NULL))
  }
})


test_that("the events are the ones mice writes", {
  skip_if_not_installed("mice")
  # One category for each case but two leaves fewer cases than predictors.
  d <- withr::with_seed(2, data.frame(x = stats::rnorm(30), y = stats::rnorm(30)))
  d$id <- factor(pmin(seq_len(30), 28))
  d$k <- 1
  d$copy <- d$x * 2
  d$y[1:4] <- NA
  spec <- list(variables = c("x", "y"), iterations = 2L)
  made <- withr::with_seed(3, nomologR:::nomo_missing_mi_impute(d, spec, 1L))
  expect_identical(nomologR:::nomo_missing_mi_crowded(made$events), "y")
  expect_identical(nomologR:::nomo_missing_mi_dropped(made$events),
                   c(k = "constant", copy = "collinear"))
  expect_match(nomologR:::nomo_missing_mi_steps(made$events)[[1L]],
               "^mice left these predictors out of some steps when imputing y: ")
  # mice's count of its events is not reported as a warning.
  expect_length(made$heard, 0L)
})


test_that("what a difference from FIML may mean depends on the settings", {
  cause <- function(auxiliary = NA_character_, imputations = 20L) {
    nomologR:::nomo_missing_mi_cause(list(auxiliary = auxiliary, imputations = imputations))
  }
  expect_match(cause(), "so the cause may be misfit of the fitted model rather than the missing data.",
               fixed = TRUE)
  expect_no_match(cause(), "auxiliary|random variation")
  # FIML does not use auxiliary variables, so they come first.
  named <- cause("ageyr")
  expect_match(named, "^FIML does not use the auxiliary variables, so the cause may be what they tell")
  expect_match(named, "It may also be misfit of the fitted model", fixed = TRUE)
  expect_no_match(named, "rather than the missing data", fixed = TRUE)
  expect_match(cause(imputations = 5L),
               "With only 5 imputed data sets, random variation between them may contribute too.",
               fixed = TRUE)
})


test_that("two strategies are said to analyze the same cases only when they do", {
  cases <- nomologR:::nomo_missing_mi_cases
  label <- c("multiple imputation", "FIML")
  expect_match(cases(c("mi", "ml"), c(301, 301), label), "^Both strategies analyze the same cases.")
  expect_match(cases(c("mi", "ml"), c(301, 271), label),
               "^Multiple imputation also uses 30 cases with no item observed, which FIML leaves out")
  # Pairwise deletion uses the cases with both items of each pair.
  expect_null(cases(c("pairwise", "mi"), c(301, 301), label))
  expect_null(cases(c("listwise", "ml"), c(301, 301), label))
})


# Continuous items ---------------------------------------------------------------

test_that("the pooled estimates are close to FIML's when the model fits", {
  skip_on_cran()
  mi_engines()
  x <- mi_run("continuous")
  expect_identical(x$strategies$strategy, c("listwise", "ml", "mi"))
  expect_identical(x$reference, "ml")
  row <- x$strategies[x$strategies$strategy == "mi", ]
  expect_identical(row$label, "Multiple imputation")
  expect_identical(row$lavaan_missing, "mi")
  expect_identical(row$requires, "MAR")
  expect_true(row$available && row$converged && row$admissible)
  expect_identical(row$n_used, 301)
  expect_identical(row$n_discarded, 0)

  mi <- x$estimates[x$estimates$strategy == "mi", ]
  expect_identical(nrow(mi), 13L)
  expect_lt(max(abs(mi$difference_in_se)), 0.5)
  expect_match(mi_log(x, "estimates_agree"), "No estimate under multiple imputation", fixed = TRUE)
  fit <- x$fit[x$fit$strategy == "mi", ]
  expect_identical(fit$df, 23)
  expect_true(all(is.finite(unlist(fit[-1L]))))
})


test_that("the results are Rubin's rules over the fits to the imputed data sets", {
  skip_on_cran()
  mi_engines()
  x <- mi_run("continuous")
  sets <- x$fits$mi$imputed
  # Fitted again, one at a time, without lavaan.mi.
  fits <- lapply(seq_len(sets$m), function(i) {
    lavaan::cfa(mi_model, data = mice::complete(sets, i))
  })
  solutions <- lapply(fits, lavaan::standardizedSolution)
  wanted <- solutions[[1L]]$op == "=~"
  estimates <- sapply(solutions, function(s) s$est.std[wanted])
  errors <- sapply(solutions, function(s) s$se[wanted])
  by_hand <- sqrt(rowMeans(errors^2) + (1 + 1 / 5) * apply(estimates, 1, stats::var))

  mi <- x$estimates[x$estimates$strategy == "mi" & x$estimates$type == "loading", ]
  rows <- match(mi$parameter, paste(solutions[[1L]]$lhs, "=~", solutions[[1L]]$rhs)[wanted])
  expect_equal(mi$estimate, rowMeans(estimates)[rows], tolerance = 1e-6)
  expect_equal(mi$se, by_hand[rows], tolerance = 1e-5)
  expect_equal(x$fit$SRMR[x$fit$strategy == "mi"],
               mean(vapply(fits, lavaan::fitMeasures, 0, fit.measures = "srmr")), tolerance = 1e-5)
  # lavaan.mi pools the standardized solution itself, with the same estimates.
  theirs <- as.data.frame(lavaan.mi::standardizedSolution.mi(x$fits$mi$fit))
  theirs <- theirs[theirs$op == "=~", ]
  expect_equal(mi$estimate, theirs$est.std[match(mi$parameter, paste(theirs$lhs, "=~", theirs$rhs))],
               tolerance = .02)
})


test_that("the settings are recorded, and the imputation model holds what was named", {
  skip_on_cran()
  mi_engines()
  x <- mi_run("continuous")
  i <- nomo_table(x, "imputation")
  expect_identical(nrow(i), 1L)
  expect_identical(i$imputations, 5L)
  expect_identical(i$set_by, "researcher")
  expect_true(is.na(i$pilot_imputations) && is.na(i$pilot_fmi) && is.na(i$pilot_fmi_upper))
  expect_identical(c(i$n_pooled, i$n_left_out, i$n_inadmissible), c(5L, 0L, 0L))
  expect_identical(c(i$estimator, i$pool_method, i$auxiliary), c("ML", "D4", "ageyr"))
  expect_false(i$pool_robust)
  expect_identical(i$seed, 2026L)
  expect_identical(i$lavaan_mi_version, utils::packageDescription("lavaan.mi")$Version)

  v <- nomo_table(x, "imputation_variables")
  expect_identical(v$variable, c("x1", "x2", "x3", "x9", "x4", "x5", "x6", "x7", "x8", "ageyr"))
  expect_identical(unique(v$role), c("item", "auxiliary"))
  expect_identical(v$method[v$n_missing > 0], rep("norm", 3L))
  expect_true(all(is.na(v$method[v$n_missing == 0])))
  # Neither the groups nor any other column was used.
  expect_identical(names(x$fits$mi$imputed$data), v$variable)
  expect_match(mi_log(x, "imputation_model"),
               "the 9 items of the model and the auxiliary variable ageyr; no other column",
               fixed = TRUE)
  expect_match(mi_log(x, "imputation_number"), "5 imputed data sets were requested, fewer than 20.",
               fixed = TRUE)
  expect_match(mi_log(x, "imputation_number", "recommendation"), "at least 20", fixed = TRUE)
  expect_match(mi_log(x, "imputation_methods"), "\"norm\" for x9, x7, x8", fixed = TRUE)
  expect_length(mi_log(x, "imputation_estimator"), 0L)
  expect_match(mi_log(x, "missing_mechanism", "recommendation"),
               "Multiple imputation, like FIML, suits data that are MAR", fixed = TRUE)
})


test_that("a scale missing as a whole is imputed close to FIML when the model is correct", {
  skip_on_cran()
  mi_engines()
  # Every y item is missing for the same cases, as after dropout. With mice's
  # default of 5 iterations the factor correlation came out about 2 standard
  # errors low in data like these, and with 50 about 0.1.
  n <- 1000
  d <- withr::with_seed(11, {
    f <- stats::rnorm(n)
    g <- .5 * f + sqrt(.75) * stats::rnorm(n)
    item <- function(by) .9 * by + sqrt(.19) * stats::rnorm(n)
    d <- data.frame(x1 = item(f), x2 = item(f), x3 = item(f), x4 = item(f),
                    y1 = item(g), y2 = item(g), y3 = item(g), y4 = item(g))
    z <- as.numeric(scale(rowSums(d[, 1:4])))
    d[stats::runif(n) < stats::plogis(-.5 - .8 * z), 5:8] <- NA
    d
  })
  model <- "fx =~ x1 + x2 + x3 + x4\nfy =~ y1 + y2 + y3 + y4"
  x <- nomo_missing(nomo_cfa(model, d, missing = "ml"), d, strategies = c("ml", "mi"),
                    reliability = FALSE, imputations = 5, seed = 2)
  mi <- x$estimates[x$estimates$strategy == "mi", ]
  expect_lt(max(abs(mi$difference_in_se)), 1)
  expect_identical(nomo_table(x, "imputation")$iterations, 50L)
  expect_equal(x$fits$mi$imputed$iteration, 50)
  expect_identical(mi_log(x, "imputation_iterations"),
                   "mice ran 50 iterations for each imputed data set.")
})


test_that("a model fitted with MLR is refitted with MLM, and its scaled test is D4's", {
  skip_on_cran()
  mi_engines()
  x <- mi_run("robust")
  i <- nomo_table(x, "imputation")
  expect_identical(c(i$estimator, i$pool_method), c("MLM", "D4"))
  expect_false(i$pool_robust)
  expect_match(mi_log(x, "imputation_estimator"),
               "The model was fitted with MLR, and MLM was used for the imputed data sets.",
               fixed = TRUE)
  expect_match(mi_log(x, "imputation_pooling", "recommendation"),
               "The unscaled statistic is pooled and then given the average scaling", fixed = TRUE)
  expect_match(mi_log(x, "imputation_pooling", "recommendation"),
               "its error rate about as well as D3, and better than D2", fixed = TRUE)
  expect_identical(mi_log(x, "imputation_pooling", "reference"),
                   "Chan & Meng (2022); Grund et al. (2023); Jia et al. (2026)")

  # The pooled naive statistic over the harmonic mean of the scaling factors.
  fit <- x$fits$mi$fit
  measures <- lavaan::fitMeasures(fit, pool.method = "D4", pool.robust = FALSE)
  scaling <- vapply(fit@testList, function(t) t[[2L]]$scaling.factor, 0)
  expect_equal(x$fit$chi_square[x$fit$strategy == "mi"],
               measures[["chisq"]] * mean(1 / scaling), tolerance = 1e-6)

  # Reliability is the mean over the imputed data sets.
  omega <- x$reliability[x$reliability$strategy == "mi" & x$reliability$metric == "omega", ]
  each <- vapply(seq_len(3L), function(k) {
    one <- lavaan::cfa(mi_small, mice::complete(x$fits$mi$imputed, k), estimator = "MLM")
    nomo_reliability(one)$omega$estimate
  }, numeric(2L))
  expect_equal(omega$estimate, rowMeans(each), tolerance = 1e-5)
  expect_match(mi_log(x, "imputation_fit_indices"), "each reliability coefficient, which has no interval",
               fixed = TRUE)
})


test_that("a model that leaves out a loading is said to misfit, not the data to be at fault", {
  skip_on_cran()
  mi_engines()
  # b3 also measures A, and b1 and b2 are mostly missing for high scores on A.
  n <- 1000
  d <- withr::with_seed(31, {
    f <- matrix(stats::rnorm(n * 2), n) %*% chol(matrix(c(1, .3, .3, 1), 2))
    e <- function(sd) stats::rnorm(n, sd = sd)
    d <- data.frame(
      a1 = .7 * f[, 1] + e(.7), a2 = .7 * f[, 1] + e(.7), a3 = .7 * f[, 1] + e(.7),
      b1 = .7 * f[, 2] + e(.7), b2 = .7 * f[, 2] + e(.7),
      b3 = .5 * f[, 2] + .7 * f[, 1] + e(.6)
    )
    high <- rowMeans(d[, 1:3]) > 0
    for (v in c("b1", "b2")) d[[v]][high & stats::runif(n) < .8] <- NA
    d
  })
  compare <- function(model) {
    nomo_missing(nomo_cfa(model, d, missing = "ml"), d, strategies = c("ml", "mi"),
                 reliability = FALSE, imputations = 3, seed = 7)
  }
  largest <- function(x) max(abs(x$estimates$difference_in_se), na.rm = TRUE)
  x <- compare("A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3")
  expect_gt(largest(x), 0.5)
  # With the loading in the model, the same imputations come closer to FIML.
  expect_lt(largest(compare("A =~ a1 + a2 + a3 + b3\nB =~ b1 + b2 + b3")), largest(x))
  cause <- "may be misfit of the fitted model rather than the missing data"
  flat <- function(x) gsub("\\s+", " ", paste(capture.output(print(x)), collapse = " "))
  expect_match(flat(x), cause, fixed = TRUE)
  expect_match(flat(summary(x)), cause, fixed = TRUE)
  advice <- mi_log(x, "estimate_difference", "recommendation")
  expect_match(advice, cause, fixed = TRUE)
  expect_match(advice, "Both strategies analyze the same cases.", fixed = TRUE)
  expect_match(nomologR:::nomo_report_missing(x)$summary, cause, fixed = TRUE)
})


# Ordered items ------------------------------------------------------------------

test_that("ordered items are imputed as categories, pooled with D2, and fitted as they were", {
  skip_on_cran()
  mi_engines()
  x <- mi_run("ordered")
  # It asks less of the data than either deletion, so it is the reference.
  expect_identical(x$reference, "mi")
  i <- nomo_table(x, "imputation")
  expect_identical(c(i$estimator, i$pool_method), c("WLSMV", "D2"))
  expect_true(i$pool_robust)
  v <- nomo_table(x, "imputation_variables")
  expect_identical(v$method[match(c("x7", "x8", "x9", "x1"), v$variable)],
                   c("polr", "logreg", "polr", NA))
  done <- mice::complete(x$fits$mi$imputed, 1L)
  expect_false(anyNA(done))
  expect_identical(levels(done$x8), c("0", "1"))

  # lavaan gives a robust RMSEA but no robust CFI, so all three are scaled.
  measures <- suppressWarnings(
    lavaan::fitMeasures(x$fits$mi$fit, pool.method = "D2", pool.robust = TRUE)
  )
  expect_true(is.na(measures[["cfi.robust"]]))
  fit <- x$fit[x$fit$strategy == "mi", ]
  expect_equal(c(fit$chi_square, fit$CFI, fit$TLI, fit$RMSEA),
               as.numeric(measures[c("chisq.scaled", "cfi.scaled", "tli.scaled", "rmsea.scaled")]))
  expect_match(mi_log(x, "imputation_fit_indices"), "CFI, TLI, and RMSEA are the scaled versions",
               fixed = TRUE)

  expect_equal(c(i$iterations, x$fits$mi$imputed$iteration), c(20, 20))
  expect_match(mi_log(x, "imputation_iterations", "recommendation"),
               "because categories take much longer to impute", fixed = TRUE)
  # The other strategies have the same version, so that the rows can be compared.
  # For the robust CFI lavaan fits the model once more, to the polychoric
  # correlations, and warns that a variance of that fit is negative. Here the
  # tests ask lavaan themselves; nomologR keeps such warnings for its log.
  measures_of <- function(fit, which) suppressWarnings(lavaan::fitMeasures(fit, which))
  other <- measures_of(x$fits$pairwise$fit,
                       c("cfi.scaled", "tli.scaled", "rmsea.scaled", "cfi.robust"))
  pairwise <- x$fit[x$fit$strategy == "pairwise", ]
  expect_equal(c(pairwise$CFI, pairwise$TLI, pairwise$RMSEA), as.numeric(other[1:3]))
  expect_false(isTRUE(all.equal(pairwise$CFI, other[["cfi.robust"]])))
  expect_identical(i$fit_indices, "scaled")
  note <- "the scaled versions under every strategy, so that they can be compared"
  long <- gsub("\\s+", " ", paste(capture.output(print(summary(x))), collapse = " "))
  expect_match(long, note, fixed = TRUE)
  expect_match(nomologR:::nomo_report_missing(x)$fit_note, note, fixed = TRUE)

  # D2's p value is from its F distribution: by hand, from the scaled statistic
  # of each imputed data set.
  fits <- lapply(seq_len(3L), function(k) {
    suppressWarnings(
      lavaan::cfa(mi_small, mice::complete(x$fits$mi$imputed, k), ordered = names(mi_ordered),
                  estimator = "WLSMV")
    )
  })
  w <- vapply(fits, lavaan::fitMeasures, 0, fit.measures = "chisq.scaled")
  r <- (1 + 1 / 3) * stats::var(sqrt(w))
  statistic <- max(0, (mean(w) / 8 - 2 * r) / (1 + r))
  df2 <- 8^(-3 / 3) * 2 * (1 + 1 / r)^2
  expect_equal(fit$chi_square, statistic * 8, tolerance = 1e-5)
  expect_equal(i$pool_df2, df2, tolerance = 1e-4)
  expect_equal(fit$p_value, stats::pf(statistic, 8, df2, lower.tail = FALSE), tolerance = 1e-5)
  expect_match(mi_log(x, "imputation_pooling"),
               sprintf("its p value is from an F distribution with %.1f denominator degrees", df2),
               fixed = TRUE)
  # The mean of each imputed data set's own indices is given beside them.
  own <- vapply(fits, measures_of, numeric(3L),
                which = c("cfi.scaled", "tli.scaled", "rmsea.scaled"))
  expect_equal(c(i$mean_cfi, i$mean_tli, i$mean_rmsea), as.numeric(rowMeans(own)), tolerance = 1e-5)
  expect_match(mi_log(x, "imputation_fit_indices", "recommendation"),
               "RMSEA in particular can look too good", fixed = TRUE)

  caution <- "With ordered items the pooled test, and the CFI, TLI, and RMSEA computed from it,"
  pooling <- mi_log(x, "imputation_pooling", "recommendation")
  expect_match(pooling, caution, fixed = TRUE)
  # Liu and Sriutaisuk's (2020) worst case is a model with no complete item, so
  # the run's own count stands beside it.
  expect_match(pooling, "too often when every item of the model had missing values", fixed = TRUE)
  expect_match(pooling, "Here 3 of the model's 6 items had missing values.", fixed = TRUE)
  expect_identical(mi_log(x, "imputation_pooling", "reference"),
                   "Liu & Sriutaisuk (2020); Sriutaisuk et al. (2025)")
  expect_match(mi_log(x, "imputation_methods", "recommendation"), "an imputed value is one that was observed",
               fixed = TRUE)
  shown <- gsub("\\s+", " ", paste(capture.output(print(x)), collapse = " "))
  expect_match(shown, caution, fixed = TRUE)
  expect_match(shown, "D2 -- A method of pooling test statistics", fixed = TRUE)
  # Listwise deletion differs, and its difference is not attributed to FIML.
  advice <- mi_log(x, "estimate_difference", "recommendation")
  expect_match(advice[[1L]], "this difference estimates the bias listwise deletion introduces",
               fixed = TRUE)
  expect_match(advice[[1L]], "It may also show misfit of the fitted model", fixed = TRUE)
})


test_that("the scaled RMSEA does not depend on the order of the imputed data sets", {
  skip_on_cran()
  mi_engines()
  sets <- mi_run("ordered")$fits$mi$imputed
  data <- lapply(seq_len(3L), function(k) mice::complete(sets, k))
  # One factor for two, so that the RMSEA is not 0.
  model <- "g =~ x1 + x2 + x3 + x7 + x8 + x9"
  pooled <- function(data, estimator) {
    spec <- list(ordered = names(mi_ordered), guidance = nomo_defaults())
    fit <- suppressWarnings(
      lavaan.mi::cfa.mi(model, data, ordered = names(mi_ordered), estimator = estimator)
    )
    got <- nomologR:::nomo_missing_mi_fit_measures(fit, spec, srmr = 0)
    c(got$evidence$value[got$evidence$metric == "RMSEA"],
      suppressWarnings(lavaan::fitMeasures(fit, pool.method = "D2", pool.robust = TRUE)[["rmsea.scaled"]]))
  }
  # With WLSM, lavaan takes the correction from the first imputed data set.
  given <- pooled(data, "WLSM")
  reversed <- pooled(rev(data), "WLSM")
  expect_gt(given[[1L]], 0)
  expect_equal(given[[1L]], reversed[[1L]])
  expect_false(isTRUE(all.equal(given[[2L]], reversed[[2L]])))
  # With WLSMV it does not, and the two agree.
  mean_and_variance <- pooled(data, "WLSMV")
  expect_equal(mean_and_variance[[1L]], mean_and_variance[[2L]])
  expect_identical(nomologR:::nomo_missing_mi_rmsea(0, 0, 301), 0)
})


test_that("without a scaled test the standard statistic is pooled, and its indices stay", {
  skip_on_cran()
  mi_engines()
  x <- nomo_missing(nomo_cfa(mi_small, mi_ordered, ordered = names(mi_ordered), estimator = "DWLS"),
                    mi_ordered, strategies = c("pairwise", "mi"), reliability = FALSE,
                    imputations = 2, seed = 4)
  i <- nomo_table(x, "imputation")
  expect_identical(i$fit_indices, "standard")
  expect_false(i$pool_robust)
  fit <- x$fit[x$fit$strategy == "mi", ]
  expect_equal(fit$p_value, stats::pf(fit$chi_square / fit$df, fit$df, i$pool_df2, lower.tail = FALSE))
  expect_identical(x$fit$CFI[x$fit$strategy == "pairwise"],
                   x$fits$pairwise$fit_evidence$value[x$fits$pairwise$fit_evidence$metric == "CFI"])
  note <- nomologR:::nomo_missing_mi_fit_note(i)
  expect_match(note, "^Under multiple imputation they come from the pooled test")
})


# The random numbers --------------------------------------------------------------

test_that("the seed repeats a run, and the session's random numbers are put back", {
  skip_on_cran()
  mi_engines()
  set.seed(41)
  before <- .Random.seed
  a <- mi_ask(imputations = 2, seed = 7)
  expect_identical(.Random.seed, before)
  b <- mi_ask(imputations = 2, seed = 7)
  tables <- c("strategies", "estimates", "fit", "decision_log", "imputation", "imputation_variables")
  for (table in tables) expect_identical(a[[table]], b[[table]], label = table)

  # Without a seed one is drawn from the session's numbers, and recorded.
  drawn <- mi_ask(imputations = 2)
  expect_identical(.Random.seed, before)
  seed <- drawn$imputation$seed
  expect_false(seed == 7L)
  again <- mi_ask(imputations = 2, seed = seed)
  expect_identical(again$estimates, drawn$estimates)
  expect_false(isTRUE(all.equal(a$estimates$estimate, drawn$estimates$estimate)))
})


test_that("more imputed data sets are added to the earlier ones, and none is a copy", {
  skip_on_cran()
  mi_engines()
  spec <- nomologR:::nomo_missing_mi_request(
    mi_fit(), mi_data, "mi", imputations = NULL, auxiliary = NULL, seed = 7, reliability = FALSE
  )
  expect_identical(spec$pilot, 20L)
  d <- nomologR:::nomo_missing_mi_data(mi_data, spec)
  withr::with_seed(7, {
    first <- nomologR:::nomo_missing_mi_stage(d, spec, 2L)
    second <- nomologR:::nomo_missing_mi_stage(d, spec, 5L, earlier = first)
  })
  expect_identical(as.integer(second$sets$m), 5L)
  expect_length(second$values, 5L)
  for (item in c("x7", "x8", "x9")) {
    drawn <- as.matrix(second$sets$imp[[item]])
    expect_identical(unname(drawn[, 1:2]), unname(as.matrix(first$sets$imp[[item]])))
    expect_identical(anyDuplicated(t(drawn)), 0L)
  }

  # The whole rule, from a pilot of 3 and with a target its number meets soon.
  spec$pilot <- 3L
  local_mocked_bindings(nomo_missing_mi_number = function(fmi, pooled, least) {
    expect_identical(c(pooled, least), c(3L, 3L))
    list(upper = .5, imputations = 5L)
  })
  mi <- nomologR:::nomo_missing_mi_run(mi_data, spec)
  expect_s3_class(mi, "nomo_missing_mi")
  i <- mi$imputation
  expect_identical(c(i$imputations, i$pilot_imputations, i$n_pooled), c(5L, 3L, 5L))
  expect_identical(i$set_by, "two-stage rule")
})


test_that("by default the pilot of 20 sets the number, which the log explains", {
  skip_on_cran()
  mi_engines()
  # Few values are missing, so the pilot itself is enough.
  d <- lavaan::HolzingerSwineford1939[, c("x1", "x2", "x3")]
  withr::with_seed(4, d$x3[stats::runif(nrow(d)) < .05] <- NA)
  x <- nomo_missing(nomo_cfa("visual =~ x1 + x2 + x3", d, missing = "ml"), d,
                    strategies = c("ml", "mi"), reliability = FALSE, seed = 5)
  i <- nomo_table(x, "imputation")
  expect_identical(i$pilot_imputations, 20L)
  expect_gte(i$imputations, 20L)
  expect_gt(i$pilot_fmi, 0)
  rule <- nomologR:::nomo_missing_mi_number(i$pilot_fmi, 20)
  expect_equal(i$pilot_fmi_upper, rule$upper)
  expect_identical(i$imputations, rule$imputations)
  entry <- mi_log(x, "imputation_number")
  expect_match(entry, "A pilot of 20 imputed data sets gave a largest fraction of missing", fixed = TRUE)
  expect_match(entry, nomo_present_stat(i$pilot_fmi_upper, "proportion"), fixed = TRUE)
  expect_match(entry, i$pilot_parameter, fixed = TRUE)
  shown <- paste(capture.output(print(x)), collapse = "\n")
  expect_match(shown, "20 (two-stage rule)", fixed = TRUE)
  expect_match(shown, "Largest FMI: ", fixed = TRUE)
  expect_match(shown, "FMI -- Fraction of missing information", fixed = TRUE)
  # A saturated model has no test, and so no p value.
  expect_true(all(is.na(x$fit$p_value)))
  settings <- nomologR:::nomo_missing_mi_settings(i)
  expect_true("Largest fraction of missing information in the pilot" %in% settings$setting)
  expect_identical(settings$value[settings$setting == "Imputed data sets"], "20 (two-stage rule)")
})


# What can go wrong ----------------------------------------------------------------

# A result with the counts a test wants, from the shared run.
mi_changed <- function(...) {
  mi <- mi_run("continuous")$fits$mi
  change <- list(...)
  for (name in names(change)) {
    if (name %in% names(mi$imputation)) {
      mi$imputation[[name]] <- change[[name]]
    } else {
      mi[[name]] <- change[[name]]
    }
  }
  nomologR:::nomo_missing_mi_log(nomologR:::nomo_log_new(), mi, n_cases = 301L)
}

test_that("imputed data sets without a usable solution are counted and reported", {
  skip_on_cran()
  mi_engines()
  log <- mi_changed(n_left_out = 1L, n_pooled = 4L)
  left <- log[log$metric == "imputations_left_out", ]
  expect_match(left$observation, "1 of 5 imputed data sets was left out", fixed = TRUE)
  expect_match(left$recommendation, "No others were imputed in their place", fixed = TRUE)
  expect_identical(left$severity, "info")

  log <- mi_changed(n_left_out = 2L, n_pooled = 3L, converged = FALSE)
  left <- log[log$metric == "nonconvergence", ]
  expect_match(left$observation, "2 of 5 imputed data sets were left out", fixed = TRUE)
  expect_match(left$recommendation, "Fewer than 80%", fixed = TRUE)
  expect_identical(left$severity, "review")

  log <- mi_changed(n_inadmissible = 2L)
  bad <- log[log$metric == "inadmissible_solution", ]
  expect_match(bad$observation, "in 2 of the 5 imputed data sets pooled", fixed = TRUE)
  expect_identical(bad$severity, "review")
})


test_that("the other entries of the log read as they should", {
  skip_on_cran()
  mi_engines()
  log <- mi_changed(imputations = 40L)
  expect_identical(log$observation[log$metric == "imputation_number"],
                   "40 imputed data sets were requested.")
  log <- mi_changed(n_used = 299L)
  expect_match(log$observation[log$metric == "imputation_cases"],
               "2 cases had no observed value in the imputation model and were left out.",
               fixed = TRUE)
  log <- mi_changed(notes = c("one.", "two", "three", "four", "five", "six", "seven"))
  expect_match(log$observation[log$metric == "imputation_notes"],
               "the engines reported: one; two; three; four; five; and 2 more.", fixed = TRUE)
  log <- mi_changed(crowded = c("x7", "x8"))
  crowded <- log[log$metric == "imputation_predictors", ]
  expect_match(crowded$observation, "too many predictors for the cases observed when imputing x7 and x8",
               fixed = TRUE)
  expect_identical(crowded$severity, "review")
  # Jia's (2024) result is given with its conditions.
  expect_match(mi_log(mi_run("continuous"), "imputation_methods", "recommendation"),
               "depending on the estimator and on why values were missing", fixed = TRUE)
  expect_match(mi_log(mi_run("continuous"), "imputation_pooling", "recommendation"),
               "the least reliable in small samples, with much missing data, and with many",
               fixed = TRUE)
  # A model fitted with ML has no scaling, which is what Jia et al. (2026) tested.
  expect_identical(mi_log(mi_run("continuous"), "imputation_pooling", "reference"),
                   "Chan & Meng (2022); Grund et al. (2023)")
  # RMSEA can look too good with continuous items too.
  expect_match(mi_log(mi_run("continuous"), "imputation_fit_indices", "recommendation"),
               "^RMSEA can look too good. With nonnormal continuous items, Jia et al. \\(2026\\)")
  expect_identical(mi_log(mi_run("continuous"), "imputation_fit_indices", "reference"),
                   "Jia et al. (2026)")
})


test_that("the values of a fit are kept only when lavaan.mi would pool it", {
  spec <- list(reliability = FALSE)
  values <- nomologR:::nomo_missing_mi_values
  good <- mi_fit()$fit
  expect_named(values(good, spec),
               c("standardized", "srmr", "indices", "admissible", "reliability"))
  stopped <- suppressWarnings(
    lavaan::cfa(mi_small, lavaan::HolzingerSwineford1939, control = list(iter.max = 1))
  )
  expect_null(values(stopped, spec))
  no_se <- lavaan::cfa(mi_small, lavaan::HolzingerSwineford1939, se = "none")
  expect_null(values(no_se, spec))
})


test_that("a fit that fails is left out, even the first, and the rest are pooled", {
  skip_on_cran()
  mi_engines()
  calls <- 0L
  real <- nomologR:::nomo_missing_mi_values
  local_mocked_bindings(nomo_missing_mi_values = function(obj, spec) {
    calls <<- calls + 1L
    if (calls > 1L) real(obj, spec)
  })
  x <- mi_ask(imputations = 3, seed = 7)
  i <- nomo_table(x, "imputation")
  expect_identical(c(i$imputations, i$n_pooled, i$n_left_out), c(3L, 2L, 1L))
  # Two of three are fewer than 80%.
  expect_false(x$strategies$converged[x$strategies$strategy == "mi"])
  expect_match(mi_log(x, "nonconvergence"), "1 of 3 imputed data sets was left out", fixed = TRUE)
  expect_true(all(is.finite(x$estimates$estimate)))
})


test_that("with fewer than two usable fits the strategy is unavailable, with the reason", {
  skip_on_cran()
  mi_engines()
  # The optimizer stops after one step, so no fit converges.
  fit <- nomo_cfa(mi_small, mi_data, control = list(iter.max = 1))
  x <- nomo_missing(fit, mi_data, strategies = "mi", reliability = FALSE, imputations = 2, seed = 7)
  row <- x$strategies[x$strategies$strategy == "mi", ]
  expect_false(row$available)
  expect_match(row$note, "0 of 2 imputed data sets gave a converged solution", fixed = TRUE)
  expect_match(mi_log(x, "strategy_unavailable"), "Multiple imputation could not be fitted: 0 of 2",
               fixed = TRUE)
  # The reference falls back on the strategy the model was fitted with.
  expect_identical(x$reference, "listwise")
  expect_match(mi_log(x, "reference_substituted"), "Multiple imputation could not be fitted",
               fixed = TRUE)
  expect_match(mi_log(x, "reference_substituted", "recommendation"),
               "a stronger assumption than multiple imputation's", fixed = TRUE)
  expect_false("imputation" %in% names(x))
  expect_error(nomo_table(x, "imputation"), "or when it failed", fixed = TRUE)
  expect_match(paste(capture.output(print(x)), collapse = "\n"),
               "Multiple imputation: 0 of 2 imputed data sets", fixed = TRUE)
})


test_that("an item mice would not impute stops the strategy, and no case is lost in silence", {
  skip_on_cran()
  mi_engines()
  d <- mi_data
  # The complete x7 in another unit: mice imputes x8 and x9, and leaves x7 out.
  d$x7_full <- lavaan::HolzingerSwineford1939$x7 * 10
  x <- nomo_missing(mi_fit(), d, strategies = c("ml", "mi"), reliability = FALSE,
                    imputations = 2, auxiliary = "x7_full", seed = 3)
  row <- x$strategies[x$strategies$strategy == "mi", ]
  expect_false(row$available)
  expect_match(row$note, sprintf(
    paste("mice did not impute x7, because it correlates .999 or more with x7_full, and the",
          "model would have lost %d cases. Leave x7_full out of `auxiliary`."),
    sum(is.na(d$x7))
  ), fixed = TRUE)
  # Two items of the model that repeat each other.
  twins <- data.frame(one = c(1, 5, 3, NA, 2, 6), two = 2 * c(1, 5, 3, 4, 2, 6),
                      three = c(2, NA, 1, 5, 3, 4))
  spec <- list(variables = names(twins), iterations = 2L)
  expect_error(nomologR:::nomo_missing_mi_impute(twins, spec, 1L),
               "correlates .999 or more with two, and the model would have lost 1 case. Leave one of them out of the model.",
               fixed = TRUE)
})


test_that("cases kept for an auxiliary variable, and what it adds, are named in the log", {
  skip_on_cran()
  mi_engines()
  # Everyone low on an earlier speed score has no later one, which only the
  # auxiliary variable tells, and 30 of them have no item at all.
  d <- lavaan::HolzingerSwineford1939
  d$earlier <- withr::with_seed(4, as.numeric(scale(rowMeans(d[, c("x7", "x8", "x9")]))) +
                                  stats::rnorm(nrow(d), sd = .3))
  low <- which(d$earlier < -.3)
  d[low, c("x7", "x8", "x9")] <- NA
  d[low[1:30], c("x1", "x2", "x3")] <- NA
  x <- nomo_missing(suppressWarnings(nomo_cfa(mi_small, d, missing = "ml")), d,
                    strategies = c("ml", "mi"), reliability = FALSE, imputations = 3,
                    auxiliary = "earlier", seed = 1)
  expect_identical(x$strategies$n_used[x$strategies$strategy == "mi"] -
                     x$strategies$n_used[x$strategies$strategy == "ml"], 30)
  expect_gt(max(abs(x$estimates$difference_in_se), na.rm = TRUE), 0.5)
  advice <- mi_log(x, "estimate_difference", "recommendation")
  expect_match(advice, "Multiple imputation also uses 30 cases with no item observed", fixed = TRUE)
  expect_no_match(advice, "the same cases", fixed = TRUE)
  expect_match(advice, "FIML does not use the auxiliary variables", fixed = TRUE)
  expect_match(advice, "the more plausible assumption under multiple imputation", fixed = TRUE)
  shown <- gsub("\\s+", " ", paste(capture.output(print(x)), collapse = " "))
  expect_match(shown, "FIML does not use the auxiliary variables", fixed = TRUE)
  expect_match(nomologR:::nomo_report_missing(x)$summary, "FIML does not use the auxiliary variables",
               fixed = TRUE)
})


test_that("auxiliary variables of each type are used, and the ones mice left out are named", {
  skip_on_cran()
  mi_engines()
  d <- mi_data
  d$constant <- 1
  d$form <- factor(rep(c("a", "b", "c"), length.out = nrow(d)))
  d$form[1:9] <- NA
  d$first <- d$school == "Pasteur"
  # A copy of x7, missing where x7 is: mice imputes the item and not the copy.
  d$copy <- d$x7 * 2
  asked <- c("constant", "form", "first", "copy")
  x <- nomo_missing(mi_fit(), d, strategies = c("ml", "mi"), reliability = FALSE,
                    imputations = 2, auxiliary = asked, seed = 7)
  v <- nomo_table(x, "imputation_variables")
  v <- v[match(c(asked, "x7"), v$variable), ]
  # The methods are the ones mice used, not the ones it was asked for.
  expect_identical(v$method, c(NA, "polyreg", NA, NA, "norm"))
  expect_identical(v$used, c(FALSE, TRUE, TRUE, FALSE, TRUE))
  i <- nomo_table(x, "imputation")
  expect_identical(c(i$auxiliary, i$auxiliary_unused), c("form, first", "constant, copy"))
  model <- mi_log(x, "imputation_model")
  expect_match(model, "the auxiliary variables form and first; no other column", fixed = TRUE)
  expect_match(model, paste("mice did not use constant (constant) or copy (nearly a copy of",
                            "another variable)."), fixed = TRUE)
  expect_match(mi_log(x, "imputation_methods"), "\"norm\" for x7, x8, x9; \"polyreg\" for form.",
               fixed = TRUE)
  expect_length(mi_log(x, "imputation_notes"), 0L)
  expect_match(paste(capture.output(print(x)), collapse = "\n"), "Left out by mice: constant, copy",
               fixed = TRUE)
  settings <- nomologR:::nomo_missing_mi_settings(i)
  expect_identical(settings$value[settings$setting == "Auxiliary variables mice left out"],
                   "constant, copy")
  long <- paste(capture.output(print(summary(x))), collapse = "\n")
  expect_match(long, "mice method +Used\n")
})


# With nothing missing ------------------------------------------------------------

test_that("a lavaan.mi built with another lavaan is named as the cause, with the remedy", {
  # What R says when a method was set for a generic whose arguments have changed.
  failed <- nomologR:::nomo_missing_failure(simpleError(
    "could not find symbol \"fit.measures\" in environment of the\n  generic function"
  ))
  expect_match(failed$message, "The installed lavaan.mi was built with another version of lavaan.",
               fixed = TRUE)
  expect_match(failed$message, "install.packages(\"lavaan.mi\", type = \"source\")", fixed = TRUE)
  other <- nomologR:::nomo_missing_failure(simpleError("no\n  convergence"))
  expect_identical(other$message, "no convergence")
})


test_that("with no missing values nothing is imputed", {
  local_mocked_bindings(nomo_missing_mi_engine = function() invisible(TRUE),
                        nomo_missing_mi_run = function(...) stop("should not run"))
  complete <- lavaan::HolzingerSwineford1939
  x <- nomo_missing(nomo_cfa(mi_small, complete), complete, strategies = c("listwise", "mi"),
                    reliability = FALSE)
  expect_identical(x$strategies$available, c(TRUE, FALSE))
  expect_identical(x$strategies$label, c("Listwise deletion", "Multiple imputation"))
  expect_false("imputation" %in% names(x))
})


# Presentation, and the rest of the package --------------------------------------------

test_that("print() and summary() show the settings and the imputation model", {
  skip_on_cran()
  mi_engines()
  x <- mi_run("continuous")
  shown <- paste(capture.output(print(x)), collapse = "\n")
  expect_match(shown, "\nMultiple imputation\n  Imputed data sets: 5 (as requested) | Pooled: 5\n",
               fixed = TRUE)
  expect_match(shown, "Auxiliary variables: ageyr", fixed = TRUE)
  # lavaan was given completed data, so there is no option of its to name.
  expect_match(shown, "\n  Multiple imputation  --  ")
  expect_true(is.na(nomologR:::nomo_report_missing(x)$strategies$lavaan_missing[[3L]]))
  expect_match(shown, "D4 -- Chan and Meng's (2022) method", fixed = TRUE)
  expect_no_match(shown, "FMI", fixed = TRUE)
  expect_no_match(shown, "Imputation model", fixed = TRUE)
  long <- paste(capture.output(print(summary(x))), collapse = "\n")
  expect_match(long, "\nImputation model\n  Variable  Role", fixed = TRUE)
  expect_match(long, "ageyr     auxiliary", fixed = TRUE)
  # Jia et al. (2026): pooled RMSEA was too low for a misspecified model, so the
  # fit table says so where it is read. The log has the evidence, once.
  caution <- "RMSEA can look too good for a model that does not fit well."
  expect_match(gsub("\\s+", " ", long), caution, fixed = TRUE)
  expect_match(nomologR:::nomo_report_missing(x)$fit_note, caution, fixed = TRUE)
  expect_no_match(mi_log(x, "imputation_fit_indices"), caution, fixed = TRUE)
  expect_match(mi_log(x, "imputation_fit_indices", "recommendation"), "RMSEA can look too good.",
               fixed = TRUE)
  expect_s3_class(plot(x), "ggplot")
  # Each line fits a narrow console too.
  withr::local_options(width = 60)
  expect_true(all(nchar(capture.output(print(x), print(summary(x)))) <= 60))
})


test_that("the methods used and the report's tables name it", {
  skip_on_cran()
  mi_engines()
  x <- mi_run("ordered")
  used <- nomo_methods(x)
  expect_true(all(c("multiple_imputation", "imputation_pooled_test", "pairwise_deletion") %in% used$id))
  report <- nomologR:::nomo_report_missing(x)
  expect_identical(report$imputation$value[report$imputation$setting == "Pooled test"],
                   "D2, from the scaled statistics")
  expect_identical(report$imputation$value[report$imputation$setting == "Auxiliary variables"], "none")
  expect_identical(report$imputation_variables, x$imputation_variables)
  # Each abbreviation of the report's tables and log is in its glossary.
  shown <- nomologR:::nomo_report_abbreviations(
    text = c(report$imputation$value, mi_log(mi_run("continuous"), "imputation_pooling"),
             "1 + (limit / CV)^2 / 2")
  )
  expect_true(all(c("CV", "D2", "D4") %in% shown$abbreviation))
  named <- nomologR:::nomo_missing_mi_settings(mi_run("continuous")$imputation)
  expect_identical(named$value[named$setting == "Auxiliary variables"], "ageyr")
  # The reliability comparison is reported as it is for every strategy.
  robust <- nomologR:::nomo_report_missing(mi_run("robust"))
  expect_true("Multiple imputation" %in% robust$reliability$strategy)
  expect_identical(robust$imputation$value[robust$imputation$setting == "Pooled test"],
                   "D4, from the unscaled statistics")
})


test_that("its bars count the imputations and the fits, and change no result", {
  skip_on_cran()
  mi_engines()
  ask <- function() mi_ask(imputations = 2, seed = 7)
  off <- ask()
  withr::local_options(list(nomologR.progress = NULL, knitr.in.progress = NULL, cli.dynamic = TRUE,
                            cli.progress_show_after = 0, cli.progress_handlers_only = "logger"))
  log <- capture.output(on <- ask())
  ended <- grep(" terminated ", log, value = TRUE)
  # The FIML refit, then two imputations and two fits.
  expect_identical(sub("^.* ([0-9]+/[0-9]+) terminated .*$", "\\1", ended), c("1/1", "4/4"))
  expect_identical(on$estimates, off$estimates)
  expect_identical(on$fit, off$fit)
})


test_that("the guided workflow passes its settings on for the measurement model only", {
  skip_on_cran()
  asked <- list()
  local_mocked_bindings(
    nomo_missing_mi_engine = function() invisible(TRUE),
    nomo_missing = function(fit, data, ...) {
      asked[[length(asked) + 1L]] <<- list(...)
      stop("recorded")
    }
  )
  state <- function(missing) {
    list(settings = list(missing = missing), results = list(cfa = "a", network = "b"),
         source_data = mi_data, decision_log = NULL)
  }
  run <- nomologR:::nomo_run_run_missing
  local_mocked_bindings(nomo_run_attached_failed = function(x, ...) x)
  settings <- list(strategies = c("ml", "mi"), imputations = 30, auxiliary = "ageyr", seed = 3)
  suppressMessages({
    run(state(settings), "cfa")
    run(state(settings), "network")
    run(state(list(strategies = "mi")), "network")
  })
  expect_identical(asked[[1L]], settings)
  expect_identical(asked[[2L]], list(strategies = "ml"))
  expect_identical(asked[[3L]], list())
})
