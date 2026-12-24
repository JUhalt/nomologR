# A Bayesian CFA beside maximum likelihood (#192) ------------------------------------
#
# Most tests read the parts of the function that need no sampling: the model
# syntax, the priors, what moves between them, the hypotheses, the log, and the
# printed output, from a result built by hand. One test runs blavaan itself,
# with few draws; it is skipped on CRAN and where blavaan is not installed.

bc_ab <- "A =~ a1 + a2 + a3 + a4\nB =~ b1 + b2 + b3 + b4"

bc_fit <- function() nomo_cfa(bc_ab, nomo_demo_continuous)

bc_settings <- list(chains = 3L, burnin = 100L, sample = 100L, seed = 7L, ppp = FALSE,
                    cores = 1L)

# A result as nomo_bayes_cfa() makes it, with posterior draws chosen by hand.
bc_made <- function(converged = c(TRUE, TRUE, TRUE), n = 473L, shift = 0) {
  source <- list(
    n = n, latent = c("A", "B"),
    ml = tibble::tibble(parameter = c("A=~a1", "B=~b1", "A~~B"), lhs = c("A", "B", "A"),
                        op = c("=~", "=~", "~~"), rhs = c("a1", "b1", "B"),
                        kind = c("loading", "loading", "correlation"), fixed = FALSE,
                        estimate = c(.76, .77, .45), lower = c(.68, .69, .36),
                        upper = c(.84, .85, .54))
  )
  draws <- function(centre) {
    m <- cbind(stats::qnorm(stats::ppoints(400), .76, .02), stats::qnorm(stats::ppoints(400), .77, .02),
               stats::qnorm(stats::ppoints(400), centre, .05))
    colnames(m) <- source$ml$parameter
    m
  }
  runs <- lapply(c(.45, .45 + shift, .45), function(centre) {
    d <- draws(centre)
    s <- t(apply(d, 2L, stats::quantile, probs = c(.5, .025, .975), names = FALSE))
    list(error = NULL, draws = d,
         estimates = tibble::tibble(parameter = colnames(d), estimate = s[, 1L],
                                    lower = s[, 2L], upper = s[, 3L]))
  })
  names(runs) <- nomologR:::nomo_bayes_cfa_sets
  diagnostics <- tibble::tibble(prior = names(runs), max_rhat = ifelse(converged, 1.002, 1.2),
                                min_ess = 900, divergent = 0L, converged = converged,
                                seconds = 30, ppp = NA_real_, error = NA_character_)
  estimates <- nomologR:::nomo_bayes_cfa_estimates(source$ml, runs)
  # One pair of variables carries one hypothesis, so the four are made
  # separately and put in one table.
  parts <- list(nomo_hypotheses("A <-> B" = positive(min = .40)),
                nomo_hypotheses("A -> B" = positive()),
                nomo_hypotheses("A <-> C" = positive()),
                nomo_hypotheses("B <-> A" = negligible()))
  h <- parts[[1L]]
  h$hypotheses <- dplyr::bind_rows(lapply(parts, `[[`, "hypotheses"))
  h$hypotheses$id <- paste0("H", 1:4)
  out <- list(
    n = n, chains = 3L, burnin = 1000L, sample = 1000L, seed = 7L, ppp = FALSE,
    versions = c(blavaan = "0.6-1", rstan = "2.39.1", lavaan = "0.7-4"),
    estimates = estimates,
    sensitivity = nomologR:::nomo_bayes_cfa_sensitivity(estimates, diagnostics),
    diagnostics = diagnostics,
    priors = tibble::tibble(prior = "default", parameter = "Loadings",
                            distribution = "normal(0,10)", reason = "blavaan's default"),
    hypotheses = nomologR:::nomo_bayes_cfa_hypotheses(h, source, runs, diagnostics)
  )
  out$decision_log <- nomologR:::nomo_bayes_cfa_log(out, runs)
  class(out) <- c("nomo_bayes_cfa", "list")
  out
}


# The model, the engine, and the priors ----------------------------------------------

test_that("the model is rewritten with each factor's scale set by its variance", {
  complete <- stats::na.omit(nomo_demo_continuous)
  rewrite <- function(fit) {
    table <- as.data.frame(lavaan::parTable(fit))
    latent <- lavaan::lavNames(fit, "lv")
    scale <- nomologR:::nomo_bayes_cfa_scale(table, latent)
    strsplit(nomologR:::nomo_bayes_cfa_syntax(table, scale, latent), "\n", fixed = TRUE)[[1L]]
  }
  # A marker loading is freed; a residual covariance, a loading fixed at 0, and
  # a residual variance fixed by the researcher are kept.
  lines <- rewrite(lavaan::cfa(paste(bc_ab, "a1 ~~ a2", "B =~ 0*a4", "b4 ~~ 0.2*b4", sep = "\n"),
                               complete))
  expect_true(all(c("A =~ NA*a1", "B =~ NA*b1", "A =~ a2", "a1 ~~ a2", "B =~ 0*a4",
                    "b4 ~~ 0.2*b4") %in% lines))
  # A marker the researcher chose, on a3, is freed in the same way.
  lines <- rewrite(lavaan::cfa("A =~ NA*a1 + a2 + 1*a3 + a4", complete))
  expect_true(all(c("A =~ a1", "A =~ NA*a3") %in% lines))
  # A factor variance fixed to set the scale, at any value, is left to the
  # refit, which fixes it at 1.
  lines <- rewrite(lavaan::cfa("A =~ NA*a1 + a2 + a3 + a4\nA ~~ 2*A", complete))
  expect_false(any(grepl("A ~~", lines, fixed = TRUE)))
  # Under std.lv nothing is freed.
  lines <- rewrite(lavaan::cfa(bc_ab, complete, std.lv = TRUE))
  expect_false(any(grepl("NA*", lines, fixed = TRUE)))
  # Orthogonal factors stay orthogonal.
  expect_true("A ~~ 0*B" %in% rewrite(lavaan::cfa(bc_ab, complete, orthogonal = TRUE)))
})


test_that("the engine and lavaan's version are checked first", {
  engine <- nomologR:::nomo_bayes_cfa_engine
  expect_error(engine(installed = function(p) FALSE),
               "needs `blavaan` and `rstan`. Install with install.packages(c(\"blavaan\", \"rstan\")).",
               fixed = TRUE)
  expect_error(engine(installed = function(p) p == "blavaan"), "needs `rstan`", fixed = TRUE)
  expect_error(engine(installed = function(p) TRUE, lavaan = package_version("0.6-21")),
               "needs lavaan 0.7-1 or later, for `blavaan`; this is 0.6.21", fixed = TRUE)
  expect_true(engine(installed = function(p) TRUE, lavaan = package_version("0.7-4")))
})


test_that("models it does not cover are refused with the reason", {
  complete <- stats::na.omit(nomo_demo_continuous)
  one <- "A =~ a1 + a2 + a3 + a4"
  refused <- function(fit, why) {
    expect_error(nomologR:::nomo_bayes_cfa_source(fit), why, fixed = TRUE)
  }
  grouped <- transform(complete, g = rep_len(c("x", "y"), nrow(complete)))
  refused(lavaan::cfa(one, grouped, group = "g"), "several groups or levels")
  cut3 <- as.data.frame(lapply(complete[paste0("a", 1:4)], function(v) as.integer(cut(v, 3))))
  refused(suppressWarnings(nomo_cfa(one, cut3, ordered = paste0("a", 1:4))), "ordered categories")
  refused(lavaan::sem(paste0(one, "\nA ~~ b1"), complete), "not items of a factor")
  refused(lavaan::cfa(one, nomo_demo_continuous, missing = "fiml"), "missing values")
  refused(lavaan::cfa("A =~ l1*a1 + l1*a2 + a3 + a4", complete), "labels or constraints")
  # lavaan warns that its starting values imply a correlation above 1.
  refused(suppressWarnings(lavaan::cfa(paste(bc_ab, "A ~~ 0.3*B", sep = "\n"), complete)),
          "a factor covariance is fixed at a value other than 0.")
  # b1 sets B's scale, and fixing a4 at .5 on B sets it again.
  refused(lavaan::cfa(paste(bc_ab, "B =~ 0.5*a4", sep = "\n"), complete),
          "the scale of B is set more than once")
  refused(lavaan::cfa(paste(one, "A ~~ 1*A", sep = "\n"), complete),
          "the scale of A is set more than once")
})


test_that("the source holds the standardized ML loadings and factor correlations", {
  source <- nomologR:::nomo_bayes_cfa_source(bc_fit())
  expect_identical(source$ml$parameter, c(paste0("A=~a", 1:4), paste0("B=~b", 1:4), "A~~B"))
  expect_identical(source$ml$kind, c(rep("loading", 8L), "correlation"))
  expect_identical(source$n, nrow(stats::na.omit(nomo_demo_continuous[c(paste0("a", 1:4),
                                                                          paste0("b", 1:4))])))
  expect_equal(source$scale, max(apply(source$data, 2L, stats::sd)))
  expect_false(any(source$ml$fixed))
  orthogonal <- nomologR:::nomo_bayes_cfa_source(
    lavaan::cfa(bc_ab, stats::na.omit(nomo_demo_continuous), orthogonal = TRUE)
  )
  expect_identical(orthogonal$ml$fixed, c(rep(FALSE, 8L), TRUE))
})


test_that("the three prior sets are blavaan's defaults, ten times wider, and scaled", {
  skip_if_not_installed("blavaan")
  priors <- nomologR:::nomo_bayes_cfa_priors(1.25)
  expect_identical(priors$table$distribution, c(
    "normal(0,10)", "gamma(1,.5)[sd]", "beta(1,1)",
    "normal(0,100)", "gamma(1,.05)[sd]", "beta(1,1)",
    "normal(0,1.25)", "gamma(1,0.8)[sd]", "beta(2,2)"
  ))
  # The default set is blavaan's own.
  defaults <- blavaan::dpriors()
  expect_identical(unname(priors$dp$default[c("lambda", "theta", "rho")]),
                   unname(defaults[c("lambda", "theta", "rho")]))
  expect_match(priors$table$reason[[7L]], "largest item standard deviation, 1.25", fixed = TRUE)
  expect_identical(priors$table$reason[[9L]], "Keeps factor correlations away from -1 and 1")
})


# What moves, and the hypotheses -----------------------------------------------------

test_that("an estimate that moves by more than .10 between prior sets is flagged", {
  x <- bc_made(shift = .15)
  s <- x$sensitivity
  expect_identical(s$parameter, c("A=~a1", "B=~b1", "A~~B"))
  expect_equal(s$shift[[3L]], .15, tolerance = .01)
  expect_identical(s$flagged, c(FALSE, FALSE, TRUE))
  expect_match(paste(x$decision_log$observation, collapse = " "),
               "1 estimate moves by more than .10 between prior sets: A~~B", fixed = TRUE)
  # A set that did not converge is left out. The shift is the range across the
  # sets that did, so the wider and narrower sets are compared without the
  # default, and two moves of .08 in opposite directions are a shift of .16.
  expect_false(any(bc_made(converged = c(TRUE, FALSE, TRUE), shift = .15)$sensitivity$flagged))
  expect_identical(bc_made(converged = c(FALSE, TRUE, TRUE), shift = .15)$sensitivity$flagged,
                   c(FALSE, FALSE, TRUE))
  estimates <- tibble::tibble(source = c("ML", "default", "wider", "narrower"),
                              parameter = "A~~B", estimate = c(.45, .45, .53, .37))
  diagnostics <- tibble::tibble(prior = c("default", "wider", "narrower"), converged = TRUE)
  opposite <- nomologR:::nomo_bayes_cfa_sensitivity(estimates, diagnostics)
  expect_equal(opposite$shift, .16)
  expect_true(opposite$flagged)
  # With fewer than two sets, nothing is compared, and the output says so.
  one <- bc_made(converged = c(TRUE, FALSE, FALSE))
  expect_true(all(is.na(one$sensitivity$shift)))
  expect_match(gsub("\\s+", " ", paste(capture.output(print(one)), collapse = " ")),
               "Fewer than two prior sets converged, so the estimates were not compared.",
               fixed = TRUE)
})


test_that("a region's probability is the share of draws inside it", {
  inside <- nomologR:::nomo_bayes_cfa_in_region
  draws <- c(-.2, .1, .2, .3, .4)
  expect_equal(inside(draws, .2, Inf, TRUE, FALSE), .6)
  expect_equal(inside(draws, .2, Inf, FALSE, FALSE), .4)
  expect_equal(inside(draws, -Inf, .1, FALSE, TRUE), .4)
  expect_equal(inside(draws, -Inf, .1, FALSE, FALSE), .2)
  expect_equal(inside(draws, -.15, .15, TRUE, TRUE), .2)
})


test_that("hypotheses are evaluated only for standardized factor correlations", {
  x <- bc_made()
  h <- x$hypotheses
  expect_identical(h$id, c("H1", "H2", "H3", "H4"))
  # H1: A <-> B >= .40, with draws centred on .45 (SD .05).
  expect_equal(h$p_default[[1L]], stats::pnorm(.40, .45, .05, lower.tail = FALSE), tolerance = .01)
  expect_equal(h$ml_estimate[[1L]], .45)
  expect_identical(h$not_evaluated[[2L]], "A directed path needs the structural model of nomo_network().")
  expect_identical(h$not_evaluated[[3L]], "Not a correlation between two factors of this model.")
  expect_identical(h$not_evaluated[[4L]], "A negligible() prediction without a region has no probability.")
  expect_true(all(is.na(unlist(h[2:4, c("p_default", "p_wider", "p_narrower")]))))
  # A set that did not converge gives no probability.
  expect_true(is.na(bc_made(converged = c(TRUE, FALSE, TRUE))$hypotheses$p_wider[[1L]]))

  unstandardized <- nomo_hypotheses("A <-> B" = positive(scale = "unstandardized"))
  source <- list(ml = x$estimates[x$estimates$source == "ML", ])
  source$ml$fixed <- FALSE
  evaluated <- nomologR:::nomo_bayes_cfa_hypotheses(unstandardized, source, list(), x$diagnostics)
  expect_identical(evaluated$not_evaluated, "Only standardized factor correlations are evaluated.")
  source$ml$fixed <- source$ml$parameter == "A~~B"
  fixed <- nomologR:::nomo_bayes_cfa_hypotheses(nomo_hypotheses("A <-> B" = positive()), source,
                                                list(), x$diagnostics)
  expect_identical(fixed$not_evaluated, "The model fixes this correlation.")
})


# The log and the output -------------------------------------------------------------

test_that("the log records the run, failed or unconverged fits, and the sample size", {
  x <- bc_made(converged = c(TRUE, FALSE, TRUE))
  log <- x$decision_log
  expect_match(log$observation[[1L]], "blavaan 0.6-1 under three prior sets, 3 chains of 1000",
               fixed = TRUE)
  expect_match(log$observation[[1L]], "(seed 7)", fixed = TRUE)
  expect_true(any(log$severity == "concern" & grepl("wider priors the largest R-hat is 1.200",
                                                    log$observation, fixed = TRUE)))
  expect_match(paste(log$observation, collapse = " "), "At N = 473, ML and Bayesian", fixed = TRUE)
  x$diagnostics$error[[3L]] <- "sampling failed"
  x$seed <- NA_integer_
  x$n <- 60L
  log <- nomologR:::nomo_bayes_cfa_log(x, list())
  expect_match(log$observation[[1L]], "without a seed", fixed = TRUE)
  expect_true(any(grepl("The fit under the narrower priors failed: sampling failed",
                        log$observation, fixed = TRUE)))
  expect_false(any(grepl("At N =", log$observation, fixed = TRUE)))
})


test_that("print() and summary() show estimates, diagnostics, and probabilities", {
  x <- bc_made(shift = .15)
  shown <- gsub("\\s+", " ", paste(capture.output(print(x)), collapse = " "))
  expect_match(shown, "<nomo_bayes_cfa> Bayesian CFA beside maximum likelihood", fixed = TRUE)
  expect_match(shown, "Merkle et al. (2021).", fixed = TRUE)
  expect_match(shown, "Draws per chain: 1000 after 1000 warm-up", fixed = TRUE)
  expect_match(shown, "A~~B *", fixed = TRUE)
  # Each posterior column shows its own medians, not the first one repeated.
  expect_match(shown, "B=~b1 0.77 0.77 0.77 0.77", fixed = TRUE)
  expect_match(shown, "A~~B * 0.45 0.45 0.60 0.45", fixed = TRUE)
  expect_match(shown, "* Moves by more than .10 between prior sets.", fixed = TRUE)
  expect_match(shown, "Posterior probability of each predicted region", fixed = TRUE)
  expect_match(shown, "H2 not evaluated: A directed path", fixed = TRUE)
  expect_match(shown, "H1 A <-> B >= .40 .45 [.36, .54] .84", fixed = TRUE)
  # Every draw inside, or none, is beyond what the draws resolve.
  x$hypotheses$p_default[[1L]] <- 1
  x$hypotheses$p_wider[[1L]] <- 0
  edge <- gsub("\\s+", " ", paste(capture.output(print(x)), collapse = " "))
  expect_match(edge, "> .99 < .01", fixed = TRUE)
  expect_match(shown, "the probability you require is yours to state in advance", fixed = TRUE)
  expect_false(grepl("The priors Set", shown, fixed = TRUE))

  detail <- gsub("\\s+", " ", paste(capture.output(print(summary(x))), collapse = " "))
  expect_match(detail, "<nomo_bayes_cfa summary>", fixed = TRUE)
  expect_match(detail, "Estimates and 95% intervals", fixed = TRUE)
  expect_match(detail, "normal(0,10)", fixed = TRUE)
  expect_match(detail, "Software: blavaan 0.6-1, rstan 2.39.1, lavaan 0.7-4.", fixed = TRUE)

  # Without hypotheses, an unconverged set, no seed, and the PPP column.
  x <- bc_made(converged = c(TRUE, FALSE, TRUE))
  x$hypotheses <- NULL
  x$seed <- NA_integer_
  x$ppp <- TRUE
  x$diagnostics$ppp <- c(.41, NA, .38)
  x$diagnostics$error[[3L]] <- "sampling failed"
  shown <- gsub("\\s+", " ", paste(capture.output(print(x)), collapse = " "))
  expect_match(shown, "Seed: none", fixed = TRUE)
  expect_match(shown, "PPP", fixed = TRUE)
  expect_match(shown, "failed", fixed = TRUE)
  expect_match(shown, "No estimate moves by more than .10", fixed = TRUE)
  # The set that did not converge shows no estimates, so its column is left out.
  expect_match(shown, "Parameter ML Default Narrower A=~a1", fixed = TRUE)
  expect_false(grepl("predicted region", shown, fixed = TRUE))
})


test_that("every row of the estimates names its parameter, and a failed set has none", {
  e <- bc_made()$estimates
  expect_identical(unique(e$source), c("ML", "default", "wider", "narrower"))
  expect_false(anyNA(e[c("lhs", "op", "rhs", "kind", "fixed")]))
  ml <- e[e$source == "ML", -1L]
  for (set in c("default", "wider", "narrower")) {
    expect_identical(e[e$source == set, names(ml)[1:6]], ml[1:6], label = set)
  }
  posterior <- function(set) e[e$source == set, c("parameter", "estimate", "lower", "upper")]
  runs <- list(default = list(estimates = posterior("default")),
               wider = list(estimates = posterior("wider")[0L, ]),
               narrower = list(estimates = posterior("narrower")))
  partial <- nomologR:::nomo_bayes_cfa_estimates(ml, runs)
  expect_identical(unique(partial$source), c("ML", "default", "narrower"))
  expect_identical(nrow(partial), 3L * nrow(ml))
})


test_that("nomo_table() returns each table and says when there are no hypotheses", {
  x <- bc_made()
  expect_identical(nomo_table(x), x$estimates)
  for (type in c("estimates", "sensitivity", "diagnostics", "priors", "hypotheses",
                 "decision_log")) {
    expect_identical(nomo_table(x, type), x[[type]], label = type)
  }
  x$hypotheses <- NULL
  expect_error(nomo_table(x, "hypotheses"), "has no hypotheses", fixed = TRUE)
  expect_identical(nomologR:::nomo_methods_used(x), "bayesian_cfa")
})


test_that("arguments are checked before anything is fitted", {
  skip_if_not_installed("blavaan")
  skip_if_not_installed("rstan")
  skip_if(utils::packageVersion("lavaan") < "0.7-1")
  fit <- bc_fit()
  expect_error(nomo_bayes_cfa(fit, chains = 2), "at least 3", fixed = TRUE)
  expect_error(nomo_bayes_cfa(fit, burnin = 50), "`burnin` must be one whole number of at least 100",
               fixed = TRUE)
  expect_error(nomo_bayes_cfa(fit, sample = 1.5), "`sample` must be", fixed = TRUE)
  expect_error(nomo_bayes_cfa(fit, seed = 1.5), "`seed` must be NULL", fixed = TRUE)
  expect_error(nomo_bayes_cfa(fit, ppp = NA), "`ppp` must be TRUE or FALSE", fixed = TRUE)
  expect_error(nomo_bayes_cfa(fit, cores = 0), "`cores` must be", fixed = TRUE)
  expect_error(nomo_bayes_cfa(fit, hypotheses = list()), "`hypotheses` must be NULL", fixed = TRUE)
})


test_that("a fit that fails is kept as an error, and all failing is an error", {
  skip_if_not_installed("blavaan")
  skip_if_not_installed("rstan")
  skip_if(utils::packageVersion("lavaan") < "0.7-1")
  local_mocked_bindings(nomo_bayes_cfa_fit = function(...) stop("no samples"))
  source <- nomologR:::nomo_bayes_cfa_source(bc_fit())
  run <- nomologR:::nomo_bayes_cfa_run(source, NULL, bc_settings)
  expect_identical(run$error, "no samples")
  expect_false(run$diagnostics$converged)
  expect_error(nomo_bayes_cfa(bc_fit(), burnin = 100, sample = 100, seed = 1),
               "The Bayesian fit failed under every prior set: no samples", fixed = TRUE)
  # A failure while the draws are read, after sampling, is kept the same way.
  local_mocked_bindings(nomo_bayes_cfa_fit = function(...) "fitted",
                        nomo_bayes_cfa_summarize = function(...) stop("no draws for A=~a1"))
  run <- nomologR:::nomo_bayes_cfa_run(source, NULL, bc_settings)
  expect_identical(run$error, "no draws for A=~a1")
  expect_false(run$diagnostics$converged)
  expect_true(run$diagnostics$seconds >= 0)
})


test_that("without a seed or hypotheses the result says so", {
  skip_if_not_installed("blavaan")
  skip_if_not_installed("rstan")
  skip_if(utils::packageVersion("lavaan") < "0.7-1")
  made <- bc_made()
  local_mocked_bindings(nomo_bayes_cfa_run = function(source, dp, settings) {
    set <- names(which(vapply(nomologR:::nomo_bayes_cfa_priors(source$scale)$dp,
                              identical, logical(1), dp)))[[1L]]
    d <- made$diagnostics[made$diagnostics$prior == set, -1L]
    e <- made$estimates[made$estimates$source == set, -1L]
    list(error = NULL, draws = NULL, estimates = e[c("parameter", "estimate", "lower", "upper")],
         diagnostics = d)
  })
  # The made result has three parameters; the model's own ML table has nine,
  # so only those three are compared here.
  x <- suppressWarnings(nomo_bayes_cfa(bc_fit(), burnin = 100, sample = 100))
  expect_identical(x$seed, NA_integer_)
  expect_null(x$hypotheses)
  expect_match(x$decision_log$observation[[1L]], "without a seed", fixed = TRUE)
  expect_identical(x$diagnostics$prior, c("default", "wider", "narrower"))
})


test_that("two flagged estimates are counted in the plural", {
  x <- bc_made(shift = .15)
  x$sensitivity$flagged <- c(TRUE, FALSE, TRUE)
  x$sensitivity$shift[[1L]] <- .12
  log <- nomologR:::nomo_bayes_cfa_log(x, list())
  expect_match(paste(log$observation, collapse = " "),
               "2 estimates move by more than .10 between prior sets: A=~a1, A~~B", fixed = TRUE)
})


test_that("standardized draws use fixed values and treat a missing covariance as zero", {
  skip_on_cran()
  skip_if_not_installed("blavaan")
  # c1 loads on two factors whose covariance the model leaves out, and the
  # loading of b1 is fixed at .5. Every item has a model-implied variance of 1.
  draws <- cbind("A=~a1" = c(.6, .8), "a1~~a1" = c(.64, .36), "b1~~b1" = .75,
                 "A=~c1" = .4, "B=~c1" = .3, "c1~~c1" = .75)
  table <- data.frame(lhs = c("A", "B", "A", "B", "a1", "b1", "c1", "A", "B"),
                      op = c("=~", "=~", "=~", "=~", "~~", "~~", "~~", "~~", "~~"),
                      rhs = c("a1", "b1", "c1", "c1", "a1", "b1", "c1", "A", "B"),
                      free = c(1, 0, 2, 3, 4, 5, 6, 0, 0),
                      est = c(.7, .5, .4, .3, .5, .75, .75, 1, 1))
  local_mocked_bindings(blavInspect = function(object, what, ...) list(draws), .package = "blavaan")
  local_mocked_bindings(parTable = function(object) table, .package = "lavaan")
  out <- nomologR:::nomo_bayes_cfa_draws(NULL, c("A=~a1", "B=~b1", "A=~c1", "B=~c1"))
  expect_equal(unname(out[1L, ]), c(.6, .5, .4, .3))
  expect_equal(unname(out[2L, ]), c(.8, .5, .4, .3))
  expect_identical(colnames(out), c("A=~a1", "B=~b1", "A=~c1", "B=~c1"))
})


# blavaan itself ---------------------------------------------------------------------

# One small real fit, shared by the tests that need blavaan's own objects.
bc_real <- local({
  made <- NULL
  function() {
    if (is.null(made)) {
      source <- nomologR:::nomo_bayes_cfa_source(bc_fit())
      dp <- nomologR:::nomo_bayes_cfa_priors(source$scale)$dp$default
      made <<- list(source = source, dp = dp,
                    fitted = nomologR:::nomo_bayes_cfa_fit(source, dp, bc_settings))
    }
    made
  }
})


test_that("the posterior predictive p-value is asked for and read when wanted", {
  skip_on_cran()
  skip_if_not_installed("blavaan")
  skip_if_not_installed("rstan")
  skip_if(utils::packageVersion("lavaan") < "0.7-1")
  real <- bc_real()
  asked <- NULL
  local_mocked_bindings(nomo_bayes_cfa_fit = function(source, dp, settings) {
    asked <<- settings$ppp
    real$fitted
  })
  # blavaan's fitMeasures() is a method for lavaan's generic.
  local_mocked_bindings(fitMeasures = function(object, fit.measures, ...) c(ppp = .42),
                        .package = "lavaan")
  run <- nomologR:::nomo_bayes_cfa_run(real$source, real$dp, utils::modifyList(bc_settings,
                                                                               list(ppp = TRUE)))
  expect_true(asked)
  expect_equal(run$diagnostics$ppp, .42)
  # Without it, nothing is computed.
  run <- nomologR:::nomo_bayes_cfa_run(real$source, real$dp, bc_settings)
  expect_true(is.na(run$diagnostics$ppp))
})


test_that("the fit asks blavaan for the test only with ppp, and a missing draw is an error", {
  skip_on_cran()
  skip_if_not_installed("blavaan")
  skip_if_not_installed("rstan")
  skip_if(utils::packageVersion("lavaan") < "0.7-1")
  real <- bc_real()
  args <- NULL
  local_mocked_bindings(blavaan = function(...) {
    args <<- list(...)
    real$fitted
  }, .package = "blavaan")
  nomologR:::nomo_bayes_cfa_fit(real$source, real$dp, utils::modifyList(bc_settings,
                                                                       list(ppp = TRUE)))
  expect_identical(args$test, "standard")
  expect_identical(args$std.lv, TRUE)
  nomologR:::nomo_bayes_cfa_fit(real$source, real$dp, bc_settings)
  expect_identical(args$test, "none")
  expect_identical(args$seed, 7L)
  expect_error(nomologR:::nomo_bayes_cfa_draws(real$fitted, c("A=~a1", "C=~c1")),
               "blavaan returned no draws for C=~c1.", fixed = TRUE)
  # The direct standardization gives blavaan's own standardized draws.
  ours <- nomologR:::nomo_bayes_cfa_draws(real$fitted, real$source$ml$parameter)
  theirs <- as.matrix(blavaan::standardizedPosterior(real$fitted))
  colnames(theirs) <- gsub(" ", "", colnames(theirs), fixed = TRUE)
  expect_equal(unname(ours), unname(theirs[, colnames(ours)]), tolerance = 1e-10)
  # A free parameter without draws is an error.
  inspect <- blavaan::blavInspect
  local_mocked_bindings(blavInspect = function(object, what, ...) {
    out <- inspect(object, what)
    if (identical(what, "mcmc")) out <- lapply(out, function(m) m[, -1L, drop = FALSE])
    out
  }, .package = "blavaan")
  expect_error(nomologR:::nomo_bayes_cfa_draws(real$fitted, real$source$ml$parameter),
               "blavaan returned no draws for A=~a1.", fixed = TRUE)
})



test_that("a real fit agrees with ML, converges, and leaves the session's stream alone", {
  skip_on_cran()
  skip_if_not_installed("blavaan")
  skip_if_not_installed("rstan")
  skip_if(utils::packageVersion("lavaan") < "0.7-1")
  h <- nomo_hypotheses("A <-> B" = positive(min = .30))
  withr::with_seed(3, {
    before <- nomo_test_rng_state()
    x <- nomo_bayes_cfa(bc_fit(), hypotheses = h, burnin = 300, sample = 300, seed = 2026)
    expect_identical(nomo_test_rng_state(), before)
  })
  expect_s3_class(x, "nomo_bayes_cfa")
  expect_identical(x$diagnostics$prior, c("default", "wider", "narrower"))
  expect_identical(x$diagnostics$divergent, c(0L, 0L, 0L))
  expect_true(all(x$diagnostics$converged))
  # At N = 473 the posterior medians are close to the ML estimates.
  s <- x$sensitivity
  ml <- x$estimates[x$estimates$source == "ML", ]
  expect_lt(max(abs(s$default - ml$estimate[match(s$parameter, ml$parameter)])), .03)
  expect_false(any(s$flagged))
  expect_false(anyNA(x$estimates$kind))
  expect_gt(x$hypotheses$p_default, .99)
  expect_identical(nomologR:::nomo_methods_used(x), "bayesian_cfa")
  # Nothing is written where the session works.
  expect_false(dir.exists("lavExport"))
})
