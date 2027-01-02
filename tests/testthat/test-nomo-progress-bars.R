# Progress bars for long runs (#186) --------------------------------------------
#
# A bar is drawn only in a console that redraws a line in place and outside
# knitr, unless options(nomologR.progress = FALSE) turns bars off. testthat
# sets cli.dynamic to FALSE, so a test sees no bar unless it asks for one, as
# progress_on() does. It also shows a bar at once (cli.progress_show_after =
# 0) and, unless a test asks for the console's own handler, draws it with
# cli's logger handler. The logger writes a line with the bar's count when the
# bar is created and when it ends, however long the steps take, so what a test
# reads does not depend on the machine's speed.
#
# The logger's lines and the text of a drawn bar are cli's output, which cli
# does not document as an interface, so the expectations that read them run
# off CRAN only. The expectations that run on CRAN check what nomologR
# promises: bars opened and closed, messages passed on, and results and
# .Random.seed the same with a bar or without.

progress_on <- function(handler = "logger", .local_envir = parent.frame()) {
  withr::local_options(
    list(
      nomologR.progress = NULL,
      knitr.in.progress = NULL,
      cli.dynamic = TRUE,
      cli.progress_show_after = 0,
      cli.progress_handlers_only = handler
    ),
    .local_envir = .local_envir
  )
}

progress_off <- function(.local_envir = parent.frame()) {
  withr::local_options(list(nomologR.progress = FALSE), .local_envir = .local_envir)
}

# The count the logger wrote when the bar was created, and when it ended.
logged <- function(log) {
  c(
    created = sub("^.* ([0-9]+/[0-9]+) created$", "\\1", grep(" created$", log, value = TRUE)),
    ended = sub("^.* ([0-9]+/[0-9]+) terminated .*$", "\\1",
                grep(" terminated ", log, value = TRUE))
  )
}

# The value of `expr`, and the messages it sent, muffled.
messages_of <- function(expr) {
  sent <- list()
  value <- withCallingHandlers(expr, message = function(m) {
    sent[[length(sent) + 1L]] <<- m
    invokeRestart("muffleMessage")
  })
  list(value = value, messages = sent)
}

is_bar <- function(m) inherits(m, "cliMessage")

# What nomo_progress_clear() sends at a console width of `width`.
clearing <- function(width) paste0("\r", strrep(" ", width), "\r")


test_that("a test sees no bar unless it asks for one", {
  expect_false(nomo_progress_enabled())
  expect_null(nomo_progress_start(3L, "Test: steps"))
})


test_that("a bar counts its steps and is closed when its loop ends", {
  progress_on()
  expect_true(nomo_progress_enabled())

  before <- cli::cli_progress_num()
  steps <- function() {
    bar <- nomo_progress_start(3L, "Test: steps")
    expect_type(bar, "character")
    expect_identical(cli::cli_progress_num(), before + 1L)
    for (i in 1:3) nomo_progress_tick(bar)
    nomo_progress_done(bar)
    expect_identical(cli::cli_progress_num(), before)
    "returned"
  }
  log <- capture.output(value <- steps())
  expect_identical(value, "returned")

  # `set` gives the steps done in all.
  set_log <- capture.output(local({
    bar <- nomo_progress_start(10L, "Test: steps")
    nomo_progress_tick(bar, set = 7L)
    nomo_progress_done(bar)
  }))
  expect_identical(cli::cli_progress_num(), before)

  skip_on_cran()
  expect_identical(logged(log), c(created = "0/3", ended = "3/3"))
  expect_match(log[[length(log)]], "terminated (done)", fixed = TRUE)
  expect_identical(logged(set_log), c(created = "0/10", ended = "7/10"))
})


test_that("a bar over long steps is drawn at once, with its count before the bar", {
  skip_on_cran()
  progress_on("cli")
  withr::local_options(cli.width = 60)
  shown <- messages_of(local({
    bar <- nomo_progress_start(2L, "Test: steps", show_now = TRUE)
    nomo_progress_done(bar)
  }))
  first <- conditionMessage(shown$messages[[1L]])
  expect_true(is_bar(shown$messages[[1L]]))
  expect_true(startsWith(first, "\rTest: steps 0/2 | ETA: "))

  # A console too narrow for the whole line loses the end of the bar, not the
  # count or the time left. Where cli marks the cut with "...", not an ellipsis
  # character, 28 columns are the fewest that hold both.
  withr::local_options(cli.width = 28)
  shown <- messages_of(local({
    bar <- nomo_progress_start(2L, "Test: steps", show_now = TRUE)
    nomo_progress_done(bar)
  }))
  expect_match(conditionMessage(shown$messages[[1L]]), "Test: steps 0/2 | ETA: ?", fixed = TRUE)

  # Without `show_now`, nothing is drawn before a step ends.
  shown <- messages_of(local({
    bar <- nomo_progress_start(2L, "Test: steps")
    nomo_progress_done(bar)
  }))
  expect_length(shown$messages, 0L)
})


test_that("no bar is drawn when turned off, while knitting, in a static console, or for no steps", {
  progress_on()
  expect_true(nomo_progress_enabled())
  withr::with_options(list(nomologR.progress = FALSE), expect_false(nomo_progress_enabled()))
  # Any value other than TRUE turns the bars off.
  withr::with_options(list(nomologR.progress = "no"), expect_false(nomo_progress_enabled()))
  withr::with_options(list(knitr.in.progress = TRUE), expect_false(nomo_progress_enabled()))
  withr::with_options(list(cli.dynamic = FALSE), expect_false(nomo_progress_enabled()))
  expect_null(nomo_progress_start(0L, "Test: steps", show_now = TRUE))

  progress_off()
  log <- capture.output(bar <- nomo_progress_start(3L, "Test: steps", show_now = TRUE))
  expect_null(bar)
  expect_identical(log, character())
  expect_null(nomo_progress_tick(NULL))
  expect_null(nomo_progress_tick(NULL, set = 2L, force = TRUE))
  expect_null(nomo_progress_done(NULL))
  add <- function(x, y) x + y
  expect_identical(nomo_progress_counting(NULL, add), add)
  expect_identical(nomo_progress_counting(NULL, add, skip = 1L), add)
})


test_that("a function passed to another package ticks the bar on each call", {
  progress_on()
  log <- capture.output(local({
    bar <- nomo_progress_start(4L, "Test: calls")
    counted <- nomo_progress_counting(bar, function(x, y) {
      if (x < 0) stop("negative")
      x + y
    })
    expect_identical(counted(1, y = 2), 3)
    expect_identical(counted(2, y = 2), 4)
    # A call that fails is still a step taken.
    expect_error(counted(-1, y = 2), "negative")
    nomo_progress_done(bar)
  }))
  # lavaan's bootstrap calls its function on the fitted model before the
  # resamples, a call that `skip` leaves uncounted.
  skip_log <- capture.output(local({
    bar <- nomo_progress_start(2L, "Test: calls")
    counted <- nomo_progress_counting(bar, function(x) x * 10, skip = 1L)
    expect_identical(vapply(1:3, counted, numeric(1)), c(10, 20, 30))
    nomo_progress_done(bar)
  }))

  skip_on_cran()
  expect_identical(logged(log), c(created = "0/4", ended = "3/4"))
  expect_identical(logged(skip_log), c(created = "0/2", ended = "2/2"))
})


test_that("a message from another package clears the bar's line and is passed on", {
  progress_on()
  withr::local_options(cli.width = 20)
  plain <- simpleMessage("From another package.\n")
  own <- structure(
    class = c("cliMessage", "simpleMessage", "message", "condition"),
    list(message = "\rTest: steps 1/2\r", call = NULL)
  )
  # Nothing without a bar, or for a message of cli's own, such as a redraw.
  expect_length(messages_of(nomo_progress_clear(NULL, plain))$messages, 0L)
  expect_length(messages_of(nomo_progress_clear("cli-0-0", own))$messages, 0L)
  sent <- messages_of(nomo_progress_clear("cli-0-0", plain))$messages
  expect_identical(vapply(sent, conditionMessage, ""), clearing(20L))
  # The clearing is a message, so suppressMessages() hides it with the bar.
  expect_length(
    messages_of(suppressMessages(nomo_progress_clear("cli-0-0", plain)))$messages, 0L
  )

  # Around a counted call, the clearing comes first and the message itself
  # follows unchanged.
  capture.output(shown <- messages_of(local({
    bar <- nomo_progress_start(1L, "Test: calls")
    counted <- nomo_progress_counting(bar, function() {
      message("From another package.")
      "value"
    })
    value <- counted()
    nomo_progress_done(bar)
    value
  })))
  expect_identical(shown$value, "value")
  expect_identical(vapply(shown$messages, conditionMessage, ""),
                   c(clearing(20L), "From another package.\n"))
})


test_that("a failure in cli does not stop the analysis", {
  progress_on()
  # A bar cli does not know: the helpers carry on.
  expect_null(nomo_progress_tick("cli-0-0"))
  expect_null(nomo_progress_tick("cli-0-0", set = 0L, force = TRUE))
  expect_null(nomo_progress_done("cli-0-0"))
  expect_null(nomo_progress_try(stop("dropped")))
  expect_identical(nomo_progress_try(1L), 1L)

  skip_on_cran()
  # cli does stop for a bar it does not know, which is the error dropped.
  expect_error(cli::cli_progress_update(id = "cli-0-0"))
})


test_that("a console that cli cannot inspect gets no bar", {
  # It replaces a function of cli, which a test run on CRAN does not do.
  skip_on_cran()
  progress_on()
  testthat::local_mocked_bindings(
    is_dynamic_tty = function(...) stop("no console"),
    .package = "cli"
  )
  expect_false(nomo_progress_enabled())
  expect_null(nomo_progress_start(3L, "Test: steps"))
})


test_that("a bar is closed when the function that started it stops", {
  progress_on()
  before <- cli::cli_progress_num()
  fails <- function() {
    bar <- nomo_progress_start(5L, "Test: steps", show_now = TRUE)
    nomo_progress_tick(bar)
    stop("stopped")
  }
  log <- capture.output(expect_error(fails(), "stopped"))
  expect_identical(cli::cli_progress_num(), before)

  skip_on_cran()
  expect_identical(logged(log), c(created = "0/5", ended = "1/5"))
  expect_match(log[[length(log)]], "terminated", fixed = TRUE)
})


test_that("a bar draws no random numbers", {
  # With the logger, and with the console's own handler, which draws the bar
  # and the clearing as messages.
  for (handler in c("logger", "cli")) {
    progress_on(handler)
    withr::with_seed(8301, {
      before <- nomo_test_rng_state()
      log <- capture.output(shown <- messages_of(local({
        bar <- nomo_progress_start(50L, "Test: steps", show_now = TRUE)
        counted <- nomo_progress_counting(bar, function() message("From another package."))
        for (i in 1:49) nomo_progress_tick(bar)
        counted()
        nomo_progress_done(bar)
      })))
      expect_identical(nomo_test_rng_state(), before, label = handler)
    })
  }

  skip_on_cran()
  # The console's handler did draw the bar, at once.
  expect_true(is_bar(shown$messages[[1L]]))
  progress_on()
  log <- capture.output(local({
    bar <- nomo_progress_start(50L, "Test: steps")
    for (i in 1:50) nomo_progress_tick(bar)
    nomo_progress_done(bar)
  }))
  expect_identical(logged(log), c(created = "0/50", ended = "50/50"))
})


progress_population <- "A =~ 0.7*a1 + 0.7*a2 + 0.6*a3\nB =~ 0.7*b1 + 0.6*b2 + 0.6*b3\nA ~~ 0.3*B"
progress_simulate <- function(progress, n, seed = NULL) {
  if (progress) progress_on() else progress_off()
  nomo_power_simulate(progress_population, n = n, reps = 2, seed = seed)
}


test_that("a seeded power simulation gives the same result with a bar or without", {
  # About five seconds on a slow machine, most of it lavaan's first fits.
  skip_on_cran()
  withr::with_seed(8302, {
    log <- capture.output(on <- progress_simulate(TRUE, n = 40, seed = 3))
    state_on <- nomo_test_rng_state()
  })
  withr::with_seed(8302, {
    off <- progress_simulate(FALSE, n = 40, seed = 3)
    state_off <- nomo_test_rng_state()
  })
  expect_identical(logged(log), c(created = "0/2", ended = "2/2"))
  expect_identical(on, off)
  expect_identical(state_on, state_off)
})


test_that("an unseeded power simulation leaves the session's stream where it would be", {
  skip_on_cran()
  # Without a seed the replications draw from the session's stream as it
  # stands, so a bar that drew a number would change the samples too.
  withr::with_seed(8303, {
    log <- capture.output(on <- progress_simulate(TRUE, n = c(40, 60)))
    state_on <- nomo_test_rng_state()
  })
  withr::with_seed(8303, {
    off <- progress_simulate(FALSE, n = c(40, 60))
    state_off <- nomo_test_rng_state()
  })
  # One bar counts the replications at every sample size.
  expect_identical(logged(log), c(created = "0/4", ended = "4/4"))
  expect_identical(on, off)
  expect_identical(state_on, state_off)
})


test_that("parallel analysis gives the same result and seed with a bar or without", {
  data <- stats::na.omit(nomo_demo_continuous)
  retain <- function(progress) {
    if (progress) progress_on() else progress_off()
    nomo_factors(data, n_iter = 10, criterion_set = "minimal", seed = 3)
  }

  withr::with_seed(8304, {
    log <- capture.output(on <- retain(TRUE))
    state_on <- nomo_test_rng_state()
  })
  withr::with_seed(8304, {
    off <- retain(FALSE)
    state_off <- nomo_test_rng_state()
  })
  expect_identical(on, off)
  expect_identical(state_on, state_off)

  skip_on_cran()
  expect_identical(logged(log), c(created = "0/10", ended = "10/10"))
})


test_that("the console's own bar leaves polychoric parallel analysis unchanged", {
  # A few seconds: ten polychoric null matrices.
  skip_on_cran()
  data <- nomo_demo_ordinal[1:200, paste0("a", 1:5)]
  retain <- function(progress) {
    if (progress) progress_on("cli") else progress_off()
    messages_of(nomo_factors(data, n_iter = 10, criterion_set = "minimal", seed = 3))
  }
  withr::with_seed(8307, {
    on <- retain(TRUE)
    state_on <- nomo_test_rng_state()
  })
  withr::with_seed(8307, {
    off <- retain(FALSE)
    state_off <- nomo_test_rng_state()
  })
  expect_identical(on$value$correlation_method, "polychoric")
  expect_identical(on$value, off$value)
  expect_identical(state_on, state_off)
  # The note that says the analysis can take minutes comes first (#183), then
  # the bar, before the first polychoric null data set is done. Every other
  # message is the same as without a bar.
  bars <- vapply(on$messages, is_bar, logical(1))
  expect_identical(which(bars)[[1L]], 2L)
  expect_match(conditionMessage(on$messages[[1L]]), "this can take several minutes", fixed = TRUE)
  expect_match(conditionMessage(on$messages[[2L]]), "Parallel analysis: null data sets 0/10",
               fixed = TRUE)
  expect_identical(lapply(on$messages[!bars], conditionMessage),
                   lapply(off$messages, conditionMessage))
})


test_that("a serial bootstrap counts its resamples, and one on workers shows no bar", {
  # It replaces a function of lavaan, which a test run on CRAN does not do.
  skip_on_cran()
  progress_on()
  evidence <- tibble::tibble(
    construct = c("F1", "F2"), block = "overall", metric = "omega", estimate = .8
  )
  type_context <- tibble::tibble(construct = c("F1", "F2"), indicator_type = "continuous")
  fit_info <- list(fit = structure(list(), class = "lavaan"), latent_names = c("F1", "F2"))
  passed <- NULL
  # The stand-in calls FUN as lavaan does: once on the fitted model, then once
  # for each resample, with the arguments that are not lavaan's own.
  testthat::local_mocked_bindings(
    bootstrapLavaan = function(object, R, type, FUN, parallel, ncpus, iseed, ...) {
      passed <<- FUN
      for (i in 0:R) FUN(object, ...)
      matrix(.8, nrow = R, ncol = 2L)
    },
    .package = "lavaan"
  )
  testthat::local_mocked_bindings(nomo_reliability_boot_stat = function(...) c(.8, .8))
  ci <- function(ncpus) {
    nomo_reliability_bootstrap_ci(
      fit_info, evidence, type_context,
      obs.var = TRUE, ordinal_scale = TRUE, include_alpha = FALSE,
      level = .95, R = 12L, seed = 1L, ncpus = ncpus
    )
  }

  # The call on the fitted model is not counted, so the bar counts the 12
  # resamples.
  log <- capture.output(serial <- ci(1L))
  expect_identical(logged(log), c(created = "0/12", ended = "12/12"))
  expect_false(identical(passed, nomo_reliability_boot_stat))
  expect_true(serial$status$available)

  log <- capture.output(workers <- ci(2L))
  expect_identical(log, character())
  expect_identical(passed, nomo_reliability_boot_stat)
  expect_identical(workers$intervals, serial$intervals)
})


test_that("a seeded bootstrap gives the same intervals with a bar or without", {
  skip_on_cran()
  fit <- nomo_cfa("A =~ a1 + a2 + a3 + a4\nB =~ b1 + b2 + b3 + b4", nomo_demo_continuous)
  boot <- function(progress) {
    if (progress) progress_on() else progress_off()
    nomo_reliability(fit, ci = "bootstrap", ci_boot = 20, ci_seed = 3)
  }

  withr::with_seed(8305, {
    log <- capture.output(on <- boot(TRUE))
    state_on <- nomo_test_rng_state()
  })
  withr::with_seed(8305, {
    off <- boot(FALSE)
    state_off <- nomo_test_rng_state()
  })
  # Each of the 20 resamples, and not lavaan's call on the fitted model.
  expect_identical(logged(log), c(created = "0/20", ended = "20/20"))
  expect_identical(on, off)
  expect_identical(state_on, state_off)
})


test_that("a stability run counts its resamples, and one on workers shows no bar (#196)", {
  # It replaces functions of parallel, which a test run on CRAN does not do.
  skip_on_cran()
  items <- c("a1", "a2", "a3", "a4")
  efa <- nomo_efa(nomo_demo_continuous, items = items, factors = 1)
  counts <- nomo_factors(nomo_demo_continuous, items = items, n_iter = 10)
  run <- function(progress, workers = 1) {
    if (progress) progress_on() else progress_off()
    nomo_stability(nomo_demo_continuous, efa, counts, resamples = 12, seed = 3, workers = workers)
  }
  tables <- c("factor_counts", "structure", "items", "loadings", "replications", "decision_log")

  withr::with_seed(8307, {
    log <- capture.output(on <- run(TRUE))
    state_on <- nomo_test_rng_state()
  })
  withr::with_seed(8307, {
    off <- run(FALSE)
    state_off <- nomo_test_rng_state()
  })
  expect_identical(logged(log), c(created = "0/12", ended = "12/12"))
  expect_identical(unclass(on)[tables], unclass(off)[tables])
  expect_identical(state_on, state_off)

  testthat::local_mocked_bindings(
    makePSOCKcluster = function(workers) NULL,
    clusterCall = function(cl, fun, ...) NULL,
    clusterApply = function(cl, x, fun, ...) lapply(x, fun, ...),
    stopCluster = function(cl) NULL,
    .package = "parallel"
  )
  log <- capture.output(workers <- run(TRUE, workers = 2))
  expect_identical(log, character())
  expect_identical(unclass(workers)[tables], unclass(on)[tables])
})


test_that("the sensitivity refits of a single indicator are unchanged by a bar", {
  skip_on_cran()
  dat <- withr::with_seed(8306, {
    f <- stats::rnorm(400)
    data.frame(y = .5 * f + stats::rnorm(400, sd = .8), comp = f + stats::rnorm(400, sd = .5))
  })
  h <- nomo_hypotheses("comp -> y" = positive())
  network <- function(progress, reliability, data = dat, handler = "logger") {
    if (progress) progress_on(handler) else progress_off()
    nomo_network("y ~ comp", data, h, single_indicators = list(comp = reliability))
  }
  log <- capture.output(on <- network(TRUE, .8))
  off <- network(FALSE, .8)
  # The reliability .05 and .10 either side of .80.
  expect_identical(logged(log), c(created = "0/4", ended = "4/4"))
  for (table in c("hypothesis_evidence", "single_indicator_sensitivity", "decision_log")) {
    expect_identical(on[[table]], off[[table]], label = table)
  }
  # At .95 only the two lower reliabilities stay below 1 and are refitted.
  log <- capture.output(network(TRUE, .95))
  expect_identical(logged(log), c(created = "0/2", ended = "2/2"))

  # With a validation sample and a standard error, the validation sample's
  # refits have a bar of their own, named as such.
  s <- nomo_split(dat, validation_prop = .5, seed = 11)
  with_se <- nomo_single_indicator(.8, se = .03)
  on <- messages_of(network(TRUE, with_se, s, handler = "cli"))
  off <- network(FALSE, with_se, s)
  drawn <- vapply(on$messages[vapply(on$messages, is_bar, logical(1))], conditionMessage, "")
  expect_true(any(grepl("Single-indicator sensitivity: refits 0/4", drawn, fixed = TRUE)))
  expect_true(any(grepl("Single-indicator sensitivity: validation refits 0/2", drawn,
                        fixed = TRUE)))
  for (table in c("hypothesis_evidence", "single_indicator_sensitivity", "decision_log")) {
    expect_identical(on$value[[table]], off[[table]], label = table)
  }
  expect_identical(on$value$validation$hypothesis_evidence, off$validation$hypothesis_evidence)
})


test_that("invariance, missing-data, and method-variance runs are unchanged by a bar", {
  skip_on_cran()
  # Fitted lavaan models record how long they took, so the tables are compared.
  invariance <- function(progress) {
    if (progress) progress_on() else progress_off()
    nomo_invariance("visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
                    data = lavaan::HolzingerSwineford1939, group = "school",
                    levels = c("configural", "metric", "scalar"))
  }
  log <- capture.output(on <- invariance(TRUE))
  off <- invariance(FALSE)
  expect_identical(logged(log), c(created = "0/3", ended = "3/3"))
  expect_identical(on$fit_evidence, off$fit_evidence)
  expect_identical(on$decision_log, off$decision_log)

  # The model was fitted listwise, so it is refitted listwise and with FIML.
  missing <- function(progress) {
    if (progress) progress_on() else progress_off()
    model <- "A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3 + b4 + b5"
    nomo_missing(nomo_cfa(model, data = nomo_demo_continuous),
                 data = nomo_demo_continuous, reliability = FALSE)
  }
  log <- capture.output(on <- missing(TRUE))
  off <- missing(FALSE)
  expect_identical(logged(log), c(created = "0/2", ended = "2/2"))
  for (table in c("strategies", "estimates", "fit", "decision_log")) {
    expect_identical(on[[table]], off[[table]], label = table)
  }
  # With nothing missing, only the original strategy is refitted.
  complete <- stats::na.omit(nomo_demo_continuous)
  log <- capture.output(local({
    progress_on()
    nomo_missing(nomo_cfa("A =~ a1 + a2 + a3 + a4 + a5", data = complete),
                 data = complete, reliability = FALSE)
  }))
  expect_identical(logged(log), c(created = "0/1", ended = "1/1"))

  # Seven models with two substantive factors.
  population <- paste(
    "A =~ 0.7*a1 + 0.7*a2 + 0.6*a3 + 0.6*a4",
    "B =~ 0.7*b1 + 0.6*b2 + 0.6*b3 + 0.5*b4",
    "M =~ 0.7*m1 + 0.7*m2 + 0.6*m3",
    paste0("CMV =~ ", paste0("0.3*", c(paste0("a", 1:4), paste0("b", 1:4), paste0("m", 1:3)),
                             collapse = " + ")),
    "A ~~ 0.4*B", "A ~~ 0*M", "B ~~ 0*M", "CMV ~~ 0*A + 0*B + 0*M",
    sep = "\n"
  )
  data <- withr::with_seed(2010, nomo_test_draw(nomo_test_population_cov(population), 600,
                                                exact = TRUE))
  marker <- function(progress) {
    if (progress) progress_on() else progress_off()
    nomo_method_variance("A =~ a1 + a2 + a3 + a4\nB =~ b1 + b2 + b3 + b4", data,
                         marker = c("m1", "m2", "m3"))
  }
  log <- capture.output(on <- marker(TRUE))
  off <- marker(FALSE)
  expect_identical(logged(log), c(created = "0/7", ended = "7/7"))
  for (table in c("models", "comparisons", "decision_log")) {
    expect_identical(on[[table]], off[[table]], label = table)
  }
})


test_that("semTools' note on a higher-order model prints on a cleared line", {
  skip_on_cran()
  # The second-order model of test-nomo-invariance.R. semTools notes at each
  # level that it identifies the model by unit loadings, in a message that
  # would otherwise print over the start of the bar.
  dat <- withr::with_seed(3, {
    n <- 300
    make_group <- function(shift) {
      g <- stats::rnorm(n, shift)
      out <- list()
      for (k in 1:3) {
        f <- .8 * g + stats::rnorm(n, sd = .6)
        for (j in 1:3) out[[paste0("y", k, j)]] <- .8 * f + stats::rnorm(n, sd = .6)
      }
      as.data.frame(out)
    }
    rbind(transform(make_group(0), grp = "a"), transform(make_group(.5), grp = "b"))
  })
  model <- paste(
    "F1 =~ y11 + y12 + y13", "F2 =~ y21 + y22 + y23", "F3 =~ y31 + y32 + y33",
    "G =~ F1 + F2 + F3", sep = "\n"
  )
  higher <- function(progress) {
    if (progress) progress_on("cli") else progress_off()
    withr::local_options(cli.width = 40)
    messages_of(nomo_invariance(model, dat, group = "grp", localize = FALSE,
                                levels = c("configural", "metric", "scalar")))
  }
  on <- higher(TRUE)
  off <- higher(FALSE)

  texts <- vapply(on$messages, conditionMessage, "")
  bars <- vapply(on$messages, is_bar, logical(1))
  notes <- which(grepl("ID.fac set to \"ul\"", texts, fixed = TRUE))
  expect_gt(length(notes), 0L)
  # The bar is drawn first, and each note follows a clearing of its line.
  expect_true(bars[[1L]])
  expect_identical(texts[notes - 1L], rep(clearing(40L), length(notes)))
  # The notes, and every other message from semTools, are what they are
  # without a bar.
  passed <- !bars & texts != clearing(40L)
  expect_identical(texts[passed], vapply(off$messages, conditionMessage, ""))
  expect_identical(on$value$ID.fac, "ul")
  expect_identical(on$value$fit_evidence, off$value$fit_evidence)
  expect_identical(on$value$decision_log, off$value$decision_log)
})


test_that("a bar that cli cannot create is left out (#186)", {
  # It replaces a function of cli, which a test run on CRAN does not do.
  skip_on_cran()
  progress_on()
  testthat::local_mocked_bindings(
    cli_progress_bar = function(...) stop("no bar"),
    .package = "cli"
  )
  expect_null(nomo_progress_start(3L, "Test: steps", show_now = TRUE))
})


test_that("a bar is closed when a user's message handler exits or stops (#186)", {
  progress_on("cli")
  steps <- function() {
    bar <- nomo_progress_start(2L, "Test: steps", show_now = TRUE)
    for (i in 1:2) nomo_progress_tick(bar, force = TRUE)
    nomo_progress_done(bar)
    "returned"
  }
  before <- cli::cli_progress_num()
  expect_identical(tryCatch(steps(), message = function(m) "caught"), "caught")
  expect_identical(cli::cli_progress_num(), before)
  strict <- function() withCallingHandlers(steps(), message = function(m) stop("strict"))
  expect_error(strict(), "strict")
  expect_identical(cli::cli_progress_num(), before)
  # An ordinary run after them closes its own bar, too.
  expect_identical(messages_of(steps())$value, "returned")
  expect_identical(cli::cli_progress_num(), before)
})


test_that("lavaan's note on standardized data prints on a cleared line (#186)", {
  skip_on_cran()
  progress_on("cli")
  withr::local_options(cli.width = 50)
  data <- as.data.frame(scale(lavaan::HolzingerSwineford1939[paste0("x", 1:9)]))
  sent <- messages_of(suppressWarnings(nomo_method_variance(
    "visual =~ x1 + x2 + x3", data = data, marker = c("x7", "x8", "x9")
  )))$messages
  notes <- which(!vapply(sent, is_bar, logical(1)) &
                   !vapply(sent, function(m) startsWith(conditionMessage(m), "\r"), logical(1)))
  skip_if(!length(notes), "This lavaan sends no note on standardized data.")
  cleared <- vapply(sent[notes - 1L], conditionMessage, "")
  expect_identical(unique(cleared), clearing(50L))
})
