# Progress bars for long runs (#186) --------------------------------------------
#
# A few analyses repeat one slow step many times: the null data sets of
# parallel analysis, the replications of a power simulation, the resamples of
# a reliability or HTMT bootstrap, the levels of an invariance sequence, the refits of
# a missing-data comparison, the imputations and fits of multiple imputation,
# the models of the marker technique, and the sensitivity refits of a network
# with single indicators. On real data they
# can run for many minutes, and without a sign of progress a long run cannot
# be told from a stalled one. These helpers draw a cli progress bar over such
# a loop.
#
# A bar is drawn only where it leaves no trace, which needs all of:
#
# * a console that redraws a line in place, as cli::is_dynamic_tty() reports.
#   Elsewhere cli prints each update as a line of its own, which stays: in the
#   output of Rscript written to a file, of R CMD check, and of testthat, which
#   sets cli.dynamic to FALSE, so that a test snapshot would record the bar;
# * knitr not running. In a knitted document, such as a vignette or the
#   nomo_report() render, cli writes each update into the document, even when
#   the console is dynamic;
# * options(nomologR.progress = FALSE) not set. Any value other than TRUE, the
#   default, turns the bars off.
#
# cli then decides the rest. It draws a bar only when a step ends, and only
# once the loop has run for a second or two (the cli.progress_show_after
# option), so a quick loop of many short steps shows nothing. A loop of a few
# long steps, such as the levels of an invariance sequence, would then show
# nothing until its first step ended, a quarter of the run or more, so its bar
# is drawn as the loop starts (`show_now`). cli clears the bar when the loop
# ends (cli.progress_clear). cli sends a bar as a message, so
# suppressMessages() hides it as it hides other messages.
#
# The line shows the count and the time left before the bar itself, as in
# "Measurement invariance: levels 2/4 | ETA: 3m" and then the bar. cli cuts a
# line at the console's width, and in cli's own layout, which ends with the
# percentage and the time left, a narrow console cut those first.
#
# A message that another package prints while a bar is drawn starts at the
# beginning of the bar's line, and the end of the bar would stay beside it.
# A calling handler that sees such a message calls nomo_progress_clear(),
# which clears the line first and lets the message through as it is; cli
# draws the bar again, below the message, at the next step. The handler is
# set around the step that is known to print one (semTools' note on
# higher-order models, in each invariance level; lavaan's note on standardized
# data, in each model of the marker technique) and around each call of a
# function that nomo_progress_counting() counts.
#
# A bar changes nothing that a run computes or returns. cli counts its bars
# itself and draws no random numbers, so .Random.seed is the same with a bar or
# without one; tests/testthat/test-nomo-progress-bars.R checks both. A failure
# in cli must not stop an analysis either, so every call to cli goes through
# nomo_progress_try(), which drops an error. That matters most in the
# bootstrap, where lavaan would record a resample whose tick failed as a failed
# resample.
#
# Helper API
#   nomo_progress_start(total, name, show_now = FALSE, envir = parent.frame())
#       a bar of `total` steps, labeled `name` in sentence case with what is
#       counted after a colon ("Parallel analysis: null data sets"). Returns the
#       bar's id, or NULL when no bar is drawn. `show_now` draws the bar at
#       once, for a loop of a few long steps. The bar is closed when `envir`,
#       the frame of the function that started it, exits, after an error too.
#   nomo_progress_tick(bar, set = NULL, force = FALSE)
#       one more step done, or `set` steps done in all; `force` draws the bar
#       now. Nothing for NULL.
#   nomo_progress_done(bar)
#       closes the bar when the loop ends before the function that started it
#       returns. Nothing for NULL.
#   nomo_progress_clear(bar, condition)
#       clears the bar's line before a message `condition` from another
#       package prints. Nothing for NULL or for cli's own messages.
#   nomo_progress_counting(bar, fun, skip = 0L)
#       `fun`, ticking `bar` each time it is called after the first `skip`
#       calls, for a loop that another package runs and calls back into, such
#       as lavaan::bootstrapLavaan(). `fun` itself when there is no bar.
#
# ?nomologR describes the bars for users, in its Progress bars section
# (R/utils-aaa.R).

nomo_progress_enabled <- function() {
  isTRUE(getOption("nomologR.progress", TRUE)) &&
    !isTRUE(getOption("knitr.in.progress")) &&
    isTRUE(nomo_progress_try(cli::is_dynamic_tty()))
}


nomo_progress_try <- function(expr) {
  tryCatch(expr, error = function(e) NULL)
}


# cli's progress variables are named with cli::, as cli advises for a package,
# so the line reads the same from any function's frame.
nomo_progress_format <- paste(
  "{cli::pb_name}{cli::pb_current}/{cli::pb_total}",
  "| ETA: {cli::pb_eta} {cli::pb_bar}"
)


nomo_progress_start <- function(total, name, show_now = FALSE, envir = parent.frame()) {
  if (total < 1L || !nomo_progress_enabled()) return(NULL)
  # `auto_terminate = FALSE` keeps the bar until the loop says it is done, so a
  # tick after the last step finds it rather than failing. `current = FALSE`
  # leaves any bar the caller's own code has open in that frame alone.
  bar <- nomo_progress_try(cli::cli_progress_bar(
    name = name,
    total = total,
    format = nomo_progress_format,
    auto_terminate = FALSE,
    current = FALSE,
    .auto_close = FALSE,
    .envir = envir
  ))
  if (is.null(bar)) return(NULL)
  # cli's own closing sends the clearing of the line as a message. A user's
  # handler that exits on a message, or stops, would interrupt it, and cli
  # would draw the bar again after every later message of the session.
  withr::defer(nomo_progress_abandon(bar), envir = envir)
  if (isTRUE(show_now)) nomo_progress_tick(bar, set = 0L, force = TRUE)
  bar
}


nomo_progress_tick <- function(bar, set = NULL, force = FALSE) {
  if (is.null(bar)) return(invisible(NULL))
  nomo_progress_try(cli::cli_progress_update(set = set, id = bar, force = force))
  invisible(NULL)
}


# Closes a bar its loop did not close, as after an error. No message is sent,
# so no handler can interrupt it: the line is cleared with cat().
nomo_progress_abandon <- function(bar) {
  open <- nomo_progress_try(cli::cli_progress_num())
  suppressMessages(nomo_progress_done(bar))
  closed <- isTRUE(nomo_progress_try(cli::cli_progress_num() < open))
  if (closed) cat(nomo_progress_blank(), file = stderr())
  invisible(NULL)
}


nomo_progress_done <- function(bar) {
  if (is.null(bar)) return(invisible(NULL))
  nomo_progress_try(cli::cli_progress_done(id = bar))
  invisible(NULL)
}


# The clearing is sent as a message, as cli sends the bar, so that
# suppressMessages(), which hides the bar, hides it too. It is as wide as the
# console, the widest line cli draws.
nomo_progress_clear <- function(bar, condition) {
  if (is.null(bar) || inherits(condition, "cliMessage")) return(invisible(NULL))
  nomo_progress_try(message(nomo_progress_blank(), appendLF = FALSE))
  invisible(NULL)
}

nomo_progress_blank <- function() {
  paste0("\r", strrep(" ", cli::console_width()), "\r")
}


nomo_progress_counting <- function(bar, fun, skip = 0L) {
  if (is.null(bar)) return(fun)
  force(fun)
  calls <- 0L
  function(...) {
    calls <<- calls + 1L
    if (calls > skip) on.exit(nomo_progress_tick(bar))
    withCallingHandlers(
      fun(...),
      message = function(m) nomo_progress_clear(bar, m)
    )
  }
}
