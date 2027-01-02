# Console presentation helpers (#89, #144) -------------------------------------
#
# Every print() and summary() method writes through these helpers so that the
# console output follows one set of rules, the output style nomologR shares
# with contentvalidR (#144):
#
# * a header names the object's class and what it is, on one line;
# * prose is wrapped to min(console width, 80) - 1, and a statistical clause
#   ("p < .001", "N = 473", "[.12, .34]", "F(2, 14)") is never broken across
#   lines; tables may use the full console width;
# * R code is ASCII; output is ASCII except proper names, which the code writes
#   with \u escapes, such as Muth\u00e9n;
# * tables are aligned text with curated columns and no type row; a column that
#   is empty everywhere is dropped, and a table too wide for the console first
#   tightens its column gaps, then drops trailing columns (never the stub or a
#   status column) and names them with the call that shows them;
# * numbers have one precision and one leading-zero rule per quantity, are
#   rounded half away from zero for display only, never print a negative zero,
#   and p values follow APA style; a missing value is shown as "--";
# * a flagged unit's explanation is printed in full as a wrapped bullet, never
#   cut off inside a table cell;
# * status words are shown in one vocabulary: blank (no flag), "review",
#   "concern", "not computed"; sentence case in cells and at line starts,
#   lowercase in running prose.
#
# The helpers change only what is printed. Returned objects, nomo_table() types,
# and decision-log values are untouched, as the stability policy requires.
#
# Helper API (for every print() and summary() method) ---------------------------
#
# Layout
#   nomo_present_header(class, title, summary = FALSE, source = NULL)
#       "<class> Title" or "<class summary> Title", wrapped only when the
#       console is narrower than the line. `source` adds a second line directly
#       beneath, a narrative citation as a sentence ("Anderson and Gerbing
#       (1991)."); "&" is written "and".
#   nomo_present_section(title)       a blank line, then the title (sentence
#                                     case, no colon); content is indented 2.
#   nomo_present_text(..., indent = 0L, exdent = indent)   wrapped prose.
#   nomo_present_facts(parts, indent = 0L)   "Label: value | Label: value",
#                                     broken only between parts; a label keeps
#                                     its value; `indent` for facts in a section.
#   nomo_present_bullets(items, indent = 2L)   "  - item", hanging indent.
#   nomo_present_notes(notes)         bullets from a data frame with `severity`
#                                     and `note`: "  - Review: Note."
#   nomo_present_flagged(log, recommendation = FALSE, unit, status, text)
#       the "Flagged" section: one bullet per unit, "  - b5 (Review): Sentence.",
#       concern before review, units sharing a status and an explanation
#       grouped ("  - B2, C2 (Review): ..."), a later unit's leading "The"
#       lowercased ("The Agency EFA, the Persistence EFA"). Reads a decision
#       log (`object`, `severity`, `observation`, and `recommendation` when
#       asked), or the `unit`, `status`, and `text` vectors given;
#       `recommendation` may also be the recommendations to follow `text`.
#       An observation is ended with a full stop before its recommendation.
#   nomo_present_then_recommend(observation, recommendation)
#       an observation ended with a full stop, then its recommendation.
#   nomo_present_table(x, columns, formats = list(), more = NULL, indent = 2L,
#                      keep = nomo_present_keep, keep_empty = character(),
#                      keep_if_room = character())
#       an aligned table, under the narrow-console rule shared with
#       contentvalidR (#198; contentvalidR#111). `columns` maps display labels
#       to columns of `x`, `formats` maps a column to a function returning
#       text. Text is left-aligned and numbers right-aligned; intervals
#       ("[.12, .34]"), counts ("18/20"), percentages and "< .001" count as
#       numbers. Columns are indented 2 and separated by 2 spaces, tightened to
#       1 before any column is dropped for width. Columns whose label is in
#       `keep` and the first (stub) column are never dropped; `keep` holds
#       what a reader needs to check the decision: the decision or status and
#       what it is read from (its test, with the statistic and df beside a p,
#       or its count and the criterion), and in a table that makes no decision,
#       the statistic it reports. The others go from the right, and the line
#       "Not shown for width: X, Y. See <more> for every column." names them,
#       where `more` is a call that shows every column, such as
#       nomo_table(x, "fit"); a column that shares its label is named after
#       the column it follows ("95% CI for ICC(C,1)"). Every call passes
#       `more`, even for a table too narrow to lose a column; a test reads the
#       sources to check it. Still too wide with nothing left to drop, the
#       stub's names are shortened in the middle to no fewer than 12 columns,
#       keeping their start and end, when the table then fits and no two
#       different names come to look alike (a name that already repeats may
#       still repeat), and a line says so; otherwise they print in full. Missing
#       cells are "--"; a column that is "--" everywhere is dropped unless its
#       label is in `keep_empty`. A label in `keep_if_room` is kept like one in
#       `keep` when the kept columns fit with it, and is otherwise dropped in
#       its turn. After a drop the gaps widen back to 2 spaces when they fit.
#       Returns the labels dropped for width, invisibly, so a caller can leave
#       out notes on columns not shown.
#   nomo_present_key(entries, title = "What these columns mean")
#       a key section; `entries` is a named vector, c(SE = "Standard error."),
#       printed "  SE -- Standard error." with a 6-space hanging indent.
#   nomo_present_pointer(call, what, blank = TRUE)
#       the closing pointer line: "See summary(x) for the flagged items and
#       nomo_table(x, "fit") for every index." Calls are never broken.
#   nomo_present_wrap(text, width = nomo_present_prose_width(), ...)
#       strwrap() with every statistical clause kept whole (nomo_present_bind()),
#       for a layout the helpers above do not cover; `...` goes to strwrap().
#
# Numbers (display only; stored values are untouched)
#   nomo_round_half_up(x, digits)     the rounding agreed with contentvalidR:
#                                     half away from zero, so .625 is .63.
#   nomo_present_round(x, digits)     the same, then the negative-zero guard.
#   nomo_present_stat(x, kind, digits = NULL, reference = NULL, signed = FALSE,
#                     given = FALSE)
#       THE entry point for a statistic: the kind's precision and leading-zero
#       rule (table below). `digits` overrides the precision, and the digits
#       a print() call was given override both, except for a count (see
#       "`digits` in print()" below). `reference` gives a value just off a
#       printed reference (a review reference or criterion) the extra
#       decimals it needs to differ from it (guide point 9): a communality of
#       .398 beside a reference of .40 prints .398. A value equal to its
#       reference prints with the reference's decimals.
#       `signed = TRUE` prints a change with its sign, unsigned when it rounds
#       to zero. `given = TRUE` marks a reference or a value the researcher
#       gave, such as a requested proportion: print()'s digits can add
#       decimals to it but never take them away.
#   nomo_present_number(x, digits = 3L, bounded = FALSE)   fixed decimals;
#                                     `bounded = TRUE` drops the leading zero.
#   nomo_present_signed(x, digits = 3L, bounded = FALSE)   "+0.022", "-0.400",
#                                     and "0.000" (never "+0.000" or "-0.000").
#   nomo_present_p(p)                 ".043", "< .001", "> .999".
#   nomo_present_p_clause(p)          "p = .043", "p < .001", "p > .999"; "" when
#                                     missing.
#   nomo_present_ci(lower, upper, digits = 3L, bounded = FALSE, kind = NULL)
#                                     "[LL, UL]"; "--" when either bound is
#                                     missing, never half an interval.
#   nomo_present_ci_label(level = 0.95)   "95% CI", the level from the object;
#                                     each of several levels keeps its own
#                                     digits, at most two decimals ("95% CI",
#                                     "97.5% CI", "96.67% CI").
#   nomo_present_chisq(stat, df, p, n = NULL, delta = FALSE)
#       "chi-square(34) = 75.83, p < .001"; with `n` (a contingency table)
#       "chi-square(1, N = 40) = 10.00, p = .002"; with `delta = TRUE`
#       "Delta chi-square(6) = 12.34, p = .015".
#   nomo_present_percent(x, base = NULL)   a proportion as a percentage: whole
#                                     numbers when every base is under 100, one
#                                     decimal otherwise or when no base is given.
#
# Words
#   nomo_present_status(x)            stored status words for a cell or a line
#                                     start: KEEP, none, info, ok -> "" (no
#                                     flag); REVIEW, review -> "Review"; STRONG
#                                     REVIEW, concern -> "Concern"; unavailable
#                                     -> "Not computed". Stored values never
#                                     change.
#   nomo_present_flag(x)              the same in lowercase, for running prose.
#   nomo_present_flag_counts(x)       "2 concern, 1 review" or "none".
#   nomo_present_count(n, singular, plural), nomo_present_noun(...)   "2 factors".
#   nomo_present_or(x, word = "or")   "a, b, or c".
#   nomo_present_origin(x, cell = FALSE)   "a priori", "post hoc" (no hyphen);
#                                     sentence case in a cell.
#   nomo_present_ordinal(n)           "1st", "2nd", "93rd", "11th"; "--" when
#                                     missing.
#
# Digits
#   nomo_present_local_digits(digits)   first in every print() method: sets the
#                                     digits it was given until it returns.
#   nomo_present_digits()             those digits, or NULL.
#   nomo_present_digits_unused(digits, why)   for a print() with no statistic:
#                                     a message that `digits` changes nothing.
#
# Widths and markers
#   nomo_present_width()              the console width, as it is, for tables.
#   nomo_present_prose_width()        min(nomo_present_width(), 80) - 1, the
#                                     width prose is wrapped to.
#   nomo_present_missing              "--", the missing marker. APA tables keep
#                                     their em dash (nomo_apa_dash).
#
# Plots use the status shapes and colors in R/nomo_plot_helpers.R.
#
# Kinds for nomo_present_stat() -------------------------------------------------
#
# One precision and one leading-zero rule per quantity (guide points 8 and 9;
# APA 7, Section 6.36). A statistic that cannot exceed 1 in absolute value is
# "bounded" and printed without a leading zero; one that can keeps it.
#
#   kind         digits     leading zero  quantities
#   p            3          no            p values: "< .001", ".043", "> .999"
#   fit_bounded  2          no            CFI; 3 digits for a change
#   fit          2          kept          TLI (can exceed 1), RMSEA, SRMR, RMSR;
#                                         3 digits for a change
#   r            2          no            correlations, kappa
#   reliability  2          no            omega, alpha, ICC, AVE, determinacy, H
#   loading      2          kept          standardized loadings (a Heywood value
#                                         exceeds 1)
#   htmt         2          kept          HTMT, HTMT2 (can exceed 1)
#   proportion   2          no            proportions and shares
#   power        2          no            power and coverage
#   level        as given,  no            a significance level: .05, .10, .025;
#                at least 2               a power target and the references of
#                                         a power analysis: .80, .91
#   stat         2          kept          chi-square, t, F, z, and differences
#   estimate     2          kept          unstandardized estimates, means, SDs,
#                                         SEs
#   ic           2          kept          AIC, BIC
#   df           0 or 2     kept          degrees of freedom: "34", or "33.47"
#                                         when fractional
#   count        0          kept          counts: N, n, k
#
# A change (signed = TRUE) follows its quantity's leading-zero rule, and a
# change in fit has three decimals: a CFI change prints "+.002", an RMSEA
# change "-0.004". A fit reference, or a fit value the researcher gave, prints
# with the decimals it was written with, from two to four.
#
# `digits` in print() (#145) ----------------------------------------------------
#
# Every print() method takes `digits` and starts with
# nomo_present_local_digits(digits). NULL, the default, prints each kind with
# its digits in the table above, and a call's own `digits`, such as the three
# decimals of residual correlations. A number replaces both for the rest of
# that print() call, in nomo_present_stat(), nomo_present_ci() with a kind, and
# a table column without a format. p values, df, significance levels and
# power targets, counts, and percentages keep their own format; a reference or
# a value the researcher gave (`given = TRUE`) gets more decimals but never
# fewer; a value beside its reference still gets the decimals that tell them
# apart; and text kept from the analysis, such as a decision log's
# observation, keeps the decimals it was written with.
# A print() with no statistic to round, such as a model's syntax, says so with
# nomo_present_digits_unused(). ?printing documents this for users.

nomo_present_missing <- "--"

# A no-break space binds the parts of a statistical clause before strwrap(),
# which does not break at it, and is turned back into a space afterwards.
nomo_present_nbsp <- "\u00a0"

# Status and decisive-test columns, by display label, that a table never drops
# for width (guide point 5), with the statistic and df a p is read from. Matched
# in any case. A call adds what its own decision is read from, or, in a table
# that makes no decision, the statistic it reports (#198).
nomo_present_keep <- c("Flag", "Status", "Concordance", "Replication", "Meets",
                       "p", "LRT p", "Method p",
                       # A p is never shown without its test (#198).
                       "Chi-square", "Delta chi-square", "Score chi-square", "df")

nomo_present_kinds <- list(
  p = list(digits = 3L, bounded = TRUE),
  # A change in fit, printed with its sign, keeps three decimals: -.008 and
  # -.012 would both read "-.01", on either side of a reference of .01.
  fit_bounded = list(digits = 2L, bounded = TRUE, change = 3L),
  fit = list(digits = 2L, bounded = FALSE, change = 3L),
  r = list(digits = 2L, bounded = TRUE),
  reliability = list(digits = 2L, bounded = TRUE),
  loading = list(digits = 2L, bounded = FALSE),
  htmt = list(digits = 2L, bounded = FALSE),
  proportion = list(digits = 2L, bounded = TRUE),
  power = list(digits = 2L, bounded = TRUE),
  level = list(digits = 2L, bounded = TRUE),
  stat = list(digits = 2L, bounded = FALSE),
  estimate = list(digits = 2L, bounded = FALSE),
  ic = list(digits = 2L, bounded = FALSE),
  df = list(digits = 0L, bounded = FALSE),
  count = list(digits = 0L, bounded = FALSE)
)


# Digits ------------------------------------------------------------------------

# The `digits` a print() call was given, for the formatters to read while it
# runs. NULL outside print() and when none was given.
nomo_present_state <- new.env(parent = emptyenv())

nomo_present_digits <- function() {
  nomo_present_state$digits
}

nomo_present_check_digits <- function(digits) {
  if (!nomo_is_whole_number(digits) || digits < 0 || digits > 10) {
    stop("`digits` must be NULL or one whole number from 0 to 10.", call. = FALSE)
  }
  as.integer(digits)
}

# Sets `digits` until the print() method that calls this returns, however it
# returns. NULL leaves the setting as it is.
nomo_present_local_digits <- function(digits, frame = parent.frame()) {
  if (is.null(digits)) return(invisible(NULL))
  digits <- nomo_present_check_digits(digits)
  old <- nomo_present_state$digits
  nomo_present_state$digits <- digits
  withr::defer(nomo_present_state$digits <- old, envir = frame)
  invisible(NULL)
}

# For a print() method that shows no statistic to round: `digits` is checked,
# and a value given is said to change nothing rather than being ignored
# without a word.
nomo_present_digits_unused <- function(digits, why) {
  if (is.null(digits)) return(invisible(NULL))
  nomo_present_check_digits(digits)
  message("`digits` changes nothing here: ", why)
  invisible(NULL)
}


#' Print a result or its summary
#'
#' Every result prints with `print()`, and so does its `summary()`. `print()`
#' shows a result's main evidence and any flags and ends with a pointer to
#' where to look next; `summary()` shows the full evidence, with the reason
#' for every flag. Printing changes nothing in the object.
#'
#' **Decimals.** Each statistic prints with the decimals of its kind: three
#' for a *p* value, and two for most others, such as a correlation, a
#' reliability, a loading, or a fit index such as CFI or RMSEA. A few
#' quantities have three because values often agree to two, such as a change
#' in a fit index, a cutoff from [nomo_fit_cutoffs()], or a residual
#' correlation. A number given as `digits` replaces these decimals
#' for every statistic shown, interval bounds included. It leaves alone:
#'
#' * *p* values, degrees of freedom, significance levels, power targets,
#'   counts, and percentages, which keep their own format;
#' * references and values you gave, such as a review reference, a requested
#'   validation proportion, a reliability given to [nomo_single_indicator()],
#'   or a bound of a predicted region. `digits` can give them more decimals
#'   but never fewer, so a reference of .95 never prints as "1.0";
#' * the decimals of a value beside its reference. A value that differs from
#'   the reference but would print as it takes extra decimals, so a flag never
#'   reads ".40 is below .40"; a value equal to it prints as the reference
#'   does;
#' * text written when the analysis ran, such as a flag's explanation from the
#'   decision log, which keeps the decimals it was written with.
#'
#' Rounding is for display only, half away from zero. Returned values are not
#' rounded.
#'
#' Some printouts show no statistic for `digits` to change: a `nomo_model` and
#' a `nomo_partial` print syntax, `print()` of a `nomo_screen` shows counts,
#' the summary of a `nomo_run` shows what its stages recorded, and the cells of
#' a `nomo_apa_table` are formatted by APA rules when the table is built. Given
#' `digits`, these say so in a message and print as usual.
#'
#' The results of [nomo_screen()] and [nomo_factors()] also have print pages
#' of their own: [print.nomo_screen()], [print.summary_nomo_screen()],
#' [print.nomo_factors()], and [print.summary_nomo_factors()].
#'
#' @param x A result, or the summary of one.
#' @param digits `NULL` (default) for the decimals of each kind of statistic,
#'   or one whole number from 0 to 10 for the decimals of every statistic
#'   shown. See **Decimals**.
#' @param ... Unused.
#'
#' @return `x`, invisibly.
#'
#' @examples
#' model <- '
#'   visual  =~ x1 + x2 + x3
#'   textual =~ x4 + x5 + x6
#'   speed   =~ x7 + x8 + x9
#' '
#' cfa <- nomo_cfa(model, data = lavaan::HolzingerSwineford1939)
#' cfa
#' print(cfa, digits = 3)
#' print(summary(cfa), digits = 3)
#' @name printing
#' @order 1
NULL


# Widths ------------------------------------------------------------------------

# options() only accepts a width from 10 to 10000, so it is always usable.
# There is no floor: below 40 columns, a table laid out for 40 would wrap
# every long row and lose its alignment, while one laid out for the console
# drops columns and stays aligned (the rule shared with contentvalidR, #198).
nomo_present_width <- function() {
  as.integer(getOption("width", 80L))
}

# Prose is capped at 80 columns, less one, however wide the console (guide
# point 24). strwrap() keeps each line shorter than the width it is given.
nomo_present_prose_width <- function() {
  min(nomo_present_width(), 80L) - 1L
}


# Line binding ------------------------------------------------------------------

# Joins the parts of a clause that must stay on one line with no-break spaces:
# a name, its relation, and the next word ("p < .001", "N = 473", "alpha =
# .05", "CI = confidence"); a closing parenthesis and its value ("F(2, 14) =
# 3.21", "chi-square(34) = 75.83"); an interval ("[.12, .34]") and its label
# ("95% CI [.12, .34]"); the degrees of freedom of a test ("F(2, 14)",
# "chi-square(1, N = 40)") and "Delta" to the test it names ("Delta
# chi-square(6)"); a page citation ("p. 260", "pp. 6-47"); and a call written
# in prose, such as nomo_table(x, "criteria"). A name may hold underscores and
# dots ("ord.scale = TRUE"). As contentvalidR does.
nomo_present_bind <- function(x) {
  nb <- nomo_present_nbsp
  rel <- "([<>]=?|!?=)"
  # A name that itself follows a relation is left free, so a chain such as
  # "a > b > c" binds only its first clause and can still be wrapped. A name
  # just inside a parenthesis, such as "(p = .043)" or a named argument, binds
  # only a value that does not open another call, so a line of code such as
  # "decisions = list(cfa_model = list(value = ...))" never becomes one run.
  name <- "([A-Za-z][A-Za-z0-9_.-]*)"
  x <- gsub(paste0("(?<![<>=] )(?<![A-Za-z0-9_.(])", name, " ", rel, " "),
            paste0("\\1", nb, "\\2", nb), x, perl = TRUE)
  x <- gsub(paste0("(?<=\\()", name, " ", rel, " (?=[^\\s(]*(\\s|$))"),
            paste0("\\1", nb, "\\2", nb), x, perl = TRUE)
  x <- gsub(paste0("\\) ", rel, " "), paste0(")", nb, "\\1", nb), x, perl = TRUE)
  x <- gsub("\\[([^]\\[]*), ([^]\\[]*)\\]", paste0("[\\1,", nb, "\\2]"), x,
            perl = TRUE)
  x <- gsub("\\(([0-9.]+), ", paste0("(\\1,", nb), x, perl = TRUE)
  x <- gsub("([0-9.]+%) CI\\b", paste0("\\1", nb, "CI"), x, perl = TRUE)
  x <- gsub("\\bCI \\[", paste0("CI", nb, "["), x, perl = TRUE)
  x <- gsub("\\bDelta chi-square", paste0("Delta", nb, "chi-square"), x, perl = TRUE)
  x <- gsub("\\b(pp?\\.) (?=[0-9])", paste0("\\1", nb), x, perl = TRUE)
  # A short call's arguments stay with it: nomo_table(x, "criteria"). A call
  # with named arguments or one longer than 30 characters is left free, so a
  # narrow console can still wrap it.
  calls <- gregexpr("(?<![A-Za-z0-9_.])[A-Za-z.][A-Za-z0-9_.]*\\([^()=]*\\)", x, perl = TRUE)
  regmatches(x, calls) <- lapply(regmatches(x, calls), function(call) {
    short <- nchar(call, type = "width") <= 30L
    call[short] <- gsub(" ", nb, call[short], fixed = TRUE)
    call
  })
  x
}

# Wrapped lines with every clause kept whole; the no-break spaces are spaces
# again in what is printed.
nomo_present_wrap <- function(text, width = nomo_present_prose_width(), ...) {
  lines <- strwrap(nomo_present_bind(text), width = width, ...)
  gsub(nomo_present_nbsp, " ", lines, fixed = TRUE)
}

# Nothing to print prints nothing: paste0() would turn no lines into one empty
# line, as when every note under a table was for a column it dropped (#145).
nomo_present_cat <- function(lines) {
  cat(paste0(lines, rep("\n", length(lines))), sep = "")
}


# Layout ------------------------------------------------------------------------

nomo_present_header <- function(class, title, summary = FALSE, source = NULL) {
  tag <- sprintf("<%s%s>", class, if (isTRUE(summary)) " summary" else "")
  tag <- gsub(" ", nomo_present_nbsp, tag, fixed = TRUE)
  nomo_present_cat(nomo_present_wrap(paste(tag, title)))
  if (length(source) && !is.na(source[[1L]]) && nzchar(source[[1L]])) {
    source <- gsub(" & ", " and ", source[[1L]], fixed = TRUE)
    if (!grepl("[.!?]$", source)) source <- paste0(source, ".")
    nomo_present_cat(nomo_present_wrap(source))
  }
  invisible(NULL)
}


nomo_present_section <- function(title) {
  cat("\n")
  nomo_present_cat(nomo_present_wrap(title))
}


# One or more paragraphs, each wrapped to the prose width.
nomo_present_text <- function(..., indent = 0L, exdent = indent) {
  text <- paste0(...)
  nomo_present_cat(nomo_present_wrap(text, indent = indent, exdent = exdent))
}


# A line of "label: value" parts joined by " | ", broken between parts when it
# would run past the prose width. A label keeps its value on its line.
# `indent` sets facts inside a section, such as the fit indices under a model.
nomo_present_facts <- function(parts, indent = 0L) {
  parts <- parts[!is.na(parts) & nzchar(parts)]
  if (!length(parts)) return(invisible(NULL))
  width <- nomo_present_prose_width()
  parts <- sub(": ", paste0(":", nomo_present_nbsp), parts, fixed = TRUE)
  # A single part longer than the line, such as a long stage sequence, is
  # wrapped with a hanging indent.
  emit <- function(line) {
    nomo_present_cat(nomo_present_wrap(line, width, indent = indent, exdent = indent + 2L))
  }
  line <- parts[[1L]]
  for (part in parts[-1L]) {
    candidate <- paste(line, part, sep = " | ")
    # strwrap() breaks a line that is not shorter than its width.
    if (indent + nchar(candidate, type = "width") >= width) {
      emit(line)
      line <- part
    } else {
      line <- candidate
    }
  }
  emit(line)
}


# Bullets with a hanging indent, so a long explanation stays readable.
nomo_present_bullets <- function(items, indent = 2L) {
  items <- items[!is.na(items) & nzchar(items)]
  pad <- strrep(" ", indent)
  for (item in items) {
    nomo_present_cat(nomo_present_wrap(item, initial = paste0(pad, "- "),
                                       prefix = paste0(pad, "  ")))
  }
}


# Notes with a severity: a review or concern note is prefixed with its status,
# and an informational note is printed as it is.
nomo_present_notes <- function(notes) {
  if (!is.data.frame(notes) || !nrow(notes)) return(invisible(NULL))
  status <- nomo_present_status(notes$severity)
  nomo_present_bullets(ifelse(nzchar(status), paste0(status, ": ", notes$note), notes$note))
}


# The "Flagged" section (guide point 22): one bullet per unit, "- b5 (Review):
# A complete sentence.", concern before review, and units that share a status
# and an explanation grouped on one bullet ("- B2, C2 (Review): ..."). From a
# decision log, the unit is its `object` and the explanation its observation,
# followed by its recommendation when `recommendation = TRUE`, as a summary
# gives it; `recommendation` may instead be the recommendations themselves, to
# follow `text`. An observation is ended with a full stop before its
# recommendation. In a group, a later unit that starts with "The" starts
# lowercase ("The Agency EFA, the Persistence EFA"); "A" is left alone, since
# it is as likely a construct's name as an article. Nothing is printed when
# nothing is flagged.
nomo_present_flagged <- function(log = NULL, recommendation = FALSE,
                                 unit = log[["object"]], status = log[["severity"]],
                                 text = NULL) {
  if (is.null(text) && !is.null(log)) text <- log[["observation"]]
  if (isTRUE(recommendation) && !is.null(log)) recommendation <- log[["recommendation"]]
  if (is.character(recommendation)) text <- nomo_present_then_recommend(text, recommendation)
  shown <- nomo_present_status(status)
  n <- length(shown)
  unit <- if (is.null(unit)) rep("", n) else as.character(unit)
  text <- if (is.null(text)) rep("", n) else trimws(as.character(text))
  unit[is.na(unit)] <- ""
  text[is.na(text)] <- ""
  flagged <- shown %in% c("Concern", "Review")
  if (!any(flagged)) return(invisible(NULL))
  shown <- shown[flagged]
  unit <- unit[flagged]
  text <- text[flagged]
  text <- ifelse(nzchar(text) & !grepl("[.!?]$", text), paste0(text, "."), text)

  key <- paste(shown, text, sep = "\r")
  keys <- unique(key[order(match(shown, c("Concern", "Review")))])
  bullets <- vapply(keys, function(k) {
    same <- key == k
    units <- unique(unit[same & nzchar(unit)])
    units[-1L] <- sub("^The ", "the ", units[-1L])
    label <- if (length(units)) {
      paste0(paste(units, collapse = ", "), nomo_present_nbsp, "(", shown[same][[1L]], ")")
    } else {
      shown[same][[1L]]
    }
    if (nzchar(text[same][[1L]])) paste0(label, ": ", text[same][[1L]]) else label
  }, character(1), USE.NAMES = FALSE)
  nomo_present_section("Flagged")
  nomo_present_bullets(bullets)
}


# An observation followed by its recommendation, as a summary's "Flagged"
# section gives them. The observation is ended with a full stop first, since a
# lavaan message kept as an observation has none; a missing or empty
# recommendation adds nothing.
nomo_present_then_recommend <- function(observation, recommendation) {
  observation <- trimws(as.character(observation))
  observation[is.na(observation)] <- ""
  recommendation <- trimws(as.character(recommendation))
  recommendation[is.na(recommendation)] <- ""
  ended <- !nzchar(observation) | !nzchar(recommendation) | grepl("[.!?]$", observation)
  trimws(paste(ifelse(ended, observation, paste0(observation, ".")), recommendation))
}


# A key to the abbreviations a table shows (guide point 23): a section, then one
# entry per abbreviation, "  SE -- Standard error.", with a 6-space hanging
# indent.
nomo_present_key <- function(entries, title = "What these columns mean") {
  entries <- entries[!is.na(entries) & nzchar(entries)]
  if (!length(entries)) return(invisible(NULL))
  nomo_present_section(title)
  text <- trimws(entries)
  text <- ifelse(grepl("[.!?]$", text), text, paste0(text, "."))
  nb <- nomo_present_nbsp
  for (i in seq_along(text)) {
    nomo_present_cat(nomo_present_wrap(
      paste0(names(entries)[[i]], nb, "--", nb, text[[i]]), indent = 2L, exdent = 6L
    ))
  }
}


# The closing pointer (guide point 6): "See <call using x> for <what>.", one
# sentence for any number of calls, after a blank line unless `blank = FALSE`.
nomo_present_pointer <- function(call, what, blank = TRUE) {
  if (!length(call)) return(invisible(NULL))
  call <- gsub(" ", nomo_present_nbsp, call, fixed = TRUE)
  if (isTRUE(blank)) cat("\n")
  nomo_present_text("See ", nomo_present_or(paste(call, "for", what), "and"), ".")
}


# A proportion as a percentage (guide point 14): whole numbers when every base
# is under 100, and one decimal otherwise, so that 499 of 500 reads as 99.8%
# rather than rounding to 100%. Without a base, one decimal. Rounded half up;
# "--" when it is not available.
nomo_present_percent <- function(x, base = NULL) {
  x <- suppressWarnings(as.numeric(x))
  base <- suppressWarnings(as.numeric(base))
  digits <- if (length(base) && all(is.finite(base) & base < 100)) 0L else 1L
  out <- paste0(formatC(nomo_present_round(100 * x, digits), format = "f",
                        digits = digits), "%")
  out[!is.finite(x)] <- nomo_present_missing
  out
}


# A noun in the number its count takes, and the count with it: "1 factor",
# "2 factors", rather than "2 factor(s)".
nomo_present_noun <- function(n, singular, plural = paste0(singular, "s")) {
  ifelse(n == 1, singular, plural)
}

nomo_present_count <- function(n, singular, plural = paste0(singular, "s")) {
  paste(n, nomo_present_noun(n, singular, plural))
}


# Alternatives joined as prose: "a", "a or b", "a, b, or c"; with
# `word = "and"`, a list: "a and b", "a, b, and c".
nomo_present_or <- function(x, word = "or") {
  n <- length(x)
  if (n < 3L) return(paste(x, collapse = paste0(" ", word, " ")))
  paste0(paste(x[-n], collapse = ", "), ", ", word, " ", x[[n]])
}


# A stored origin in words: "a priori" and "post hoc" take no hyphen (guide
# point 25), and a cell starts with a capital.
nomo_present_origin <- function(x, cell = FALSE) {
  out <- gsub("[_-]", " ", tolower(as.character(x)))
  if (isTRUE(cell)) out <- paste0(toupper(substr(out, 1L, 1L)), substring(out, 2L))
  out[is.na(x)] <- nomo_present_missing
  out
}


# An ordinal: "1st", "2nd", "3rd", "11th", "93rd"; the missing marker, not
# "NANA", when there is no number.
nomo_present_ordinal <- function(n) {
  n <- as.integer(round(n))
  last <- n %% 10L
  teen <- n %% 100L %in% 11:13
  suffix <- ifelse(teen, "th", ifelse(last == 1L, "st", ifelse(last == 2L, "nd",
                   ifelse(last == 3L, "rd", "th"))))
  out <- paste0(n, suffix)
  out[is.na(n)] <- nomo_present_missing
  out
}


# Numbers -----------------------------------------------------------------------

# Rounding for display, half away from zero, as agreed with contentvalidR
# (#144): .625 prints .63, where formatC() rounds half to even and prints .62.
# The 1e-9 absorbs the binary error that leaves .625 a hair below its tie.
nomo_round_half_up <- function(x, digits) {
  s <- 10^digits
  sign(x) * floor(abs(x) * s + 0.5 + 1e-9) / s
}

# The negative-zero guard: a value that rounds to zero is zero, so it is never
# printed "-0.00".
nomo_present_round <- function(x, digits) {
  x <- nomo_round_half_up(x, digits)
  x[is.finite(x) & x == 0] <- 0
  x
}


nomo_present_number <- function(x, digits = 3L, bounded = FALSE) {
  x <- suppressWarnings(as.numeric(x))
  out <- formatC(nomo_present_round(x, digits), format = "f", digits = digits)
  if (isTRUE(bounded)) out <- sub("^(-?)0\\.", "\\1.", out)
  out[!is.finite(x)] <- nomo_present_missing
  out
}


# A change with its sign. A value that rounds to zero carries none: "+0.000"
# and "-0.000" would show a direction the data do not (guide point 15).
nomo_present_signed <- function(x, digits = 3L, bounded = FALSE) {
  x <- nomo_present_round(suppressWarnings(as.numeric(x)), digits)
  out <- nomo_present_number(x, digits, bounded)
  up <- is.finite(x) & x > 0
  out[up] <- paste0("+", out[up])
  out
}


# APA style: three decimals without the leading zero, "< .001" below that, and
# "> .999" where three decimals would print 1.000.
nomo_present_p <- function(p) {
  p <- suppressWarnings(as.numeric(p))
  out <- nomo_present_number(p, 3L, bounded = TRUE)
  out[is.finite(p) & out == "1.000"] <- "> .999"
  out[is.finite(p) & p < 0.001] <- "< .001"
  out
}


# "p < .001", "p = .043", or "p > .999"; empty when p is not available.
nomo_present_p_clause <- function(p) {
  shown <- nomo_present_p(p)
  ifelse(shown == nomo_present_missing, "",
         ifelse(grepl("^[<>]", shown), paste("p", shown), paste("p =", shown)))
}


# "[LL, UL]", or the missing marker when either bound is missing: never half an
# interval. `kind` takes the digits and bound rule of nomo_present_stat().
nomo_present_ci <- function(lower, upper, digits = 3L, bounded = FALSE, kind = NULL) {
  if (!is.null(kind)) {
    rule <- nomo_present_kinds[[nomo_match_arg(kind, names(nomo_present_kinds))]]
    if (missing(digits)) digits <- rule$digits
    digits <- nomo_null_default(nomo_present_digits(), digits)
    bounded <- rule$bounded
  }
  lower <- suppressWarnings(as.numeric(lower))
  upper <- suppressWarnings(as.numeric(upper))
  out <- sprintf("[%s, %s]", nomo_present_number(lower, digits, bounded),
                 nomo_present_number(upper, digits, bounded))
  out[!is.finite(lower) | !is.finite(upper)] <- nomo_present_missing
  out
}


# The heading of an interval, with the level taken from the object: "95% CI".
# Each level keeps its own digits, so c(.95, .975) gives "95% CI" and
# "97.5% CI", not "95.0% CI". A computed level, such as the 1 - .10 / 3 that
# adjusts for three pairs, has two decimals, "96.67% CI" (#203), unless they
# would make it 100%.
nomo_present_ci_label <- function(level = 0.95) {
  shown <- round(100 * level, 2L)
  shown <- ifelse(shown == 100, 100 * level, shown)
  paste0(vapply(shown, format, character(1), trim = TRUE), "% CI")
}


# Degrees of freedom: whole numbers as integers, a fractional (scaled) df with
# two decimals.
nomo_present_df <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  out <- nomo_present_number(x, 2L)
  whole <- is.finite(x) & abs(x - round(x)) < 1e-8
  out[whole] <- format(round(x[whole]), trim = TRUE, scientific = FALSE)
  out
}


# A significance level keeps the digits it was given, at least two, without the
# leading zero: .05, .10, .025, .001. A computed level such as .05 / 3 is shown
# to three significant digits (.0167).
nomo_present_level <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  out <- vapply(x, function(a) {
    if (!is.finite(a)) return(nomo_present_missing)
    a <- signif(a, 3L)
    given <- format(a, digits = 15L, scientific = FALSE, drop0trailing = TRUE)
    decimals <- if (grepl(".", given, fixed = TRUE)) {
      nchar(sub("^[^.]*\\.", "", given))
    } else {
      0L
    }
    nomo_present_number(a, max(2L, decimals), bounded = TRUE)
  }, character(1))
  unname(out)
}


# The decimals a fit or HTMT reference was written with, from two to four, so
# that one of .025 never prints as "0.03".
nomo_present_decimals <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  exact <- vapply(2:4, function(d) all(abs(x - round(x, d)) < 1e-9), logical(1))
  min(c((2:4)[exact], 4L))
}


# One entry point for a statistic: the precision and leading-zero rule of its
# kind (see the table at the top of this file).
nomo_present_stat <- function(x, kind, digits = NULL, reference = NULL,
                              signed = FALSE, given = FALSE) {
  kind <- nomo_match_arg(kind, names(nomo_present_kinds))
  if (kind == "p") return(nomo_present_p(x))
  if (kind == "df") return(nomo_present_df(x))
  if (kind == "level") return(nomo_present_level(x))
  rule <- nomo_present_kinds[[kind]]
  is_fit <- !is.null(rule$change)
  if (is.null(digits)) digits <- if (is_fit && isTRUE(signed)) rule$change else rule$digits
  # A count is a whole number whatever the decimals print() was given. A
  # reference, or a value the researcher gave, takes more decimals from them
  # but never fewer, so it is never misstated: a reference of .95 is not "1.0".
  printed <- if (kind == "count") NULL else nomo_present_digits()
  # A latent correlation can be read against an HTMT reference, which is then
  # given as an "r".
  referenced <- is_fit || kind == "htmt" || (kind == "r" && isTRUE(given))
  written <- if (referenced) nomo_present_decimals(if (isTRUE(given)) x else reference)
  kept <- max(digits, printed, written)
  if (isTRUE(given)) digits <- kept else if (!is.null(printed)) digits <- printed
  format_at <- function(v, d) {
    out <- if (isTRUE(signed)) nomo_present_signed(v, d, rule$bounded) else
      nomo_present_number(v, d, rule$bounded)
    # A heterotrait-monotrait ratio can be infinite, which is not a missing
    # value and is not to be shown as one (#207).
    if (kind == "htmt") out[v %in% Inf] <- "Inf"
    out
  }
  x <- suppressWarnings(as.numeric(x))
  if (is.null(reference)) return(format_at(x, digits))

  # A value equal to its reference prints as the reference does, so a split
  # never reads ".35 requested, .4 realized". A value that differs from its
  # reference but would print as the reference gets up to three more decimals,
  # so a flag never reads "0.40 is below 0.40".
  reference <- rep_len(suppressWarnings(as.numeric(reference)), length(x))
  shown_digits <- rep(as.integer(digits), length(x))
  shown_digits[is.finite(x) & is.finite(reference) & x == reference] <- as.integer(kept)
  # A fit index starts from two decimals, so it may need one more step. One that
  # already prints in full, such as an RMSEA of .03 beside .025, needs none.
  full <- function(v, d) is_fit & is.finite(v) & abs(v - nomo_present_round(v, d)) < 1e-9
  for (extra in seq_len(if (is_fit) 4L else 3L)) {
    same <- is.finite(x) & is.finite(reference) & x != reference &
      nomo_present_round(x, shown_digits) == nomo_present_round(reference, shown_digits) &
      !(full(x, shown_digits) & full(reference, 4L))
    if (!any(same)) break
    shown_digits[same] <- shown_digits[same] + 1L
  }
  vapply(seq_along(x), function(i) format_at(x[[i]], shown_digits[[i]]), character(1))
}


# A chi-square test as APA writes it (guide point 17): "chi-square(34) =
# 75.83, p < .001"; with the N of a contingency table, "chi-square(1, N = 40) =
# 10.00, p = .002"; and a difference test, "Delta chi-square(6) = 12.34, p =
# .015". Empty when there is no statistic.
nomo_present_chisq <- function(stat, df, p = NA_real_, n = NULL, delta = FALSE) {
  size <- max(length(stat), length(df), length(p))
  stat <- rep_len(suppressWarnings(as.numeric(stat)), size)
  p <- rep_len(p, size)
  inside <- nomo_present_df(df)
  if (!is.null(n)) inside <- paste0(inside, ", N = ", nomo_present_stat(n, "count"))
  out <- paste0(if (isTRUE(delta)) "Delta chi-square(" else "chi-square(", inside,
                ") = ", nomo_present_stat(stat, "stat"))
  clause <- nomo_present_p_clause(p)
  out <- ifelse(nzchar(clause), paste0(out, ", ", clause), out)
  out[!is.finite(stat)] <- ""
  out
}


# Status words ------------------------------------------------------------------

# The package records flags in several vocabularies (KEEP / REVIEW / STRONG
# REVIEW for loadings, info / review / concern for evidence, and so on). They
# are displayed in one: blank for no flag, then "review", then "concern", and
# "not computed". This is the lowercase form, for running prose.
nomo_present_flag <- function(x) {
  key <- toupper(trimws(as.character(x)))
  map <- c(
    "KEEP" = "", "NONE" = "", "INFO" = "", "OK" = "",
    "REVIEW" = "review",
    "STRONG REVIEW" = "concern", "CONCERN" = "concern",
    "UNAVAILABLE" = "not computed"
  )
  out <- unname(map[key])
  unknown <- is.na(out)
  out[unknown] <- tolower(as.character(x))[unknown]
  out[is.na(out)] <- ""
  out
}

# The same words in sentence case, for a table cell or the start of a line
# (guide point 18): "", "Review", "Concern", "Not computed".
nomo_present_status <- function(x) {
  flag <- nomo_present_flag(x)
  paste0(toupper(substr(flag, 1L, 1L)), substring(flag, 2L))
}


# "2 concern, 1 review", concern first as in a Flagged section (guide point
# 22), or "none".
nomo_present_flag_counts <- function(x) {
  flags <- nomo_present_flag(x)
  review <- sum(flags == "review")
  concern <- sum(flags == "concern")
  if (!review && !concern) return("none")
  sprintf("%d concern, %d review", concern, review)
}


# The display flag as a plot legend shows it: "none" stands in for the blank
# flag, and the levels run in order of severity.
nomo_present_flag_legend <- function(x) {
  flag <- nomo_present_flag(x)
  flag[!nzchar(flag)] <- "none"
  factor(flag, levels = c("none", "review", "concern"))
}

# The status shapes of nomo_plot_status_shapes (R/nomo_plot_helpers.R), for the
# plots that map nomo_present_flag_legend(): filled circle, open circle, filled
# square.
nomo_present_flag_shapes <- c(none = 16, review = 1, concern = 15)


# Tables ------------------------------------------------------------------------

# Leave out a column whose values are all the same, such as a block column that
# only ever says "overall"; it says nothing the heading does not.
nomo_present_drop_constant <- function(columns, label, values) {
  if (length(unique(values)) < 2L) columns[names(columns) != label] else columns
}


# Whether a column of formatted text holds numbers, to be right-aligned:
# estimates, signed changes, intervals ("[.12, .34]"), counts ("18/20"),
# percentages and "< .001". The missing marker and "none" do not decide it, and
# a column with nothing else is not taken for numbers. As contentvalidR's
# .looks_numeric() (#198).
nomo_present_looks_numeric <- function(v) {
  v <- v[!(v %in% c("", nomo_present_missing, "-", "none", "NA"))]
  if (!length(v)) return(FALSE)
  num <- "^([<>] ?)?[-+]?([0-9]+([.][0-9]+)?|[.][0-9]+)%?$"
  all(grepl(num, v) | grepl("^\\[.*\\]$", v) | grepl("^[0-9]+/[0-9]+$", v) |
        v %in% c("Inf", "-Inf"))
}


# Text no wider than `w` console columns: a longer string keeps its start and
# end, joined by "...", so that names sharing an opening stay apart. Widths are
# display columns, so a wide (CJK) character counts as two. As contentvalidR's
# .shorten_middle() (#198).
nomo_present_shorten_middle <- function(x, w) {
  x <- as.character(x)
  long <- !is.na(x) & nchar(x, type = "width") > w
  room <- max(2L, w - 3L)
  head <- ceiling(room / 2)
  tail <- room - head
  x[long] <- vapply(x[long], function(s) {
    ch <- strsplit(s, "", fixed = TRUE)[[1L]]
    cw <- nchar(ch, type = "width")
    n_head <- sum(cumsum(cw) <= head)
    n_tail <- sum(cumsum(rev(cw)) <= tail)
    paste0(paste(ch[seq_len(n_head)], collapse = ""), "...",
           paste(ch[length(ch) - rev(seq_len(n_tail)) + 1L], collapse = ""))
  }, character(1), USE.NAMES = FALSE)
  x
}


# A call such as nomo_table(x, "fit") with its spaces made no-break, so that a
# note never wraps inside it, unless it is wider than the line it is on.
nomo_present_bind_call <- function(call, indent) {
  if (nchar(call, type = "width") > nomo_present_prose_width() - indent) return(call)
  gsub(" ", nomo_present_nbsp, call, fixed = TRUE)
}


# An aligned text table, under the narrow-console rule shared with
# contentvalidR (#198; contentvalidR#111, the rule written above its
# .print_table()). `columns` maps each display label to a column of `x`;
# `formats` maps a column name to a function returning character values.
# Numbers are right-aligned, and so is formatted text that reads as numbers,
# such as an interval. A column that is empty or missing in every row is
# dropped, unless its label is in `keep_empty`, as for a decisive test column
# whose "--" a note explains. A table wider than the console tightens its
# column gaps from 2 spaces to 1, then drops columns from the right, never the
# first (the stub) or one whose label is in `keep`, nor one in `keep_if_room`
# when the kept columns fit with it (#203), names them alongside `more`, a call
# that shows every column, and widens its gaps again when they fit. A column
# that shares its label with another is named after the column it follows
# ("95% CI for ICC(C,1)"). If it is still too wide with nothing left to
# drop, the stub's names are shortened in the middle, to no fewer than 12
# columns, when that makes the table fit and no two different names come to look
# alike; otherwise they print in full and the lines wrap. It returns the labels it dropped for
# width, invisibly, so a caller can leave out notes on columns not shown.
nomo_present_table <- function(x, columns, formats = list(), more = NULL,
                               indent = 2L, keep = nomo_present_keep,
                               keep_empty = character(), keep_if_room = character()) {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  columns <- columns[unname(columns) %in% names(x)]
  if (!nrow(x) || !length(columns)) return(invisible(character()))
  missing_mark <- nomo_present_missing

  cells <- lapply(unname(columns), function(col) {
    value <- x[[col]]
    fmt <- formats[[col]]
    if (is.function(fmt)) {
      out <- fmt(value)
    } else if (is.numeric(value) && !is.integer(value)) {
      out <- nomo_present_number(value, nomo_null_default(nomo_present_digits(), 3L))
    } else if (is.logical(value)) {
      out <- ifelse(is.na(value), missing_mark, ifelse(value, "yes", "no"))
    } else {
      out <- as.character(value)
    }
    out[is.na(out)] <- missing_mark
    out
  })
  names(cells) <- names(columns)
  # Numbers, including formatted p values, are right-aligned, and so is text
  # that reads as numbers, such as an interval or a count (#198).
  numeric_col <- vapply(seq_along(cells), function(i) {
    is.numeric(x[[unname(columns)[[i]]]]) || nomo_present_looks_numeric(cells[[i]])
  }, logical(1))

  # A lone "-" from an older formatter counts as missing too.
  shown <- vapply(cells, function(v) any(nzchar(v) & !(v %in% c(missing_mark, "-"))),
                  logical(1)) | tolower(names(cells)) %in% tolower(keep_empty)
  cells <- cells[shown]
  numeric_col <- numeric_col[shown]
  if (!length(cells)) return(invisible(character()))

  # A column that shares its label with another is named, in the note, after
  # the column it follows: "95% CI for ICC(C,1)" (#198).
  labels <- names(cells)
  named <- labels
  shared <- which(labels %in% labels[duplicated(labels)] & seq_along(labels) > 1L)
  named[shared] <- paste(labels[shared], "for", labels[shared - 1L])

  # By position, so two columns may share a label.
  widths <- vapply(seq_along(cells), function(i) {
    max(nchar(c(names(cells)[[i]], cells[[i]]), type = "width"))
  }, integer(1))
  kept <- seq_along(cells) == 1L | tolower(names(cells)) %in% tolower(keep)
  room <- nomo_present_width()
  wanted <- kept | names(cells) %in% keep_if_room
  if (indent + sum(widths[wanted]) + sum(wanted) - 1L <= room) kept <- wanted
  total <- function(gap) indent + sum(widths) + gap * (length(widths) - 1L)
  gap <- if (total(2L) > room) 1L else 2L
  hidden <- character()
  hidden_named <- character()
  while (total(gap) > room && any(!kept)) {
    drop <- max(which(!kept))
    hidden <- c(names(cells)[[drop]], hidden)
    hidden_named <- c(named[[drop]], hidden_named)
    cells <- cells[-drop]
    widths <- widths[-drop]
    numeric_col <- numeric_col[-drop]
    kept <- kept[-drop]
    named <- named[-drop]
  }
  # The columns left may fit with the usual gaps again.
  if (length(hidden) && total(2L) <= room) gap <- 2L

  # Nothing left to drop and still too wide: the stub's names are shortened in
  # the middle, keeping their start and end, to no fewer than 12 columns, but
  # only when the table then fits and no two different names come to look
  # alike; otherwise they print in full, since a line still too wide wraps on
  # the console all the same (#198).
  shortened <- FALSE
  if (total(gap) > room && widths[[1L]] > 12L) {
    stub <- cells[[1L]]
    short <- nomo_present_shorten_middle(stub, max(12L, widths[[1L]] - (total(gap) - room)))
    short_width <- max(nchar(c(names(cells)[[1L]], short), type = "width"))
    fits <- total(gap) - widths[[1L]] + short_width <= room
    # A name that already repeats, such as a factor's in a loadings table, may
    # still repeat; two different names may not come to look alike.
    distinct <- length(unique(short)) == length(unique(stub))
    if (fits && distinct && !identical(short, stub)) {
      cells[[1L]] <- short
      widths[[1L]] <- short_width
      shortened <- TRUE
    }
  }

  align <- function(v, w, right) {
    space <- strrep(" ", pmax(0L, w - nchar(v, type = "width")))
    if (right) paste0(space, v) else paste0(v, space)
  }
  pad <- strrep(" ", indent)
  sep <- strrep(" ", gap)
  emit <- function(row) cat(pad, sub("\\s+$", "", paste(row, collapse = sep)), "\n", sep = "")
  emit(vapply(seq_along(cells), function(i) {
    align(names(cells)[[i]], widths[[i]], numeric_col[[i]])
  }, character(1)))
  for (r in seq_len(nrow(x))) {
    emit(vapply(seq_along(cells), function(i) {
      align(cells[[i]][[r]], widths[[i]], numeric_col[[i]])
    }, character(1)))
  }
  call <- if (!is.null(more)) nomo_present_bind_call(more, indent)
  if (length(hidden)) {
    # A label of several words, such as "Max SE bias" or "95% CI for V", is
    # never broken when it fits on a line.
    fits <- nchar(hidden_named, type = "width") <= nomo_present_prose_width() - indent
    labels <- hidden_named
    labels[fits] <- gsub(" ", nomo_present_nbsp, labels[fits], fixed = TRUE)
    note <- paste0("Not shown for width: ", paste(labels, collapse = ", "), ".")
    if (!is.null(more)) note <- paste0(note, " See ", call, " for every column.")
    nomo_present_text(note, indent = indent)
  }
  if (shortened) {
    note <- "Long names are shortened in the middle to fit."
    if (!is.null(more)) note <- paste0(note, " See ", call, " for them in full.")
    nomo_present_text(note, indent = indent)
  }
  invisible(hidden)
}
