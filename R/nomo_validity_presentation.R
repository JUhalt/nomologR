# Presentation methods for convergent/discriminant evidence -------------------

nomo_validity_convergent_table <- function(x) {
  # An AVE table without rows has no columns either.
  ave_cols <- c("construct", "block", "estimate", "attention")
  ave <- if (all(ave_cols %in% names(x$ave))) {
    x$ave[, ave_cols, drop = FALSE]
  } else {
    tibble::tibble()
  }
  if (nrow(ave)) {
    names(ave)[names(ave) == "estimate"] <- "AVE"
    names(ave)[names(ave) == "attention"] <- "ave_attention"
  }

  loads <- x$standardized_loadings
  # The loading table carries no group or level labels, so loadings are not
  # pooled into a summary across groups or levels; nomo_invariance() compares
  # them.
  if (nrow(loads) && isTRUE(x$ngroups == 1L) && isTRUE(x$nlevels == 1L)) {
    pieces <- split(loads, loads$factor)
    loading_summary <- tibble::tibble(
      construct = names(pieces),
      min_abs_loading = vapply(pieces, function(z) {
        vals <- abs(z$loading[is.finite(z$loading)])
        if (length(vals)) min(vals) else NA_real_
      }, numeric(1)),
      median_abs_loading = vapply(pieces, function(z) {
        vals <- abs(z$loading[is.finite(z$loading)])
        if (length(vals)) stats::median(vals) else NA_real_
      }, numeric(1)),
      n_loading_review = vapply(pieces, function(z) {
        sum(nomo_validity_loading_flagged(z, x$loading_reference), na.rm = TRUE)
      }, integer(1)),
      loading_concern = vapply(pieces, function(z) {
        any(z$attention == "STRONG REVIEW", na.rm = TRUE)
      }, logical(1))
    )
  } else {
    loading_summary <- tibble::tibble()
  }

  if (nrow(ave) && nrow(loading_summary)) {
    out <- merge(ave, loading_summary, by = "construct", all = TRUE, sort = FALSE)
  } else if (nrow(ave)) {
    out <- ave
    out$min_abs_loading <- NA_real_
    out$median_abs_loading <- NA_real_
    out$n_loading_review <- NA_integer_
    out$loading_concern <- FALSE
  } else if (nrow(loading_summary)) {
    out <- loading_summary
    out$block <- "overall"
    out$AVE <- NA_real_
    out$ave_attention <- "unavailable"
  } else {
    return(tibble::tibble())
  }

  # A construct with loadings but no AVE row, such as a single-indicator
  # factor, has no AVE to flag.
  out$block[is.na(out$block)] <- "overall"
  out$ave_attention[is.na(out$ave_attention)] <- "unavailable"
  out$signal <- ifelse(
    out$loading_concern | out$ave_attention == "concern",
    "concern",
    ifelse(
      out$ave_attention == "review" |
        (is.finite(out$n_loading_review) & out$n_loading_review > 0L),
      "review",
      "info"
    )
  )
  out$loading_concern <- NULL
  # In the order the model defines the constructs, as the other tables list
  # them; merge() and split() would not keep it (#145).
  out <- out[order(
    match(out$construct, nomo_validity_construct_order(x)),
    match(out$block, unique(out$block))
  ), , drop = FALSE]
  tibble::as_tibble(out[, c(
    "construct", "block", "AVE", "min_abs_loading", "median_abs_loading",
    "n_loading_review", "signal"
  ), drop = FALSE])
}


# Loadings flagged for their size, or because none was available. A loading
# flagged only for its sign (usefulness-02) is left out: AVE squares the
# loadings, and the loading_signs concern reports the sign.
nomo_validity_loading_flagged <- function(loads, reference) {
  loads$attention != "KEEP" &
    !(loads$attention == "REVIEW" & is.finite(loads$loading) & abs(loads$loading) >= reference)
}


# Constructs in the order the model defines them.
# With one construct there are no pairs, and the pair tables have no columns;
# `[[` returns NULL for a missing column where tibble's `$` warns.
nomo_validity_construct_order <- function(x) {
  unique(as.character(c(
    x$standardized_loadings[["factor"]],
    x$ave[["construct"]],
    x$latent_correlations[["construct_1"]],
    x$latent_correlations[["construct_2"]]
  )))
}


# Latent correlations list a pair in model order (A, B), while the HTMT-family
# tables come from a matrix's lower triangle (B, A). Both are symmetric, so a
# pair is put in model order before tables are merged or labeled; otherwise each
# pair appears twice, once with its correlation and once with its HTMT (#89).
nomo_validity_orient_pairs <- function(tab, order) {
  if (!nrow(tab) || !all(c("construct_1", "construct_2") %in% names(tab))) {
    return(tab)
  }
  pos_1 <- match(tab$construct_1, order)
  pos_2 <- match(tab$construct_2, order)
  swap <- !is.na(pos_1) & !is.na(pos_2) & pos_1 > pos_2
  if (any(swap)) {
    first <- tab$construct_1[swap]
    tab$construct_1[swap] <- tab$construct_2[swap]
    tab$construct_2[swap] <- first
  }
  tab
}


# A pair's separation flag. HTMT2 leads and HTMT stands in for it, as before;
# the latent correlation sets the flag only where neither was computed, as the
# fix plan has it, so a pair is evaluated whenever either exists. A latent
# correlation beyond 1 is inadmissible, a concern whatever HTMT says (#145). An
# infinite or undefined HTMT2 was computed, and is a concern as it is in
# `discriminant`; HTMT does not stand in for it (#207).
nomo_validity_separation_flag <- function(htmt2, htmt, latent_attention, reference) {
  primary <- ifelse(nomo_validity_has_ratio(htmt2), htmt2, htmt)
  ifelse(
    !nomo_validity_has_ratio(primary), latent_attention,
    ifelse(latent_attention %in% "concern" | !is.finite(primary), "concern",
           ifelse(primary > reference, "review", "info"))
  )
}


# Which rows of a latent-correlation table the model fixes, such as the zeros
# of a bifactor model or `A ~~ 0*B`, read from lavaan's parameter table: one
# row per row of `latent`, with `fixed` and `where`, the group or level of the
# parameter it was matched with. Nothing is taken to be fixed for a saved
# object that has no fit.
#
# A row is matched in its own group and level, its block, labeled as
# nomo_validity_latent_correlations() labels it: a correlation fixed in one
# group, as with `A ~~ c(NA, 0)*B`, is an estimate in the others (#145). The
# table takes its rows from the parameter table in that table's order, so the
# k-th row of a pair in a block is the k-th parameter of that pair there.
# `where` names the block in words: "even, within".
nomo_validity_latent_fixed <- function(latent, fit) {
  out <- data.frame(fixed = logical(nrow(latent)), where = character(nrow(latent)))
  model <- if (nrow(latent)) tryCatch(
    list(pt = as.data.frame(lavaan::parTable(fit)),
         groups = lavaan::lavInspect(fit, "group.label"),
         levels = lavaan::lavInspect(fit, "level.label")),
    error = function(e) NULL
  )
  if (is.null(model)) return(out)
  pt <- model$pt[model$pt$op == "~~" & model$pt$lhs != model$pt$rhs, , drop = FALSE]
  block <- nomo_lavaan_block_label(pt, model$groups, model$levels)
  key <- function(a, b, block) {
    pair <- paste(pmin(a, b), pmax(a, b), block, sep = "\r")
    paste(pair, stats::ave(seq_along(pair), pair, FUN = seq_along), sep = "\r")
  }
  pos <- match(key(latent$construct_1, latent$construct_2, latent$block),
               key(pt$lhs, pt$rhs, block))
  out$fixed <- pt$free[pos] %in% 0L
  out$where <- nomo_lavaan_block_label(pt, model$groups, model$levels, sep = ", ")[pos]
  out
}


# The pairs whose latent correlation the model fixes, in model order, with the
# value it is fixed at and `label`, the words print() and summary() name them
# in, as the APA table's note does. A pair fixed wherever it appears is named
# once, however many groups or levels the model has. A pair the model fixes in
# some groups or levels and estimates in others is named with each group or
# level that fixes it, so it is not read as fixed in all of them (#145).
nomo_validity_fixed_pairs <- function(x) {
  latent <- nomo_validity_orient_pairs(
    x$latent_correlations, nomo_validity_construct_order(x)
  )
  found <- nomo_validity_latent_fixed(latent, x$fit)
  is_fixed <- found$fixed
  # No pair is fixed. With one construct the table has no columns either.
  if (!any(is_fixed)) {
    return(tibble::tibble(factor1 = character(), factor2 = character(),
                          correlation = numeric(), label = character()))
  }
  pair <- paste(latent$construct_1, latent$construct_2, sep = "\r")
  fixed <- latent[is_fixed, , drop = FALSE]
  label <- paste(fixed$construct_1, "with", fixed$construct_2)
  partly <- pair[is_fixed] %in% pair[!is_fixed]
  label[partly] <- paste0(label[partly], " (", found$where[is_fixed][partly], ")")
  keep <- !duplicated(label)
  tibble::tibble(
    factor1 = as.character(fixed$construct_1[keep]),
    factor2 = as.character(fixed$construct_2[keep]),
    correlation = as.numeric(fixed$correlation[keep]),
    label = label[keep]
  )
}


# `attention = TRUE` keeps the latent correlation's own flag, which the summary
# reads to say when it and the HTMT-family value disagree.
#
# A latent correlation the model fixes is left out (#145). It is a constraint
# the researcher imposed, not an estimate, so it is no evidence that two
# constructs are separate: a bifactor model's six zeros had been tabled as
# ".00 [.00, .00]" and counted as six pairs without a separation flag. Such a
# pair keeps its row only when it has an HTMT-family value, which is computed
# from the data, or has none because its items were never observed together
# (#207). Everything that shows pairs reads this table, so the filter is here
# once: nomo_table(), summary(), print()'s count, the plot, and the APA table.
#
# The bootstrap intervals of HTMT2 and HTMT are at the end, and only when they
# were requested, so the table is otherwise as it was before them (#203).
nomo_validity_discriminant_table <- function(x, attention = FALSE) {
  order <- nomo_validity_construct_order(x)
  latent <- nomo_validity_orient_pairs(x$latent_correlations, order)
  latent <- latent[!nomo_validity_latent_fixed(latent, x$fit)$fixed, , drop = FALSE]
  if (nrow(latent)) {
    # A saved object from before latent correlations were flagged (#145).
    if (!"attention" %in% names(latent)) {
      latent <- nomo_validity_latent_attention(latent, x$htmt_reference)
    }
    latent_cols <- intersect(
      c("construct_1", "construct_2", "block", "correlation", "ci_lower", "ci_upper",
        "attention"),
      names(latent)
    )
    latent <- latent[, latent_cols, drop = FALSE]
    names(latent)[names(latent) == "correlation"] <- "latent_r"
    names(latent)[names(latent) == "ci_lower"] <- "latent_r_ci_lower"
    names(latent)[names(latent) == "ci_upper"] <- "latent_r_ci_upper"
    names(latent)[names(latent) == "attention"] <- "latent_r_attention"
  }

  h2 <- nomo_validity_htmt_columns(x$htmt2, "HTMT2", order)

  h1 <- nomo_validity_htmt_columns(x$htmt, "HTMT", order)

  keys <- c("construct_1", "construct_2", "block")
  intervals <- identical(x$ci, "bootstrap")
  available <- list(latent, h2, h1)
  available <- available[vapply(available, nrow, integer(1)) > 0L]
  # Without a pair to show, the table has no rows and its usual columns, as
  # ?nomo_table says of an empty table: with one construct, and when the model
  # fixes every correlation and no HTMT-family value was computed.
  if (!length(available)) {
    return(tibble::tibble(
      construct_1 = character(), construct_2 = character(), block = character(),
      latent_r = numeric(), latent_r_ci_lower = numeric(), latent_r_ci_upper = numeric(),
      HTMT2 = numeric(), HTMT = numeric(), signal = character(),
      latent_r_attention = if (isTRUE(attention)) character(),
      HTMT2_ci_lower = if (intervals) numeric(), HTMT2_ci_upper = if (intervals) numeric(),
      HTMT2_ci_n_success = if (intervals) integer(),
      HTMT_ci_lower = if (intervals) numeric(), HTMT_ci_upper = if (intervals) numeric(),
      HTMT_ci_n_success = if (intervals) integer()
    ))
  }

  out <- available[[1L]]
  if (length(available) > 1L) {
    for (i in 2:length(available)) {
      out <- merge(out, available[[i]], by = keys, all = TRUE, sort = FALSE)
    }
  }

  if (!"latent_r" %in% names(out)) out$latent_r <- NA_real_
  if (!"latent_r_ci_lower" %in% names(out)) out$latent_r_ci_lower <- NA_real_
  if (!"latent_r_ci_upper" %in% names(out)) out$latent_r_ci_upper <- NA_real_
  if (!"latent_r_attention" %in% names(out)) out$latent_r_attention <- "unavailable"
  if (!"HTMT2" %in% names(out)) out$HTMT2 <- NA_real_
  if (!"HTMT" %in% names(out)) out$HTMT <- NA_real_
  # Requested, but for a variant that was not: its columns are there and empty.
  interval_cols <- if (intervals) nomo_validity_interval_columns
  for (nm in setdiff(interval_cols, names(out))) {
    out[[nm]] <- if (endsWith(nm, "n_success")) NA_integer_ else NA_real_
  }

  out$latent_r_attention[is.na(out$latent_r_attention)] <- "unavailable"
  out$signal <- nomo_validity_separation_flag(
    out$HTMT2, out$HTMT, out$latent_r_attention, x$htmt_reference
  )
  out <- out[order(
    match(out$construct_1, order), match(out$construct_2, order), out$block
  ), , drop = FALSE]

  tibble::as_tibble(out[, c(
    keys, "latent_r", "latent_r_ci_lower", "latent_r_ci_upper",
    "HTMT2", "HTMT", "signal", if (isTRUE(attention)) "latent_r_attention",
    interval_cols
  ), drop = FALSE])
}


nomo_validity_interval_columns <- c(
  "HTMT2_ci_lower", "HTMT2_ci_upper", "HTMT2_ci_n_success",
  "HTMT_ci_lower", "HTMT_ci_upper", "HTMT_ci_n_success"
)


# One HTMT-family table as columns of the discriminant table: the value, named
# for its method, and its interval when one was requested.
nomo_validity_htmt_columns <- function(tab, method, order) {
  tab <- nomo_validity_orient_pairs(tab, order)
  if (!nrow(tab)) return(tab)
  interval <- intersect(c("ci_lower", "ci_upper", "ci_n_success"), names(tab))
  tab <- tab[, c("construct_1", "construct_2", "block", "estimate", interval), drop = FALSE]
  names(tab)[-(1:3)] <- c(method, if (length(interval)) paste(method, interval, sep = "_"))
  tab
}


# Whether the discriminant table has a bootstrap interval of `method`.
nomo_validity_has_interval <- function(discriminant, method) {
  any(!is.na(discriminant[[paste0(method, "_ci_upper")]]))
}


# An interval as a cell, "[0.17, 0.79]", or "--" where none is given. The upper
# limit is the one compared with the reference, so it takes the decimals that
# tell the two apart. It is infinite when the ratio was in too many resamples.
nomo_validity_interval_cell <- function(lower, upper, reference) {
  ifelse(is.na(upper), nomo_present_missing,
         sprintf("[%s, %s]", nomo_present_stat(lower, "htmt"),
                 nomo_present_stat(upper, "htmt", reference = reference)))
}


# Which upper limits are below the reference, to follow "The upper limit of the
# HTMT2 interval is". Up to three pairs whose limit is not are named; with more
# the reader gets their number and, from the caller, the table that has them.
nomo_validity_limits_text <- function(pairs, below, reference) {
  reference <- sprintf("below the reference (%s) for",
                       nomo_present_stat(reference, "htmt", given = TRUE))
  n <- length(pairs)
  over <- pairs[!below]
  if (n == 1L) return(paste0(if (!below) "not ", reference, " ", pairs))
  if (!any(below)) return(paste("not", reference, "any of the", n, "pairs"))
  paste0(
    reference, " ", sum(below), " of ", n, " pairs",
    if (length(over)) {
      paste(", and not for", if (length(over) > 3L) {
        paste("the other", length(over))
      } else {
        nomo_present_or(over, "and")
      })
    }
  )
}


# What print() and summary() say of requested intervals: how they were made,
# what went wrong in the resamples, and how many upper limits are below the
# reference. The flags do not read the intervals, and the last sentence says
# so. Nothing without a request, and for a result saved before there were
# intervals.
nomo_validity_present_intervals <- function(status, discriminant, reference) {
  if (!identical(status$method, "bootstrap")) return(invisible(NULL))
  used <- status$min_successful_draws
  if (is.na(used)) {
    nomo_present_text("HTMT intervals: not available. ", status$reason)
    return(invisible(NULL))
  }
  # Spelled out, as in the reliability print.
  nomo_present_facts(c(
    paste0("HTMT intervals: ", sub(" CI$", "", nomo_present_ci_label(status$level)),
           " percentile bootstrap"),
    sprintf("Draws: %d requested", status$requested_draws),
    sprintf("Fewest usable draws: %d", used),
    paste0("Seed: ", if (is.na(status$seed)) "none, so not reproducible" else status$seed),
    if (status$workers > 1L) sprintf("Workers: %d", status$workers) else ""
  ))
  if (nzchar(status$reason)) nomo_present_text("Bootstrap note: ", status$reason)

  methods <- Filter(function(m) nomo_validity_has_interval(discriminant, m),
                    c("HTMT2", "HTMT"))
  if (!length(methods)) return(invisible(NULL))
  pairs <- paste(discriminant$construct_1, discriminant$construct_2, sep = " vs. ")
  # An infinite or undefined ratio is a concern, and the resamples of the zero
  # correlations behind it give an interval that is too low. It is not counted
  # as one below the reference (#207).
  not_finite <- function(method) {
    value <- discriminant[[method]]
    which(nomo_validity_has_ratio(value) & !is.finite(value))
  }
  said <- vapply(methods, function(method) {
    upper <- discriminant[[paste0(method, "_ci_upper")]]
    given <- !is.na(upper)
    given[not_finite(method)] <- FALSE
    if (!any(given)) return("")
    nomo_validity_limits_text(pairs[given], upper[given] < reference, reference)
  }, character(1))
  # HTMT2 and HTMT often agree, and are then named together.
  for (text in setdiff(said, "")) {
    same <- methods[said == text]
    nomo_present_text(sprintf(
      "The upper %s of the %s %s %s.",
      nomo_present_noun(length(same), "limit", "limits"), nomo_present_or(same, "and"),
      nomo_present_noun(length(same), "interval is", "intervals are"), text
    ))
  }
  for (method in methods) {
    if (!length(not_finite(method))) next
    nomo_present_text(sprintf(
      "%s is infinite or undefined for %s, so its interval there is no evidence of separation.",
      method, nomo_validity_name_pairs(pairs[not_finite(method)])
    ))
  }
  # A pair with a ratio but no interval is not among those counted above.
  for (method in intersect(c("HTMT2", "HTMT"), names(discriminant))) {
    lacking <- pairs[!is.na(discriminant[[method]]) &
                       is.na(discriminant[[paste0(method, "_ci_upper")]])]
    if (!length(lacking)) next
    nomo_present_text(sprintf(
      "No %s interval is given for %s: fewer than half of the resamples gave a value.",
      method, if (length(lacking) > 3L) {
        paste(length(lacking), "of", length(pairs), "pairs")
      } else {
        nomo_present_or(lacking, "and")
      }
    ))
  }
  nomo_present_text(
    "A pair's flag follows its estimate, not its interval.",
    if (any(grepl(", and not for the other [0-9]+$", said))) {
      paste0(" See ", nomo_present_bind_call("nomo_table(x, \"discriminant\")", 0L),
             " for each pair's limits.")
    }
  )
  invisible(NULL)
}


# Pairs left unflagged by their HTMT-family value although their latent
# correlation could exceed the reference. The flag follows HTMT (#145), so the
# summary says so rather than showing a blank flag beside a flagged log row.
nomo_validity_latent_beside <- function(x) {
  tab <- nomo_validity_discriminant_table(x, attention = TRUE)
  if (!nrow(tab)) return(character())
  beside <- tab[tab$latent_r_attention == "review" & tab$signal == "info", , drop = FALSE]
  nomo_validity_unit(paste(beside$construct_1, beside$construct_2, sep = " vs. "),
                     beside$block)
}


# The separation flags in words, for nomo_validity() and nomo_run(): "none" or
# their number, and "not evaluated" when no pair has any evidence. `evaluated`
# is "2 of 3 pairs evaluated" when only some have, so that "none" is not read as
# an answer for all of them (#207). It is "" otherwise.
nomo_validity_separation_counts <- function(discriminant) {
  signal <- discriminant[["signal"]]
  missing <- signal %in% "unavailable"
  if (length(signal) && all(missing)) return(list(flags = "not evaluated", evaluated = ""))
  pair <- paste(discriminant[["construct_1"]], discriminant[["construct_2"]], sep = "\r")
  total <- length(unique(pair))
  list(
    flags = nomo_present_flag_counts(signal),
    evaluated = if (any(missing)) {
      sprintf("%d of %s evaluated", total - length(unique(pair[missing])),
              nomo_present_count(total, "pair"))
    } else {
      ""
    }
  )
}


# Shared by print() and summary(): the cases, the counts, the references, and
# how the separation evidence was evaluated. Constructs are counted once however
# many groups or levels they appear in, and a flag count names what it counts,
# so "none" never reads as "no separation" (#145).
nomo_validity_present_facts <- function(cases, constructs, ngroups, nlevels, ave_reference,
                                        htmt_reference, convergent, discriminant,
                                        fixed = 0L) {
  constructs <- unique(c(constructs, convergent[["construct"]]))
  blocks <- if (isTRUE(ngroups > 1L)) {
    c("Groups", nomo_present_count(ngroups, "group"))
  } else if (isTRUE(nlevels > 1L)) {
    c("Levels", nomo_present_count(nlevels, "level"))
  } else {
    character()
  }
  nomo_present_facts(c(
    cases,
    sprintf("Constructs: %d", length(constructs)),
    if (length(blocks)) sprintf("%s: %s", blocks[[1L]], sub(" .*$", "", blocks[[2L]])) else ""
  ))
  nomo_present_facts(c(
    paste0("AVE reference: ", nomo_present_stat(ave_reference, "reliability", given = TRUE)),
    paste0("HTMT reference: ", nomo_present_stat(htmt_reference, "htmt", given = TRUE))
  ))

  pair_cols <- intersect(c("construct_1", "construct_2"), names(discriminant))
  pairs <- nrow(unique(discriminant[pair_cols]))
  within <- if (length(blocks)) paste0(" in ", blocks[[2L]]) else ""
  convergent_text <- if (nrow(convergent)) {
    sprintf("%s (%s%s)", nomo_present_flag_counts(convergent$signal),
            nomo_present_count(length(unique(convergent$construct)), "construct"), within)
  } else {
    "not evaluated"
  }
  # `fixed` counts the pairs whose correlation the model fixes. When no pair
  # is left to evaluate because of them, the line says so; it had read "none"
  # over the pairs, as if their separation had been checked (#145).
  separation_text <- if (!pairs && fixed > 0L) {
    "not evaluated (the model fixes every factor correlation)"
  } else if (!pairs) {
    "not applicable (one construct)"
  } else {
    counted <- nomo_validity_separation_counts(discriminant)
    sprintf("%s (%s%s)", counted$flags,
            if (nzchar(counted$evaluated)) counted$evaluated else nomo_present_count(pairs, "pair"),
            if (counted$flags == "not evaluated") "" else within)
  }
  nomo_present_facts(c(
    paste0("Convergent flags: ", convergent_text),
    paste0("Separation flags: ", separation_text)
  ))
  invisible(NULL)
}


# Why some pairs have no ratio, or no latent correlation, in one note for print()
# and summary() (#207). `x` is either object. Nothing when every pair has both,
# and for a result saved before there was such a check.
nomo_validity_apart_note <- function(x, discriminant) {
  apart <- x$htmt_apart
  note <- character()
  if (NROW(apart)) {
    one <- nrow(apart) == 1L
    latent <- is.finite(discriminant$latent_r[!is.na(nomo_validity_apart_row(discriminant, apart))])
    note <- c(
      paste0(
        "No ", nomo_present_or(x$htmt_status$method[x$htmt_status$requested]),
        " value is given for ",
        nomo_validity_name_pairs(paste(apart$construct_1, apart$construct_2, sep = " vs. ")),
        ", because ", nomo_validity_apart_why(unique(unlist(apart$items))), "."
      ),
      if (length(x$htmt_single)) {
        paste0("Pairs with ", nomo_present_or(x$htmt_single), " have none either, because it is ",
               "not defined for a construct with one indicator.")
      },
      if (all(latent)) {
        if (one) {
          "The flag rests on the latent correlation."
        } else {
          "Their flags rest on the latent correlations."
        }
      } else if (any(latent)) {
        paste("Their flags rest on the latent correlations where there are any; a pair",
              "without one has no construct-separation evidence.")
      } else {
        paste("There is no construct-separation evidence for",
              if (one) "this pair." else "these pairs.")
      },
      trimws(nomo_validity_apart_latent(apart[apart$linked, , drop = FALSE]))
    )
  }
  unlinked <- x$latent_unlinked
  if (NROW(unlinked)) {
    unlinked <- nomo_validity_unit(
      paste(unlinked$construct_1, unlinked$construct_2, sep = " vs. "), unlinked$block
    )
    note <- c(note, nomo_validity_unlinked_text(unlinked))
  }
  paste(note[nzchar(note)], collapse = " ")
}


# What the HTMT-family evidence rests on, when it was not computed. Latent
# correlations carry the evidence only where the model estimates one: when it
# fixes every one, as a bifactor model does, there is none to show (#145).
nomo_validity_htmt_note <- function(x, discriminant, fixed) {
  status <- x$htmt_status
  apart <- nomo_validity_apart_note(x, discriminant)
  if (NROW(x$htmt_apart) || !nrow(status) || any(status$available)) return(apart)
  estimated <- any(is.finite(discriminant[["latent_r"]]))
  carried <- if (nrow(fixed) && !estimated) {
    ", and the model fixes every factor correlation, so there is no construct-separation evidence to show."
  } else if (nzchar(apart) && !estimated) {
    paste0(", and there is no construct-separation evidence to show. ", apart)
  } else if (nzchar(apart)) {
    paste0(", so the latent correlations carry the construct-separation evidence. ", apart)
  } else {
    ", so the latent correlations carry the construct-separation evidence."
  }
  if (!any(status$requested)) {
    return(paste0("HTMT-family values were not requested", carried))
  }
  if (identical(x$htmt_applicable, FALSE)) {
    return(trimws(paste(
      "HTMT-family values are not defined for this model:",
      sub("^HTMT/HTMT2 ", "HTMT ", status$reason[[1L]]), apart
    )))
  }
  paste0("HTMT-family values could not be computed (see x$htmt_status)", carried)
}


# A construct or pair as a flagged unit: "A", "A vs. B", and the group or level
# when the model has more than one.
nomo_validity_unit <- function(unit, block) {
  ifelse(block == "overall", unit, paste0(unit, " in ", block))
}


# One sentence per flagged construct and pair, for print().
nomo_validity_flagged_brief <- function(x, convergent, discriminant) {
  units <- character()
  status <- character()
  text <- character()

  ave_ref <- x$ave_reference
  flagged <- convergent[convergent[["signal"]] %in% c("review", "concern"), , drop = FALSE]
  for (i in seq_len(nrow(flagged))) {
    row <- flagged[i, , drop = FALSE]
    parts <- character()
    if (is.finite(row$AVE) && (row$AVE < ave_ref || row$AVE > 1 || row$AVE < 0)) {
      parts <- c(parts, if (row$AVE < 0 || row$AVE > 1) {
        sprintf("AVE %s is outside 0 to 1", nomo_present_stat(row$AVE, "reliability"))
      } else {
        sprintf("AVE %s is below the review reference %s",
                nomo_present_stat(row$AVE, "reliability", reference = ave_ref),
                nomo_present_stat(ave_ref, "reliability", given = TRUE))
      })
    }
    if (is.finite(row$n_loading_review) && row$n_loading_review > 0L) {
      loads <- x$standardized_loadings
      items <- loads$item[loads$factor == row$construct &
                            nomo_validity_loading_flagged(loads, x$loading_reference)]
      total <- sum(loads$factor == row$construct)
      parts <- c(parts, sprintf(
        "%d of %d standardized loadings %s flagged (%s)",
        row$n_loading_review, total,
        nomo_present_noun(row$n_loading_review, "is", "are"),
        paste(items, collapse = ", ")
      ))
    }
    if (!length(parts)) parts <- "the AVE is not admissible"
    units <- c(units, nomo_validity_unit(row$construct, row$block))
    status <- c(status, row$signal)
    text <- c(text, paste0(nomo_validity_capitalize(paste(parts, collapse = "; ")), "."))
  }

  ref <- x$htmt_reference
  flagged <- discriminant[discriminant[["signal"]] %in% c("review", "concern"), , drop = FALSE]
  for (i in seq_len(nrow(flagged))) {
    row <- flagged[i, , drop = FALSE]
    parts <- character()
    method <- if (nomo_validity_has_ratio(row$HTMT2)) "HTMT2" else "HTMT"
    value <- row[[method]]
    if (nomo_validity_has_ratio(value) && !is.finite(value)) {
      parts <- c(parts, paste(method, nomo_validity_not_finite_text(method, value)))
    } else if (is.finite(value) && value > ref) {
      interval <- if (nomo_validity_has_interval(row, method)) {
        paste0(", ", nomo_present_ci_label(x$ci_level), " ", nomo_validity_interval_cell(
          row[[paste0(method, "_ci_lower")]], row[[paste0(method, "_ci_upper")]], ref
        ), ",")
      } else {
        ""
      }
      parts <- c(parts, sprintf(
        "%s %s%s is above the review reference %s", method,
        nomo_present_stat(value, "htmt", reference = ref), interval,
        nomo_present_stat(ref, "htmt", given = TRUE)
      ))
    }
    r <- row$latent_r
    if (is.finite(r)) {
      limit <- max(abs(c(row$latent_r_ci_lower, row$latent_r_ci_upper)))
      read <- if (is.finite(limit)) limit else abs(r)
      if (abs(r) > 1) {
        parts <- c(parts, sprintf("latent r %s is beyond 1", nomo_present_stat(r, "r")))
      } else if (read > ref) {
        interval <- nomo_present_ci(row$latent_r_ci_lower, row$latent_r_ci_upper, kind = "r")
        parts <- c(parts, if (interval != nomo_present_missing) {
          sprintf("latent r %s, 95%% CI %s, could exceed %s", nomo_present_stat(r, "r"),
                  interval, nomo_present_stat(ref, "r", given = TRUE))
        } else {
          sprintf("latent r %s exceeds %s", nomo_present_stat(r, "r", reference = ref),
                  nomo_present_stat(ref, "r", given = TRUE))
        })
      }
    }
    units <- c(units, nomo_validity_unit(paste(row$construct_1, row$construct_2, sep = " vs. "),
                                         row$block))
    status <- c(status, row$signal)
    text <- c(text, paste0(nomo_validity_capitalize(paste(parts, collapse = "; ")), "."))
  }

  # Indicators that load against their factor, named in the log's own words
  # (usefulness-02).
  signs <- x$decision_log[x$decision_log$metric %in% "loading_signs", , drop = FALSE]
  list(unit = c(units, signs$object), status = c(status, signs$severity),
       text = c(text, signs$observation))
}


nomo_validity_capitalize <- function(x) {
  paste0(toupper(substr(x, 1L, 1L)), substring(x, 2L))
}


#' @rdname printing
#' @export
print.nomo_validity <- function(x, digits = NULL, ...) {
  nomo_present_local_digits(digits)
  convergent <- nomo_validity_convergent_table(x)
  discriminant <- nomo_validity_discriminant_table(x)
  fixed <- nomo_validity_fixed_pairs(x)
  nomo_present_header("nomo_validity", "Convergent and discriminant evidence")
  nomo_validity_present_facts(
    nomo_lavaan_cases_fact(nomo_lavaan_cases(x[["fit"]])), nomo_validity_construct_order(x),
    x$ngroups, x$nlevels, x$ave_reference, x$htmt_reference, convergent, discriminant,
    fixed = nrow(fixed)
  )
  note <- nomo_validity_htmt_note(x, discriminant, fixed)
  if (nzchar(note)) nomo_present_text(note)
  nomo_validity_present_intervals(x$ci_status, discriminant, x$htmt_reference)
  if (x$ngroups > 1L || x$nlevels > 1L) {
    nomo_present_text(
      "Loadings are not pooled across groups or levels; nomo_invariance() ",
      "compares them."
    )
  }

  brief <- nomo_validity_flagged_brief(x, convergent, discriminant)
  nomo_present_flagged(unit = brief$unit, status = brief$status, text = brief$text)

  cat("\n")
  key <- c(
    "AVE = average variance extracted",
    "HTMT = heterotrait-monotrait ratio, HTMT2 its geometric-mean form",
    if (any(grepl("% CI [", brief$text, fixed = TRUE))) "CI = confidence interval"
  )
  nomo_present_text(paste0(paste(key, collapse = "; "), "."))
  if (isTRUE(x$fornell_larcker_requested)) {
    nomo_present_text("The Fornell-Larcker comparison is legacy, supporting evidence only.")
  }
  nomo_present_text(
    "No single index is treated as a declaration that a construct is valid or invalid."
  )
  nomo_present_pointer("summary(x)", "the evidence for each construct and pair")
  invisible(x)
}


#' Summarize convergent and discriminant measurement evidence
#'
#' @param object A `nomo_validity` object.
#' @param ... Unused.
#'
#' @return An object of class `summary_nomo_validity`. `$convergent` combines
#'   AVE with a compact loading summary, while `$discriminant` aligns latent
#'   correlations, HTMT2, and original HTMT without repeating the full CFA
#'   loading table. `$n_used` and `$data_n` are the cases the model analyzed
#'   and the rows of the data it was given. Printed, it shows those cases,
#'   both tables, the legacy Fornell-Larcker comparison when it was requested,
#'   and the full reason for each flag.
#' @export
summary.nomo_validity <- function(object, ...) {
  cases <- nomo_lavaan_cases(object[["fit"]])
  out <- list(
    n_used = cases$n_used,
    data_n = cases$data_n,
    convergent = nomo_validity_convergent_table(object),
    discriminant = nomo_validity_discriminant_table(object),
    fixed_pairs = nomo_validity_fixed_pairs(object),
    latent_beside = nomo_validity_latent_beside(object),
    htmt_status = object$htmt_status,
    htmt_applicable = object$htmt_applicable,
    htmt_apart = object$htmt_apart,
    htmt_single = object$htmt_single,
    latent_unlinked = object$latent_unlinked,
    ci_status = object$ci_status,
    ngroups = object$ngroups,
    nlevels = object$nlevels,
    ave_reference = object$ave_reference,
    htmt_reference = object$htmt_reference,
    construct_order = nomo_validity_construct_order(object),
    fornell_larcker_requested = object$fornell_larcker_requested,
    fornell_larcker = object$fornell_larcker,
    fornell_larcker_pairs = object$fornell_larcker_pairs,
    fornell_larcker_reason = object$fornell_larcker_reason,
    fit_context = object$fit_context,
    references = object$references,
    decision_log = object$decision_log
  )
  class(out) <- c("summary_nomo_validity", "list")
  out
}


#' @rdname printing
#' @export
print.summary_nomo_validity <- function(x, digits = NULL, ...) {
  nomo_present_local_digits(digits)
  nomo_present_header("nomo_validity", "Convergent and discriminant evidence",
                      summary = TRUE)
  # A summary saved before fixed correlations were set apart has none listed.
  fixed <- x$fixed_pairs
  nomo_validity_present_facts(
    nomo_lavaan_cases_fact(x), x$construct_order, x$ngroups, x$nlevels, x$ave_reference,
    x$htmt_reference, x$convergent, x$discriminant, fixed = NROW(fixed)
  )
  nomo_validity_present_intervals(x$ci_status, x$discriminant, x$htmt_reference)

  nomo_present_section("Convergent evidence by construct")
  if (nrow(x$convergent)) {
    show <- x$convergent
    show$flag <- nomo_present_status(show$signal)
    ave_ref <- x$ave_reference
    nomo_present_table(
      show,
      nomo_present_drop_constant(c(
        "Construct" = "construct", "Block" = "block", "AVE" = "AVE",
        "Min |loading|" = "min_abs_loading", "Median |loading|" = "median_abs_loading",
        "Loadings flagged" = "n_loading_review", "Flag" = "flag"
      ), "Block", show$block),
      formats = list(
        AVE = function(v) nomo_present_stat(v, "reliability", reference = ave_ref),
        min_abs_loading = function(v) nomo_present_stat(v, "loading"),
        median_abs_loading = function(v) nomo_present_stat(v, "loading")
      ),
      more = "nomo_table(x, \"convergent\")",
      keep = c(nomo_present_keep, "AVE", "Loadings flagged")
    )
    if (x$ngroups > 1L || x$nlevels > 1L) {
      nomo_present_text(
        "Loading summaries are left out rather than pooled across groups or levels.",
        indent = 2L
      )
    }
  } else {
    nomo_present_text("No convergent summary is available.", indent = 2L)
  }

  nomo_present_section("Construct separation")
  kept <- character()
  if (nrow(x$discriminant)) {
    show <- x$discriminant
    show$interval <- nomo_present_ci(show$latent_r_ci_lower, show$latent_r_ci_upper, kind = "r")
    show$flag <- nomo_present_status(show$signal)
    htmt <- function(v) nomo_present_stat(v, "htmt", reference = x$htmt_reference)
    columns <- c(
      "Construct 1" = "construct_1", "Construct 2" = "construct_2",
      "Block" = "block", "Latent r" = "latent_r", "95% CI" = "interval",
      "HTMT2" = "HTMT2", "HTMT" = "HTMT", "Flag" = "flag"
    )
    # A bootstrap interval follows its value, with its own level in the
    # heading. On a narrow console the one of the leading ratio stays longest.
    for (method in Filter(function(m) nomo_validity_has_interval(show, m), c("HTMT", "HTMT2"))) {
      cell <- paste0(method, "_interval")
      show[[cell]] <- nomo_validity_interval_cell(
        show[[paste0(method, "_ci_lower")]], show[[paste0(method, "_ci_upper")]],
        x$htmt_reference
      )
      heading <- paste(method, nomo_present_ci_label(x$ci_status$level))
      columns <- append(columns, stats::setNames(cell, heading), match(method, columns))
      kept <- heading
    }
    nomo_present_table(
      show,
      nomo_present_drop_constant(columns, "Block", show$block),
      formats = list(latent_r = function(v) nomo_present_stat(v, "r"), HTMT2 = htmt,
                     HTMT = htmt),
      more = "nomo_table(x, \"discriminant\")",
      keep = c(nomo_present_keep, "Construct 2", "Latent r", "HTMT2"),
      # A ratio that no pair has keeps its column when it was requested and a
      # note or a flag explains its "--" (#207).
      keep_empty = if (NROW(x$htmt_apart)) {
        x$htmt_status$method[x$htmt_status$requested]
      } else {
        Filter(function(m) any(is.nan(show[[m]])), c("HTMT2", "HTMT"))
      },
      keep_if_room = kept
    )
    apart <- nomo_validity_apart_note(x, show)
    if (nzchar(apart)) nomo_present_text(apart, indent = 2L)
    beyond <- pmax(abs(show$latent_r_ci_lower), abs(show$latent_r_ci_upper)) > 1
    if (any(beyond, na.rm = TRUE)) {
      nomo_present_text(
        "An interval that runs past 1 is lavaan's symmetric interval; a ",
        "correlation cannot reach 1, and the limit beyond the reference is what ",
        "flags the pair.",
        indent = 2L
      )
    }
    beside <- x$latent_beside
    if (length(beside)) {
      n <- length(beside)
      nomo_present_text(
        paste(beside, collapse = ", "), " ", nomo_present_noun(n, "is", "are"),
        " not flagged: ", nomo_present_noun(n, "its HTMT-family value is", "their HTMT-family values are"),
        " within the reference, although ",
        nomo_present_noun(n, "its latent correlation", "their latent correlations"),
        " could exceed it. The flag follows HTMT2 or HTMT, and the latent ",
        "correlation only where neither was computed.",
        indent = 2L
      )
    }
  } else if (!NROW(fixed)) {
    nomo_present_text("No pairwise construct-separation summary is available.", indent = 2L)
  }
  # A correlation the model fixes is named as fixed, in the words the CFA
  # summary uses, and is not tabled as an estimate (#145).
  if (NROW(fixed)) {
    nomo_cfa_present_fixed(fixed, estimated = any(is.finite(x$discriminant[["latent_r"]])),
                           labels = fixed$label)
  }

  unavailable <- x$htmt_status[
    x$htmt_status$requested & !x$htmt_status$available,
    , drop = FALSE
  ]
  # When items never observed together are the only reason, the note under the
  # table has given it.
  noted <- NROW(x$htmt_apart) > 0L && !any(x$htmt_status$available) &&
    length(unique(unavailable$reason)) == 1L
  if (nrow(unavailable) && !noted) {
    nomo_present_section(if (identical(x$htmt_applicable, FALSE)) {
      "HTMT-family values not defined"
    } else {
      "HTMT-family values not computed"
    })
    nomo_present_bullets(paste0(unavailable$method, ": ", unavailable$reason))
  }

  if (isTRUE(x$fornell_larcker_requested)) {
    nomo_present_section("Fornell-Larcker comparison (legacy, supporting only)")
    pairs <- x$fornell_larcker_pairs
    if (is.data.frame(pairs) && nrow(pairs)) {
      pairs <- nomo_validity_orient_pairs(pairs, x$construct_order)
      pairs$flag <- nomo_present_status(pairs$attention)
      # Root AVE is compared with |r|, so both print as correlations do.
      nomo_present_table(
        pairs,
        c("Construct 1" = "construct_1", "Construct 2" = "construct_2",
          "|Latent r|" = "abs_latent_correlation", "Smaller root AVE" = "min_sqrt_ave",
          "Flag" = "flag"),
        formats = list(
          abs_latent_correlation = function(v) nomo_present_stat(v, "r"),
          min_sqrt_ave = function(v) nomo_present_stat(v, "r")
        ),
        more = "summary(x)$fornell_larcker_pairs",
        keep = c(nomo_present_keep, "Construct 2", "|Latent r|", "Smaller root AVE")
      )
    } else {
      nomo_present_text(x$fornell_larcker_reason, indent = 2L)
    }
  }

  # Each flag in full, as the decision log explains it. The note under the
  # separation table has said why a pair has no value. Its log row is for review,
  # but it is not a flag of the pair, which the table shows without one (#207).
  log <- x$decision_log
  log <- log[!log$metric %in% c("htmt_no_joint_cases", "latent_no_joint_cases"), , drop = FALSE]
  unit <- gsub(" vs ", " vs. ", log$object, fixed = TRUE)
  unit[unit == "measurement_model"] <- ""
  nomo_present_flagged(unit = unit, status = log$severity, text = log$observation)

  boot <- length(kept) > 0L
  key <- c(
    AVE = "Average variance extracted, the mean share of its indicators' variance a construct explains",
    "|loading|" = "Absolute standardized loading",
    "Latent r" = "Correlation between two constructs in the CFA",
    CI = if (boot) {
      "Confidence interval: lavaan's for the latent r, percentile bootstrap for an HTMT-family value"
    } else {
      "Confidence interval, as lavaan computes it"
    },
    HTMT2 = "Heterotrait-monotrait ratio with geometric means (Roemer et al., 2021)",
    HTMT = "Heterotrait-monotrait ratio (Henseler et al., 2015)",
    "Root AVE" = "Square root of AVE, which the Fornell-Larcker comparison sets against |r|"
  )
  # AVE and the HTMT family are named in the closing paragraph whatever the
  # tables show, so they are always defined.
  pairs <- x$fornell_larcker_pairs
  shown <- c(
    AVE = TRUE,
    "|loading|" = any(is.finite(x$convergent[["min_abs_loading"]])),
    "Latent r" = any(is.finite(x$discriminant[["latent_r"]])),
    CI = boot || any(is.finite(x$discriminant[["latent_r_ci_lower"]])),
    HTMT2 = TRUE,
    HTMT = TRUE,
    "Root AVE" = isTRUE(x$fornell_larcker_requested) && is.data.frame(pairs) && nrow(pairs) > 0L
  )
  nomo_present_key(key[shown])

  cat("\n")
  nomo_present_text(
    "Standardized loadings and AVE address convergent evidence; latent ",
    "correlations and HTMT-family statistics address construct separation. ",
    "These are complementary questions, not interchangeable pass/fail tests."
  )
  nomo_present_pointer(
    c("nomo_table(x, \"discriminant\")", "nomo_table(x, \"decision_log\")"),
    c("every value", "the reasoning behind each flag")
  )
  invisible(x)
}


#' Plot convergent or discriminant validity evidence
#'
#' @param x A `nomo_validity` object.
#' @param type Plot type: `"ave"` or `"discriminant"`. The discriminant plot
#'   draws each pair at the value that sets its flag: HTMT2, HTMT when HTMT2
#'   was not computed, and the latent correlation with its interval when
#'   neither was. HTMT2 and HTMT have their bootstrap interval when
#'   [nomo_validity()] was given `ci = "bootstrap"`. An infinite ratio is drawn
#'   at the right edge and labeled `Inf`. A pair without a value, or whose
#'   ratio is undefined, is not drawn, and the caption names it.
#' @param ... Unused.
#' @return A `ggplot2` object. The conceptual 0-to-1 coefficient range is shown
#'   by default and expands only if an empirical value lies outside it. Each
#'   point's shape and color show its flag, the same flag as in `summary()` and
#'   [nomo_table()], with a legend whenever a point is flagged.
#'
#' @examples
#' fit <- nomo_cfa(
#'   "Agency =~ ag1 + ag2 + ag3 + ag4\nPersistence =~ pe1 + pe2 + pe3 + pe4",
#'   data = nomo_demo_network, modification_indices = FALSE
#' )
#' val <- nomo_validity(fit)
#' p <- plot(val, type = "ave")
#' p <- plot(val, type = "discriminant")
#' @export
plot.nomo_validity <- function(x, type = c("ave", "discriminant"), ...) {
  type <- nomo_match_arg(type)

  if (type == "ave") {
    dat <- x$ave
    dat <- dat[is.finite(dat$estimate), , drop = FALSE]
    if (!nrow(dat)) stop("No finite AVE estimates are available to plot.", call. = FALSE)

    dat$construct <- factor(dat$construct, levels = rev(unique(dat$construct)))
    dat$flag <- nomo_plot_status(dat$attention)
    ref <- x$ave_reference
    p <- ggplot2::ggplot(
      dat, ggplot2::aes(x = estimate, y = construct, shape = flag, colour = flag)
    ) +
      ggplot2::geom_vline(xintercept = ref, linetype = 2) +
      ggplot2::geom_point(size = 3) +
      nomo_plot_status_scales(dat$flag) +
      ggplot2::scale_x_continuous(labels = nomo_plot_bounded_labels) +
      ggplot2::coord_cartesian(xlim = nomo_plot_x_limits(dat$estimate)) +
      nomo_plot_labs(
        title = "Convergent evidence: AVE",
        subtitle = paste0(
          "Dashed line = review reference (", nomo_present_stat(ref, "reliability"),
          "). Item loadings remain in the CFA plot."
        ),
        x = "Average variance extracted (AVE)",
        y = NULL,
        caption = "AVE is convergent-validity evidence, not reliability."
      ) +
      ggplot2::theme_minimal()

    if (length(unique(dat$block)) > 1L) {
      p <- p + ggplot2::facet_wrap(stats::as.formula("~ block"))
    }
    return(p)
  }

  # Each pair is drawn at the value that sets its flag, with the flag the
  # summary and nomo_table() show: HTMT2, HTMT where HTMT2 is missing, and the
  # latent correlation with its interval where neither was computed (#145).
  dat <- nomo_validity_discriminant_table(x)
  if (!nrow(dat)) {
    stop(
      "No construct pairs are available to plot; inspect `x$latent_correlations` ",
      "and `x$htmt_status`.",
      call. = FALSE
    )
  }
  dat$source <- ifelse(nomo_validity_has_ratio(dat$HTMT2), "HTMT2",
                       ifelse(nomo_validity_has_ratio(dat$HTMT), "HTMT", "latent r"))
  dat$estimate <- ifelse(dat$source == "HTMT2", dat$HTMT2,
                         ifelse(dat$source == "HTMT", dat$HTMT, dat$latent_r))
  dat$pair <- paste(dat$construct_1, dat$construct_2, sep = " vs. ")
  missing <- dat[is.na(dat$estimate), , drop = FALSE]
  dat <- dat[!is.na(dat$estimate), , drop = FALSE]
  undefined <- is.nan(missing$estimate)
  if (!nrow(dat) && any(undefined)) {
    stop(
      missing$source[undefined][[1L]], " is undefined for ",
      nomo_validity_name_pairs(unique(missing$pair[undefined])),
      " (zero divided by zero), so there is no value to plot; see `summary(x)`.",
      call. = FALSE
    )
  }
  if (!nrow(dat)) {
    stop(
      "No HTMT-family value or latent correlation is available to plot; inspect ",
      "`x$htmt_status` and `x$latent_correlations`.",
      call. = FALSE
    )
  }

  sources <- intersect(c("HTMT2", "HTMT", "latent r"), dat$source)
  latent <- dat$source == "latent r"
  # With mixed sources, the pairs read from the latent correlation say so.
  if (length(sources) > 1L) dat$pair[latent] <- paste0(dat$pair[latent], " (latent r)")
  # An infinite ratio has no place on the axis, so its label gives the value
  # (#207).
  infinite <- is.infinite(dat$estimate)
  dat$pair[infinite] <- paste0(dat$pair[infinite], " (", dat$source[infinite], " = Inf)")
  dat$pair <- factor(dat$pair, levels = rev(unique(dat$pair)))
  dat$flag <- nomo_plot_status(dat$signal)
  dat$ci_lower <- ifelse(latent, dat$latent_r_ci_lower, NA_real_)
  dat$ci_upper <- ifelse(latent, dat$latent_r_ci_upper, NA_real_)
  for (method in Filter(function(m) nomo_validity_has_interval(dat, m), c("HTMT2", "HTMT"))) {
    rows <- dat$source == method
    dat$ci_lower[rows] <- dat[[paste0(method, "_ci_lower")]][rows]
    dat$ci_upper[rows] <- dat[[paste0(method, "_ci_upper")]][rows]
  }
  # A bar with an infinite limit is drawn to the edge of the panel.
  intervals <- dat[!is.na(dat$ci_lower) & !is.na(dat$ci_upper), , drop = FALSE]

  ref <- x$htmt_reference
  only_latent <- identical(sources, "latent r")
  kind <- if (only_latent) "r" else "htmt"
  # A negative latent correlation is read by its size, so the reference is
  # drawn on both sides.
  lines <- if (any(dat$estimate[latent] < 0)) c(-ref, ref) else ref
  subtitle <- paste0("Dashed line = review reference (", nomo_present_stat(ref, kind, given = TRUE), ").")
  if (any(intervals$source == "latent r")) {
    subtitle <- paste(
      subtitle,
      "Bars = 95% confidence interval of latent r; its limit farthest from zero",
      "is compared with the reference."
    )
  }
  ratios <- intersect(c("HTMT2", "HTMT"), intervals$source)
  if (length(ratios)) {
    subtitle <- paste(
      subtitle,
      sprintf("Bars = %s percentile bootstrap interval of %s; the flag follows the estimate.",
              sub(" CI$", "", nomo_present_ci_label(x$ci_level)), nomo_present_or(ratios, "and"))
    )
  }
  caption <- "Values past the line prompt investigation; they do not mandate merging."
  if (any(is.infinite(intervals$ci_upper))) {
    caption <- paste(caption, "A bar that runs to the edge has no finite upper limit.")
  }
  for (method in unique(dat$source[infinite])) {
    caption <- paste0(
      caption, " A point at the right edge: ", method, " ",
      nomo_validity_not_finite_text(method, Inf), "."
    )
  }
  # Why a pair is drawn at its latent correlation, or not at all.
  apart <- x$htmt_apart
  if (NROW(apart)) {
    one <- nrow(apart) == 1L
    caption <- paste0(
      caption, " ",
      nomo_validity_name_pairs(paste(apart$construct_1, apart$construct_2, sep = " vs. ")),
      if (one) " has no " else " have no ",
      nomo_present_or(x$htmt_status$method[x$htmt_status$requested]), ": some of ",
      if (one) "its" else "their", " items were never answered by the same person."
    )
  }
  for (rows in split(missing, undefined)) {
    caption <- paste0(
      caption, " Not drawn: ", paste(unique(rows$pair), collapse = ", "),
      if (is.nan(rows$estimate[[1L]])) {
        paste0(", whose ", rows$source[[1L]], " is undefined.")
      } else {
        ", with no value computed."
      }
    )
  }
  label <- nomo_validity_capitalize(nomo_present_or(sources))

  p <- ggplot2::ggplot(dat, ggplot2::aes(x = estimate, y = pair)) +
    ggplot2::geom_vline(xintercept = lines, linetype = 2) +
    ggplot2::geom_segment(
      data = intervals,
      ggplot2::aes(x = ci_lower, xend = ci_upper, y = pair, yend = pair),
      colour = "grey60", linewidth = 0.7
    ) +
    ggplot2::geom_point(ggplot2::aes(shape = flag, colour = flag), size = 3) +
    nomo_plot_status_scales(dat$flag) +
    # The bars are drawn first and may lack a pair, which would then go last.
    ggplot2::scale_y_discrete(limits = levels(dat$pair)) +
    ggplot2::coord_cartesian(
      xlim = nomo_plot_x_limits(c(dat$estimate, intervals$ci_lower, intervals$ci_upper)),
      # A point on the edge of the panel is drawn whole.
      clip = if (any(infinite)) "off" else "on"
    ) +
    nomo_plot_labs(
      title = paste0("Construct separation: ", nomo_present_or(sources, "and")),
      subtitle = subtitle,
      x = label,
      y = NULL,
      caption = caption
    ) +
    ggplot2::theme_minimal()
  if (only_latent) {
    p <- p + ggplot2::scale_x_continuous(labels = nomo_plot_bounded_labels)
  }

  if (length(unique(dat$block)) > 1L) {
    p <- p + ggplot2::facet_wrap(stats::as.formula("~ block"))
  }
  p
}

utils::globalVariables(c(
  "estimate", "construct", "flag", "block", "pair", "ci_lower", "ci_upper"
))
