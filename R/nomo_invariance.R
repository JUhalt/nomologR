# Measurement invariance -------------------------------------------------------

nomo_invariance_sequences <- function(ordered = character(),
                                      category_table = NULL) {
  if (!length(ordered)) {
    return(list(
      sequence = c("configural", "metric", "scalar", "strict"),
      constraints = list(
        configural = character(),
        metric = "loadings",
        scalar = c("loadings", "intercepts"),
        strict = c("loadings", "intercepts", "residuals")
      ),
      type = "continuous",
      identification_note = paste(
        "Continuous indicators use the conventional configural, metric,",
        "scalar, and strict sequence."
      )
    ))
  }

  if (is.null(category_table) || !nrow(category_table)) {
    stop("Ordered indicators require observed category information.", call. = FALSE)
  }

  counts <- category_table$categories

  if (any(counts == 2L)) {
    return(list(
      sequence = c("configural", "strong", "strict"),
      constraints = list(
        configural = character(),
        strong = c("thresholds", "loadings", "intercepts"),
        strict = c("thresholds", "loadings", "intercepts", "residuals")
      ),
      type = if (all(counts == 2L)) {
        "ordered_binary"
      } else {
        "ordered_with_binary"
      },
      identification_note = paste(
        "At least one binary indicator is present. Under Wu-Estabrook",
        "identification, threshold, loading, and intercept restrictions cannot",
        "be treated as independent sequential tests for binary indicators, so",
        "the first equality step is labeled strong and imposes them together."
      )
    ))
  }

  if (any(counts == 3L)) {
    return(list(
      sequence = c("configural", "metric", "scalar", "strict"),
      constraints = list(
        configural = character(),
        metric = c("thresholds", "loadings"),
        scalar = c("thresholds", "loadings", "intercepts"),
        strict = c("thresholds", "loadings", "intercepts", "residuals")
      ),
      type = if (all(counts == 3L)) {
        "ordered_three_category"
      } else {
        "ordered_with_three_category"
      },
      identification_note = paste(
        "At least one three-category indicator is present. Threshold equality",
        "is required for identification and is therefore imposed together with",
        "the loading-equality step rather than presented as an independent",
        "threshold-invariance test."
      )
    ))
  }

  list(
    sequence = c("configural", "thresholds", "metric", "scalar", "strict"),
    constraints = list(
      configural = character(),
      thresholds = "thresholds",
      metric = c("thresholds", "loadings"),
      scalar = c("thresholds", "loadings", "intercepts"),
      strict = c("thresholds", "loadings", "intercepts", "residuals")
    ),
    type = "ordered_polytomous",
    identification_note = paste(
      "Threshold invariance is evaluated before loading invariance under",
      "Wu-Estabrook identification because all declared ordered indicators",
      "have at least four observed categories."
    )
  )
}


# The completed levels as a path for print(), summary() and nomo_run()'s key
# evidence; "none" when the first level failed, since completed_levels holds
# only converged levels (#145).
nomo_invariance_level_path <- function(levels) {
  if (length(levels)) paste(levels, collapse = " -> ") else "none"
}


# Appended to an error that arises only because indicators are ordered, when
# some were detected from their storage rather than named in `ordered`: the
# ordered sequence, the std.lv requirement and the estimator limits would
# otherwise come with no word on why they apply (#145).
nomo_invariance_detected_note <- function(detected) {
  if (!length(detected)) return("")
  n <- length(detected)
  sprintf(
    " %s %s stored as %s and modeled as ordered; convert %s to numeric to model %s as continuous.",
    nomo_present_or(detected, "and"),
    nomo_present_noun(n, "is", "are"),
    nomo_present_noun(n, "an ordered factor", "ordered factors"),
    nomo_present_noun(n, "it", "them"),
    nomo_present_noun(n, "it", "them")
  )
}


nomo_invariance_validate_levels <- function(levels, sequence, note = "") {
  if (is.null(levels)) return(sequence)

  if (!is.character(levels) || !length(levels) || anyNA(levels)) {
    stop("`levels` must be NULL or a non-empty character vector.", call. = FALSE)
  }

  levels <- tolower(trimws(levels))
  if (any(!levels %in% sequence) || anyDuplicated(levels)) {
    stop(
      sprintf(
        "`levels` may contain only: %s.%s",
        paste(sequence, collapse = ", "),
        note
      ),
      call. = FALSE
    )
  }

  expected <- sequence[seq_along(levels)]
  if (!identical(levels, expected)) {
    stop(
      paste0(
        "`levels` must form an ordered prefix of ",
        paste(sequence, collapse = " -> "),
        ".",
        note
      ),
      call. = FALSE
    )
  }

  levels
}


nomo_invariance_ordered_categories <- function(data, ordered) {
  if (!length(ordered)) {
    return(tibble::tibble(
      item = character(),
      categories = integer()
    ))
  }

  categories <- vapply(
    ordered,
    function(item) {
      x <- data[[item]]
      x <- x[!is.na(x)]
      length(unique(x))
    },
    integer(1)
  )

  tibble::tibble(
    item = ordered,
    categories = unname(categories)
  )
}


nomo_invariance_validate_ordered_categories <- function(category_table) {
  if (!nrow(category_table)) return(invisible(TRUE))

  if (any(category_table$categories < 2L)) {
    bad <- category_table$item[category_table$categories < 2L]
    stop(
      sprintf(
        "Ordered indicator(s) have fewer than two observed categories: %s.",
        paste(bad, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


nomo_invariance_first_measure <- function(measures, candidates) {
  if (!length(measures)) return(NA_real_)

  for (candidate in candidates) {
    if (candidate %in% names(measures)) {
      value <- suppressWarnings(as.numeric(measures[[candidate]])[1L])
      if (length(value) && is.finite(value)) return(value)
    }
  }

  NA_real_
}


# The version of each fit statistic shown, one for every level (#145): the
# chi-square, its df, and its p value are scaled where every fitted level has a
# scaled test, and CFI and RMSEA are robust, else scaled, else standard, as
# every fitted level reports them. Chosen level by level, a change in CFI could
# compare a robust value with a standard one. Named by fit_evidence column.
nomo_invariance_fit_variants <- function(fit_measures) {
  measured <- Filter(length, fit_measures)
  available <- function(candidate) {
    length(measured) > 0L && all(vapply(measured, function(m) {
      is.finite(nomo_invariance_first_measure(m, candidate))
    }, logical(1)))
  }
  pick <- function(candidates) {
    found <- Filter(available, candidates)
    if (length(found)) found[[1L]] else candidates[[length(candidates)]]
  }
  scaled <- identical(pick(c("chisq.scaled", "chisq")), "chisq.scaled")
  c(
    chisq = if (scaled) "chisq.scaled" else "chisq",
    df = if (scaled) "df.scaled" else "df",
    pvalue = if (scaled) "pvalue.scaled" else "pvalue",
    cfi = pick(c("cfi.robust", "cfi.scaled", "cfi")),
    rmsea = pick(c("rmsea.robust", "rmsea.scaled", "rmsea")),
    srmr = "srmr"
  )
}


# The fit evidence in the versions chosen above, with each change recomputed
# from them. A change is shown only where both levels converged, and fitting
# stops at the first level that does not, so the level before is the row above.
nomo_invariance_apply_variants <- function(evidence, fit_measures, variants) {
  if (!NROW(evidence)) return(evidence)
  for (column in names(variants)) {
    evidence[[column]] <- vapply(evidence$level, function(level) {
      nomo_invariance_first_measure(fit_measures[[level]], variants[[column]])
    }, numeric(1), USE.NAMES = FALSE)
  }
  n <- nrow(evidence)
  if (n > 1L) {
    now <- seq.int(2L, n)
    both <- evidence$converged[now] %in% TRUE & evidence$converged[now - 1L] %in% TRUE
    for (index in c("cfi", "rmsea", "srmr")) {
      change <- evidence[[index]][now] - evidence[[index]][now - 1L]
      evidence[[paste0("delta_", index)]][now] <- ifelse(both, change, NA_real_)
    }
  }
  evidence
}


# The cases the models used (#145). lavaan deletes incomplete cases listwise
# unless `missing` says otherwise, and the output had shown no sample size at
# all. Every level fits the same variables to the same rows, so the first
# fitted level gives the count, and each group's across groups.
nomo_invariance_cases <- function(fits, data_n) {
  fit <- Find(Negate(is.null), fits)
  inspect <- function(what) {
    if (is.null(fit)) return(NULL)
    tryCatch(lavaan::lavInspect(fit, what), error = function(e) NULL)
  }
  nobs <- inspect("nobs")
  nobs <- if (is.numeric(nobs) && length(nobs)) as.integer(nobs) else NA_integer_
  labels <- as.character(inspect("group.label"))
  list(
    data_n = as.integer(data_n),
    n_used = sum(nobs),
    group_n = if (length(labels) > 1L && length(labels) == length(nobs)) {
      tibble::tibble(group = labels, n = nobs)
    }
  )
}


# lavaan's warning or error as a sentence for the log: its whitespace
# collapsed and the internal function name it starts with removed. Its
# jargon is spelled out ("ov variances" reads "observed-variable variances";
# guide point 23), its capitals and exclamation marks are calmed ("has NOT
# been found!" reads "has not been found."; guide point 18), and it ends with
# a period, so a recommendation can follow it (#145). With `period = FALSE`,
# for messages joined into one sentence, it ends without one.
nomo_invariance_warning_text <- function(x, period = TRUE) {
  x <- trimws(gsub("\\s+", " ", x))
  x <- sub("^lavaan( WARNING| ERROR)?(->[A-Za-z0-9_.]+\\(\\))?:\\s*", "", x)
  # A whole word only: "ov.names" and "cov.lv" are R names and stay as written.
  word <- function(w) sprintf("(?<![[:alnum:]_.])%s(?![[:alnum:]_.])", w)
  spelled <- c(ov = "observed-variable", lv = "latent-variable",
               ovs = "observed variables", lvs = "latent variables")
  for (w in names(spelled)) x <- gsub(word(w), spelled[[w]], x, perl = TRUE)
  x <- gsub(word("(NOT|ALL|ONLY|NEVER|NO)"), "\\L\\1", x, perl = TRUE)
  # "!=" is code and stays.
  x <- gsub("!(?=\\s|$)", ".", x, perl = TRUE)
  x <- sub("[[:space:];:,.]+$", "", x)
  if (isTRUE(period)) x <- ifelse(nzchar(x) & !grepl("[?]$", x), paste0(x, "."), x)
  x
}


# `measures` are the level's lavaan fit measures, which the caller computes
# once and keeps with the result (#183).
nomo_invariance_fit_row <- function(level,
                                    constraints,
                                    fit,
                                    warnings = character(),
                                    error = NULL,
                                    partial_requested = character(),
                                    measures = numeric()) {
  partial_label <- if (length(partial_requested)) {
    paste(partial_requested, collapse = "; ")
  } else {
    ""
  }

  if (is.null(fit)) {
    return(
      tibble::tibble(
        level = level,
        constraints = if (length(constraints)) {
          paste(constraints, collapse = ", ")
        } else {
          "none"
        },
        partial_requested = partial_label,
        status = "fit_error",
        converged = FALSE,
        chisq = NA_real_,
        df = NA_real_,
        pvalue = NA_real_,
        cfi = NA_real_,
        rmsea = NA_real_,
        srmr = NA_real_,
        delta_cfi = NA_real_,
        delta_rmsea = NA_real_,
        delta_srmr = NA_real_,
        lrt_chisq = NA_real_,
        lrt_df = NA_real_,
        lrt_p = NA_real_,
        warnings = paste(warnings, collapse = " | "),
        error = if (is.null(error)) "" else as.character(error)
      )
    )
  }

  converged <- isTRUE(tryCatch(
    lavaan::lavInspect(fit, "converged"),
    error = function(e) FALSE
  ))

  tibble::tibble(
    level = level,
    constraints = if (length(constraints)) {
      paste(constraints, collapse = ", ")
    } else {
      "none"
    },
    partial_requested = partial_label,
    status = if (converged) "estimated" else "not_converged",
    converged = converged,
    chisq = nomo_invariance_first_measure(
      measures,
      c("chisq.scaled", "chisq")
    ),
    df = nomo_invariance_first_measure(
      measures,
      c("df.scaled", "df")
    ),
    pvalue = nomo_invariance_first_measure(
      measures,
      c("pvalue.scaled", "pvalue")
    ),
    cfi = nomo_invariance_first_measure(
      measures,
      c("cfi.robust", "cfi.scaled", "cfi")
    ),
    rmsea = nomo_invariance_first_measure(
      measures,
      c("rmsea.robust", "rmsea.scaled", "rmsea")
    ),
    srmr = nomo_invariance_first_measure(
      measures,
      "srmr"
    ),
    delta_cfi = NA_real_,
    delta_rmsea = NA_real_,
    delta_srmr = NA_real_,
    lrt_chisq = NA_real_,
    lrt_df = NA_real_,
    lrt_p = NA_real_,
    warnings = paste(warnings, collapse = " | "),
    error = ""
  )
}


nomo_invariance_lrt <- function(previous_fit, current_fit) {
  warnings <- character()

  tab <- tryCatch(
    withCallingHandlers(
      as.data.frame(lavaan::lavTestLRT(previous_fit, current_fit)),
      warning = function(w) {
        warnings <<- unique(c(warnings, conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) NULL
  )

  if (is.null(tab) || nrow(tab) < 2L) {
    return(list(
      chisq = NA_real_,
      df = NA_real_,
      p = NA_real_,
      warnings = warnings
    ))
  }

  last <- tab[nrow(tab), , drop = FALSE]
  nms <- names(last)

  pick <- function(pattern) {
    hit <- grep(pattern, nms, ignore.case = TRUE)
    if (!length(hit)) return(NA_real_)
    value <- suppressWarnings(as.numeric(last[[hit[[1L]]]])[1L])
    if (!length(value) || !is.finite(value)) NA_real_ else value
  }

  list(
    chisq = pick("chisq.*diff|diff.*chisq"),
    df = pick("^df.*diff|diff.*df"),
    p = pick("pr\\(>chisq\\)|p.*value|pvalue"),
    warnings = warnings
  )
}


nomo_invariance_add_comparison <- function(current_row,
                                           previous_row,
                                           previous_fit,
                                           current_fit) {
  current_row$delta_cfi <- current_row$cfi - previous_row$cfi
  current_row$delta_rmsea <- current_row$rmsea - previous_row$rmsea
  current_row$delta_srmr <- current_row$srmr - previous_row$srmr

  lrt <- nomo_invariance_lrt(previous_fit, current_fit)
  current_row$lrt_chisq <- lrt$chisq
  current_row$lrt_df <- lrt$df
  current_row$lrt_p <- lrt$p

  list(row = current_row, warnings = lrt$warnings)
}


# A release in lavaan syntax, parsed as semTools parses `group.partial`.
nomo_invariance_parse_release <- function(release) {
  rows <- tryCatch(
    lavaan::lavParseModelString(release, as.data.frame. = TRUE),
    error = function(e) NULL
  )
  if (!NROW(rows)) {
    stop(
      sprintf(
        paste0(
          "Release `%s` is not lavaan parameter syntax such as `F =~ x2`, ",
          "`x3 ~ 1`, `u2 | t1`, or `x1 ~~ x1`."
        ),
        release
      ),
      call. = FALSE
    )
  }
  rows
}


# The model's loadings, as factor and item, against which releases are checked.
# A model lavaan cannot parse is left to lavaan, which explains the error.
nomo_invariance_model_structure <- function(model) {
  pt <- lavaan::lavaanify(model)
  loadings <- pt[pt$op == "=~", , drop = FALSE]
  tibble::tibble(factor = loadings$lhs, item = loadings$rhs)
}


# Each release must name a parameter of `model` that some level holds equal
# (#145): semTools ignores a release that matches nothing, which had left the
# model fully constrained while the fit table, summary, and log reported the
# release. A release applies from the level that first holds its parameter type
# equal. Declared earlier, it changes nothing before that level, so it is
# moved there and the log says so. Declared later, the level before would hold
# the parameter equal and the next free it, so the two models would not be
# nested and their difference test would be invalid; that is an error.
# Returns the releases at the levels they apply from, and the declared levels.
nomo_invariance_validate_partial <- function(partial, sequence_info, structure,
                                             hint = "") {
  if (is.null(partial)) return(list(partial = NULL, declared = NULL))

  if (!inherits(partial, "nomo_partial")) {
    stop("`partial` must be NULL or an object created by `nomo_partial()`.", call. = FALSE)
  }

  sequence <- sequence_info$sequence
  bad <- setdiff(unique(partial$releases$level), sequence)
  if (length(bad)) {
    stop(
      sprintf(
        paste0(
          "Partial-invariance release level(s) are not part of this model's ",
          "sequence: %s."
        ),
        paste(bad, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  types <- c("=~" = "loadings", "~1" = "intercepts", "|" = "thresholds",
             "~~" = "residuals")
  nouns <- c(loadings = "a loading", intercepts = "an intercept",
             thresholds = "a threshold", residuals = "a residual variance")
  indicators <- setdiff(structure$item, structure$factor)
  declared <- partial$releases$level

  for (i in seq_len(nrow(partial$releases))) {
    release <- partial$releases$syntax[[i]]
    rows <- nomo_invariance_parse_release(release)
    named <- ifelse(
      rows$op == "=~",
      paste(rows$lhs, rows$rhs) %in% paste(structure$factor, structure$item),
      rows$lhs %in% indicators & (rows$op != "~~" | rows$rhs == rows$lhs)
    )
    type <- unique(unname(types[rows$op]))
    if (anyNA(type) || length(type) != 1L || !all(named)) {
      stop(
        sprintf(
          paste0(
            "Release `%s` does not name a loading (`F =~ x2`), intercept ",
            "(`x3 ~ 1`), threshold (`u2 | t1`), or residual variance ",
            "(`x1 ~~ x1`) of an indicator in `model`, the parameters the ",
            "levels hold equal.%s"
          ),
          release, hint
        ),
        call. = FALSE
      )
    }

    holds <- vapply(
      sequence,
      function(level) type %in% sequence_info$constraints[[level]],
      logical(1)
    )
    if (!any(holds)) {
      stop(
        sprintf(
          "Release `%s` frees %s, and no level of this sequence holds %s equal.",
          release, nouns[[type]], type
        ),
        call. = FALSE
      )
    }
    first <- sequence[holds][[1L]]
    if (match(declared[[i]], sequence) > match(first, sequence)) {
      stop(
        sprintf(
          paste0(
            "Release `%s` frees %s, and %s are first held equal at the %s ",
            "level, so declare it at %s rather than %s: released only from %s ",
            "on, the %s model would not be nested in the model before it."
          ),
          release, nouns[[type]], type, first, first, declared[[i]],
          declared[[i]], declared[[i]]
        ),
        call. = FALSE
      )
    }
    partial$releases$level[[i]] <- first
  }

  list(partial = partial, declared = declared)
}


# semTools ignores a release it cannot apply, such as a marker loading fixed at
# 1 or a threshold fixed for identification. So each release applied at a level
# must free a parameter in the generated syntax: one estimated in some group or
# occasion and not labeled equal across them (#145). `names_map` gives, across
# occasions, each item's and factor's names in the fitted model.
nomo_invariance_check_releases <- function(syntax, releases, level, ngroups,
                                           names_map = NULL,
                                           parameterization = NULL) {
  if (!length(releases)) return(invisible(TRUE))
  # Without ordered indicators there is no parameterization to pass.
  args <- list(syntax, ngroups = ngroups)
  args$parameterization <- parameterization
  pt <- suppressWarnings(do.call(lavaan::lavaanify, args))
  expand <- function(name) {
    if (name %in% names(names_map)) names_map[[name]] else name
  }
  for (release in releases) {
    rows <- nomo_invariance_parse_release(release)
    freed <- vapply(seq_len(nrow(rows)), function(i) {
      hit <- pt$op == rows$op[[i]] &
        pt$lhs %in% expand(rows$lhs[[i]]) &
        pt$rhs %in% expand(rows$rhs[[i]]) &
        (rows$op[[i]] != "~~" | pt$lhs == pt$rhs)
      any(pt$free[hit] > 0L) && length(unique(pt$label[hit])) > 1L
    }, logical(1))
    if (!all(freed)) {
      stop(
        sprintf(
          paste0(
            "Release `%s` frees no parameter at the %s level: the generated ",
            "model fixes it or still holds it equal, as for a marker loading ",
            "or a threshold fixed for identification. Remove the release."
          ),
          release, level
        ),
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}


nomo_invariance_partial_for_level <- function(partial, level, sequence) {
  if (is.null(partial) || identical(level, "configural")) {
    return(character())
  }

  current_index <- match(level, sequence)
  release_index <- match(partial$releases$level, sequence)

  unique(
    partial$releases$syntax[
      is.finite(release_index) & release_index <= current_index
    ]
  )
}


nomo_invariance_partial_cumulative <- function(partial, levels, sequence) {
  rows <- lapply(
    levels,
    function(level) {
      requested <- nomo_invariance_partial_for_level(
        partial = partial,
        level = level,
        sequence = sequence
      )

      tibble::tibble(
        level = level,
        requested_release = if (length(requested)) {
          paste(requested, collapse = "; ")
        } else {
          ""
        }
      )
    }
  )

  dplyr::bind_rows(rows)
}


nomo_invariance_score_test <- function(fit, level) {
  if (is.null(fit) || identical(level, "configural")) {
    return(list(
      table = tibble::tibble(),
      raw = NULL,
      warning = character(),
      error = NULL
    ))
  }

  warnings <- character()
  error <- NULL

  score <- tryCatch(
    withCallingHandlers(
      lavaan::lavTestScore(
        fit,
        univariate = TRUE,
        cumulative = FALSE,
        epc = TRUE,
        standardized = TRUE
      ),
      warning = function(w) {
        warnings <<- unique(c(warnings, conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      error <<- conditionMessage(e)
      NULL
    }
  )

  if (is.null(score) || is.null(score$uni)) {
    return(list(
      table = tibble::tibble(),
      raw = score,
      warning = warnings,
      error = error
    ))
  }

  uni <- as.data.frame(score$uni)
  if (!nrow(uni)) {
    return(list(
      table = tibble::tibble(),
      raw = score,
      warning = warnings,
      error = error
    ))
  }

  get_numeric <- function(candidates) {
    hit <- intersect(candidates, names(uni))
    if (!length(hit)) return(rep(NA_real_, nrow(uni)))
    suppressWarnings(as.numeric(uni[[hit[[1L]]]]))
  }

  constraint <- if (all(c("lhs", "op", "rhs") %in% names(uni))) {
    paste(uni$lhs, uni$op, uni$rhs)
  } else {
    # A non-empty data.frame always has row names, including automatic ones.
    row.names(uni)
  }

  tab <- tibble::tibble(
    level = level,
    constraint_index = seq_len(nrow(uni)),
    constraint = as.character(constraint),
    score_x2 = get_numeric(c("X2", "Chisq", "chisq")),
    df = get_numeric(c("df", "Df")),
    p_value = get_numeric(c("p.value", "pvalue", "Pr(>Chisq)")),
    diagnostic_only = TRUE
  )

  tab <- tab[order(tab$score_x2, decreasing = TRUE, na.last = TRUE), , drop = FALSE]

  list(
    table = tab,
    raw = score,
    warning = warnings,
    error = error
  )
}


nomo_invariance_decision_log <- function(group,
                                         groups,
                                         requested_levels,
                                         fit_evidence,
                                         estimator,
                                         missing,
                                         ID.fac,
                                         ID.cat,
                                         parameterization,
                                         ordered,
                                         category_table,
                                         sequence_note,
                                         partial = NULL,
                                         localize = TRUE,
                                         score_diagnostics = NULL,
                                         design = "groups",
                                         ordered_detected = character(),
                                         ID.fac_requested = ID.fac,
                                         partial_declared = partial$releases$level,
                                         cases = NULL,
                                         engine_warnings = list(),
                                         comparison_warnings = list(),
                                         configural_flags = character(),
                                         improper = NULL) {
  log <- nomo_log_new()
  across_occasions <- identical(design, "occasions")

  log <- nomo_log_add(
    log,
    stage = "invariance",
    object = group,
    metric = if (across_occasions) "occasions" else "grouping_variable",
    reference = paste(groups, collapse = ", "),
    severity = "info",
    observation = sprintf(
      if (across_occasions) {
        "Measurement invariance was evaluated across %d occasions of the same measures."
      } else {
        "Measurement invariance was evaluated across %d observed groups."
      },
      length(groups)
    ),
    recommendation = paste(
      "Interpret comparisons only to the level supported by measurement",
      "evidence and the intended substantive comparison."
    )
  )

  log <- nomo_log_add(
    log,
    stage = "invariance",
    object = "model",
    metric = "requested_levels",
    reference = paste(requested_levels, collapse = " -> "),
    severity = "info",
    observation = paste0(
      "Requested sequence: ",
      paste(requested_levels, collapse = " -> "),
      "."
    ),
    recommendation = sequence_note
  )

  if (length(ordered)) {
    log <- nomo_log_add(
      log,
      stage = "invariance",
      object = "model",
      metric = "ordered_identification",
      reference = paste0(ID.cat, " / ", parameterization),
      severity = "info",
      observation = paste(
        sprintf(
          "%s %s modeled using `%s` categorical identification.",
          nomo_present_count(length(ordered), "ordered indicator"),
          nomo_present_noun(length(ordered), "was", "were"),
          ID.cat
        ),
        sequence_note
      ),
      recommendation = sequence_note
    )

    cat_ref <- paste0(
      category_table$item,
      "=",
      category_table$categories,
      collapse = ", "
    )

    log <- nomo_log_add(
      log,
      stage = "invariance",
      object = "ordered_indicators",
      metric = "observed_categories",
      reference = cat_ref,
      severity = "info",
      observation = paste0("Observed category counts: ", cat_ref, "."),
      recommendation = "Keep category structure visible when reporting invariance."
    )
  }
  log <- nomo_ordered_detected_log(log, ordered_detected, "invariance")

  if (!is.null(estimator)) {
    log <- nomo_log_add(
      log,
      stage = "invariance",
      object = "model",
      metric = "estimator",
      reference = estimator,
      severity = "info",
      observation = sprintf("Estimator `%s` was used.", estimator),
      recommendation = "Interpret fit-change evidence in light of the estimator."
    )
  }

  if (!is.null(missing)) {
    log <- nomo_log_add(
      log,
      stage = "invariance",
      object = "model",
      metric = "missing",
      reference = missing,
      severity = "info",
      observation = sprintf("Missing-data option `%s` was requested.", missing),
      recommendation = "Keep the missing-data strategy consistent across levels."
    )
  }

  log <- nomo_invariance_cases_log(log, cases, missing, ordered)

  switched <- !identical(ID.fac, ID.fac_requested)
  log <- nomo_log_add(
    log,
    stage = "invariance",
    object = "model",
    metric = "factor_identification",
    reference = ID.fac,
    severity = if (switched) "review" else "info",
    observation = if (switched) {
      sprintf(
        paste(
          "Factor identification uses `%s`, not the requested `%s`: semTools",
          "identifies a model with higher-order factors by unit loadings."
        ),
        ID.fac, ID.fac_requested
      )
    } else {
      sprintf("Factor identification uses `%s`.", ID.fac)
    },
    recommendation = if (switched) {
      paste(
        "Latent means are reported only where the reference's latent mean is",
        "fixed at 0 and its variance at 1, so none are reported here."
      )
    } else {
      "Identification is explicit and held consistent across levels."
    }
  )

  if (!is.null(partial) && nrow(partial$releases)) {
    for (i in seq_len(nrow(partial$releases))) {
      row <- partial$releases[i, , drop = FALSE]
      declared <- partial_declared[[i]]
      log <- nomo_log_add(
        log,
        stage = "invariance_partial",
        object = row$syntax[[1L]],
        metric = "researcher_requested_release",
        reference = row$level[[1L]],
        severity = "info",
        observation = if (identical(declared, row$level[[1L]])) {
          sprintf(
            "Researcher requested release `%s` beginning at the %s level.",
            row$syntax[[1L]],
            row$level[[1L]]
          )
        } else {
          sprintf(
            paste(
              "Researcher requested release `%s` at the %s level. No level",
              "holds its parameters equal before %s, so it applies from there."
            ),
            row$syntax[[1L]], declared, row$level[[1L]]
          )
        },
        recommendation = paste(
          "Rationale:",
          row$rationale[[1L]],
          "The release is never selected automatically by nomologR."
        )
      )
    }
  }

  for (i in seq_len(nrow(fit_evidence))) {
    row <- fit_evidence[i, , drop = FALSE]
    severity <- if (identical(row$status[[1L]], "estimated")) "info" else "concern"

    log <- nomo_log_add(
      log,
      stage = "invariance",
      object = row$level[[1L]],
      metric = "invariance_level",
      severity = severity,
      observation = if (identical(row$status[[1L]], "estimated")) {
        sprintf(
          "%s model estimated with equality constraints on: %s.",
          tools::toTitleCase(row$level[[1L]]),
          row$constraints[[1L]]
        )
      } else if (identical(row$status[[1L]], "not_converged")) {
        sprintf("The %s model did not converge.", row$level[[1L]])
      } else {
        reason <- nomo_invariance_warning_text(row$error[[1L]])
        sprintf(
          "The %s model could not be fitted%s",
          row$level[[1L]],
          if (nzchar(reason)) paste0(": ", reason) else "."
        )
      },
      recommendation = if (identical(row$status[[1L]], "estimated")) {
        paste(
          "Inspect absolute fit, change in fit, parameter behavior, and localized",
          "strain together. No single change index is treated as a pass/fail rule."
        )
      } else {
        paste(
          "Investigate the model/syntax before imposing additional equality",
          "constraints."
        )
      }
    )
  }
  log <- nomo_invariance_configural_log(log, configural_flags, across_occasions)
  log <- nomo_invariance_improper_log(log, improper)

  # lavaan's warnings stay visible as review rows (#145): before, they were
  # kept only in `engine_warnings` and the fit table's `warnings` column.
  warned <- list(
    list(found = engine_warnings, metric = "engine_warning",
         text = "lavaan warned when fitting the %s model: %s"),
    list(found = comparison_warnings, metric = "comparison_warning",
         text = "lavaan warned when comparing the %s model with the one before it: %s")
  )
  for (kind in warned) {
    for (level in names(kind$found)) {
      for (message in unique(kind$found[[level]])) {
        log <- nomo_log_add(
          log,
          stage = "invariance",
          object = level,
          metric = kind$metric,
          reference = "Engine warnings must remain visible",
          severity = "review",
          observation = sprintf(kind$text, level, nomo_invariance_warning_text(message)),
          recommendation = paste(
            "Inspect the warning before interpreting this level's fit and its",
            "change from the level before."
          )
        )
      }
    }
  }

  if (isTRUE(localize) && !is.null(score_diagnostics)) {
    n_local <- sum(vapply(
      score_diagnostics,
      function(x) nrow(x$table),
      integer(1)
    ))

    # The row counts the diagnostics that were kept. That they exist is
    # information, never a flag: with the default `localize = TRUE` every run
    # has some, and "review" would then mean nothing.
    log <- nomo_log_add(
      log,
      stage = "invariance",
      object = "equality_constraints",
      metric = "score_diagnostics",
      value = n_local,
      reference = "diagnostic only",
      severity = "info",
      observation = sprintf(
        "%s %s retained.",
        nomo_present_count(n_local, "univariate equality-constraint score diagnostic"),
        nomo_present_noun(n_local, "was", "were")
      ),
      recommendation = paste(
        "Use these diagnostics to localize strain, not to authorize automatic",
        "constraint release. Partial invariance requires an explicit researcher",
        "specification and rationale."
      )
    )
  }

  log
}


# The configural model's fit against the review references in
# `guidance$fit_reference`, as nomo_cfa() applies them (usefulness-05). Every
# later level adds constraints to this model, so when it misfits, the changes
# in fit compare models that may all be misspecified. The values are the versions
# the fit table shows; TLI, which it does not show, is the version of CFI. The
# flags read as nomo_network()'s do: "CFI .923 is below .950".
nomo_invariance_configural_flags <- function(fit_evidence, fit_measures, fit_variants, refs) {
  configural <- fit_evidence[fit_evidence$level == "configural" &
                               fit_evidence$status == "estimated", , drop = FALSE]
  if (!nrow(configural)) return(character())
  tli <- nomo_invariance_first_measure(fit_measures[["configural"]],
                                       sub("^cfi", "tli", fit_variants[["cfi"]]))
  nomo_network_fit_flags(
    data.frame(cfi = configural$cfi[[1L]], tli = tli, rmsea = configural$rmsea[[1L]],
               srmr = configural$srmr[[1L]]),
    refs
  )
}


nomo_invariance_configural_log <- function(log, flags, across_occasions) {
  if (!length(flags)) return(log)
  n <- length(flags)
  nomo_log_add(
    log,
    stage = "invariance",
    object = "configural",
    metric = "configural_fit",
    value = n,
    reference = "Fit references in nomo_defaults()$fit_reference",
    severity = "review",
    observation = sprintf(
      paste(
        "The configural model's fit is beyond the review %s: %s. The changes in",
        "fit compare models that may all be misspecified; inspect the configural",
        "model first."
      ),
      nomo_present_noun(n, "reference", "references"), nomo_present_or(flags, "and")
    ),
    recommendation = sprintf(
      paste(
        "Fit the model %s with nomo_cfa() to see where it misfits, before",
        "reading the changes in fit at later levels."
      ),
      if (across_occasions) "at each occasion" else "in each group"
    )
  )
}


# Each improper-solution signal at each level, as a concern (usefulness-03).
# The level is the unit the Flagged section shows, and the group, when there
# are groups, is named in the sentence.
nomo_invariance_improper_log <- function(log, improper) {
  for (i in seq_len(NROW(improper))) {
    row <- improper[i, , drop = FALSE]
    grouped <- !is.na(row$group[[1L]])
    where <- if (grouped) sprintf(" in group %s", row$group[[1L]]) else ""
    kind <- if (identical(row$issue[[1L]], "standardized_loading_beyond_one")) "loading" else "estimate"
    log <- nomo_log_add(
      log,
      stage = "invariance",
      object = row$level[[1L]],
      metric = row$issue[[1L]],
      value = row$value[[1L]],
      reference = "Proper solutions should not contain inadmissible variances, loadings, or latent correlations",
      severity = "concern",
      observation = if (row$issue[[1L]] %in% nomo_invariance_matrix_issues) {
        sprintf("In the %s model%s, the %s", row$level[[1L]], where, row$explanation[[1L]])
      } else {
        sprintf(
          "%s In the %s model, the value for %s%s is %s.",
          row$explanation[[1L]], row$level[[1L]], row$object[[1L]], where,
          nomo_present_stat(row$value[[1L]], kind)
        )
      },
      recommendation = sprintf(
        paste(
          "Do not read this level's fit, or its change from the level before, until",
          "the improper solution is understood; check %s sample size first."
        ),
        if (grouped) "the group's" else "the"
      )
    )
  }
  log
}


# The analyzed sample in the log (#145): a review row when lavaan left cases
# out, which it does listwise unless `missing` says otherwise. With every case
# used there is nothing to review, and print() and summary() give the count.
# nomo_method_variance() logs its sample with it too.
nomo_invariance_cases_log <- function(log, cases, missing, ordered, stage = "invariance") {
  if (is.null(cases) || !is.finite(cases$n_used)) return(log)
  dropped <- cases$data_n - cases$n_used
  if (dropped <= 0) return(log)
  sizes <- if (is.null(cases$group_n)) {
    ""
  } else {
    sprintf(" (%s)", paste(cases$group_n$group, "n =", cases$group_n$n, collapse = ", "))
  }
  nomo_log_add(
    log,
    stage = stage,
    object = "sample",
    metric = "cases_used",
    value = cases$n_used,
    reference = "The analyzed sample should remain visible, since missing-data handling can change it",
    severity = "review",
    observation = sprintf(
      "%d of %d input cases were used%s; %s with missing values %s left out.",
      cases$n_used, cases$data_n, sizes, nomo_present_count(dropped, "case"),
      nomo_present_noun(dropped, "was", "were")
    ),
    recommendation = if (!is.null(missing)) {
      sprintf(
        "Confirm that the case loss follows the intended missing-data strategy (`missing = \"%s\"`).",
        missing
      )
    } else {
      paste(
        "lavaan deletes incomplete cases listwise unless `missing` says otherwise.",
        "Confirm that this is the intended missing-data strategy;",
        if (length(ordered)) {
          "with ordered indicators, `missing = \"pairwise\"` keeps the available pairs of responses."
        } else {
          "`missing = \"fiml\"` uses incomplete cases with continuous indicators."
        }
      )
    }
  )
}


# semTools' spellings of its three ways to identify a factor, lowercased, as
# semTools::measEq.syntax() reads them (#145): fixing the factor's variance
# ("std.lv"), a unit loading ("UL"), or effects coding.
nomo_invariance_id_fac_methods <- list(
  std.lv = c("std.lv", "unit.variance", "uv", "fixed.factor", "fixed-factor"),
  ul = c("auto.fix.first", "unit.loading", "ul", "marker", "ref", "marker.variable",
         "marker-variable", "ref.indicator", "reference.indicator", "reference-indicator"),
  effects.coding = c("fx", "ec", "effects", "effects.coding", "effects-coding",
                     "effects.code", "effects-code")
)

# The method an `ID.fac` spelling names, or NA for one semTools does not know.
nomo_invariance_id_fac_method <- function(ID.fac) {
  hit <- vapply(nomo_invariance_id_fac_methods, function(set) tolower(ID.fac) %in% set,
                logical(1))
  if (any(hit)) names(nomo_invariance_id_fac_methods)[hit][[1L]] else NA_character_
}


# Checks and normalizes the options nomo_invariance() and
# nomo_invariance_longitudinal() share, and chooses the invariance sequence.
# With `model`, model indicators stored as ordered factors are treated as
# declared, since lavaan fits them as categorical whether or not `ordered` names
# them (#145); the longitudinal function detects them by item before it calls
# this, passes no `model`, and passes the items it detected as
# `ordered_detected` so the errors below can name them. `structure` holds the
# model's loadings, as factor and item, against which partial releases are
# checked; it is evaluated only when there are releases.
nomo_invariance_prepare <- function(data,
                                    ordered,
                                    levels,
                                    partial,
                                    localize,
                                    estimator,
                                    missing,
                                    ID.fac,
                                    ID.cat,
                                    parameterization,
                                    guidance,
                                    model = NULL,
                                    structure = NULL,
                                    release_hint = "",
                                    ordered_detected = character()) {
  if (is.null(ordered)) {
    ordered <- character()
  } else {
    if (!is.character(ordered) || anyNA(ordered) ||
        any(!nzchar(trimws(ordered)))) {
      stop("`ordered` must be NULL or a character vector of indicator names.", call. = FALSE)
    }
    ordered <- unique(trimws(ordered))
    missing_ordered <- setdiff(ordered, names(data))
    if (length(missing_ordered)) {
      stop(
        sprintf(
          "Ordered indicator(s) not found in `data`: %s.",
          paste(missing_ordered, collapse = ", ")
        ),
        call. = FALSE
      )
    }
  }

  if (!is.null(model)) {
    found <- nomo_ordered_indicators(model, data, ordered)
    ordered <- found$ordered
    ordered_detected <- found$detected
  }
  detected_note <- nomo_invariance_detected_note(ordered_detected)

  if (!is.logical(localize) || length(localize) != 1L || is.na(localize)) {
    stop("`localize` must be TRUE or FALSE.", call. = FALSE)
  }

  category_table <- nomo_invariance_ordered_categories(data, ordered)
  nomo_invariance_validate_ordered_categories(category_table)

  sequence_info <- nomo_invariance_sequences(
    ordered = ordered,
    category_table = category_table
  )
  levels <- nomo_invariance_validate_levels(
    levels = levels,
    sequence = sequence_info$sequence,
    note = detected_note
  )
  releases <- nomo_invariance_validate_partial(
    partial, sequence_info, structure, release_hint
  )

  if (!is.null(estimator)) {
    if (!is.character(estimator) || length(estimator) != 1L ||
        is.na(estimator) || !nzchar(trimws(estimator))) {
      stop("`estimator` must be NULL or one non-empty character value.", call. = FALSE)
    }
    estimator <- toupper(trimws(estimator))
  }

  if (!is.null(missing)) {
    if (!is.character(missing) || length(missing) != 1L ||
        is.na(missing) || !nzchar(trimws(missing))) {
      stop("`missing` must be NULL or one non-empty character value.", call. = FALSE)
    }
    missing <- trimws(missing)
  }

  if (!is.character(ID.fac) || length(ID.fac) != 1L ||
      is.na(ID.fac) || !nzchar(trimws(ID.fac))) {
    stop("`ID.fac` must be one non-empty character value.", call. = FALSE)
  }
  ID.fac <- trimws(ID.fac)
  # Every spelling semTools accepts names one of its three methods, so the
  # checks below test the method, not the spelling (#145).
  ID.fac_method <- nomo_invariance_id_fac_method(ID.fac)
  if (is.na(ID.fac_method)) {
    stop(
      sprintf(
        paste0(
          "`ID.fac` must be one of \"std.lv\", \"UL\", or \"effects.coding\", ",
          "or a semTools alias for one of them, not \"%s\"."
        ),
        ID.fac
      ),
      call. = FALSE
    )
  }

  # The level sequences and their notes are built for Wu and Estabrook's (2016)
  # identification. Under semTools' other choices the levels would not
  # constrain what their labels say: under Millsap and Tein's, the thresholds
  # step also fixes the intercepts and the scalar step adds nothing (#145).
  if (!is.character(ID.cat) || length(ID.cat) != 1L || is.na(ID.cat) ||
      !tolower(trimws(ID.cat)) %in%
        c("wu.estabrook.2016", "wu.2016", "wu.estabrook", "wu", "wu2016")) {
    stop(
      paste0(
        "`ID.cat` must be \"Wu.Estabrook.2016\" or a semTools alias for it ",
        "(\"Wu.2016\", \"Wu.Estabrook\", \"Wu\"): the ordered-indicator ",
        "sequences follow Wu and Estabrook's (2016) identification."
      ),
      call. = FALSE
    )
  }
  ID.cat <- trimws(ID.cat)

  if (!is.character(parameterization) || length(parameterization) != 1L ||
      is.na(parameterization) || !nzchar(trimws(parameterization))) {
    stop("`parameterization` must be one non-empty character value.", call. = FALSE)
  }
  parameterization <- tolower(trimws(parameterization))

  if (!is.list(guidance)) {
    stop("`guidance` must be a list returned by `nomo_defaults()`.", call. = FALSE)
  }
  # The configural model's fit is checked against these references.
  if (!is.list(guidance$fit_reference)) {
    stop("`guidance$fit_reference` must be a list, as in `nomo_defaults()`.", call. = FALSE)
  }
  nomo_defaults_check_safeguards(guidance)

  if (length(ordered) && !identical(ID.fac_method, "std.lv")) {
    stop(
      paste0(
        "Wu-Estabrook categorical identification should use `ID.fac = \"std.lv\"` ",
        "or a semTools alias for it, such as \"UV\" or \"fixed.factor\".",
        detected_note
      ),
      call. = FALSE
    )
  }

  if (length(ordered) && !is.null(estimator) && grepl("^ML", estimator)) {
    stop(
      paste0(
        "ML-family estimators are not supported here with declared ordered ",
        "indicators. Leave `estimator = NULL` for WLSMV or select a ",
        "categorical-data estimator supported by lavaan.",
        detected_note
      ),
      call. = FALSE
    )
  }

  if (length(ordered) && !is.null(missing) &&
      tolower(missing) %in% c("ml", "fiml", "ml.x", "fiml.x")) {
    stop(
      paste0(
        "FIML is not supported by lavaan for declared ordered indicators.",
        detected_note
      ),
      call. = FALSE
    )
  }
  estimator_requested <- estimator
  estimator_source <- if (length(ordered) && is.null(estimator_requested)) {
    estimator_requested <- "WLSMV"
    "ordered_default"
  } else if (is.null(estimator_requested)) {
    "lavaan_default"
  } else {
    "researcher"
  }

  list(
    ordered = ordered,
    ordered_detected = ordered_detected,
    category_table = category_table,
    sequence_info = sequence_info,
    levels = levels,
    partial = releases$partial,
    partial_declared = releases$declared,
    missing = missing,
    ID.fac = ID.fac,
    ID.cat = ID.cat,
    parameterization = parameterization,
    estimator_requested = estimator_requested,
    estimator_source = estimator_source
  )
}


# Fits each requested level in turn and stops at the first that fails or does
# not converge. `syntax_base` and `fit_base` hold the measEq.syntax() and lavaan
# arguments every level shares; `equal` and `release` name the measEq.syntax()
# arguments that carry a level's equality constraints and partial releases:
# group.equal and group.partial across groups, long.equal and long.partial
# across occasions. `ngroups` and `names_map` let each release be checked in
# the generated syntax (see nomo_invariance_check_releases()).
nomo_invariance_fit_levels <- function(levels,
                                       constraints,
                                       partial,
                                       sequence_info,
                                       syntax_base,
                                       fit_base,
                                       equal,
                                       release,
                                       localize,
                                       ngroups = 1L,
                                       names_map = NULL) {
  syntax <- list()
  syntax_text <- list()
  fits <- list()
  fit_measures <- list()
  engine_warnings <- list()
  comparison_warnings <- list()
  evidence_rows <- list()
  score_diagnostics <- list()
  improper <- list()
  # semTools identifies a model with higher-order factors by unit loadings,
  # whatever `ID.fac` asks for, and says so in a message (#145).
  ID.fac_used <- NULL

  previous_level <- NULL
  # A level can take minutes, so the bar is drawn before the first one ends.
  bar <- nomo_progress_start(length(levels), "Measurement invariance: levels", show_now = TRUE)

  for (level in levels) {
    equality <- constraints[[level]]

    partial_for_level <- nomo_invariance_partial_for_level(
      partial = partial,
      level = level,
      sequence = sequence_info$sequence
    )

    syntax_args <- syntax_base
    syntax_args[[equal]] <- if (length(equality)) equality else ""
    syntax_args[[release]] <- if (length(partial_for_level)) partial_for_level else ""

    syn <- tryCatch(
      withCallingHandlers(
        do.call(semTools::measEq.syntax, syntax_args),
        message = function(m) {
          if (grepl("ID.fac set to \"ul\"", conditionMessage(m), fixed = TRUE)) {
            ID.fac_used <<- "ul"
          }
          nomo_progress_clear(bar, m)
        }
      ),
      error = function(e) {
        stop(
          sprintf(
            "Could not generate %s invariance syntax: %s",
            level,
            conditionMessage(e)
          ),
          call. = FALSE
        )
      }
    )

    syntax[[level]] <- syn
    syntax_text[[level]] <- as.character(syn)
    nomo_invariance_check_releases(
      syntax_text[[level]], partial_for_level, level, ngroups, names_map,
      fit_base$parameterization
    )

    warnings <- character()
    fit_error <- NULL

    fit_args <- c(list(model = syntax_text[[level]]), fit_base)

    fit <- tryCatch(
      withCallingHandlers(
        do.call(lavaan::cfa, fit_args),
        warning = function(w) {
          warnings <<- unique(c(warnings, conditionMessage(w)))
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) {
        fit_error <<- conditionMessage(e)
        NULL
      }
    )

    # Computed once per level and read by the evidence row too (#183). A
    # warning lavaan raises here is recorded with the level's, as a warning
    # of the fit is, and not sent on: lavaan 0.7-4 warns that robust fit
    # measures are not available once thresholds are constrained, which the
    # level's row should say and a console warning per level should not.
    if (!is.null(fit)) {
      fit_measures[[level]] <- tryCatch(
        withCallingHandlers(
          lavaan::fitMeasures(fit),
          warning = function(w) {
            warnings <<- unique(c(warnings, conditionMessage(w)))
            invokeRestart("muffleWarning")
          }
        ),
        error = function(e) numeric()
      )
    } else {
      fit_measures[[level]] <- numeric()
    }

    fits[[level]] <- fit
    engine_warnings[[level]] <- warnings

    row <- nomo_invariance_fit_row(
      level = level,
      constraints = equality,
      fit = fit,
      warnings = warnings,
      error = fit_error,
      partial_requested = partial_for_level,
      measures = fit_measures[[level]]
    )

    if (!is.null(previous_level) &&
        !is.null(fit) &&
        isTRUE(row$converged[[1L]]) &&
        !is.null(fits[[previous_level]]) &&
        isTRUE(evidence_rows[[previous_level]]$converged[[1L]])) {
      comp <- nomo_invariance_add_comparison(
        current_row = row,
        previous_row = evidence_rows[[previous_level]],
        previous_fit = fits[[previous_level]],
        current_fit = fit
      )
      row <- comp$row
      comparison_warnings[[level]] <- comp$warnings
    } else {
      comparison_warnings[[level]] <- character()
    }

    evidence_rows[[level]] <- row

    if (isTRUE(localize) && !is.null(fit) && isTRUE(row$converged[[1L]])) {
      score_diagnostics[[level]] <- nomo_invariance_score_test(fit, level)
    } else {
      score_diagnostics[[level]] <- list(
        table = tibble::tibble(),
        raw = NULL,
        warning = character(),
        error = NULL
      )
    }
    if (isTRUE(row$converged[[1L]])) improper[[level]] <- nomo_invariance_improper(fit, level)

    if (is.null(fit) || !isTRUE(row$converged[[1L]])) {
      break
    }

    nomo_progress_tick(bar)
    previous_level <- level
  }
  nomo_progress_done(bar)

  variants <- nomo_invariance_fit_variants(fit_measures)
  list(
    syntax = syntax,
    syntax_text = syntax_text,
    fits = fits,
    fit_measures = fit_measures,
    engine_warnings = engine_warnings,
    comparison_warnings = comparison_warnings,
    score_diagnostics = score_diagnostics,
    fit_evidence = nomo_invariance_apply_variants(
      dplyr::bind_rows(evidence_rows), fit_measures, variants
    ),
    fit_variants = variants,
    ID.fac = ID.fac_used,
    improper = dplyr::bind_rows(improper)
  )
}


# The improper-solution checks nomo_cfa() makes (usefulness-03), on one
# level's fit and in each group: a negative variance, a standardized loading
# beyond 1, or a latent correlation beyond 1. They are nomo_cfa()'s own checks,
# so a check added there is made here too. The latent and residual covariance
# matrices are checked here, for each group by name, so nomo_cfa_heywood() is
# given no fit to check them again. lavaan's warning about the same solution is
# kept as a review row; the signal itself is a concern, as in nomo_cfa(). The
# standardized values come from parameterEstimates(), whose std.all column is
# standardizedSolution()'s est.std; a warning raised while standardizing an
# improper solution is the signal reported, so it is muffled.
nomo_invariance_improper <- function(fit, level) {
  estimates <- tryCatch(
    suppressWarnings(as.data.frame(lavaan::parameterEstimates(
      fit, se = FALSE, zstat = FALSE, pvalue = FALSE, ci = FALSE, standardized = TRUE
    ))),
    error = function(e) NULL
  )
  if (is.null(estimates) || !nrow(estimates)) return(NULL)
  estimates$est.std <- estimates$std.all
  grouped <- "group" %in% names(estimates)
  labels <- as.character(lavaan::lavInspect(fit, "group.label"))
  latent <- lavaan::lavNames(fit, "lv")
  observed <- lavaan::lavNames(fit, "ov")
  matrices <- nomo_invariance_matrices(fit)
  dplyr::bind_rows(lapply(if (grouped) sort(unique(estimates$group)) else 1L, function(g) {
    rows <- if (grouped) estimates[estimates$group == g, , drop = FALSE] else estimates
    found <- nomo_cfa_heywood(rows, rows, latent_names = latent, observed_names = observed)
    found <- dplyr::bind_rows(
      found, nomo_invariance_not_positive_definite(lapply(matrices, `[[`, g), found$issue)
    )
    found$level <- rep(level, nrow(found))
    found$group <- rep(if (grouped) labels[[g]] else NA_character_, nrow(found))
    found
  }))
}


# Each group's latent covariance matrix, and the residual covariance matrix
# of its numeric indicators, as lavaan checks them after estimation.
nomo_invariance_matrices <- function(fit) {
  ordered <- lavaan::lavNames(fit, "ov.ord")
  list(
    cov.lv = lapply(lavaan::lavInspect(fit, "cov.lv", drop.list.single.group = FALSE), unclass),
    theta = lapply(lavaan::lavInspect(fit, "theta", drop.list.single.group = FALSE), function(m) {
      keep <- !rownames(m) %in% ordered
      unclass(m)[keep, keep, drop = FALSE]
    })
  )
}


# The improper-solution signals that are about a whole matrix.
nomo_invariance_matrix_issues <- c(
  cov.lv = "latent_covariance_not_positive_definite",
  theta = "residual_covariance_not_positive_definite"
)


# A latent or residual covariance matrix of one group that is not positive
# definite (usefulness-03): no real variables could have those covariances,
# even when every variance is positive and every correlation is within 1. The
# test and its tolerance are lavaan's own post-estimation check. As there, a
# matrix is not checked when a variance in it is already negative; nor is the
# latent matrix checked when a latent correlation beyond 1 already shows it is
# improper. `found` holds the issues nomo_cfa_heywood() found in the group.
# `value` is the smallest eigenvalue of the matrix as correlations, which does
# not depend on how the factors are scaled.
nomo_invariance_not_positive_definite <- function(matrices, found) {
  checks <- list(
    cov.lv = list(skip = c("negative_latent_variance", "latent_correlation_beyond_one"),
                  object = "Latent covariances", of = "factors", near = "factor"),
    theta = list(skip = "negative_observed_residual_variance",
                 object = "Residual covariances", of = "residuals", near = "residual")
  )
  rows <- list()
  for (what in names(checks)) {
    check <- checks[[what]]
    m <- matrices[[what]]
    if (any(check$skip %in% found) || !NROW(m) || anyNA(m)) next
    values <- eigen(m, symmetric = TRUE, only.values = TRUE)$values
    if (!any(values < -.Machine$double.eps^(3 / 4) * max(1, abs(values[[1L]])))) next
    positive <- diag(m) > 0
    smallest <- min(eigen(stats::cov2cor(m[positive, positive, drop = FALSE]),
                          symmetric = TRUE, only.values = TRUE)$values)
    # The factors are named; a residual matrix would list every indicator.
    described <- switch(what,
      cov.lv = paste("latent covariance matrix of", nomo_present_or(rownames(m), "and")),
      theta = "residual covariance matrix (theta)"
    )
    rows[[length(rows) + 1L]] <- tibble::tibble(
      object = check$object,
      issue = nomo_invariance_matrix_issues[[what]],
      value = smallest,
      severity = "concern",
      explanation = sprintf(
        paste(
          "%s is not positive definite (smallest eigenvalue %s), so no real %s",
          "could have these correlations: the solution is improper. Inspect %s",
          "correlations near 1 and identification."
        ),
        described, nomo_present_stat(smallest, "estimate", reference = 0), check$of, check$near
      )
    )
  }
  dplyr::bind_rows(rows)
}


# The measEq.syntax() and lavaan arguments shared by every level.
nomo_invariance_engine_args <- function(syntax_base,
                                        fit_base,
                                        ordered,
                                        parameterization,
                                        ID.cat,
                                        estimator,
                                        missing) {
  if (length(ordered)) {
    syntax_base$ordered <- ordered
    syntax_base$parameterization <- parameterization
    syntax_base$ID.cat <- ID.cat
    fit_base$ordered <- ordered
    fit_base$parameterization <- parameterization
  }
  if (!is.null(estimator)) fit_base$estimator <- estimator
  if (!is.null(missing)) fit_base$missing <- missing
  list(syntax = syntax_base, fit = fit_base)
}


#' Evaluate measurement invariance across groups
#'
#' `nomo_invariance()` evaluates increasingly constrained multi-group CFA models
#' while retaining every generated `semTools::measEq.syntax()` object and every
#' fitted lavaan model.
#'
#' The sequence is adapted to the observed category structure. Continuous
#' indicators use configural -> metric -> scalar -> strict. Ordered indicators
#' with four or more categories permit a separate threshold step. Three-category
#' indicators require threshold equality as part of the metric step. When any
#' binary indicator is present, threshold, loading, and intercept restrictions
#' are imposed together at the first equality step (`strong`) because those
#' restrictions cannot be treated as independent tests under Wu-Estabrook
#' identification.
#'
#' Partial invariance is researcher controlled. Supply an object from
#' `nomo_partial()` to request specific equality-constraint releases. Releases
#' are carried forward to more restrictive levels and their rationales are
#' retained. `nomo_invariance()` never searches for a combination of releases
#' that makes a fit rule pass.
#'
#' Each release must name a loading, intercept, threshold, or residual variance
#' of an indicator in `model`, and must free that parameter in the generated
#' model: `semTools::measEq.syntax()` ignores a release it cannot match, so a
#' misspelled name, or a marker loading fixed at 1, is an error rather than a
#' fully constrained model reported as partial. A release applies from the
#' level that first holds its parameter type equal (loadings at `metric`,
#' intercepts at `scalar`, and so on, as the sequence for the indicators sets
#' them). Declared at an earlier level, where it would change nothing, it is
#' moved to that first level and the decision log says so. Declared at a later
#' level, it is an error, because the earlier model would hold the parameter
#' equal and the later one free it, so the two would not be nested.
#'
#' When `localize = TRUE`, univariate score tests for equality constraints are
#' retained as diagnostic evidence. They are explicitly not used to modify the
#' fitted model. Each test frees one equality constraint. With two groups it
#' compares them; with three or more, it frees one group's parameter while the
#' other groups stay equal, so the output labels it "(three vs. others)", not
#' as a comparison of two groups. The first group is the reference and is
#' never freed on its own, so when it alone differs, every other group shows
#' similar strain on that parameter.
#'
#' With a robust estimator, such as MLR or the WLSMV default for ordered
#' indicators, the chi-square, its degrees of freedom, and its p value are
#' lavaan's scaled versions, and the likelihood-ratio tests are scaled
#' difference tests. CFI and RMSEA are the robust versions, or the scaled ones
#' where a level has no robust value. One version is used at every level, so a
#' change in fit never compares two versions; `fit_variants` names it, and
#' `print()` and `summary()` say which is shown.
#'
#' A long run shows a progress bar counting the levels fitted.
#' `options(nomologR.progress = FALSE)` turns bars off; **Progress bars** in
#' [nomologR-package] says when a bar is shown.
#'
#' lavaan deletes incomplete cases listwise unless `missing` says otherwise.
#' `n_used` gives the cases the models used, and the decision log flags any
#' left out for review.
#'
#' Every later level adds constraints to the configural model, so its fit is
#' checked against the review references in `guidance$fit_reference`, as
#' [nomo_cfa()] checks a model: CFI or TLI below its reference, or RMSEA or
#' SRMR above it, in the versions the fit table shows, is flagged for review.
#' The changes in fit then compare models that may all be misspecified, so
#' inspect the configural model first. At every level and in each group, the
#' solution is checked for the signals of an improper solution: a negative
#' variance, a standardized loading or latent correlation beyond 1, and a
#' latent or residual covariance matrix that is not positive definite. Each
#' signal found is a concern.
#'
#' @param model A researcher-specified lavaan measurement-model syntax string or
#'   an object created by `nomo_model()`.
#' @param data A non-empty data frame.
#' @param group Character scalar naming the grouping variable in `data`. The
#'   group that appears first in `data` is the reference for latent means.
#' @param ordered Optional character vector naming ordered indicators. Model
#'   indicators stored as ordered factors are modeled as ordered whether or not
#'   they are named here, since lavaan fits them as categorical; the result's
#'   `ordered` includes them, `ordered_detected` lists them, and the decision
#'   log lists them for review. They then follow the rules for ordered
#'   indicators: the ordered `levels` sequence, `ID.fac = "std.lv"`, and no
#'   ML-family estimator or FIML. Convert such columns to numeric to model
#'   them as continuous.
#' @param levels Optional invariance levels. `NULL` uses the sequence implied by
#'   the indicator category structure.
#' @param partial Optional researcher-specified partial-invariance releases from
#'   `nomo_partial()`.
#' @param localize Logical. If `TRUE`, retain equality-constraint score tests as
#'   diagnostic evidence. Diagnostics never trigger automatic release/refitting.
#' @param estimator Optional lavaan estimator. Ordered models default to WLSMV.
#' @param missing Optional lavaan missing-data option.
#' @section Latent means:
#' Once intercepts are invariant, fully or with researcher-specified partial
#' releases, groups can be compared on the construct itself (Byrne, Shavelson,
#' & Muthén, 1989). This is the structured-means form of known-groups evidence:
#' a difference theory predicts between groups that differ on the construct.
#' At each level that holds intercepts equal, `latent_means` gives each group's
#' latent means relative to the reference group, which the default
#' `ID.fac = "std.lv"` fixes at a mean of 0 and a variance of 1. The reference
#' is the group that appears first in `data`, in the order of the rows rather
#' than of a factor's levels, as lavaan orders the groups; sort the rows to
#' choose it. `reference_group` names it. Each
#' mean is then a difference in the reference group's latent standard
#' deviations, the effect size Hancock (2001) describes. The fitted model
#' decides which means are reported: only those of factors whose reference
#' mean is fixed at 0 and variance at 1, and only where the compared group's
#' mean is estimated. So the table is empty under another identification, and
#' for a model with higher-order factors, which `semTools::measEq.syntax()`
#' identifies by unit loadings (the decision log records the switch). A factor
#' whose intercepts are all released has no estimated difference; the decision
#' log says so. Where the intercepts are not invariant, the means are not
#' comparable until the non-invariant intercepts are released with
#' [nomo_partial()] (Vandenberg & Lance, 2000).
#'
#' @param ID.fac Factor-identification method passed to
#'   `semTools::measEq.syntax()`: `"std.lv"` (the default), `"UL"`, or
#'   `"effects.coding"`. semTools' other spellings of each are accepted and
#'   treated alike: `"unit.variance"`, `"UV"`, `"fixed.factor"`, and
#'   `"fixed-factor"` are `"std.lv"`.
#' @param ID.cat Ordered-indicator identification passed to
#'   `semTools::measEq.syntax()`. Only Wu and Estabrook's (2016) identification
#'   is supported, as `"Wu.Estabrook.2016"` (the default) or a semTools alias
#'   for it (`"Wu.2016"`, `"Wu.Estabrook"`, `"Wu"`): the level sequences and
#'   their notes are built for it, and under semTools' other choices the levels
#'   would not constrain what their names say.
#' @param parameterization Lavaan categorical parameterization. `"theta"` is
#'   the default for ordered indicators.
#' @param guidance Guidance settings from [nomo_defaults()].
#'   A list holding only the settings to change is completed from the defaults;
#'   a name that is not a setting is an error. Its `fit_reference` is applied
#'   to the configural model (see Details).
#'
#' @return A `nomo_invariance` object. The fields to read are:
#'
#'   * `groups` and `requested_levels`.
#'   * `completed_levels`: the levels that were estimated and converged.
#'     Fitting stops at the first level that fails or does not converge; that
#'     level is in `fit_evidence` but not here.
#'   * `fit_evidence`: one row per level, with its fit, its change from the
#'     level before, the likelihood-ratio test, and any warning or error. With
#'     a robust estimator the chi-square, `df`, and `pvalue` are scaled and
#'     `cfi` and `rmsea` robust, the same version at every level.
#'   * `fit_variants`: the `lavaan::fitMeasures()` measure behind each column
#'     of `fit_evidence`, such as `c(chisq = "chisq.scaled", cfi =
#'     "cfi.robust", ...)`.
#'   * `n_used`: the number of cases the models used, and `group_n` each
#'     group's (`group`, `n`).
#'   * `local_strain`: score diagnostics for each equality constraint, which
#'     localize strain without releasing anything.
#'   * `partial`: the researcher-specified releases, when given, each at the
#'     level it applies from.
#'   * `latent_means`: at each level that holds intercepts equal, each group's
#'     latent means relative to the reference group, in the reference group's
#'     latent standard deviations, with their intervals. See **Latent means**.
#'   * `fits`: the fitted `lavaan` model at each level.
#'   * `syntax_text`: the model syntax at each level.
#'   * `engine_warnings`: warnings `lavaan` raised at each level.
#'   * `indicator_type`, `identification_note`, and `decision_log`.
#'
#'   Other fields record the call, the settings used, and intermediate engine
#'   results. They may change between releases and are not part of the stable
#'   interface (see `?nomologR`).
#'
#'   `print()` shows the cases, the fit at each level with its change from the
#'   level before, and any flag. `summary()` adds the chi-square tests, what
#'   each level holds equal, the releases, the latent means, the largest score
#'   diagnostics, and each flag's recommendation.
#'
#' @references
#' Historical foundations:
#'
#' Jöreskog, K. G. (1971). Simultaneous factor analysis in several
#' populations. *Psychometrika, 36*(4), 409-426. \doi{10.1007/BF02291366}
#'
#' Meredith, W. (1993). Measurement invariance, factor analysis and factorial
#' invariance. *Psychometrika, 58*(4), 525-543. \doi{10.1007/BF02294825}
#'
#' Vandenberg, R. J., & Lance, C. E. (2000). A review and synthesis of the
#' measurement invariance literature: Suggestions, practices, and
#' recommendations for organizational research. *Organizational Research
#' Methods, 3*(1), 4-70. \doi{10.1177/109442810031002}
#'
#' Latent means and partial invariance:
#'
#' Byrne, B. M., Shavelson, R. J., & Muthén, B. (1989). Testing for the
#' equivalence of factor covariance and mean structures: The issue of partial
#' measurement invariance. *Psychological Bulletin, 105*(3), 456-466.
#' \doi{10.1037/0033-2909.105.3.456}
#'
#' Hancock, G. R. (2001). Effect size, power, and sample size determination
#' for structured means modeling and MIMIC approaches to between-groups
#' hypothesis testing of means on a single latent construct. *Psychometrika,
#' 66*(3), 373-388. \doi{10.1007/BF02294440}
#'
#' Change-in-fit evidence:
#'
#' Chen, F. F. (2007). Sensitivity of goodness of fit indexes to lack of
#' measurement invariance. *Structural Equation Modeling, 14*(3), 464-504.
#' \doi{10.1080/10705510701301834}
#'
#' Cheung, G. W., & Rensvold, R. B. (2002). Evaluating goodness-of-fit indexes
#' for testing measurement invariance. *Structural Equation Modeling, 9*(2),
#' 233-255. \doi{10.1207/S15328007SEM0902_5}
#'
#' Putnick, D. L., & Bornstein, M. H. (2016). Measurement invariance
#' conventions and reporting: The state of the art and future directions for
#' psychological research. *Developmental Review, 41*, 71-90.
#' \doi{10.1016/j.dr.2016.06.004}
#'
#' Ordered-categorical indicators:
#'
#' Svetina, D., Rutkowski, L., & Rutkowski, D. (2020). Multiple-group
#' invariance with categorical outcomes using updated guidelines: An
#' illustration using Mplus and the lavaan/semTools packages. *Structural
#' Equation Modeling, 27*(1), 111-130. \doi{10.1080/10705511.2019.1602776}
#'
#' Wu, H., & Estabrook, R. (2016). Identification of confirmatory factor
#' analysis models of different levels of invariance for ordered categorical
#' outcomes. *Psychometrika, 81*(4), 1014-1045.
#' \doi{10.1007/s11336-016-9506-0}
#'
#' @seealso [nomo_partial()] for researcher-specified releases.
#'
#' @examples
#' inv <- nomo_invariance(
#'   "Agency =~ ag1 + ag2 + ag3 + ag4",
#'   data = nomo_demo_network,
#'   group = "group",
#'   levels = c("configural", "metric", "scalar")
#' )
#' inv
#' nomo_table(inv, "fit")
#' head(nomo_table(inv, "local_strain"))
#'
#' \donttest{
#' # A release is a documented researcher decision, never an automatic search.
#' release <- nomo_partial(
#'   level = "scalar",
#'   syntax = "ag3 ~ 1",
#'   rationale = "Prior evidence anticipated a mode difference in ag3 wording."
#' )
#' inv_partial <- nomo_invariance(
#'   "Agency =~ ag1 + ag2 + ag3 + ag4",
#'   data = nomo_demo_network,
#'   group = "group",
#'   levels = c("configural", "metric", "scalar"),
#'   partial = release
#' )
#' nomo_table(inv_partial, "fit")
#' nomo_table(inv_partial, "partial")
#' }
#' @family measurement invariance
#' @export
nomo_invariance <- function(model,
                            data,
                            group,
                            ordered = NULL,
                            levels = NULL,
                            partial = NULL,
                            localize = TRUE,
                            estimator = NULL,
                            missing = NULL,
                            ID.fac = "std.lv",
                            ID.cat = "Wu.Estabrook.2016",
                            parameterization = "theta",
                            guidance = nomo_defaults()) {
  if (inherits(model, "nomo_model")) model <- as.character(model)

  if (!is.character(model) || length(model) != 1L || is.na(model) ||
      !nzchar(trimws(model))) {
    stop("`model` must be one non-empty lavaan measurement-model string.", call. = FALSE)
  }

  if (!is.data.frame(data) || nrow(data) < 1L) {
    stop("`data` must be a non-empty data frame.", call. = FALSE)
  }

  if (!is.character(group) || length(group) != 1L || is.na(group) ||
      !nzchar(trimws(group))) {
    stop("`group` must be one non-empty column name.", call. = FALSE)
  }
  group <- trimws(group)

  if (!group %in% names(data)) {
    stop(sprintf("Grouping variable `%s` was not found in `data`.", group), call. = FALSE)
  }

  if (anyNA(data[[group]])) {
    stop(
      "`group` contains missing values. Resolve or explicitly exclude them before invariance testing.",
      call. = FALSE
    )
  }

  groups <- unique(as.character(data[[group]]))
  if (length(groups) < 2L) {
    stop("Measurement invariance requires at least two observed groups.", call. = FALSE)
  }

  guidance <- nomo_guidance_complete(guidance)
  prepared <- nomo_invariance_prepare(
    data = data,
    ordered = ordered,
    levels = levels,
    partial = partial,
    localize = localize,
    estimator = estimator,
    missing = missing,
    ID.fac = ID.fac,
    ID.cat = ID.cat,
    parameterization = parameterization,
    guidance = guidance,
    model = model,
    structure = nomo_invariance_model_structure(model)
  )
  ordered <- prepared$ordered
  category_table <- prepared$category_table
  sequence_info <- prepared$sequence_info
  levels <- prepared$levels
  partial <- prepared$partial
  missing <- prepared$missing
  ID.fac <- prepared$ID.fac
  ID.cat <- prepared$ID.cat
  parameterization <- prepared$parameterization
  estimator_requested <- prepared$estimator_requested
  estimator_source <- prepared$estimator_source
  # After the argument checks, so their more specific messages come first.
  nomo_check_model_variables(model, data)

  constraints <- sequence_info$constraints

  partial_requested <- nomo_invariance_partial_cumulative(
    partial = partial,
    levels = levels,
    sequence = sequence_info$sequence
  )

  engine <- nomo_invariance_engine_args(
    syntax_base = list(
      configural.model = model,
      data = data,
      group = group,
      ID.fac = ID.fac,
      meanstructure = TRUE,
      return.fit = FALSE
    ),
    fit_base = list(data = data, group = group),
    ordered = ordered,
    parameterization = parameterization,
    ID.cat = ID.cat,
    estimator = estimator_requested,
    missing = missing
  )
  run <- nomo_invariance_fit_levels(
    levels = levels,
    constraints = constraints,
    partial = partial,
    sequence_info = sequence_info,
    syntax_base = engine$syntax,
    fit_base = engine$fit,
    equal = "group.equal",
    release = "group.partial",
    localize = localize,
    ngroups = length(groups)
  )
  syntax <- run$syntax
  syntax_text <- run$syntax_text
  fits <- run$fits
  fit_measures <- run$fit_measures
  engine_warnings <- run$engine_warnings
  comparison_warnings <- run$comparison_warnings
  score_diagnostics <- run$score_diagnostics
  fit_evidence <- run$fit_evidence
  ID.fac_requested <- ID.fac
  if (!is.null(run$ID.fac)) ID.fac <- run$ID.fac

  local_strain <- dplyr::bind_rows(
    lapply(score_diagnostics, function(x) x$table)
  )
  cases <- nomo_invariance_cases(fits, nrow(data))

  decision_log <- nomo_invariance_decision_log(
    group = group,
    groups = groups,
    requested_levels = levels,
    fit_evidence = fit_evidence,
    estimator = estimator_requested,
    missing = missing,
    ID.fac = ID.fac,
    ID.cat = if (length(ordered)) ID.cat else NA_character_,
    parameterization = if (length(ordered)) {
      parameterization
    } else {
      NA_character_
    },
    ordered = ordered,
    category_table = category_table,
    sequence_note = sequence_info$identification_note,
    partial = partial,
    localize = localize,
    score_diagnostics = score_diagnostics,
    ordered_detected = prepared$ordered_detected,
    ID.fac_requested = ID.fac_requested,
    partial_declared = prepared$partial_declared,
    cases = cases,
    engine_warnings = engine_warnings,
    comparison_warnings = comparison_warnings,
    configural_flags = nomo_invariance_configural_flags(
      fit_evidence, fit_measures, run$fit_variants, guidance$fit_reference
    ),
    improper = run$improper
  )

  means <- nomo_invariance_latent_means(
    fits = fits,
    constraints = constraints,
    fit_evidence = fit_evidence
  )
  latent_means <- means$table
  decision_log <- dplyr::bind_rows(
    decision_log,
    nomo_invariance_latent_means_log(latent_means),
    nomo_invariance_fixed_means_log(means$fixed)
  )

  out <- list(
    call = match.call(),
    model = model,
    data_n = nrow(data),
    n_used = cases$n_used,
    group_n = cases$group_n,
    group = group,
    groups = groups,
    indicator_type = sequence_info$type,
    identification_note = sequence_info$identification_note,
    ordered = ordered,
    ordered_detected = prepared$ordered_detected,
    ordered_categories = category_table,
    requested_levels = levels,
    # A level that failed or did not converge stays in fit_evidence (#145).
    completed_levels = fit_evidence$level[fit_evidence$status == "estimated"],
    constraints = constraints[fit_evidence$level],
    partial = partial,
    partial_requested = partial_requested,
    localize = localize,
    score_diagnostics = score_diagnostics,
    local_strain = local_strain,
    estimator = if (is.null(estimator_requested)) {
      NA_character_
    } else {
      estimator_requested
    },
    estimator_source = estimator_source,
    missing = missing,
    ID.fac = ID.fac,
    ID.cat = if (length(ordered)) ID.cat else NA_character_,
    parameterization = if (length(ordered)) {
      parameterization
    } else {
      NA_character_
    },
    syntax = syntax,
    syntax_text = syntax_text,
    fits = fits,
    fit_measures = fit_measures,
    fit_evidence = fit_evidence,
    fit_variants = run$fit_variants,
    latent_means = latent_means,
    engine_warnings = engine_warnings,
    comparison_warnings = comparison_warnings,
    decision_log = decision_log,
    guidance = guidance
  )

  class(out) <- c("nomo_invariance", "list")
  out
}


# Latent means ----------------------------------------------------------------------
#
# The structured-means comparison of groups on the construct: at each level
# whose intercepts are held equal, fully or with the researcher's partial
# releases, the groups' latent means can be compared (Byrne, Shavelson, &
# Muthen, 1989). Where the reference group's latent mean is fixed at 0 and its
# variance at 1, as std.lv identification fixes them, each mean is a difference
# in the reference group's latent standard deviations, the effect size Hancock
# (2001) describes.
#
# The fitted parameter table decides which means qualify, not `ID.fac` (#145).
# semTools identifies a higher-order model by unit loadings whatever `ID.fac`
# asks for, which had left a group's own mean reported as a standardized
# difference; and a factor whose intercepts are all released keeps its means
# fixed at 0, which had been reported as a difference of 0 [0, 0]. Such fixed
# means are returned in `fixed`, for the log.
nomo_invariance_latent_means <- function(fits, constraints, fit_evidence) {
  out <- tibble::tibble(
    level = character(),
    group = character(),
    reference_group = character(),
    factor = character(),
    estimate = numeric(),
    se = numeric(),
    ci_lower = numeric(),
    ci_upper = numeric(),
    p_value = numeric()
  )

  converged <- fit_evidence$level[fit_evidence$converged %in% TRUE]
  rows <- lapply(converged, function(level) {
    if (!"intercepts" %in% constraints[[level]]) return(NULL)
    fit <- fits[[level]]
    est <- nomo_invariance_mean_estimates(fit)
    scaled <- Filter(
      function(f) nomo_invariance_scaled(est$table, f),
      lavaan::lavNames(fit, type = "lv")
    )
    means <- est$means[est$means$lhs %in% scaled & est$means$group > 1L, , drop = FALSE]
    labels <- lavaan::lavInspect(fit, "group.label")
    free <- means[means$free > 0L, , drop = FALSE]
    list(
      table = tibble::tibble(
        level = level,
        group = labels[free$group],
        reference_group = labels[[1L]],
        factor = free$lhs,
        estimate = free$est,
        se = free$se,
        ci_lower = free$ci.lower,
        ci_upper = free$ci.upper,
        p_value = free$pvalue
      ),
      fixed = tibble::tibble(
        level = level,
        factor = unique(means$lhs[means$free == 0L]),
        design = "groups"
      )
    )
  })
  list(
    table = dplyr::bind_rows(out, lapply(rows, `[[`, "table")),
    fixed = dplyr::bind_rows(nomo_invariance_no_fixed(), lapply(rows, `[[`, "fixed"))
  )
}


nomo_invariance_no_fixed <- function() {
  tibble::tibble(level = character(), factor = character(), design = character())
}


# The latent means of a fitted model with their intervals, each marked free or
# fixed from the parameter table, which parameterEstimates() does not report.
# `table` is the parameter table, for nomo_invariance_scaled().
nomo_invariance_mean_estimates <- function(fit) {
  pt <- lavaan::parTable(fit)
  pe <- lavaan::parameterEstimates(fit, ci = TRUE)
  # A one-group model, as across occasions, has no group column.
  pe$group <- if (is.null(pe$group)) 1L else pe$group
  means <- pe[pe$op == "~1", , drop = FALSE]
  means$free <- pt$free[match(
    paste(means$lhs, "~1", means$group),
    paste(pt$lhs, pt$op, pt$group)
  )]
  list(table = pt, means = means)
}


# Whether a factor's latent mean is fixed at 0 and its variance at 1 in the
# first group, the reference, so that other means are in its latent SDs.
nomo_invariance_scaled <- function(pt, factor) {
  mean <- pt[pt$lhs == factor & pt$op == "~1" & pt$group == 1L, , drop = FALSE]
  var <- pt[pt$lhs == factor & pt$op == "~~" & pt$rhs == factor & pt$group == 1L, ,
            drop = FALSE]
  nrow(mean) == 1L && nrow(var) == 1L && mean$free == 0L && var$free == 0L &&
    mean$est == 0 && var$est == 1
}


# A factor scaled in the reference whose mean is fixed in a compared group or
# occasion has no estimated difference: semTools fixes it when every intercept
# of the factor's indicators is released.
nomo_invariance_fixed_means_log <- function(fixed) {
  log <- nomo_log_new()
  if (!nrow(fixed)) return(log)
  unit <- if (identical(fixed$design[[1L]], "occasions")) "on every occasion" else "in every group"
  factors <- unique(fixed$factor)
  nomo_log_add(
    log, stage = "invariance", object = paste(factors, collapse = ", "),
    metric = "latent_means_fixed",
    value = length(factors),
    reference = "A latent mean is identified only with an intercept held equal",
    severity = "review",
    observation = sprintf(
      paste(
        "No latent mean difference is estimated for %s at the %s %s: with",
        "every intercept of %s indicators released, %s latent mean is fixed",
        "at 0 %s."
      ),
      paste(factors, collapse = ", "),
      paste(unique(fixed$level), collapse = " and "),
      nomo_present_noun(length(unique(fixed$level)), "level", "levels"),
      nomo_present_noun(length(factors), "its", "their"),
      nomo_present_noun(length(factors), "its", "each"),
      unit
    ),
    recommendation = paste(
      "To compare latent means, keep at least one of the factor's intercepts",
      "equal; the decision to release them all is the researcher's."
    )
  )
}


nomo_invariance_latent_means_log <- function(latent_means) {
  log <- nomo_log_new()
  if (!nrow(latent_means)) return(log)
  # The most constrained level with latent means, the one a comparison would
  # usually be reported from.
  level <- latent_means$level[[nrow(latent_means)]]
  rows <- latent_means[latent_means$level == level, , drop = FALSE]
  number <- function(x) nomo_present_number(x, 2L)
  nomo_log_add(
    log, stage = "invariance", object = "latent_means",
    metric = "latent_means",
    value = nrow(rows),
    reference = paste(
      "Latent means are comparable only with invariant intercepts, fully or",
      "partially (Byrne, Shavelson, & Muth\u00e9n, 1989)"
    ),
    severity = "info",
    observation = sprintf(
      "At the %s level, latent means relative to %s, in its latent standard deviations: %s.",
      level, rows$reference_group[[1L]],
      paste0(
        rows$factor, " in ", rows$group, " ", number(rows$estimate), " [",
        number(rows$ci_lower), ", ", number(rows$ci_upper), "]",
        collapse = "; "
      )
    ),
    recommendation = paste(
      "As known-groups evidence, compare each difference with the one theory",
      "predicts (Hancock, 2001). If the intercepts are not invariant, release",
      "those the local-strain table points to with nomo_partial() before",
      "interpreting the means (Vandenberg & Lance, 2000)."
    )
  )
}
