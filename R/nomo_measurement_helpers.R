# Shared measurement-model helpers --------------------------------------------

# A model that names a variable the data lack would otherwise reach lavaan,
# whose error names its internal step rather than the argument to fix (#89).
# The check runs before fitting and names each absent variable. A model lavaan
# cannot parse is left to lavaan, which explains the syntax error.
nomo_check_model_variables <- function(model, data, data_arg = "data") {
  observed <- tryCatch(
    as.character(lavaan::lavNames(lavaan::lavaanify(model), type = "ov")),
    error = function(e) character()
  )
  absent <- setdiff(observed, names(data))
  if (length(absent)) {
    stop(
      sprintf(
        "`model` names variable(s) not found in `%s`: %s. Check the spelling against names(%s).",
        data_arg, paste(absent, collapse = ", "), data_arg
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}


# A model indicator stored as an ordered factor is categorical to lavaan
# whether or not `ordered` names it. Such columns are treated as declared, so
# what the result records is what was fitted (#145). `detected` holds the
# columns added here, for the decision log.
nomo_ordered_indicators <- function(model, data, ordered = character()) {
  ordered <- as.character(ordered)
  indicators <- tryCatch(
    as.character(lavaan::lavNames(lavaan::lavaanify(model), type = "ov")),
    error = function(e) character()
  )
  present <- intersect(indicators, names(data))
  stored <- present[vapply(data[present], is.ordered, logical(1))]
  detected <- setdiff(stored, ordered)
  list(ordered = c(ordered, detected), detected = detected)
}


nomo_ordered_detected_log <- function(log, detected, stage) {
  if (!length(detected)) return(log)
  nomo_log_add(
    log, stage = stage, object = paste(detected, collapse = ", "),
    metric = "ordered_detected",
    value = length(detected),
    reference = "Ordered factors are modeled as ordered-categorical indicators",
    severity = "review",
    observation = sprintf(
      "%s stored as %s and not named in `ordered`: %s. %s modeled as ordered, as lavaan fits %s.",
      nomo_present_count(length(detected), "indicator is", "indicators are"),
      nomo_present_noun(length(detected), "an ordered factor", "ordered factors"),
      paste(detected, collapse = ", "),
      nomo_present_noun(length(detected), "It is", "They are"),
      nomo_present_noun(length(detected), "it", "them")
    ),
    recommendation = paste(
      "Name these columns in `ordered` to make the choice explicit, or convert",
      "them to numeric to model them as continuous."
    )
  )
}


nomo_measurement_fit <- function(x, arg = "fit", allow_cross_loadings = FALSE) {
  wrapper <- NULL
  source <- "lavaan"

  if (inherits(x, "nomo_cfa")) {
    wrapper <- x
    x <- x$fit
    source <- "nomo_cfa"
  }

  is_lavaan <- inherits(x, "lavaan") ||
    tryCatch(methods::is(x, "lavaan"), error = function(e) FALSE)

  if (!is_lavaan) {
    stop(
      sprintf("`%s` must be a `nomo_cfa` object or fitted `lavaan` model.", arg),
      call. = FALSE
    )
  }

  converged <- isTRUE(tryCatch(
    lavaan::lavInspect(x, "converged"),
    error = function(e) FALSE
  ))

  if (!converged) {
    stop(
      sprintf(
        "`%s` did not converge. Measurement evidence is not computed from a nonconverged model.",
        arg
      ),
      call. = FALSE
    )
  }

  pe <- tryCatch(
    lavaan::parameterEstimates(x),
    error = function(e) NULL
  )
  lv <- tryCatch(
    as.character(lavaan::lavNames(x, type = "lv")),
    error = function(e) character()
  )

  if (!is.null(pe) && length(lv)) {
    # Shared by reliability and validity, so the messages name neither (#145).
    structural <- pe$op == "~" & pe$lhs %in% lv & pe$rhs %in% lv
    if (any(structural, na.rm = TRUE)) {
      stop(
        sprintf(
          paste(
            "`%s` contains latent structural regressions. Measurement evidence",
            "is computed from CFA measurement models only; fit or pass the",
            "measurement model separately."
          ),
          arg
        ),
        call. = FALSE
      )
    }

    higher_order <- pe$op == "=~" & pe$rhs %in% lv
    if (any(higher_order, na.rm = TRUE)) {
      stop(
        sprintf(
          paste(
            "`%s` contains a higher-order measurement model.",
            "This function evaluates first-order CFA composites; use",
            "`nomo_hierarchical()` for omega hierarchical, subscale omegas,",
            "explained common variance, and PUC in higher-order and bifactor models."
          ),
          arg
        ),
        call. = FALSE
      )
    }

    loading_cols <- intersect(c("lhs", "rhs", "group", "level"), names(pe))
    loadings <- pe[pe$op == "=~", loading_cols, drop = FALSE]
    block_cols <- intersect(c("group", "level"), names(loadings))
    if (length(block_cols)) {
      block_key <- apply(loadings[block_cols], 1L, paste, collapse = ":")
    } else {
      block_key <- rep("overall", nrow(loadings))
    }
    item_key <- paste(block_key, loadings$rhs, sep = "::")
    factor_count <- vapply(
      split(loadings$lhs, item_key),
      function(z) length(unique(z)),
      integer(1)
    )
    cross_keys <- names(factor_count)[factor_count > 1L]
    cross_loaded_items <- unique(loadings$rhs[item_key %in% cross_keys])

    if (length(cross_loaded_items) && !isTRUE(allow_cross_loadings)) {
      stop(
        paste0(
          sprintf("`%s` contains cross-loaded indicator(s): ", arg),
          paste(cross_loaded_items, collapse = ", "),
          ". Reliability requires a simple first-order CFA so the target composite is unambiguous.",
          " If this is a bifactor model, use `nomo_hierarchical()`."
        ),
        call. = FALSE
      )
    }
  } else {
    cross_loaded_items <- character()
  }

  # semTools reports a composite only for a factor with more than one
  # indicator, and leaves a lone composite unnamed. Its coefficients are named
  # from these factors, in model order, so a single-indicator factor beside
  # one scale does not leave that scale's omega under an invented name (#145).
  composite_names <- lv
  if (!is.null(pe) && length(lv)) {
    indicator_count <- vapply(lv, function(f) {
      length(unique(pe$rhs[pe$op == "=~" & pe$lhs == f]))
    }, integer(1))
    composite_names <- lv[indicator_count > 1L]
  }

  # lavaan fits a column stored as an ordered factor as categorical whether or
  # not `ordered` named it, and lavInspect(x, "ordered") lists only the named
  # ones. lavNames(x, "ov.ord") lists what was fitted (#145).
  ordered <- unique(tryCatch(
    as.character(lavaan::lavNames(x, type = "ov.ord")),
    error = function(e) character()
  ))

  ngroups <- suppressWarnings(as.integer(tryCatch(
    lavaan::lavInspect(x, "ngroups"),
    error = function(e) 1L
  ))[1L])
  nlevels <- suppressWarnings(as.integer(tryCatch(
    lavaan::lavInspect(x, "nlevels"),
    error = function(e) 1L
  ))[1L])
  if (!is.finite(ngroups) || ngroups < 1L) ngroups <- 1L
  if (!is.finite(nlevels) || nlevels < 1L) nlevels <- 1L

  post_check <- tryCatch(
    lavaan::lavInspect(x, "post.check"),
    error = function(e) NA
  )

  list(
    fit = x,
    wrapper = wrapper,
    source = source,
    ordered = ordered,
    post_check = post_check,
    parameter_estimates = pe,
    # The names semTools results are matched to, not every latent variable.
    latent_names = composite_names,
    cross_loaded_items = cross_loaded_items,
    ngroups = ngroups,
    nlevels = nlevels
  )
}


# Whether lavaan fitted ordered indicators with its theta parameterization,
# which fixes the residual variances of the latent responses rather than their
# total variances. semTools computes AVE and the latent-response coefficients
# in that unstandardized metric, so they differ from those of a delta fit of
# the same model (#145).
nomo_measurement_theta <- function(fit_info) {
  parameterization <- lavaan::lavInspect(fit_info$fit, "options")$parameterization
  length(fit_info$ordered) > 0L && identical(tolower(paste(parameterization)), "theta")
}


nomo_guidance_value <- function(guidance, name) {
  if (!is.list(guidance) || !name %in% names(guidance)) {
    stop(
      sprintf("`guidance` is missing required setting `%s`.", name),
      call. = FALSE
    )
  }

  value <- suppressWarnings(as.numeric(guidance[[name]])[1L])
  if (!is.finite(value)) {
    stop(
      sprintf("`guidance$%s` must be one finite numeric value.", name),
      call. = FALSE
    )
  }
  value
}


nomo_reliability_tidy <- function(x, metric, construct_names = NULL) {
  fallback_names <- function(existing, n) {
    if (!is.null(existing) && length(existing) == n && all(nzchar(existing))) {
      return(as.character(existing))
    }
    if (!is.null(construct_names) && length(construct_names) == n &&
        all(nzchar(construct_names))) {
      return(as.character(construct_names))
    }
    paste0("construct_", seq_len(n))
  }

  # semTools returns NA as a logical vector when no value is defined, as AVE
  # is for a factor with a cross-loaded indicator; it keeps its row (#145).
  values_like <- function(v) is.numeric(v) || is.logical(v)

  if (is.atomic(x) && is.null(dim(x)) && values_like(x)) {
    values <- as.numeric(x)
    blocks <- names(x)
    # One composite in a multi-group model comes back named by group.
    if (length(construct_names) == 1L && length(values) > 1L &&
        !is.null(blocks) && !any(blocks %in% construct_names)) {
      return(tibble::tibble(
        construct = as.character(construct_names),
        block = as.character(blocks),
        metric = metric,
        estimate = values
      ))
    }
    nm <- fallback_names(blocks, length(values))
    return(tibble::tibble(
      construct = nm,
      block = "overall",
      metric = metric,
      estimate = values
    ))
  }

  if (is.data.frame(x)) {
    meta_names <- intersect(names(x), c("group", "level", "block"))
    value_names <- setdiff(names(x), meta_names)
    value_names <- value_names[vapply(x[value_names], values_like, logical(1))]

    if (!length(value_names)) return(tibble::tibble())

    # Without a group column, a multi-group result names its groups in the
    # row names (#145).
    if (length(meta_names)) {
      block <- apply(x[meta_names], 1L, function(z) paste(z, collapse = ":"))
    } else if (nrow(x) == 1L) {
      block <- "overall"
    } else if (.row_names_info(x) > 0L) {
      block <- rownames(x)
    } else {
      block <- paste0("block_", seq_len(nrow(x)))
    }

    rows <- lapply(value_names, function(v) {
      tibble::tibble(
        construct = v,
        block = as.character(block),
        metric = metric,
        estimate = as.numeric(x[[v]])
      )
    })
    return(dplyr::bind_rows(rows))
  }

  if (is.list(x)) {
    nm <- fallback_names(names(x), length(x))

    rows <- lapply(seq_along(x), function(i) {
      vals <- suppressWarnings(as.numeric(x[[i]]))
      if (!length(vals)) return(NULL)
      inner <- names(x[[i]])
      # A multilevel result lists each level, with that level's factors
      # inside it.
      if (!is.null(inner) && all(inner %in% construct_names)) {
        return(tibble::tibble(
          construct = inner,
          block = nm[[i]],
          metric = metric,
          estimate = vals
        ))
      }
      blocks <- inner
      if (is.null(blocks) || any(!nzchar(blocks))) {
        blocks <- if (length(vals) == 1L) "overall" else paste0("block_", seq_along(vals))
      }
      tibble::tibble(
        construct = nm[[i]],
        block = as.character(blocks),
        metric = metric,
        estimate = vals
      )
    })
    return(dplyr::bind_rows(rows))
  }

  tibble::tibble()
}


nomo_reliability_item_types <- function(fit_info) {
  pe <- fit_info$parameter_estimates
  if (is.null(pe)) return(tibble::tibble())

  # A multi-group model lists each loading once per group; an indicator is
  # counted once.
  loads <- unique(pe[pe$op == "=~", c("lhs", "rhs"), drop = FALSE])
  if (!nrow(loads)) return(tibble::tibble())

  loads$ordered <- loads$rhs %in% fit_info$ordered
  # In the order the model defines the constructs, as `omega` and the other
  # tables list them; split() alone would sort them alphabetically (#145).
  pieces <- split(loads, factor(loads$lhs, levels = unique(loads$lhs)))

  tibble::tibble(
    construct = names(pieces),
    n_items = vapply(pieces, nrow, integer(1)),
    n_ordered = vapply(pieces, function(z) sum(z$ordered), integer(1)),
    indicator_type = vapply(pieces, function(z) {
      n_ordered <- sum(z$ordered)
      if (n_ordered == 0L) {
        "continuous"
      } else if (n_ordered == nrow(z)) {
        "ordered"
      } else {
        "mixed"
      }
    }, character(1))
  )
}



# The fit measures nomologR reads: the chi-square test, CFI, TLI, RMSEA with
# its interval, and SRMR, each in its standard, scaled, and robust versions.
# lavaan computes only the measures named. Its full set adds the GFI family and
# other indices nomologR never shows, which took most of the time with
# full-information maximum likelihood (#183).
nomo_fit_measure_names <- c(
  "chisq", "df", "pvalue", "chisq.scaled", "df.scaled", "pvalue.scaled",
  "cfi", "cfi.scaled", "cfi.robust", "tli", "tli.scaled", "tli.robust",
  "rmsea", "rmsea.scaled", "rmsea.robust",
  "rmsea.ci.lower", "rmsea.ci.lower.scaled", "rmsea.ci.lower.robust",
  "rmsea.ci.upper", "rmsea.ci.upper.scaled", "rmsea.ci.upper.robust",
  "srmr"
)


# The measures nomologR reads, with the versions lavaan's full set has. Asked
# for by name, lavaan can return versions its full set leaves out: with ULS on
# continuous data, its second test makes the CFI and RMSEA helpers add scaled
# versions, although the model has no scaled test. lavaan's full set has the
# scaled versions only with a scaled chi-square, and the robust ones only with
# a scaled chi-square, categorical data, or full-information maximum
# likelihood, so the same rule is applied here (#183).
nomo_fit_measures_read <- function(fit, extra = character()) {
  measures <- lavaan::fitMeasures(fit, c(nomo_fit_measure_names, extra))
  read <- as.character(names(measures))
  scaled <- "chisq.scaled" %in% read
  robust <- scaled || isTRUE(lavaan::lavInspect(fit, "categorical")) ||
    lavaan::lavInspect(fit, "options")$missing %in% c("ml", "ml.x")
  drop <- (!scaled & endsWith(read, ".scaled")) | (!robust & endsWith(read, ".robust"))
  if (any(drop)) measures <- structure(measures[!drop], class = class(measures))
  measures
}


# The fit context of reliability and validity. A nomo_cfa result passes the
# fit measures it stored, which are reused rather than computed again (#183).
nomo_reliability_fit_context <- function(fit, guidance, measures = NULL) {
  if (is.null(measures)) {
    measures <- tryCatch(nomo_fit_measures_read(fit),
                         error = function(e) numeric())
  }
  if (!length(measures)) return(tibble::tibble())

  tryCatch(
    nomo_cfa_fit_evidence(measures, guidance = guidance),
    error = function(e) tibble::tibble()
  )
}


# Validity-evidence helpers ----------------------------------------------------

nomo_validity_ave_tidy <- function(x, construct_names = NULL) {
  out <- nomo_reliability_tidy(x, metric = "AVE", construct_names = construct_names)
  if (!nrow(out)) return(tibble::tibble())
  out$metric <- NULL
  out
}


nomo_matrix_pairs <- function(mat, value_name = "estimate", block = "overall") {
  if (!is.matrix(mat) || nrow(mat) < 2L || ncol(mat) < 2L) {
    return(tibble::tibble())
  }

  # A matrix with at least two rows and columns always has at least one
  # lower-triangle pair.
  idx <- which(lower.tri(mat), arr.ind = TRUE)

  rn <- rownames(mat)
  cn <- colnames(mat)
  if (is.null(rn)) rn <- paste0("V", seq_len(nrow(mat)))
  if (is.null(cn)) cn <- paste0("V", seq_len(ncol(mat)))

  out <- tibble::tibble(
    construct_1 = rn[idx[, "row"]],
    construct_2 = cn[idx[, "col"]],
    block = block
  )
  out[[value_name]] <- as.numeric(mat[idx])
  out
}


# A group as its label. lavaan numbers the groups in the parameter table and
# standardizedSolution(), except for a model with both groups and levels,
# written with explicit `group:` blocks, where it stores each group's label;
# indexing the labels with a label gave NA (#145).
nomo_lavaan_group_label <- function(group, labels) {
  if (is.numeric(group)) {
    as.character(labels[group])
  } else {
    as.character(group)
  }
}


# The block of each row of a lavaan parameter table, named as the AVE table
# names its blocks: the group ("Pasteur"), the level ("within"), the group and
# the level joined by `sep` ("even:within"), or "overall" for a model with one
# group and one level. `groups` and `levels` are lavaan's labels.
nomo_lavaan_block_label <- function(pt, groups, levels, sep = ":") {
  label <- rep("overall", nrow(pt))
  if (length(groups) > 1L) label <- nomo_lavaan_group_label(pt$group, groups)
  if (length(levels) > 1L) {
    level <- as.character(levels[pt$level])
    label <- if (length(groups) > 1L) paste(label, level, sep = sep) else level
  }
  label
}


# The block of each latent correlation standardizedSolution() gives, named as
# the AVE table names its blocks, so the two tables' blocks agree.
# standardizedSolution() gives a row's group but not its level, so each row is
# matched with its parameter in the parameter table, where the k-th row of a
# pair in a group is the k-th parameter of that pair there. The block had
# named only the group, so a two-level model's within and between
# correlations had the same block (#145).
nomo_validity_latent_blocks <- function(rows, fit) {
  pt <- as.data.frame(lavaan::parTable(fit))
  pt <- pt[pt$op == "~~" & pt$lhs != pt$rhs, , drop = FALSE]
  block <- nomo_lavaan_block_label(
    pt, lavaan::lavInspect(fit, "group.label"), lavaan::lavInspect(fit, "level.label")
  )
  key <- function(a, b, group) {
    pair <- paste(pmin(a, b), pmax(a, b), group, sep = "\r")
    paste(pair, stats::ave(seq_along(pair), pair, FUN = seq_along), sep = "\r")
  }
  grouped <- "group" %in% names(rows)
  pos <- match(key(rows$lhs, rows$rhs, if (grouped) rows$group else ""),
               key(pt$lhs, pt$rhs, if (grouped) pt$group else ""))
  block[pos]
}


nomo_validity_latent_correlations <- function(fit) {
  lv <- tryCatch(
    as.character(lavaan::lavNames(fit, type = "lv")),
    error = function(e) character()
  )

  standardized <- tryCatch(
    tibble::as_tibble(lavaan::standardizedSolution(fit, type = "std.all")),
    error = function(e) tibble::tibble()
  )

  if (length(lv) && nrow(standardized) &&
      all(c("lhs", "op", "rhs", "est.std") %in% names(standardized))) {
    rows <- standardized[
      standardized$op == "~~" &
        standardized$lhs %in% lv &
        standardized$rhs %in% lv &
        standardized$lhs != standardized$rhs,
      ,
      drop = FALSE
    ]

    if (nrow(rows)) {
      block <- nomo_validity_latent_blocks(rows, fit)

      get_num <- function(name) {
        if (name %in% names(rows)) suppressWarnings(as.numeric(rows[[name]]))
        else rep(NA_real_, nrow(rows))
      }

      return(tibble::tibble(
        construct_1 = as.character(rows$lhs),
        construct_2 = as.character(rows$rhs),
        block = as.character(block),
        correlation = get_num("est.std"),
        ci_lower = get_num("ci.lower"),
        ci_upper = get_num("ci.upper")
      ))
    }
  }

  cor_lv <- tryCatch(lavaan::lavInspect(fit, "cor.lv"), error = function(e) NULL)

  add_ci <- function(x) {
    if (!nrow(x)) return(x)
    x$ci_lower <- NA_real_
    x$ci_upper <- NA_real_
    x
  }

  if (is.matrix(cor_lv)) {
    return(add_ci(nomo_matrix_pairs(cor_lv, value_name = "correlation")))
  }

  if (is.list(cor_lv)) {
    nms <- names(cor_lv)
    if (is.null(nms) || any(!nzchar(nms))) nms <- paste0("block_", seq_along(cor_lv))
    return(dplyr::bind_rows(lapply(seq_along(cor_lv), function(i) {
      add_ci(nomo_matrix_pairs(
        cor_lv[[i]], value_name = "correlation", block = nms[[i]]
      ))
    })))
  }

  tibble::tibble()
}

nomo_validity_standardized_loadings <- function(fit, guidance) {
  standardized <- tryCatch(
    tibble::as_tibble(lavaan::standardizedSolution(fit, type = "std.all")),
    error = function(e) tibble::tibble()
  )
  nomo_cfa_loadings(standardized, guidance = guidance)
}


nomo_validity_htmt_inputs <- function(fit_info) {
  if (fit_info$ngroups != 1L || fit_info$nlevels != 1L) {
    return(list(
      available = FALSE,
      reason = paste(
        "HTMT/HTMT2 is not silently pooled across groups or levels.",
        "nomologR reports it only for single-group, single-level measurement models."
      )
    ))
  }

  if (length(fit_info$cross_loaded_items)) {
    return(list(
      available = FALSE,
      reason = paste0(
        "HTMT/HTMT2 was not computed because ",
        nomo_present_noun(length(fit_info$cross_loaded_items),
                          "a cross-loaded indicator makes", "cross-loaded indicators make"),
        " simple trait membership ambiguous: ",
        paste(fit_info$cross_loaded_items, collapse = ", "),
        "."
      )
    ))
  }

  pe <- fit_info$parameter_estimates
  if (is.null(pe)) {
    return(list(
      available = FALSE,
      reason = "Measurement-model loadings could not be recovered from the fitted model."
    ))
  }

  # HTMT compares the correlations between two constructs' indicators with
  # those within each construct. With one construct, or a construct with one
  # indicator, it is not defined at all: that is not applicable, not a missing
  # result (#145). Pairs with a single-indicator construct are left out, and the
  # rest are computed.
  loads <- unique(pe[pe$op == "=~", c("lhs", "rhs"), drop = FALSE])
  constructs <- unique(loads$lhs)
  if (length(constructs) < 2L) {
    return(list(
      available = FALSE,
      applicable = FALSE,
      reason = "HTMT/HTMT2 compares two or more constructs, and this model has one."
    ))
  }
  n_items <- vapply(constructs, function(f) sum(loads$lhs == f), integer(1))
  single <- constructs[n_items < 2L]
  if (length(constructs) - length(single) < 2L) {
    return(list(
      available = FALSE,
      applicable = FALSE,
      reason = paste0(
        "HTMT/HTMT2 is not defined for a construct with one indicator (",
        paste(single, collapse = ", "), "), which has no within-construct ",
        "correlations, and fewer than two constructs have more than one."
      )
    ))
  }
  loads <- loads[!loads$lhs %in% single, , drop = FALSE]

  split_items <- split(loads$rhs, loads$lhs)
  model <- paste(
    vapply(
      names(split_items),
      function(f) paste0(f, " =~ ", paste(unique(split_items[[f]]), collapse = " + ")),
      character(1)
    ),
    collapse = "\n"
  )

  dat <- tryCatch(
    lavaan::lavInspect(fit_info$fit, "data"),
    error = function(e) NULL
  )
  if (is.list(dat) && length(dat) == 1L) dat <- dat[[1L]]
  if (!is.matrix(dat) && !is.data.frame(dat)) {
    return(list(
      available = FALSE,
      reason = "Raw observed data could not be recovered from the fitted lavaan object."
    ))
  }

  dat <- as.data.frame(dat)
  ov <- tryCatch(
    as.character(lavaan::lavNames(fit_info$fit, type = "ov")),
    error = function(e) character()
  )
  if (length(ov) == ncol(dat)) names(dat) <- ov

  # In the order semTools::htmt() takes the indicators from `model`, so that
  # the bootstrap's correlations are computed on the same columns as its own.
  required <- unique(unlist(split_items, use.names = FALSE))
  if (!all(required %in% names(dat))) {
    return(list(
      available = FALSE,
      reason = "Recovered model data could not be aligned with the indicators required for HTMT/HTMT2."
    ))
  }

  list(
    available = TRUE,
    reason = "",
    model = model,
    data = dat[, required, drop = FALSE],
    # In model order, as the output names constructs and items.
    items = split_items[unique(loads$lhs)],
    ordered = intersect(fit_info$ordered, required),
    single = single
  )
}


# The missing-data handling of the fitted model, in the terms semTools::htmt()
# passes to lavaan::lavCor(): full information when the model used maximum
# likelihood (or a two-stage estimate of the same saturated moments), pairwise
# when it used pairwise deletion, and listwise otherwise (#145).
nomo_validity_htmt_missing <- function(fit) {
  mode <- tolower(as.character(
    tryCatch(lavaan::lavInspect(fit, "options")$missing, error = function(e) "")
  )[1L])
  if (mode %in% c("ml", "ml.x", "two.stage", "robust.two.stage")) {
    "fiml"
  } else if (mode %in% c("pairwise", "available.cases", "doubly.robust")) {
    "pairwise"
  } else {
    "listwise"
  }
}


# The cases the HTMT correlations rest on under each handling: the complete
# cases, the smallest pairwise count, or every case with any indicator observed.
# `used` marks the correlations behind a value that is given (#207), so that
# neither a pairwise count of 0 nor a case without any of their indicators is
# reported for values that do not rest on it.
nomo_validity_htmt_n <- function(data, missing, used = matrix(TRUE, ncol(data), ncol(data))) {
  observed <- !is.na(as.matrix(data))
  as.integer(switch(
    missing,
    listwise = sum(rowSums(!observed) == 0L),
    pairwise = min(crossprod(observed)[used]),
    sum(rowSums(observed[, colSums(used) > 0, drop = FALSE]) > 0L)
  ))
}


# The pairs of constructs whose ratio would use two indicators that no case has
# both of (#207). Planned missing data can have such indicators. Nothing is known
# of their correlation, but lavaan::lavCor() gives one: exactly 0 under pairwise
# deletion, and 0 or another arbitrary value under full information. A 0 between
# two constructs makes HTMT2 0 and lowers HTMT, and a 0 within one makes HTMT2
# infinite and raises HTMT. Listwise deletion uses complete cases, which have
# every indicator.
#
# `pairs` has those pairs in model order, with the indicators by name in `items`.
# `linked` is FALSE when no case has an indicator of both constructs. The data
# then say nothing about the latent correlation either, and lavaan leaves it at 0.
# `used` marks, over the columns of the data, the correlations that the other
# pairs of constructs rest on.
nomo_validity_htmt_apart <- function(inputs, missing) {
  items <- unlist(inputs$items, use.names = FALSE)
  construct <- rep(names(inputs$items), lengths(inputs$items))
  joint <- crossprod(!is.na(as.matrix(inputs$data[items])))
  never <- joint == 0 & lower.tri(joint) & !identical(missing, "listwise")
  pairs <- utils::combn(names(inputs$items), 2L)
  used <- joint < 0
  without <- lapply(seq_len(ncol(pairs)), function(i) {
    own <- construct %in% pairs[, i]
    at <- which(never & outer(own, own), arr.ind = TRUE)
    if (!nrow(at)) used[own, own] <<- TRUE
    paste(items[at[, "col"]], "and", items[at[, "row"]], recycle0 = TRUE)
  })
  linked <- apply(pairs, 2L, function(pair) {
    any(joint[construct == pair[[1L]], construct == pair[[2L]]] > 0)
  })
  apart <- lengths(without) > 0L
  list(
    pairs = tibble::tibble(
      construct_1 = pairs[1L, apart], construct_2 = pairs[2L, apart], items = without[apart],
      linked = linked[apart]
    ),
    used = used[names(inputs$data), names(inputs$data)]
  )
}


# The indicators whose correlations are computed together, for the estimate and
# for every resample: as a rule all of them at once, as semTools::htmt() does.
#
# When two indicators have no case in common, all correlations cannot be computed
# at once. Under full information lavaan then fits a model in which the unknown
# one is fixed, and with strong loadings that distorts the others too: pairs of
# constructs without such indicators came out about .05 too low (#207). Under
# pairwise deletion the 0 it fills in can make the whole matrix not positive
# definite, which is an error. The indicators of a pair without such
# indicators all have joint cases, so each of these pairs is computed from its
# own.
#
# A block has the indicators and the model rows of its constructs, the pairs of
# constructs it gives a ratio for, as positions in nomo_matrix_pairs(), and the
# cells of its own matrix they are in. `apart` is the table of pairs without a
# ratio, from nomo_validity_htmt_apart().
nomo_validity_htmt_blocks <- function(model, apart = NULL) {
  model <- lavaan::lavaanify(model)
  model <- model[model$op == "=~", , drop = FALSE]
  constructs <- unique(model$lhs)
  # The order of the lower triangle, and its names for a pair.
  at <- utils::combn(length(constructs), 2L)
  pairs <- tibble::tibble(construct_1 = constructs[at[2L, ]], construct_2 = constructs[at[1L, ]])
  sets <- if (NROW(apart)) {
    as.list(which(is.na(nomo_validity_apart_row(pairs, apart))))
  } else {
    list(seq_len(nrow(pairs)))
  }
  list(constructs = constructs, sets = lapply(sets, function(set) {
    own <- constructs[constructs %in% unlist(pairs[set, ])]
    rows <- model[model$lhs %in% own, , drop = FALSE]
    list(
      items = unique(rows$rhs), model = rows, pairs = set,
      cells = cbind(match(pairs$construct_1[set], own), match(pairs$construct_2[set], own))
    )
  }))
}


# The ratios of one block, a matrix for each of `methods`, from the correlations
# of its indicators in `data`. The estimate and each resample are computed here,
# so they cannot differ in how.
#
# Nothing here calls another function of this package, so that a worker needs
# only lavaan and semTools (nomo_validity_boot_workers()).
nomo_validity_htmt_ratios <- function(data, block, missing, ordered, methods, pearson = FALSE) {
  own <- data[, block$items, drop = FALSE]
  if (ncol(own) < ncol(data)) {
    # A case on a form without any of these indicators is not an empty case,
    # which lavaan would warn about.
    own <- own[rowSums(!is.na(own)) > 0 | rowSums(!is.na(data)) == 0, , drop = FALSE]
    ordered <- ordered[ordered %in% block$items]
  }
  if (pearson) {
    r <- stats::cor(own, use = "complete.obs")
  } else {
    # lavaan prints a table of the variables before some of its errors.
    utils::capture.output(r <- lavaan::lavCor(
      own, missing = missing, ordered = if (length(ordered)) ordered
    ))
  }
  # semTools::htmt() averages over the correlations there are, so a missing
  # one would change what is estimated without a word.
  if (anyNA(r)) stop("a correlation was undefined, as for an indicator without variance")
  r <- matrix(r, nrow = ncol(own), dimnames = list(colnames(own), colnames(own)))
  # A correlation that is zero up to rounding, as one of two-category items
  # can be, would give a ratio of a few thousand in place of an infinite one.
  r[abs(r) < 1e-12] <- 0
  ratios <- lapply(methods, function(method) {
    # The one warning says that the model is already a parameter table.
    suppressWarnings(semTools::htmt(
      model = block$model, sample.cov = r, absolute = TRUE, htmt2 = method == "HTMT2"
    ))
  })
  names(ratios) <- methods
  ratios
}


# The estimates: for each method, the matrix over all constructs, NA where a
# pair has no ratio. `blocks` is from nomo_validity_htmt_blocks().
nomo_validity_htmt_matrices <- function(inputs, blocks, missing, methods) {
  k <- length(blocks$constructs)
  out <- matrix(NA_real_, k, k, dimnames = list(blocks$constructs, blocks$constructs))
  diag(out) <- 1
  class(out) <- c("lavaan.matrix.symmetric", "matrix")
  out <- rep(list(out), length(methods))
  names(out) <- methods
  for (block in blocks$sets) {
    ratios <- nomo_validity_htmt_ratios(inputs$data, block, missing, inputs$ordered, methods)
    at <- rbind(block$cells, block$cells[, 2:1])
    for (method in methods) {
      from <- ratios[[method]]
      own <- rownames(from)
      diag(out[[method]])[match(own, blocks$constructs)] <- diag(from)
      out[[method]][cbind(own[at[, 1L]], own[at[, 2L]])] <- from[at]
    }
  }
  out
}


# The row of `apart`, the pairs found above, for each row of a table of pairs,
# or NA. The HTMT-family tables name a pair in the other order.
# `block = TRUE` also matches the group.
nomo_validity_apart_row <- function(tab, apart, block = FALSE) {
  key <- function(x) {
    if (!NROW(x)) return(character())
    paste(pmin(x$construct_1, x$construct_2), pmax(x$construct_1, x$construct_2),
          if (block) x$block, sep = "\r")
  }
  match(key(tab), key(apart))
}


# Up to three names and the number of others: "a, b, c, and 4 more".
nomo_validity_up_to_three <- function(x, sep = ", ") {
  more <- length(x) - 3L
  if (more > 0L) x <- c(x[1:3], paste("and", more, "more"))
  paste(x, collapse = sep)
}


# Pairs of constructs in a sentence: "A vs. B and A vs. C", or three of them and
# the number of others.
nomo_validity_name_pairs <- function(x) {
  if (length(x) > 3L) nomo_validity_up_to_three(x) else nomo_present_or(x, "and")
}


# The pairs of constructs that no case has an indicator of both of, and whose
# latent correlation the data therefore say nothing about (#207), whether or not
# a ratio is defined or was requested for them: a construct with one indicator is
# among them. `block` is the group, as in nomo_validity_latent_correlations().
# With two levels, the cases of a cluster can link two constructs, so a
# multilevel model has none here.
nomo_validity_unlinked <- function(fit_info) {
  none <- tibble::tibble(construct_1 = character(), construct_2 = character(),
                         block = character())
  # A fit to a covariance matrix has no data to look at.
  data <- tryCatch(lavaan::lavInspect(fit_info$fit, "data"), error = function(e) NULL)
  if (is.null(data) || fit_info$nlevels != 1L) return(none)
  if (!is.list(data)) data <- list(overall = data)
  loads <- unique(as.data.frame(fit_info$parameter_estimates)[c("lhs", "op", "rhs")])
  loads <- loads[loads$op == "=~", , drop = FALSE]
  constructs <- unique(loads$lhs)
  dplyr::bind_rows(none, lapply(names(data), function(block) {
    observed <- !is.na(data[[block]])
    answered <- vapply(constructs, function(f) {
      rowSums(observed[, loads$rhs[loads$lhs == f], drop = FALSE]) > 0
    }, logical(nrow(observed)))
    joint <- crossprod(answered)
    at <- which(joint == 0 & upper.tri(joint), arr.ind = TRUE)
    tibble::tibble(construct_1 = constructs[at[, "row"]], construct_2 = constructs[at[, "col"]],
                   block = rep(block, nrow(at)))
  }))
}


# Why a pair has no ratio, to follow "because".
nomo_validity_apart_why <- function(items) {
  if (length(items) == 1L) {
    return(paste("items", items, "were never answered by the same person, so their",
                 "correlation is unknown"))
  }
  paste(length(items), "pairs of items were never answered by the same person, so their",
        "correlations are unknown:", nomo_validity_up_to_three(items, "; "))
}


# Whether the CFA used the 0 that lavaan gives for an unknown correlation, as it
# does when it is fitted to pairwise correlations. Full information and pairwise
# likelihood (PML) use only the indicators each case has.
nomo_validity_cfa_zero <- function(fit) {
  options <- lavaan::lavInspect(fit, "options")
  identical(options$missing, "pairwise") && !identical(options$estimator, "PML")
}


# What limits the latent correlation as evidence for the pairs in `apart`, the
# rows of a result's `htmt_apart`, or "".
nomo_validity_apart_latent <- function(apart) {
  none <- apart[!apart$linked, , drop = FALSE]
  paste0(
    "",
    if (any(apart$linked & apart$cfa_zero)) {
      paste(
        " The CFA used pairwise deletion, in which lavaan takes an unknown correlation as 0",
        "as well, so the latent correlation can be off. For continuous items, fit the CFA",
        "with `missing = \"fiml\"` instead."
      )
    },
    if (nrow(none)) {
      paste0(
        " ", nomo_validity_unlinked_text(paste(none$construct_1, none$construct_2, sep = " vs. ")),
        " There is no evidence of their separation in these data."
      )
    }
  )
}


# What is said of pairs of constructs that no case links.
nomo_validity_unlinked_text <- function(pairs) {
  one <- length(pairs) == 1L
  paste0(
    "For ", nomo_validity_name_pairs(pairs), ", no one answered items of both constructs, so ",
    if (one) "the latent correlation is" else "the latent correlations are",
    " unknown, and the ", if (one) "value lavaan gives for it is" else "values lavaan gives for them are",
    " no evidence."
  )
}


# Whether a ratio has a value to show. An infinite one does. So does NaN, zero
# divided by zero: the ratio was computed and is undefined. NA is a ratio not
# requested, not computed, or not given.
nomo_validity_has_ratio <- function(x) {
  !is.na(x) | is.nan(x)
}


# What a ratio that is not a finite number means, to follow its name.
nomo_validity_not_finite_text <- function(method, value) {
  if (is.nan(value)) {
    return(paste("is undefined, because correlations both within a construct and between",
                 "the two constructs are zero"))
  }
  paste("is infinite (Inf), because", if (method == "HTMT2") "a" else "every",
        "correlation within a construct is zero")
}


# `unlinked` has the pairs of constructs whose latent correlation is unknown,
# which have no comparison (#207).
nomo_validity_fornell_larcker <- function(fit, ave, unlinked = NULL) {
  cor_lv <- tryCatch(
    lavaan::lavInspect(fit, "cor.lv"),
    error = function(e) NULL
  )
  if (!is.matrix(cor_lv)) {
    return(list(
      matrix = NULL,
      pairs = tibble::tibble(),
      reason = "A single latent-correlation matrix was not available."
    ))
  }

  ave_overall <- ave[ave$block == "overall", , drop = FALSE]
  if (!nrow(ave_overall)) {
    return(list(
      matrix = NULL,
      pairs = tibble::tibble(),
      reason = "Single-block AVE values were not available."
    ))
  }

  ave_named <- stats::setNames(ave_overall$estimate, ave_overall$construct)
  factors <- intersect(rownames(cor_lv), names(ave_named))
  if (length(factors) < 2L) {
    return(list(
      matrix = NULL,
      pairs = tibble::tibble(),
      reason = "AVE and latent-correlation factor names could not be aligned for at least two constructs."
    ))
  }

  mat <- cor_lv[factors, factors, drop = FALSE]
  for (i in seq_len(NROW(unlinked))) {
    at <- match(unlist(unlinked[i, c("construct_1", "construct_2")]), factors)
    # A construct without an AVE is not in the comparison.
    if (!anyNA(at)) mat[rbind(at, rev(at))] <- NA_real_
  }
  diag_values <- ave_named[factors]
  diag_values[!is.finite(diag_values) | diag_values < 0] <- NA_real_
  diag(mat) <- sqrt(diag_values)

  corr_pairs <- nomo_matrix_pairs(mat, value_name = "latent_correlation")
  if (nrow(corr_pairs)) {
    corr_pairs$sqrt_ave_1 <- sqrt(ave_named[corr_pairs$construct_1])
    corr_pairs$sqrt_ave_2 <- sqrt(ave_named[corr_pairs$construct_2])
    corr_pairs$abs_latent_correlation <- abs(corr_pairs$latent_correlation)
    corr_pairs$min_sqrt_ave <- pmin(
      corr_pairs$sqrt_ave_1,
      corr_pairs$sqrt_ave_2,
      na.rm = FALSE
    )
    corr_pairs$difference <- corr_pairs$min_sqrt_ave - corr_pairs$abs_latent_correlation
    corr_pairs$attention <- ifelse(
      !is.finite(corr_pairs$difference),
      "unavailable",
      ifelse(corr_pairs$difference <= 0, "review", "info")
    )
  }

  list(matrix = mat, pairs = corr_pairs, reason = "")
}
