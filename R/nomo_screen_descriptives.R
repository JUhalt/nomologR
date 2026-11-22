# Item descriptives and the concentration and near-zero-variance rows. The
# floor and ceiling of a numeric-discrete item are the ends of the declared
# response scale when `scale_range` is given. Otherwise they are the lowest and
# highest observed values, since a numeric item shows only the values used: a
# pile-up in the middle of a scale whose lower categories went unused would
# read as a floor effect (#145).
nomo_screen_descriptives <- function(selected, item_summary, guidance,
                                     scale_range = NULL) {
  items <- names(selected)

  get_scalar_guidance <- function(name, fallback) {
    value <- guidance[[name]]
    if (
      is.null(value) ||
        !is.numeric(value) ||
        length(value) != 1L ||
        !is.finite(value)
    ) {
      return(fallback)
    }
    as.numeric(value)
  }

  concentration_reference <- get_scalar_guidance(
    "response_concentration_reference",
    0.80
  )
  nzv_frequency_reference <- get_scalar_guidance(
    "nzv_frequency_ratio_reference",
    19
  )
  nzv_percent_unique_reference <- get_scalar_guidance(
    "nzv_percent_unique_reference",
    10
  )

  item_summary$percent_unique <- NA_real_
  item_summary$frequency_ratio <- NA_real_
  item_summary$near_zero_variance <- FALSE
  item_summary$floor_prop <- NA_real_
  item_summary$ceiling_prop <- NA_real_
  item_summary$skewness <- NA_real_
  item_summary$excess_kurtosis <- NA_real_

  decision_log <- nomo_log_new()

  for (item in items) {
    idx <- match(item, item_summary$item)
    x <- selected[[item]]

    n_observed <- item_summary$n_observed[[idx]]
    n_unique <- item_summary$n_unique[[idx]]
    item_type <- item_summary$item_type[[idx]]
    constant <- isTRUE(item_summary$constant[[idx]])
    all_missing <- isTRUE(item_summary$all_missing[[idx]])

    if (all_missing || n_observed == 0L) {
      next
    }

    item_summary$percent_unique[[idx]] <-
      100 * n_unique / n_observed

    observed <- x[!is.na(x)]

    counts <- as.integer(table(observed, useNA = "no"))
    counts <- sort(counts[counts > 0L], decreasing = TRUE)

    if (length(counts) >= 2L) {
      item_summary$frequency_ratio[[idx]] <-
        counts[[1L]] / counts[[2L]]
    } else if (length(counts) == 1L) {
      item_summary$frequency_ratio[[idx]] <- Inf
    }

    if (!constant && length(counts) >= 2L) {
      item_summary$near_zero_variance[[idx]] <-
        is.finite(item_summary$frequency_ratio[[idx]]) &&
        item_summary$frequency_ratio[[idx]] >= nzv_frequency_reference &&
        item_summary$percent_unique[[idx]] <= nzv_percent_unique_reference
    }

    if (item_type == "ordered" && length(levels(x)) > 2L) {
      lev <- levels(x)
      observed_chr <- as.character(observed)

      item_summary$floor_prop[[idx]] <-
        mean(observed_chr == lev[[1L]])

      item_summary$ceiling_prop[[idx]] <-
        mean(observed_chr == lev[[length(lev)]])
    } else if (
      item_type == "numeric_discrete" &&
        is.numeric(x) &&
        n_unique > 2L
    ) {
      # A numeric-discrete item's values are all finite.
      ends <- if (is.null(scale_range)) range(observed) else scale_range
      item_summary$floor_prop[[idx]] <- mean(observed == ends[[1L]])
      item_summary$ceiling_prop[[idx]] <- mean(observed == ends[[2L]])
    }

    if (
      item_type == "numeric_continuous" &&
        is.numeric(x)
    ) {
      finite_observed <- observed[is.finite(observed)]

      if (
        length(finite_observed) >= 3L &&
          stats::sd(finite_observed) > 0
      ) {
        centered <- finite_observed - mean(finite_observed)
        m2 <- mean(centered^2)

        if (m2 > 0) {
          item_summary$skewness[[idx]] <-
            mean(centered^3) / (m2^(3 / 2))
        }
      }

      if (
        length(finite_observed) >= 4L &&
          stats::sd(finite_observed) > 0
      ) {
        centered <- finite_observed - mean(finite_observed)
        m2 <- mean(centered^2)

        if (m2 > 0) {
          item_summary$excess_kurtosis[[idx]] <-
            mean(centered^4) / (m2^2) - 3
        }
      }
    }

    if (
      !constant &&
        is.finite(item_summary$mode_prop[[idx]]) &&
        item_summary$mode_prop[[idx]] >= concentration_reference
    ) {
      floor_prop <- item_summary$floor_prop[[idx]]
      ceiling_prop <- item_summary$ceiling_prop[[idx]]

      metric <- "response_concentration"
      boundary_note <- ""
      # Where the ends come from: a numeric-discrete item's declared scale or
      # only the values observed; any other item's own categories. Only a
      # numeric-discrete item has ends taken from `scale_range`, so only its
      # recommendation asks for it (#145).
      end_word <- if (item_type != "numeric_discrete") {
        "response category"
      } else if (is.null(scale_range)) {
        "observed value"
      } else {
        "category of the declared response scale"
      }

      if (
        is.finite(floor_prop) &&
          floor_prop >= concentration_reference
      ) {
        metric <- "floor_concentration"
        boundary_note <- sprintf(" at the lowest %s", end_word)
      } else if (
        is.finite(ceiling_prop) &&
          ceiling_prop >= concentration_reference
      ) {
        metric <- "ceiling_concentration"
        boundary_note <- sprintf(" at the highest %s", end_word)
      }

      decision_log <- nomo_log_add(
        decision_log,
        stage = "screen",
        object = item,
        metric = metric,
        value = item_summary$mode_prop[[idx]],
        reference = sprintf(
          "Teaching reference %s of responses in one category; not a deletion rule",
          nomo_present_percent(concentration_reference, base = n_observed)
        ),
        severity = "review",
        observation = sprintf(
          "`%s` places %s of observed responses in one category%s.",
          item,
          nomo_present_percent(item_summary$mode_prop[[idx]], base = n_observed),
          boundary_note
        ),
        recommendation = paste(
          "Inspect response-option use, item wording, sample range restriction,",
          "skip/display logic, and construct targeting. High concentration can",
          "reduce information, but it does not by itself justify deleting an item.",
          if (identical(end_word, "observed value")) {
            paste(
              "A numeric item shows only the values used, so an unused end",
              "category is not visible; supply `scale_range` to compare with the",
              "ends of the response scale."
            )
          }
        )
      )
    }

    if (isTRUE(item_summary$near_zero_variance[[idx]])) {
      decision_log <- nomo_log_add(
        decision_log,
        stage = "screen",
        object = item,
        metric = "near_zero_variance",
        value = item_summary$frequency_ratio[[idx]],
        # The ratio and the percentage print as their references do, each
        # with one precision.
        reference = sprintf(
          paste0(
            "Screening heuristic: frequency ratio >= %s and ",
            "percent unique <= %s; not a psychometric law"
          ),
          nomo_present_stat(nzv_frequency_reference, "estimate"),
          nomo_present_percent(nzv_percent_unique_reference / 100)
        ),
        severity = "review",
        observation = sprintf(
          paste0(
            "`%s` has highly imbalanced observed responses ",
            "(frequency ratio %s; %s unique values)."
          ),
          item,
          nomo_present_stat(item_summary$frequency_ratio[[idx]], "estimate"),
          nomo_present_percent(item_summary$percent_unique[[idx]] / 100)
        ),
        recommendation = paste(
          "Inspect coding, sampling, item targeting, and whether this response",
          "pattern is expected for the population. Treat near-zero variance as a",
          "diagnostic condition rather than an automatic item-removal rule."
        )
      )
    }
  }

  list(
    item_summary = item_summary,
    decision_log = decision_log,
    references = list(
      response_concentration = concentration_reference,
      nzv_frequency_ratio = nzv_frequency_reference,
      nzv_percent_unique = nzv_percent_unique_reference
    )
  )
}


# Common missing-value codes. A response at one of them, set apart from an
# item's other responses, is read as a code left in the data.
nomo_screen_missing_codes <- c(-9, -99, -999, -9999, 99, 999, 9999)


# The values of a numeric item that sit far from its other responses, as a
# missing-value code left in the data does (-99 on a 1 to 6 scale). The ends
# are set apart one group at a time: a group at either end goes when the gap
# between it and the other responses is more than twice their span, or, when
# every value in it is a common code, more than half their span. The other
# responses must keep half the responses and three distinct values (two when
# the group holds only common codes). The values set apart that are not common
# codes may hold at most 5% of the responses, so a cluster of real responses at
# one end of the scale, as on a polarized item, is not named. Returns the
# isolated values with their counts and whether each is a common code, and the
# range of the rest.
nomo_screen_isolated_values <- function(v) {
  u <- sort(unique(v))
  counts <- tabulate(match(v, u), length(u))
  code <- u %in% nomo_screen_missing_codes
  half <- length(v) / 2
  few <- 0.05 * length(v)
  other_n <- 0
  lo <- 1L
  hi <- length(u)
  repeat {
    m <- hi - lo + 1L
    if (m < 3L) break
    keep <- lo:hi
    uu <- u[keep]
    cum_n <- cumsum(counts[keep])
    cum_code <- cumsum(code[keep])
    cum_other <- cumsum(counts[keep] * !code[keep])
    s <- seq_len(m - 2L)
    t <- s + 2L
    # A low group is uu[1..s] with the rest from s + 1; a high group is
    # uu[t..m] with the rest up to t - 1.
    candidates <- data.frame(
      low = c(rep(TRUE, length(s)), rep(FALSE, length(t))),
      at = c(s, t),
      gap = c(uu[s + 1L] - uu[s], uu[t] - uu[t - 1L]),
      span = c(uu[m] - uu[s + 1L], uu[t - 1L] - uu[1L]),
      only_codes = c(cum_code[s] == s, cum_code[m] - cum_code[t - 1L] == m - t + 1L),
      rest_n = c(cum_n[m] - cum_n[s], cum_n[t - 1L]),
      rest_k = c(m - s, t - 1L),
      other_n = c(cum_other[s], cum_other[m] - cum_other[t - 1L])
    )
    limit <- ifelse(candidates$only_codes, 0.5, 2)
    score <- candidates$gap / candidates$span / limit
    ok <- score > 1 & candidates$rest_n >= half &
      candidates$rest_k >= ifelse(candidates$only_codes, 2L, 3L) &
      other_n + candidates$other_n <= few
    if (!any(ok)) break
    best <- which(ok)[which.max(score[ok])]
    other_n <- other_n + candidates$other_n[[best]]
    if (candidates$low[[best]]) {
      lo <- lo + candidates$at[[best]]
    } else {
      hi <- lo + candidates$at[[best]] - 2L
    }
  }
  if (lo == 1L && hi == length(u)) {
    return(list(values = numeric(), counts = integer(), code = logical(), rest = NULL))
  }
  isolated <- setdiff(seq_along(u), lo:hi)
  list(
    values = u[isolated],
    counts = counts[isolated],
    code = code[isolated],
    rest = c(u[[lo]], u[[hi]])
  )
}


# The responses of a column that its own labels declare missing: an
# `na_values` or `na_range` attribute, as `haven` keeps user-defined missing
# values from an SPSS file. `v` holds the column's raw values.
nomo_screen_declared_missing <- function(x, v) {
  na_range <- attr(x, "na_range", exact = TRUE)
  declared <- v %in% attr(x, "na_values", exact = TRUE)
  if (is.numeric(na_range) && length(na_range) == 2L) {
    declared <- declared | (v >= na_range[[1L]] & v <= na_range[[2L]])
  }
  declared
}


# "3 responses of -99", "2 responses of 999 and 1 response of -9". A response
# code keeps the digits it has.
nomo_screen_value_counts <- function(values, counts) {
  nomo_present_or(
    paste(nomo_present_count(counts, "response"), "of", nomo_screen_code_text(values)),
    "and"
  )
}

nomo_screen_code_text <- function(values) {
  vapply(values, function(a) {
    format(a, digits = 15L, trim = TRUE, drop0trailing = TRUE)
  }, character(1))
}


# A row for each numeric item holding values that look like missing-value
# codes: values its labels declare missing, always, and, when no response
# scale was given, values set apart from its other responses. The data are
# never recoded; the rows say the values are analyzed as responses.
nomo_screen_code_log <- function(selected, scale_range = NULL) {
  log <- nomo_log_new()
  for (item in names(selected)) {
    x <- selected[[item]]
    if (!is.numeric(x)) next
    v <- x
    attributes(v) <- NULL
    v <- v[is.finite(v)]

    declared <- nomo_screen_declared_missing(x, v)
    if (any(declared)) {
      tab <- table(v[declared])
      log <- nomo_log_add(
        log,
        stage = "screen",
        object = item,
        metric = "declared_missing_values",
        value = sum(declared),
        reference = "Values the column's labels declare missing",
        severity = "concern",
        observation = sprintf(
          paste(
            "`%s` has %s that its labels declare missing (user-defined missing",
            "values, as read from SPSS). nomologR reads the raw values, so they",
            "can enter the analysis as responses."
          ),
          item, nomo_screen_value_counts(as.numeric(names(tab)), as.integer(tab))
        ),
        recommendation = paste(
          "Convert them to `NA` before analysis, for example with",
          "`haven::zap_missing()`; nomologR never recodes data."
        )
      )
      v <- v[!declared]
    }

    if (!is.null(scale_range)) next
    isolated <- nomo_screen_isolated_values(v)
    if (!length(isolated$values)) next
    codes <- isolated$values[isolated$code]
    n_flagged <- sum(isolated$counts)
    one <- length(isolated$values) == 1L
    log <- nomo_log_add(
      log,
      stage = "screen",
      object = item,
      metric = "possible_missing_code",
      value = n_flagged,
      reference = "Far from the item's other responses; no response scale was given",
      severity = if (length(codes)) "concern" else "review",
      observation = paste(
        sprintf(
          "`%s` has %s, far from its other responses (%s).",
          item, nomo_screen_value_counts(isolated$values, isolated$counts),
          nomo_screen_range_text(isolated$rest[[1L]], isolated$rest[[2L]])
        ),
        paste0(
          if (length(codes)) {
            paste(
              nomo_present_or(nomo_screen_code_text(codes), "and"),
              if (length(codes) == 1L) {
                "is a common missing-value code"
              } else {
                "are common missing-value codes"
              }
            )
          } else if (one) {
            "A value set apart like this is often a missing-value code"
          } else {
            "Values set apart like these are often missing-value codes"
          },
          if (one) {
            ", and here it is analyzed as a response."
          } else {
            ", and here they are analyzed as responses."
          }
        ),
        "Supply `scale_range = c(min, max)` to check responses against the response scale."
      ),
      recommendation = paste(
        "If these values mark missing responses, set them to `NA` in the data",
        "before analysis and record that you did; nomologR never recodes data."
      )
    )
  }
  log
}
