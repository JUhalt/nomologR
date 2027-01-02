# Scores and missing-data sensitivity in the guided workflow (#73) --------------
#
# Both are evidence about the measurement model, so they follow the CFA and are
# shown before the researcher decides whether to carry the model forward.
# Missing-data sensitivity for a network follows the network. Neither is a stage
# of its own, and neither runs unless requested.

# A request is the setting's presence, not its length. None of `missing`'s
# arguments is required, so `missing = list()` asks for the comparison with its
# defaults; `scores` is refused at validation unless it names a method.
nomo_run_attached_requested <- function(x, name) {
  name %in% names(x$settings)
}


# Requested evidence that could not be computed. It is optional and later
# stages do not depend on it, so the run continues rather than blocking, and the
# design log says what was requested and why it is absent.
nomo_run_attached_failed <- function(x, id, stage, scope, result) {
  x$decision_log <- nomo_run_workflow_log_add(
    x$decision_log,
    id = id,
    stage = stage,
    scope = scope,
    observation = paste("Requested but not computed:", result$error),
    reason = "This evidence is optional, and no later stage depends on it.",
    options = "Correct the request in `settings` and start a new `nomo_run()`.",
    consequence = "The workflow continued without it.",
    decision = "not computed",
    source = "pipeline"
  )
  x
}


nomo_run_run_scores <- function(x) {
  if (!nomo_run_attached_requested(x, "scores")) return(x)
  method <- x$settings$scores$method

  result <- nomo_run_safe_component(
    fun = nomo_scores,
    fixed = list(fit = x$results$cfa, guidance = x$guidance),
    extra = list(method = method),
    stage = "scores"
  )
  if (!result$ok) {
    return(nomo_run_attached_failed(x, "scores", "cfa", "measurement_model", result))
  }

  x$results$scores <- result$value
  x$decision_log <- nomo_run_workflow_log_add(
    x$decision_log,
    id = "scores",
    stage = "cfa",
    scope = "measurement_model",
    observation = sprintf(
      paste(
        "Scores were computed from the fitted measurement model with the",
        "%s method the researcher specified, with Grice's (2001) criteria for them."
      ),
      method
    ),
    reason = "Scoring is a modeling decision, so the method is the researcher's.",
    options = "Read the score properties and notes before using the scores in a later analysis.",
    consequence = "The data were not modified; only cases the model used were scored.",
    decision = paste0("method = \"", method, "\""),
    source = "researcher_input"
  )
  x
}


# What the comparison did, from the strategies that were fitted (#145): a
# strategy that could not be fitted, such as FIML on complete data, is named
# with the reason rather than reported as a refit.
nomo_run_missing_observation <- function(strategies, what) {
  fitted <- nomo_missing_label_inline(strategies$strategy[strategies$available])
  text <- if (length(fitted) > 1L) {
    sprintf(
      "The %s was fitted under %s to show how much its results depend on missing-data handling.",
      what, nomo_present_or(fitted, "and")
    )
  } else {
    sprintf(
      "The %s could be fitted under %s only, so no missing-data strategies were compared.",
      what, if (length(fitted)) fitted else "no strategy"
    )
  }
  unfitted <- strategies[!strategies$available, , drop = FALSE]
  if (nrow(unfitted)) {
    why <- sub("\\.$", "", sub("^Not fitted: ", "", unfitted$note))
    text <- paste0(text, " Not fitted: ", paste0(
      nomo_missing_label_inline(unfitted$strategy), " (", why, ")", collapse = "; "
    ), ".")
  }
  list(text = text, compared = length(fitted) > 1L)
}


nomo_run_run_missing <- function(x, target = c("cfa", "network")) {
  target <- nomo_match_arg(target)
  if (!nomo_run_attached_requested(x, "missing")) return(x)
  fitted <- x$results[[target]]
  if (is.null(fitted)) return(x)

  roles <- nomo_run_data_roles(x$source_data)
  data <- if (identical(target, "cfa")) roles$confirmatory else x$source_data

  # Multiple imputation covers the measurement model only, so the network is
  # compared under the other strategies named, or under nomo_missing()'s
  # defaults when there are none.
  requested <- x$settings$missing
  extra <- if (identical(target, "cfa")) {
    requested[intersect(names(requested),
                        c("strategies", "reliability", "imputations", "auxiliary", "seed"))]
  } else {
    others <- setdiff(requested$strategies, "mi")
    if (length(others)) list(strategies = others) else list()
  }

  nomo_run_progress(
    "Refitting the %s under each missing-data strategy...",
    if (identical(target, "cfa")) "measurement model" else "network"
  )
  result <- nomo_run_safe_component(
    fun = nomo_missing,
    fixed = list(fit = fitted, data = data),
    extra = extra,
    stage = "missing"
  )
  if (!result$ok) {
    return(nomo_run_attached_failed(
      x, paste0("missing_data_", target), target,
      if (identical(target, "cfa")) "measurement_model" else "theory_network", result
    ))
  }

  x$results$missing[[target]] <- result$value
  observed <- nomo_run_missing_observation(
    result$value$strategies,
    if (identical(target, "cfa")) "measurement model" else "network"
  )
  x$decision_log <- nomo_run_workflow_log_add(
    x$decision_log,
    id = paste0("missing_data_", target),
    stage = target,
    scope = if (identical(target, "cfa")) "measurement_model" else "theory_network",
    observation = observed$text,
    reason = paste(
      "Whether data are missing at random cannot be tested from the data at",
      "hand, so the dependence on the strategy is reported."
    ),
    options = "Report the strategy chosen in advance, together with this sensitivity.",
    consequence = if (observed$compared) {
      "The fitted model and its results are unchanged; the refits are kept alongside."
    } else {
      "The fitted model and its results are unchanged, and there is no refit to compare."
    },
    decision = paste("strategies:", paste(result$value$strategies$strategy, collapse = ", ")),
    source = "researcher_input"
  )
  x
}
