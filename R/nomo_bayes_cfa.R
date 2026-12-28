# A Bayesian CFA beside maximum likelihood (#192) ------------------------------------
#
# Stage 1 of the v1.3 scope: the fitted model refitted in blavaan under three
# sets of priors, with its convergence diagnostics, beside the ML estimates.
# Stage 2: the posterior probability of each region in nomo_hypotheses() that
# concerns a factor correlation. Priors built from content-validity evidence
# (#49) are not part of it.

# R-hat above this marks a fit as not converged (Depaoli & van de Schoot, 2017,
# p. 250; van Erp et al., 2018, p. 19).
nomo_bayes_cfa_rhat <- 1.05

# A standardized estimate that moves by more than this between prior sets is
# flagged (van Erp et al., 2018, p. 31, give .10 as an example threshold).
nomo_bayes_cfa_shift <- 0.10

# Below this sample size van Erp et al. (2018) found ML estimates poorer than
# Bayesian ones in their model; at and above it, ML did as well or better.
nomo_bayes_cfa_large_n <- 75L

nomo_bayes_cfa_sets <- c("default", "wider", "narrower")


#' A Bayesian CFA beside maximum likelihood
#'
#' `nomo_bayes_cfa()` refits a confirmatory factor model with `blavaan`
#' (Merkle et al., 2021) under three sets of priors and shows the posterior
#' estimates beside the maximum likelihood (ML) estimates, with the
#' diagnostics that say whether the sampling can be trusted. Given
#' [nomo_hypotheses()], it also gives the posterior probability that each
#' predicted factor correlation lies in its region.
#'
#' @details
#' **Experimental.** This function is experimental. Its arguments and output
#' may change during 1.x without a deprecation period. Any change will be
#' described in NEWS; see the package help page, `?nomologR`, for the stability
#' policy.
#'
#' **Why three sets of priors.** No default prior is best for every model and
#' sample, and in small samples the choice changes the estimates (van Erp et
#' al., 2018). Every run therefore uses three sets and shows how far each
#' standardized loading and factor correlation moves between them; a change of
#' more than .10 is flagged. The sets are:
#'
#' * *default*: `blavaan`'s own priors. Loadings normal(0, 10), residual
#'   standard deviations gamma(1, .5), and factor correlations beta(1, 1) on
#'   the interval from -1 to 1.
#' * *wider*: ten times the default spread, loadings normal(0, 100) and
#'   residual standard deviations gamma(1, .05). This is as near as `blavaan`
#'   allows to the vague priors van Erp et al. compared.
#' * *narrower*: scaled to the items. With `s` the largest item standard
#'   deviation, loadings normal(0, `s`) and residual standard deviations
#'   gamma(1, 1/`s`), and factor correlations beta(2, 2), which keeps them
#'   away from -1 and 1. With factor variances of 1 no loading can exceed its
#'   item's standard deviation, so this prior still covers every admissible
#'   loading. It uses the item standard deviations, not the estimates.
#'
#' Normal priors are given by their standard deviation, as `blavaan` takes
#' them.
#'
#' **The model refitted.** The model is refitted with every factor variance
#' fixed at 1. A fit that set a factor's scale another way, with one fixed
#' loading, is refitted with that loading free, which gives the same
#' standardized solution. Loadings and factor covariances fixed at 0, as
#' `orthogonal = TRUE` fixes them, are kept. A model the refit could not carry
#' is refused with the reason: one with parameter labels or constraints, with
#' a factor covariance fixed at another value, or with a factor whose scale is
#' set more than once, for example by two fixed loadings.
#'
#' **Convergence.** Each set runs `chains` chains. A fit with any R-hat above
#' 1.05 or any divergent transition is marked as not converged, and its
#' estimates are not used for the flags or the probabilities. Intervals are
#' 95% equal-tailed intervals of the posterior.
#'
#' **Hypotheses.** For each association between two factors of the model,
#' `A <-> B` on the standardized scale, the share of posterior draws inside
#' the predicted region is the posterior probability of the region under each
#' prior set. It is shown beside the ML estimate and its confidence interval,
#' and never replaces them. No probability is called high enough: state the
#' one you require before seeing the results (Kruschke, 2021). Directed paths
#' need the structural model of [nomo_network()] and are not evaluated here,
#' and a `negligible()` prediction without a region has no probability.
#'
#' **Posterior predictive p-value.** With `ppp = TRUE` each fit also gives
#' the posterior predictive p-value, which can take several minutes. It does
#' not behave like a p-value, and no cutoff for it has a theoretical basis
#' (Muthén & Asparouhov, 2012).
#'
#' **Sample size.** At N = 75 and above, van Erp et al. (2018) found ML as
#' good as or better than every Bayesian estimate in their model, so close
#' agreement between the two is expected there and is not added evidence.
#'
#' **What it covers.** Models for continuous items in one group with complete
#' data, in which every observed variable is an item of a factor. Other
#' models are refused with the reason. `blavaan` and `rstan` must be
#' installed, with lavaan 0.7-1 or later.
#'
#' A progress bar counts the prior sets. `options(nomologR.progress = FALSE)`
#' turns bars off; **Progress bars** in [nomologR-package] says when a bar is
#' shown.
#'
#' @param fit A [nomo_cfa()] object, or a `lavaan` fit.
#' @param hypotheses Optional [nomo_hypotheses()] object. Associations between
#'   two factors of the model are evaluated.
#' @param chains Chains per prior set, at least 3 (Kruschke, 2021).
#' @param burnin,sample Warm-up and kept draws per chain, each at least 100.
#' @param seed Optional integer seed, passed to Stan, for a reproducible
#'   result. The session's random-number state is restored afterwards.
#' @param ppp Compute the posterior predictive p-value? Default `FALSE`,
#'   because it takes much longer than the fit.
#' @param cores Chains run at once. Default `getOption("mc.cores", 1L)`.
#'
#' @return A `nomo_bayes_cfa` object. The fields to read are:
#'
#' * `estimates`: one row per standardized loading and factor correlation and
#'   per estimate: `"ML"`, then each prior set. Every row names its parameter
#'   (`lhs`, `op`, `rhs`, `kind`, and `fixed`, whether the model fixes it).
#'   `estimate` is the ML estimate or the posterior median, with `lower` and
#'   `upper` the 95% confidence or equal-tailed credible interval.
#' * `sensitivity`: each parameter's posterior median under each prior set,
#'   `shift`, the range of the medians across the sets that converged
#'   (missing when fewer than two did), and `flagged` when it is over .10.
#' * `diagnostics`: for each prior set, the largest R-hat, the smallest
#'   effective sample size, the divergent transitions, `converged`, the
#'   seconds the fit took, and the posterior predictive p-value with `ppp`.
#' * `priors`: each prior of each set, with its reason.
#' * `hypotheses`: with `hypotheses`, one row per hypothesis: its region, the
#'   ML estimate and interval, and the posterior probability of the region
#'   under each prior set, or why it was not evaluated.
#'
#' `n`, `chains`, `burnin`, `sample`, `seed` (`NA` without one), `versions`,
#' and `decision_log` record how the result was made. [nomo_table()] returns
#' each table; its default `type` is `"estimates"`. `print()` shows the
#' estimates, diagnostics, and probabilities; `summary()` adds the intervals
#' and the priors. The other fields may change between releases and are not
#' part of the stable interface (see `?nomologR`).
#'
#' @references
#' Depaoli, S., & van de Schoot, R. (2017). Improving transparency and
#' replication in Bayesian statistics: The WAMBS-Checklist. *Psychological
#' Methods, 22*(2), 240-261. \doi{10.1037/met0000065}
#'
#' Kruschke, J. K. (2021). Bayesian analysis reporting guidelines. *Nature
#' Human Behaviour, 5*(10), 1282-1291. \doi{10.1038/s41562-021-01177-7}
#'
#' Merkle, E. C., Fitzsimmons, E., Uanhoro, J., & Goodrich, B. (2021).
#' Efficient Bayesian structural equation modeling in Stan. *Journal of
#' Statistical Software, 100*(6), 1-22. \doi{10.18637/jss.v100.i06}
#'
#' Muthén, B., & Asparouhov, T. (2012). Bayesian structural equation modeling:
#' A more flexible representation of substantive theory. *Psychological
#' Methods, 17*(3), 313-335. \doi{10.1037/a0026802}
#'
#' van Erp, S., Mulder, J., & Oberski, D. L. (2018). Prior sensitivity
#' analysis in default Bayesian structural equation modeling. *Psychological
#' Methods, 23*(2), 363-388. \doi{10.1037/met0000162}
#'
#' @seealso [nomo_cfa()] for the ML fit; [nomo_hypotheses()] for the regions.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("blavaan", quietly = TRUE)) {
#'   model <- nomo_model(list(A = paste0("a", 1:4), B = paste0("b", 1:4)))
#'   fit <- nomo_cfa(model, nomo_demo_continuous)
#'   h <- nomo_hypotheses("A <-> B" = positive(min = .30))
#'   # Few draws keep the example short; use the defaults for results you report.
#'   bayes <- nomo_bayes_cfa(fit, hypotheses = h, burnin = 200, sample = 200,
#'                           seed = 2026)
#'   bayes
#' }
#' }
#' @family confirmatory measurement model
#' @export
nomo_bayes_cfa <- function(fit, hypotheses = NULL, chains = 3L, burnin = 1000L,
                           sample = 1000L, seed = NULL, ppp = FALSE,
                           cores = getOption("mc.cores", 1L)) {
  nomo_bayes_cfa_engine()
  if (!nomo_is_whole_number(chains) || chains < 3) {
    stop("`chains` must be one whole number of at least 3.", call. = FALSE)
  }
  for (arg in c("burnin", "sample")) {
    value <- get(arg)
    if (!nomo_is_whole_number(value) || value < 100) {
      stop(sprintf("`%s` must be one whole number of at least 100.", arg), call. = FALSE)
    }
  }
  if (!is.null(seed) && !nomo_is_whole_number(seed)) {
    stop("`seed` must be NULL or one whole number within R's integer range.", call. = FALSE)
  }
  if (!is.logical(ppp) || length(ppp) != 1L || is.na(ppp)) {
    stop("`ppp` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!nomo_is_whole_number(cores) || cores < 1) {
    stop("`cores` must be one whole number of at least 1.", call. = FALSE)
  }
  if (!is.null(hypotheses) && !inherits(hypotheses, "nomo_hypotheses")) {
    stop("`hypotheses` must be NULL or a `nomo_hypotheses()` object.", call. = FALSE)
  }

  source <- nomo_bayes_cfa_source(fit)
  priors <- nomo_bayes_cfa_priors(source$scale)
  settings <- list(chains = as.integer(chains), burnin = as.integer(burnin),
                   sample = as.integer(sample), seed = if (is.null(seed)) NULL else as.integer(seed),
                   ppp = ppp, cores = as.integer(cores))

  run <- function() {
    bar <- nomo_progress_start(length(nomo_bayes_cfa_sets), "Bayesian CFA: prior sets")
    out <- lapply(nomo_bayes_cfa_sets, function(set) {
      done <- nomo_bayes_cfa_run(source, priors$dp[[set]], settings)
      nomo_progress_tick(bar)
      done
    })
    nomo_progress_done(bar)
    stats::setNames(out, nomo_bayes_cfa_sets)
  }
  runs <- if (is.null(seed)) run() else withr::with_seed(as.integer(seed), run())

  failed <- vapply(runs, function(r) !is.null(r$error), logical(1))
  if (all(failed)) {
    stop("The Bayesian fit failed under every prior set: ", runs[[1L]]$error, call. = FALSE)
  }

  diagnostics <- dplyr::bind_rows(lapply(nomo_bayes_cfa_sets, function(set) {
    tibble::add_column(runs[[set]]$diagnostics, prior = set, .before = 1L)
  }))
  estimates <- nomo_bayes_cfa_estimates(source$ml, runs)

  out <- list(
    call = match.call(),
    n = source$n,
    chains = settings$chains, burnin = settings$burnin, sample = settings$sample,
    seed = if (is.null(seed)) NA_integer_ else as.integer(seed),
    ppp = ppp,
    versions = vapply(c(blavaan = "blavaan", rstan = "rstan", lavaan = "lavaan"),
                      function(p) utils::packageDescription(p, fields = "Version"),
                      character(1)),
    estimates = estimates,
    sensitivity = nomo_bayes_cfa_sensitivity(estimates, diagnostics),
    diagnostics = diagnostics,
    priors = priors$table,
    hypotheses = if (is.null(hypotheses)) NULL else
      nomo_bayes_cfa_hypotheses(hypotheses, source, runs, diagnostics)
  )
  out$decision_log <- nomo_bayes_cfa_log(out, runs)
  class(out) <- c("nomo_bayes_cfa", "list")
  out
}


# The engine and the fitted model ----------------------------------------------------

nomo_bayes_cfa_engine <- function(installed = function(p) requireNamespace(p, quietly = TRUE),
                                  lavaan = utils::packageVersion("lavaan")) {
  missing <- c("blavaan", "rstan")[!vapply(c("blavaan", "rstan"), installed, logical(1))]
  if (length(missing)) {
    stop(
      sprintf(
        "`nomo_bayes_cfa()` needs %s. Install with install.packages(c(%s)).",
        nomo_present_or(paste0("`", missing, "`"), "and"),
        paste0("\"", missing, "\"", collapse = ", ")
      ),
      call. = FALSE
    )
  }
  if (lavaan < "0.7-1") {
    stop(sprintf("`nomo_bayes_cfa()` needs lavaan 0.7-1 or later, for `blavaan`; this is %s.",
                 format(lavaan)), call. = FALSE)
  }
  invisible(TRUE)
}


nomo_bayes_cfa_refuse <- function(...) {
  stop(paste("`nomo_bayes_cfa()` cannot use this model:", ...), call. = FALSE)
}


# What the refit needs, after refusing the models it does not cover.
nomo_bayes_cfa_source <- function(fit) {
  x <- nomo_measurement_fit(fit, allow_cross_loadings = TRUE)$fit
  if (lavaan::lavInspect(x, "ngroups") > 1L || lavaan::lavInspect(x, "nlevels") > 1L) {
    nomo_bayes_cfa_refuse("it has several groups or levels. Fit it in one group.")
  }
  if (length(lavaan::lavNames(x, "ov.ord"))) {
    nomo_bayes_cfa_refuse("its items are ordered categories, which it does not cover yet.")
  }
  table <- as.data.frame(lavaan::parTable(x))
  items <- unique(table$rhs[table$op == "=~"])
  if (length(setdiff(lavaan::lavNames(x, "ov"), items))) {
    nomo_bayes_cfa_refuse("it holds observed variables that are not items of a factor.")
  }
  data <- as.data.frame(lavaan::lavInspect(x, "data"))
  if (anyNA(data)) {
    nomo_bayes_cfa_refuse("its data have missing values. Fit it to complete data.")
  }
  if (any(nzchar(table$label)) || any(table$op %in% c("==", "<", ">", ":="))) {
    nomo_bayes_cfa_refuse("it has parameter labels or constraints, which it does not carry yet.")
  }
  latent <- lavaan::lavNames(x, "lv")
  scale_loading <- nomo_bayes_cfa_scale(table, latent)

  standardized <- tibble::as_tibble(lavaan::standardizedSolution(x, type = "std.all"))
  keep <- standardized$op == "=~" |
    (standardized$op == "~~" & standardized$lhs %in% latent & standardized$rhs %in% latent &
       standardized$lhs != standardized$rhs)
  ml <- standardized[keep, , drop = FALSE]
  fixed <- paste0(table$lhs, table$op, table$rhs)[table$free == 0L & !scale_loading]
  list(
    syntax = nomo_bayes_cfa_syntax(table, scale_loading, latent),
    data = data, n = nrow(data), latent = latent,
    scale = max(sqrt(diag(stats::cov(data)))),
    ml = tibble::tibble(
      parameter = paste0(ml$lhs, ml$op, ml$rhs), lhs = ml$lhs, op = ml$op, rhs = ml$rhs,
      kind = ifelse(ml$op == "=~", "loading", "correlation"),
      fixed = paste0(ml$lhs, ml$op, ml$rhs) %in% fixed,
      estimate = ml$est.std, lower = ml$ci.lower, upper = ml$ci.upper
    )
  )
}


# Which fixed loadings only set a factor's scale. Each factor's scale must be
# set exactly once: by one loading fixed at a value other than 0, with the
# factor's variance free, or by its variance fixed, with no such loading. The
# refit fixes every factor variance at 1, so such a loading is freed and the
# standardized solution is unchanged. Anything else would mean something else
# in the refit, and the model is refused.
nomo_bayes_cfa_scale <- function(table, latent) {
  fixed <- table$free == 0L
  loading <- table$op == "=~" & fixed & table$est != 0
  variance <- table$op == "~~" & table$lhs == table$rhs & table$lhs %in% latent & fixed
  covariance <- table$op == "~~" & table$lhs != table$rhs & table$lhs %in% latent &
    table$rhs %in% latent & fixed & table$est != 0
  if (any(covariance)) {
    nomo_bayes_cfa_refuse("a factor covariance is fixed at a value other than 0.")
  }
  set <- vapply(latent, function(f) sum((loading | variance) & table$lhs == f), integer(1))
  if (any(set != 1L)) {
    nomo_bayes_cfa_refuse(paste0(
      "the scale of ", paste(latent[set != 1L], collapse = ", "), " is set more than once, ",
      "for example by two fixed loadings. The refit fixes each factor variance at 1, so ",
      "it would be a different model."
    ))
  }
  loading
}


# The model as lavaan syntax: the rows the researcher wrote, and factor
# covariances fixed at 0 that lavaan added (orthogonal = TRUE). A loading that
# only set a factor's scale is freed, and a factor variance fixed for the same
# purpose is left to the refit, which fixes it at 1. Every other fixed value
# is kept.
nomo_bayes_cfa_syntax <- function(table, scale_loading, latent) {
  factor_pair <- table$op == "~~" & table$lhs %in% latent & table$rhs %in% latent &
    table$free == 0L
  orthogonal <- table$user == 0L & factor_pair & table$lhs != table$rhs
  scale_variance <- factor_pair & table$lhs == table$rhs
  keep <- (table$user == 1L | orthogonal) & !scale_variance
  rows <- table[keep, , drop = FALSE]
  modifier <- ifelse(scale_loading[keep], "NA*",
                     ifelse(rows$free == 0L, paste0(rows$est, "*"), ""))
  paste(rows$lhs, rows$op, paste0(modifier, rows$rhs), collapse = "\n")
}


# The priors -------------------------------------------------------------------------

nomo_bayes_cfa_priors <- function(s) {
  # Four significant digits, without the padding formatC() adds.
  number <- function(v) as.character(signif(v, 4L))
  sets <- list(
    default = c(lambda = "normal(0,10)", theta = "gamma(1,.5)[sd]", rho = "beta(1,1)"),
    wider = c(lambda = "normal(0,100)", theta = "gamma(1,.05)[sd]", rho = "beta(1,1)"),
    narrower = c(lambda = sprintf("normal(0,%s)", number(s)),
                 theta = sprintf("gamma(1,%s)[sd]", number(1 / s)), rho = "beta(2,2)")
  )
  reasons <- c(
    default = "blavaan's default (Merkle et al., 2021)",
    wider = "Ten times the default spread, the nearest blavaan allows to vague priors",
    narrower = sprintf(paste(
      "Scaled to the largest item standard deviation, %s: no loading can exceed",
      "its item's standard deviation when factor variances are 1"), number(s))
  )
  parameter <- c(lambda = "Loadings", theta = "Residual standard deviations",
                 rho = "Factor correlations")
  table <- dplyr::bind_rows(lapply(names(sets), function(set) {
    tibble::tibble(prior = set, parameter = unname(parameter[names(sets[[set]])]),
                   distribution = unname(sets[[set]]),
                   reason = ifelse(names(sets[[set]]) == "rho" & set == "narrower",
                                   "Keeps factor correlations away from -1 and 1",
                                   reasons[[set]]))
  }))
  list(table = table, dp = lapply(sets, function(v) {
    blavaan::dpriors(lambda = v[["lambda"]], theta = v[["theta"]], rho = v[["rho"]])
  }))
}


# The fits ---------------------------------------------------------------------------

# One prior set: the fit, its standardized estimates, and its diagnostics. An
# error is kept, not raised, so that the other sets still run.
nomo_bayes_cfa_run <- function(source, dp, settings) {
  started <- Sys.time()
  failed <- function(e) {
    list(
      error = conditionMessage(e), draws = NULL,
      estimates = tibble::tibble(parameter = character(), estimate = numeric(),
                                 lower = numeric(), upper = numeric()),
      diagnostics = tibble::tibble(max_rhat = NA_real_, min_ess = NA_real_,
                                   divergent = NA_integer_, converged = FALSE,
                                   seconds = NA_real_, ppp = NA_real_,
                                   error = conditionMessage(e))
    )
  }
  # Reading the draws and diagnostics is inside the same handler as the fit,
  # so a failure there also gives a failed set, not a lost run.
  out <- tryCatch(
    nomo_bayes_cfa_summarize(nomo_bayes_cfa_fit(source, dp, settings), source, settings),
    error = failed
  )
  out$diagnostics$seconds <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  out
}


# The draws and diagnostics of one fit.
nomo_bayes_cfa_summarize <- function(fitted, source, settings) {
  draws <- nomo_bayes_cfa_draws(fitted, source$ml$parameter)
  summary <- t(apply(draws, 2L, stats::quantile, probs = c(0.5, 0.025, 0.975), names = FALSE))
  rhat <- blavaan::blavInspect(fitted, "rhat")
  ess <- blavaan::blavInspect(fitted, "neff")
  divergent <- nomo_bayes_cfa_divergent(blavaan::blavInspect(fitted, "mcobj"))
  max_rhat <- max(rhat, na.rm = TRUE)
  list(
    error = NULL, draws = draws,
    estimates = tibble::tibble(parameter = colnames(draws), estimate = summary[, 1L],
                               lower = summary[, 2L], upper = summary[, 3L]),
    diagnostics = tibble::tibble(
      max_rhat = max_rhat, min_ess = min(ess, na.rm = TRUE), divergent = divergent,
      converged = max_rhat <= nomo_bayes_cfa_rhat && divergent == 0L,
      seconds = NA_real_,
      ppp = if (isTRUE(settings$ppp)) unname(lavaan::fitMeasures(fitted, "ppp")) else NA_real_,
      error = NA_character_
    )
  )
}


# The ML rows, then each prior set's, every row with its parameter's lhs, op,
# rhs, kind, and fixed from the ML table, so that a filter on any of them keeps
# the posterior rows. A set that failed has no rows.
nomo_bayes_cfa_estimates <- function(ml, runs) {
  described <- ml[setdiff(names(ml), c("estimate", "lower", "upper"))]
  dplyr::bind_rows(
    tibble::add_column(ml, source = "ML", .before = 1L),
    lapply(nomo_bayes_cfa_sets, function(set) {
      rows <- dplyr::inner_join(described, runs[[set]]$estimates, by = "parameter")
      tibble::add_column(rows, source = set, .before = 1L)
    })
  )
}


# blavaan::bcfa() evaluates a call to blavaan() where it was called, which
# needs blavaan attached, so the settings bcfa() adds are given here.
nomo_bayes_cfa_fit <- function(source, dp, settings) {
  args <- list(
    model = source$syntax, data = source$data, model.type = "cfa", std.lv = TRUE,
    int.ov.free = TRUE, int.lv.free = FALSE, auto.fix.first = FALSE, auto.fix.single = TRUE,
    auto.var = TRUE, auto.cov.lv.x = TRUE, auto.cov.y = TRUE, auto.th = TRUE,
    auto.delta = TRUE, dp = dp, n.chains = settings$chains, burnin = settings$burnin,
    sample = settings$sample, adapt = settings$burnin, target = "stan",
    test = if (isTRUE(settings$ppp)) "standard" else "none",
    bcontrol = list(cores = settings$cores, refresh = 0L)
  )
  if (!is.null(settings$seed)) args$seed <- settings$seed
  # When sampling fails, blavaan writes the model and data to a folder named
  # lavExport in the working directory. The fit runs in a temporary folder,
  # removed afterwards, so that nothing is written where the user works.
  folder <- tempfile("nomo_bayes_cfa")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  quiet <- NULL
  withr::with_dir(folder, utils::capture.output(
    quiet <- suppressMessages(suppressWarnings(do.call(blavaan::blavaan, args))),
    type = "output"
  ))
  quiet
}


# Standardized draws of the loadings and factor correlations, in the order of
# the ML table. Factor variances are fixed at 1, so a factor covariance is
# already a correlation, and a standardized loading is the loading over its
# item's model-implied standard deviation. This gives the same draws as
# blavaan::standardizedPosterior(), in a tenth of the time.
nomo_bayes_cfa_draws <- function(fitted, parameters) {
  raw <- do.call(rbind, lapply(blavaan::blavInspect(fitted, "mcmc"), as.matrix))
  colnames(raw) <- gsub(" ", "", colnames(raw), fixed = TRUE)
  table <- as.data.frame(lavaan::parTable(fitted))
  table$name <- paste0(table$lhs, table$op, table$rhs)
  missing <- setdiff(table$name[table$free > 0L], colnames(raw))
  if (length(missing)) {
    stop("blavaan returned no draws for ", paste(missing, collapse = ", "), ".", call. = FALSE)
  }
  # A parameter the model fixes keeps its fixed value in every draw.
  value <- function(name) {
    if (name %in% colnames(raw)) return(raw[, name])
    rep(table$est[match(name, table$name)], nrow(raw))
  }
  loadings <- table[table$op == "=~", ]
  factors <- unique(loadings$lhs)
  correlation <- function(f, g) {
    if (f == g) return(rep(1, nrow(raw)))
    name <- c(paste0(f, "~~", g), paste0(g, "~~", f))
    name <- name[name %in% table$name]
    if (length(name)) value(name[[1L]]) else rep(0, nrow(raw))
  }
  variance <- list()
  for (item in unique(loadings$rhs)) {
    own <- loadings[loadings$rhs == item, ]
    total <- value(paste0(item, "~~", item))
    for (i in seq_len(nrow(own))) for (j in seq_len(nrow(own))) {
      total <- total + value(own$name[[i]]) * value(own$name[[j]]) *
        correlation(own$lhs[[i]], own$lhs[[j]])
    }
    variance[[item]] <- total
  }
  out <- vapply(parameters, function(name) {
    if (name %in% loadings$name) {
      value(name) / sqrt(variance[[loadings$rhs[match(name, loadings$name)]]])
    } else {
      row <- table[match(name, table$name), ]
      if (!isTRUE(row$op == "~~" && row$lhs %in% factors && row$rhs %in% factors)) {
        stop("blavaan returned no draws for ", name, ".", call. = FALSE)
      }
      correlation(row$lhs, row$rhs)
    }
  }, numeric(nrow(raw)))
  matrix(out, nrow = nrow(raw), dimnames = list(NULL, parameters))
}


nomo_bayes_cfa_divergent <- function(stanfit) {
  params <- rstan::get_sampler_params(stanfit, inc_warmup = FALSE)
  as.integer(sum(vapply(params, function(m) sum(m[, "divergent__"]), numeric(1))))
}


# What moves between prior sets ------------------------------------------------------

nomo_bayes_cfa_sensitivity <- function(estimates, diagnostics) {
  usable <- diagnostics$prior[diagnostics$converged]
  medians <- estimates[estimates$source %in% nomo_bayes_cfa_sets, , drop = FALSE]
  wide <- tibble::tibble(parameter = unique(estimates$parameter[estimates$source == "ML"]))
  for (set in nomo_bayes_cfa_sets) {
    rows <- medians[medians$source == set, , drop = FALSE]
    wide[[set]] <- rows$estimate[match(wide$parameter, rows$parameter)]
  }
  compared <- intersect(nomo_bayes_cfa_sets, usable)
  wide$shift <- if (length(compared) >= 2L) {
    medians <- as.matrix(wide[compared])
    apply(medians, 1L, max) - apply(medians, 1L, min)
  } else {
    NA_real_
  }
  wide$flagged <- !is.na(wide$shift) & wide$shift > nomo_bayes_cfa_shift
  wide
}


# Hypotheses -------------------------------------------------------------------------

nomo_bayes_cfa_in_region <- function(draws, lower, upper, lower_inclusive, upper_inclusive) {
  above <- if (is.infinite(lower) && lower < 0) TRUE else
    if (isTRUE(lower_inclusive)) draws >= lower else draws > lower
  below <- if (is.infinite(upper) && upper > 0) TRUE else
    if (isTRUE(upper_inclusive)) draws <= upper else draws < upper
  mean(above & below)
}


nomo_bayes_cfa_hypotheses <- function(hypotheses, source, runs, diagnostics) {
  h <- hypotheses$hypotheses
  rows <- lapply(seq_len(nrow(h)), function(i) {
    row <- h[i, , drop = FALSE]
    pair <- c(paste0(row$source, "~~", row$target), paste0(row$target, "~~", row$source))
    parameter <- intersect(pair, source$ml$parameter)
    reason <- if (row$relation_type != "association") {
      "A directed path needs the structural model of nomo_network()."
    } else if (!length(parameter)) {
      "Not a correlation between two factors of this model."
    } else if (isTRUE(source$ml$fixed[source$ml$parameter == parameter[[1L]]])) {
      "The model fixes this correlation."
    } else if (row$scale != "standardized") {
      "Only standardized factor correlations are evaluated."
    } else if (!isTRUE(row$confirmable)) {
      "A negligible() prediction without a region has no probability."
    } else {
      NA_character_
    }
    ml <- if (length(parameter)) source$ml[source$ml$parameter == parameter[[1L]], ] else NULL
    out <- tibble::tibble(
      id = row$id, relation = row$relation, prediction = row$prediction,
      lower = row$lower, upper = row$upper, lower_inclusive = row$lower_inclusive,
      upper_inclusive = row$upper_inclusive, scale = row$scale,
      relation_type = row$relation_type, origin = row$origin,
      magnitude_specified = row$magnitude_specified, confirmable = row$confirmable,
      ml_estimate = if (is.null(ml)) NA_real_ else ml$estimate,
      ml_lower = if (is.null(ml)) NA_real_ else ml$lower,
      ml_upper = if (is.null(ml)) NA_real_ else ml$upper,
      not_evaluated = reason
    )
    for (set in nomo_bayes_cfa_sets) {
      usable <- is.na(reason) && isTRUE(diagnostics$converged[diagnostics$prior == set])
      out[[paste0("p_", set)]] <- if (usable) {
        nomo_bayes_cfa_in_region(runs[[set]]$draws[, parameter[[1L]]], row$lower, row$upper,
                                 row$lower_inclusive, row$upper_inclusive)
      } else {
        NA_real_
      }
    }
    out
  })
  dplyr::bind_rows(rows)
}


# Decision log -----------------------------------------------------------------------

nomo_bayes_cfa_log <- function(x, runs) {
  log <- nomo_log_new()
  log <- nomo_log_add(
    log, "cfa", "Bayesian CFA", "prior sets", value = length(nomo_bayes_cfa_sets),
    severity = "info",
    observation = sprintf(
      "Refitted in blavaan %s under three prior sets, %d chains of %d draws after %d warm-up%s.",
      x$versions[["blavaan"]], x$chains, x$sample, x$burnin,
      if (is.na(x$seed)) ", without a seed" else sprintf(" (seed %d)", x$seed)
    ),
    recommendation = paste(
      "Report each prior and its reason, the chains, draws, seed, and software versions",
      "(Depaoli & van de Schoot, 2017; Kruschke, 2021)."
    )
  )
  for (set in nomo_bayes_cfa_sets) {
    d <- x$diagnostics[x$diagnostics$prior == set, , drop = FALSE]
    if (!is.na(d$error)) {
      log <- nomo_log_add(
        log, "cfa", "Convergence", "failed", severity = "concern",
        observation = sprintf("The fit under the %s priors failed: %s", set, d$error),
        recommendation = "Its estimates are left out; check the model and the data."
      )
    } else if (!d$converged) {
      log <- nomo_log_add(
        log, "cfa", "Convergence", "rhat", value = d$max_rhat,
        reference = sprintf("%.2f", nomo_bayes_cfa_rhat), severity = "concern",
        observation = sprintf(
          "Under the %s priors the largest R-hat is %.3f, with %d divergent transitions",
          set, d$max_rhat, d$divergent
        ),
        recommendation = paste(
          "Its estimates are not used. Run more warm-up and draws, and look at the traces."
        )
      )
    }
  }
  flagged <- x$sensitivity[x$sensitivity$flagged, , drop = FALSE]
  if (nrow(flagged)) {
    log <- nomo_log_add(
      log, "cfa", "Prior sensitivity", "shift", value = max(flagged$shift),
      reference = sprintf("%.2f", nomo_bayes_cfa_shift), severity = "review",
      observation = sprintf(
        "%s move%s by more than .10 between prior sets: %s",
        nomo_present_count(nrow(flagged), "estimate"), if (nrow(flagged) == 1L) "s" else "",
        paste(flagged$parameter, collapse = ", ")
      ),
      recommendation = paste(
        "The data do not settle these; report the estimates under every prior",
        "(van Erp et al., 2018)."
      )
    )
  }
  if (x$n >= nomo_bayes_cfa_large_n) {
    log <- nomo_log_add(
      log, "cfa", "Sample size", "N", value = x$n, reference = "75", severity = "info",
      observation = sprintf(
        "At N = %d, ML and Bayesian estimates are expected to agree closely", x$n
      ),
      recommendation = "Agreement here is not added evidence for the model."
    )
  }
  log
}


# Presentation ----------------------------------------------------------------------

nomo_bayes_cfa_label <- function(set) {
  c(ML = "ML", default = "Default", wider = "Wider", narrower = "Narrower")[set]
}


#' @rdname printing
#' @export
print.nomo_bayes_cfa <- function(x, digits = NULL, ...) {
  nomo_present_local_digits(digits)
  nomo_bayes_cfa_present(x)
  invisible(x)
}


#' @export
summary.nomo_bayes_cfa <- function(object, ...) {
  class(object) <- c("summary_nomo_bayes_cfa", "list")
  object
}


#' @rdname printing
#' @export
print.summary_nomo_bayes_cfa <- function(x, digits = NULL, ...) {
  nomo_present_local_digits(digits)
  nomo_bayes_cfa_present(x, detail = TRUE)
  invisible(x)
}


#' @export
nomo_table.nomo_bayes_cfa <- function(x, type = c("estimates", "sensitivity", "diagnostics",
                                                  "priors", "hypotheses", "decision_log"),
                                      ...) {
  type <- nomo_match_arg(type)
  if (type == "hypotheses" && is.null(x$hypotheses)) {
    stop("This result has no hypotheses; pass `hypotheses` to nomo_bayes_cfa().",
         call. = FALSE)
  }
  x[[type]]
}


nomo_bayes_cfa_present <- function(x, detail = FALSE) {
  nomo_present_header("nomo_bayes_cfa", "Bayesian CFA beside maximum likelihood",
                      summary = detail, source = "Merkle et al. (2021)")
  nomo_present_facts(c(
    sprintf("N: %d", x$n), sprintf("Chains: %d", x$chains),
    sprintf("Draws per chain: %d after %d warm-up", x$sample, x$burnin),
    sprintf("Seed: %s", if (is.na(x$seed)) "none" else x$seed)
  ))

  d <- x$diagnostics
  d$label <- nomo_bayes_cfa_label(d$prior)
  d$status <- ifelse(!is.na(d$error), "failed", ifelse(d$converged, "yes", "no"))
  nomo_present_section("Convergence")
  nomo_present_table(
    d, c("Priors" = "label", "Largest R-hat" = "max_rhat", "Smallest ESS" = "min_ess",
         "Divergent" = "divergent", "Converged" = "status",
         if (isTRUE(x$ppp)) c("PPP" = "ppp")),
    formats = list(max_rhat = function(v) nomo_present_number(v, 3L),
                   min_ess = function(v) nomo_present_number(v, 0L),
                   ppp = function(v) nomo_present_stat(v, "p")),
    more = "nomo_table(x, \"diagnostics\")",
    keep = c(nomo_present_keep, "Converged", "Largest R-hat", "Divergent")
  )

  s <- x$sensitivity
  shown <- data.frame(parameter = s$parameter)
  ml <- x$estimates[x$estimates$source == "ML", , drop = FALSE]
  shown$ML <- nomo_present_number(ml$estimate[match(s$parameter, ml$parameter)], 2L)
  for (set in nomo_bayes_cfa_sets) {
    # A set that did not converge shows no estimates.
    shown[[set]] <- if (isTRUE(d$converged[d$prior == set])) {
      nomo_present_number(s[[set]], 2L)
    } else {
      rep("--", nrow(s))
    }
  }
  shown$parameter <- paste0(shown$parameter, ifelse(s$flagged, " *", ""))
  nomo_present_section("Standardized estimates")
  nomo_present_table(
    shown, c("Parameter" = "parameter", "ML" = "ML", "Default" = "default",
             "Wider" = "wider", "Narrower" = "narrower"),
    more = "nomo_table(x)",
    keep = c(nomo_present_keep, "ML", "Default")
  )
  nomo_present_text("Posterior medians under each prior set. ",
                    if (all(is.na(s$shift))) {
                      "Fewer than two prior sets converged, so the estimates were not compared."
                    } else if (any(s$flagged)) {
                      "* Moves by more than .10 between prior sets."
                    } else {
                      "No estimate moves by more than .10 between prior sets."
                    },
                    indent = 2L)

  if (!is.null(x$hypotheses)) nomo_bayes_cfa_present_hypotheses(x$hypotheses)
  if (isTRUE(detail)) nomo_bayes_cfa_detail(x)

  nomo_present_flagged(x$decision_log, recommendation = TRUE)
  cat("\n")
  nomo_present_text(
    "The priors change what the estimates are; compare them before reporting one. ",
    "A posterior probability is not a test, and the probability you require is ",
    "yours to state in advance."
  )
  nomo_present_pointer(
    c(if (isTRUE(detail)) character() else "summary(x)", "nomo_table(x, \"priors\")"),
    c(if (isTRUE(detail)) character() else "the intervals and the priors",
      "every prior and its reason")
  )
  invisible(x)
}


nomo_bayes_cfa_present_hypotheses <- function(h) {
  nomo_present_section("Posterior probability of each predicted region")
  h$region <- nomo_network_region_text(h, nomo_network_kind(h$scale, h$relation_type))
  h$ml <- ifelse(is.na(h$ml_estimate), "--",
                 paste(nomo_present_stat(h$ml_estimate, "r"),
                       nomo_present_ci(h$ml_lower, h$ml_upper, 2L, bounded = TRUE)))
  # A share of draws of 0 or 1 says only that the probability is beyond what
  # the draws can resolve, so it is not printed as certain.
  probability <- function(v) {
    ifelse(is.na(v), "--", ifelse(v > .995, "> .99", ifelse(v < .005, "< .01",
                                                             nomo_present_number(v, 2L, bounded = TRUE))))
  }
  nomo_present_table(
    h, c("ID" = "id", "Relation" = "relation", "Region" = "region", "ML [95% CI]" = "ml",
         "Default" = "p_default", "Wider" = "p_wider", "Narrower" = "p_narrower"),
    formats = list(p_default = probability, p_wider = probability, p_narrower = probability),
    more = "nomo_table(x, \"hypotheses\")",
    keep = c(nomo_present_keep, "Default")
  )
  skipped <- h[!is.na(h$not_evaluated), , drop = FALSE]
  if (nrow(skipped)) {
    nomo_present_bullets(sprintf("%s not evaluated: %s", skipped$id, skipped$not_evaluated))
  }
}


# What summary() adds.
nomo_bayes_cfa_detail <- function(x) {
  e <- x$estimates
  e$label <- nomo_bayes_cfa_label(e$source)
  e$interval <- nomo_present_ci(e$lower, e$upper, 2L)
  nomo_present_section("Estimates and 95% intervals")
  nomo_present_table(
    e, c("Parameter" = "parameter", "Estimate from" = "label", "Estimate" = "estimate",
         "95% interval" = "interval"),
    formats = list(estimate = function(v) nomo_present_number(v, 2L)),
    more = "nomo_table(x)",
    keep = c(nomo_present_keep, "Estimate from", "Estimate")
  )
  nomo_present_text("ML: estimate and confidence interval. Prior sets: posterior median ",
                    "and equal-tailed credible interval.", indent = 2L)
  p <- x$priors
  p$label <- nomo_bayes_cfa_label(p$prior)
  nomo_present_section("The priors")
  nomo_present_table(
    p, c("Set" = "label", "Parameter" = "parameter", "Prior" = "distribution",
         "Reason" = "reason"),
    more = "nomo_table(x, \"priors\")",
    keep = c(nomo_present_keep, "Parameter", "Prior")
  )
  nomo_present_text("Normal priors are given by their standard deviation; [sd] puts a ",
                    "prior on a standard deviation. Software: ",
                    paste(names(x$versions), x$versions, collapse = ", "), ".", indent = 2L)
}
