#' Evaluate evidence about the number of latent factors
#'
#' `nomo_factors()` combines multiple pieces of factor-retention evidence rather
#' than treating any single rule as definitive. The primary retention evidence is
#' a common-factor parallel analysis, complemented by Velicer's original and
#' revised MAP criteria and, under the default `criterion_set = "core"`, the
#' empirical Kaiser criterion (EKC). Extended criterion sets can add NEST, Hull
#' (CAF), comparison data, and the legacy Kaiser-Guttman rule when their
#' assumptions are compatible with the analyzed data. Scree information,
#' Kaiser-Meyer-Olkin (KMO) sampling adequacy, and Bartlett's test are returned
#' as supporting diagnostics.
#'
#' Correlation choice is explicit and visible. With `correlation = "auto"`,
#' continuous indicators use Pearson correlations, all-binary indicators use
#' tetrachoric correlations, ordinal/binary indicators use polychoric
#' correlations, and genuinely mixed indicator sets use mixed correlations.
#' Numeric variables with a small number of integer-like response values are
#' treated conservatively as continuous unless the user explicitly overrides
#' their modeling type through `types`.
#'
#' Velicer's minimum average partial (MAP) criterion appears in two forms.
#' TR2, the original (Velicer, 1976), is the average squared partial
#' correlation among the items once the first m components are removed.
#' TR4, the revised form (Velicer et al., 2000), is the trace of the
#' fourth power of that partial-correlation matrix, less the number of items p,
#' divided by p(p - 1): a matrix power, not the average of fourth-power
#' correlations, so it can exceed 1. Each suggests the m at which it is
#' smallest.
#'
#' The function does not claim that a scale "has exactly" a particular number of
#' factors. It reports which factor counts deserve investigation and records
#' disagreements among retention methods.
#'
#' Comparison data (`criterion_set = "all"`) simulates populations of known
#' structure with the settings `factor_cd_population` (5000 cases),
#' `factor_cd_samples` (100 samples per candidate structure), and
#' `factor_cd_alpha` (.30) from [nomo_defaults()]. These are smaller than
#' the 10000 cases and 500 samples [EFAtools::efa_cd()] uses by default, to
#' keep the run short; raise them in `guidance` for a final analysis. The
#' settings used are recorded in the decision log.
#'
#' `print()` shows the count each main criterion suggests and the synthesis;
#' `summary()` adds the evidence by method, the parallel-analysis rule
#' sensitivity, the criteria that did not run and why, the concordance across
#' criterion families, and the supporting adequacy evidence.
#'
#' A long run shows a progress bar counting the null data sets of the parallel
#' analysis. `options(nomologR.progress = FALSE)` turns bars off; **Progress
#' bars** in [nomologR-package] says when a bar is shown.
#'
#' @param data A data frame containing candidate items.
#' @param items Optional character vector identifying item columns. If `NULL`,
#'   all columns are treated as candidate items, the print says so, and a
#'   review names each column that looks like an identifier, a demographic, or
#'   a grouping variable, as [nomo_screen()] does (see its **Item selection**).
#' @param correlation Correlation strategy: `"auto"`, `"pearson"`,
#'   `"polychoric"`, `"tetrachoric"`, or `"mixed"`.
#' @param types Optional named character vector overriding modeling types for
#'   selected items. Allowed values are `"continuous"`, `"ordinal"`, and
#'   `"binary"`. Explicit overrides are applied before default-type rejection,
#'   so researchers can intentionally model otherwise ambiguous storage (for
#'   example, an unordered factor whose levels already encode a substantive
#'   order). Overrides do not reorder or relabel categories, and the supplied
#'   data are not modified. Polychoric and mixed correlations score ordinal
#'   items by the rank of their observed values, in numeric order or a factor's
#'   level order, so codes such as 0/25/50/75/100 or 1/3/5, and factor levels
#'   nobody chose, are analyzed as consecutive categories. Pearson correlations
#'   use the values as coded (a factor's level positions). Binary items are
#'   coded 0/1. Polychoric correlations model at most 8 categories; an ordinal
#'   item with more is refused with the alternatives. For example,
#'   `c(item1 = "ordinal", item2 = "ordinal")`.
#' @param missing Missing-data handling for correlation estimation. `"pairwise"`
#'   uses pairwise-complete observations; `"complete"` restricts the analysis to
#'   cases complete on all selected items. EKC, NEST, Hull, comparison data, and
#'   Bartlett's test need one sample size for the whole matrix, so when any
#'   value is missing, `"pairwise"` skips them; the skip reason gives the number
#'   of complete cases that `missing = "complete"` would evaluate them on.
#' @param criterion_set Retention-criterion bundle. `"minimal"` uses parallel
#'   analysis plus original MAP; `"core"` (default) adds revised MAP and EKC;
#'   `"extended"` adds NEST and Hull where supported; `"all"` additionally
#'   requests comparison data and the legacy Kaiser-Guttman rule. Criteria whose
#'   assumptions are not compatible with the current data are explicitly marked
#'   as skipped rather than silently substituted. When any value is missing,
#'   EKC, NEST, Hull, and comparison data run only under `missing = "complete"`.
#' @param parallel_rule Parallel-analysis decision rule: `"percentile"`
#'   (default), `"mean"`, or `"crawford"`. A factor is retained while its
#'   observed eigenvalue exceeds the null reference. `"percentile"` compares
#'   every eigenvalue with the `quantile` of the null eigenvalues; `"mean"`
#'   compares it with their mean; `"crawford"` uses the `quantile` for the
#'   first eigenvalue and the mean for the rest (Crawford et al., 2010). All
#'   three rules are computed from the same null simulations and retained in
#'   the result as sensitivity evidence.
#' @param n_iter Number of null-data iterations used for parallel analysis, a
#'   whole number of at least 10. If
#'   `NULL`, the value in `guidance$factor_parallel_iterations` is used. It
#'   also sets the number of simulated data sets for NEST and Hull, which
#'   default to 1000 in `EFAtools`, so a small `n_iter` makes those criteria
#'   coarser too. Each null data set needs its own correlation matrix. With
#'   ordinal items it is polychoric (or mixed), which takes far longer than
#'   Pearson: the default 100 can take many minutes for a large item set, such
#'   as 25 items and 2800 cases. A message says so before parallel analysis
#'   starts. A smaller `n_iter` shortens it and makes the null reference
#'   coarser.
#' @param quantile Quantile of null eigenvalues used as the parallel-analysis
#'   reference. If `NULL`, the value in
#'   `guidance$factor_parallel_quantile` is used. Hull uses the same quantile
#'   in the parallel analysis that sets the most factors it considers.
#' @param max_factors Maximum number of factors/components evaluated for MAP,
#'   and the largest factor count comparison data tries. If `NULL`, up to 10
#'   or `p - 1`, whichever is smaller, are evaluated.
#' @param seed Integer seed for the null-data simulation. The caller's random
#'   number state is restored before return.
#' @param fm Common-factor extraction method passed to [psych::fa()] when
#'   obtaining the factor eigenvalues for parallel analysis. The default is
#'   `"minres"`. Supported values are `"minres"`, `"uls"`, `"ols"`, `"wls"`,
#'   `"gls"`, `"pa"`, `"ml"`, `"minchi"`, and `"old.min"`. For `"minchi"`,
#'   the number of cases observed for each item pair is passed to
#'   [psych::fa()], which weights the residuals by it. `"alpha"` is not
#'   available here: the eigenvalues come from a one-factor solution, which
#'   [psych::fa()] cannot fit with alpha factoring (use it in [nomo_efa()] with
#'   two or more factors). `"minrank"` is not supported, because
#'   [psych::fa()] needs the `Rcsdp` package for it.
#' @param smooth Logical. If `FALSE` (default), a non-positive-definite observed
#'   correlation matrix blocks factor-retention analysis, and the error names
#'   the item pairs that correlate above .99 in absolute value, or else the
#'   items that carry the smallest eigenvalue. If `TRUE`, smoothing is
#'   explicit, recorded, and performed with [psych::cor.smooth()]. A nearly
#'   singular matrix, whose smallest eigenvalue is from 1e-10 to 1e-08, is then
#'   used as it is, because smoothing would bring it closer to singular; that is
#'   recorded too.
#' @param guidance Guidance settings from [nomo_defaults()].
#'   A list holding only the settings to change is completed from the defaults;
#'   a name that is not a setting is an error.
#'
#' @return An object of class `nomo_factors`. The fields to read are:
#'
#'   * `items`, `n_cases`, and `n_items`. `n_cases` is the number of rows
#'     analyzed (every row under `missing = "pairwise"`, including rows with
#'     no item data; the complete rows under `missing = "complete"`).
#'   * `min_pairwise_n`: the smallest number of cases observed jointly on any
#'     item pair, the effective sample size under pairwise deletion. It equals
#'     `n_cases` when no item value is missing or `missing = "complete"`.
#'   * `item_types`: each item's screened and modeling type.
#'   * `correlation_method` and `correlation_matrix`: the correlations analyzed.
#'   * `kmo` and `bartlett`: sampling-adequacy evidence.
#'   * `parallel`, `map`, and `scree`: each criterion's result.
#'     `parallel$sensitivity` has one row per parallel-analysis rule: `rule`
#'     (`"percentile"`, `"mean"`, and `"crawford"`), `n_factors`, the count
#'     that rule suggests, and `selected`, which is `TRUE` for `parallel_rule`.
#'   * `criterion_status`: which criteria ran, and why any did not.
#'   * `evidence`, `family_evidence`, and `family_concordance`: the suggested
#'     factor counts by method and by family of related methods.
#'   * `plausible_factors` and `recommendation`: the synthesis, which is
#'     evidence for a researcher's choice, not a choice.
#'   * `decision_log`.
#'
#'   Other fields record the call, the settings used, and intermediate engine
#'   results. They may change between releases and are not part of the stable
#'   interface (see `?nomologR`).
#'
#' @references
#' Historical retention rules shown as context:
#'
#' Cattell, R. B. (1966). The scree test for the number of factors.
#' *Multivariate Behavioral Research, 1*(2), 245-276.
#' \doi{10.1207/s15327906mbr0102_10}
#'
#' Guttman, L. (1954). Some necessary conditions for common-factor analysis.
#' *Psychometrika, 19*(2), 149-161. \doi{10.1007/BF02289162}
#'
#' Kaiser, H. F. (1960). The application of electronic computers to factor
#' analysis. *Educational and Psychological Measurement, 20*(1), 141-151.
#' \doi{10.1177/001316446002000116}
#'
#' Contemporary retention evidence:
#'
#' Achim, A. (2017). Testing the number of required dimensions in exploratory
#' factor analysis. *The Quantitative Methods for Psychology, 13*(1), 64-74.
#' \doi{10.20982/tqmp.13.1.p064}
#'
#' Braeken, J., & van Assen, M. A. L. M. (2017). An empirical Kaiser
#' criterion. *Psychological Methods, 22*(3), 450-466.
#' \doi{10.1037/met0000074}
#'
#' Crawford, A. V., Green, S. B., Levy, R., Lo, W.-J., Scott, L., Svetina, D.,
#' & Thompson, M. S. (2010). Evaluation of parallel analysis methods for
#' determining the number of factors. *Educational and Psychological
#' Measurement, 70*(6), 885-901. \doi{10.1177/0013164410379332}
#'
#' Horn, J. L. (1965). A rationale and test for the number of factors in factor
#' analysis. *Psychometrika, 30*(2), 179-185. \doi{10.1007/BF02289447}
#'
#' Lorenzo-Seva, U., Timmerman, M. E., & Kiers, H. A. L. (2011). The Hull
#' method for selecting the number of common factors. *Multivariate Behavioral
#' Research, 46*(2), 340-364. \doi{10.1080/00273171.2011.564527}
#'
#' Ruscio, J., & Roche, B. (2012). Determining the number of factors to retain
#' in an exploratory factor analysis using comparison data of known factorial
#' structure. *Psychological Assessment, 24*(2), 282-292.
#' \doi{10.1037/a0025697}
#'
#' Velicer, W. F. (1976). Determining the number of components from the matrix
#' of partial correlations. *Psychometrika, 41*(3), 321-327.
#' \doi{10.1007/BF02293557}
#'
#' Velicer, W. F., Eaton, C. A., & Fava, J. L. (2000). Construct explication
#' through factor or component analysis: A review and evaluation of alternative
#' procedures for determining the number of factors or components. In R. D.
#' Goffin & E. Helmes (Eds.), *Problems and solutions in human assessment*
#' (pp. 41-71). Springer. \doi{10.1007/978-1-4615-4397-8_3}
#'
#' Supporting adequacy diagnostics:
#'
#' Bartlett, M. S. (1950). Tests of significance in factor analysis. *British
#' Journal of Statistical Psychology, 3*(2), 77-85.
#' \doi{10.1111/j.2044-8317.1950.tb00285.x}
#'
#' Kaiser, H. F. (1970). A second generation little jiffy. *Psychometrika,
#' 35*(4), 401-415. \doi{10.1007/BF02291817}
#'
#' Kaiser, H. F. (1974). An index of factorial simplicity. *Psychometrika,
#' 39*(1), 31-36. \doi{10.1007/BF02291575}
#'
#' Correlations for ordered categories:
#'
#' Flora, D. B., & Curran, P. J. (2004). An empirical evaluation of alternative
#' methods of estimation for confirmatory factor analysis with ordinal data.
#' *Psychological Methods, 9*(4), 466-491. \doi{10.1037/1082-989X.9.4.466}
#'
#' Rhemtulla, M., Brosseau-Liard, P. É., & Savalei, V. (2012). When can
#' categorical variables be treated as continuous? A comparison of robust
#' continuous and categorical SEM estimation methods under suboptimal
#' conditions. *Psychological Methods, 17*(3), 354-373.
#' \doi{10.1037/a0029315}
#'
#' @examples
#' fac <- nomo_factors(nomo_demo_continuous, n_iter = 20, seed = 2026)
#' fac
#' summary(fac)
#'
#' \donttest{
#' # Ordered five-category items are analyzed with polychoric correlations
#' fac_ord <- nomo_factors(nomo_demo_ordinal, n_iter = 10, seed = 2026)
#' fac_ord$correlation_method
#' }
#'
#' @family item audit and exploratory structure
#' @export
nomo_factors <- function(data,
                         items = NULL,
                         correlation = c(
                           "auto",
                           "pearson",
                           "polychoric",
                           "tetrachoric",
                           "mixed"
                         ),
                         types = NULL,
                         missing = c("pairwise", "complete"),
                         criterion_set = c("core", "minimal", "extended", "all"),
                         parallel_rule = c("percentile", "mean", "crawford"),
                         n_iter = NULL,
                         quantile = NULL,
                         max_factors = NULL,
                         seed = 1234L,
                         fm = "minres",
                         smooth = FALSE,
                         guidance = nomo_defaults()) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }
  if (nrow(data) == 0L) {
    stop("`data` must contain at least one row.", call. = FALSE)
  }
  if (ncol(data) == 0L) {
    stop("`data` must contain at least one column.", call. = FALSE)
  }
  if (!is.list(guidance)) {
    stop(
      "`guidance` must be a list, typically returned by `nomo_defaults()`.",
      call. = FALSE
    )
  }
  nomo_defaults_check_safeguards(guidance)
  guidance <- nomo_guidance_complete(guidance)

  correlation <- nomo_match_arg(correlation)
  missing <- nomo_match_arg(missing)
  criterion_set <- nomo_match_arg(criterion_set)
  parallel_rule <- nomo_match_arg(parallel_rule)

  all_columns <- is.null(items)
  if (all_columns) {
    items <- names(data)
  } else {
    if (!is.character(items) || length(items) == 0L) {
      stop(
        "`items` must be `NULL` or a non-empty character vector.",
        call. = FALSE
      )
    }
    if (anyNA(items) || any(items == "")) {
      stop("`items` cannot contain missing or empty names.", call. = FALSE)
    }
    if (anyDuplicated(items)) {
      stop("`items` must not contain duplicate names.", call. = FALSE)
    }
    missing_items <- setdiff(items, names(data))
    if (length(missing_items) > 0L) {
      stop(
        sprintf(
          "Unknown item column%s: %s.",
          if (length(missing_items) == 1L) "" else "s",
          paste(missing_items, collapse = ", ")
        ),
        call. = FALSE
      )
    }
  }

  if (length(items) < 3L) {
    stop(
      "`nomo_factors()` requires at least three candidate items.",
      call. = FALSE
    )
  }

  if (is.null(n_iter)) {
    n_iter <- nomo_null_default(guidance$factor_parallel_iterations, 100L)
  }
  if (
    length(n_iter) != 1L ||
      is.na(n_iter) ||
      !is.numeric(n_iter) ||
      n_iter < 10 ||
      abs(n_iter - round(n_iter)) > sqrt(.Machine$double.eps)
  ) {
    stop("`n_iter` must be a single integer of at least 10.", call. = FALSE)
  }
  n_iter <- as.integer(n_iter)

  if (is.null(quantile)) {
    quantile <- nomo_null_default(guidance$factor_parallel_quantile, 0.95)
  }
  if (
    length(quantile) != 1L ||
      is.na(quantile) ||
      !is.numeric(quantile) ||
      quantile <= 0 ||
      quantile >= 1
  ) {
    stop("`quantile` must be a single number strictly between 0 and 1.", call. = FALSE)
  }

  if (
    length(seed) != 1L ||
      is.na(seed) ||
      !is.numeric(seed) ||
      abs(seed - round(seed)) > sqrt(.Machine$double.eps)
  ) {
    stop("`seed` must be a single integer.", call. = FALSE)
  }
  seed <- as.integer(seed)

  if (!is.character(fm) || length(fm) != 1L || is.na(fm) || fm == "") {
    stop("`fm` must be a single non-empty character value.", call. = FALSE)
  }
  supported_fm <- nomo_factors_supported_fm(alpha = FALSE)
  if (!fm %in% supported_fm) {
    stop(
      sprintf(
        paste0(
          "Unsupported extraction method `fm = \"%s\"` for factor retention. ",
          "Use one of: %s."
        ),
        fm,
        paste(supported_fm, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  if (!is.logical(smooth) || length(smooth) != 1L || is.na(smooth)) {
    stop("`smooth` must be `TRUE` or `FALSE`.", call. = FALSE)
  }

  selected <- data[items]

  screen_types <- vapply(
    selected,
    nomo_screen_item_type,
    character(1)
  )

  # Hard data failures should be reported before modeling-type inference.
  # This keeps constant/all-missing items from surfacing as misleading type
  # errors and gives the researcher the most actionable diagnosis first.
  hard_bad <- vapply(
    selected,
    function(x) {
      observed <- x[!is.na(x)]
      length(observed) == 0L || length(unique(observed)) < 2L
    },
    logical(1)
  )
  if (any(hard_bad)) {
    stop(
      sprintf(
        "Factor-retention analysis requires nonconstant observed data. Inspect: %s.",
        paste(items[hard_bad], collapse = ", ")
      ),
      call. = FALSE
    )
  }

  item_types <- nomo_factors_model_types(
    selected = selected,
    items = items,
    screen_types = screen_types,
    types = types
  )

  analysis_data <- nomo_factors_numeric_data(
    selected = selected,
    item_types = item_types
  )

  if (missing == "complete") {
    complete <- stats::complete.cases(analysis_data)
    analysis_data <- analysis_data[complete, , drop = FALSE]
    if (nrow(analysis_data) < 3L) {
      stop(
        "Fewer than three complete cases remain after `missing = \"complete\"`.",
        call. = FALSE
      )
    }
  }

  pairwise_n <- nomo_factors_pairwise_n(analysis_data)
  # At least three items were required above, so there are off-diagonal pairs.
  off_diag <- pairwise_n[row(pairwise_n) != col(pairwise_n)]
  min_pairwise_n <- min(off_diag)

  if (min_pairwise_n < 3L) {
    stop(
      "At least one item pair has fewer than three jointly observed cases.",
      call. = FALSE
    )
  }

  method <- nomo_factors_choose_correlation(
    requested = correlation,
    model_types = item_types$model_type
  )

  corr <- nomo_factors_correlation(
    x = analysis_data,
    model_types = item_types$model_type,
    method = method,
    use = if (missing == "pairwise") "pairwise" else "complete"
  )

  if (any(!is.finite(corr))) {
    stop(
      paste(
        "The estimated correlation matrix contains non-finite values.",
        "Inspect sparse categories, missingness, constant pairwise subsets,",
        "or coding before factor-retention analysis."
      ),
      call. = FALSE
    )
  }

  original_min_eigen <- min(
    eigen(corr, symmetric = TRUE, only.values = TRUE)$values
  )
  smoothed <- FALSE

  if (original_min_eigen <= 1e-08) {
    if (!smooth) {
      stop(
        nomo_factors_npd_message(corr, paste(
          "If smoothing is substantively justified, rerun with `smooth = TRUE`",
          "so that the intervention is explicit and recorded."
        )),
        call. = FALSE
      )
    }
    smoothed <- original_min_eigen < nomo_factors_smooth_to
    if (smoothed) corr <- nomo_factors_smooth(corr)
  }

  post_min_eigen <- min(
    eigen(corr, symmetric = TRUE, only.values = TRUE)$values
  )

  kmo <- nomo_factors_kmo(corr, items)

  any_missing <- anyNA(analysis_data)
  bartlett <- nomo_factors_bartlett(
    corr = corr,
    n = nrow(analysis_data),
    available = missing == "complete" || !any_missing,
    hint = nomo_factors_complete_hint(analysis_data)
  )

  if (is.null(max_factors)) {
    max_factors <- min(10L, ncol(analysis_data) - 1L)
  }
  if (
    length(max_factors) != 1L ||
      is.na(max_factors) ||
      !is.numeric(max_factors) ||
      max_factors < 1 ||
      abs(max_factors - round(max_factors)) > sqrt(.Machine$double.eps)
  ) {
    stop("`max_factors` must be a positive integer.", call. = FALSE)
  }
  max_factors <- min(as.integer(max_factors), ncol(analysis_data) - 1L)

  observed_fa <- nomo_factors_factor_eigenvalues(
    corr,
    fm = fm,
    np_obs = if (fm == "minchi") pairwise_n
  )

  nomo_factors_parallel_message(method, n_iter, ncol(analysis_data), nrow(analysis_data))
  pa <- nomo_factors_parallel(
    x = analysis_data,
    model_types = item_types$model_type,
    method = method,
    use = if (missing == "pairwise") "pairwise" else "complete",
    observed = observed_fa,
    n_iter = n_iter,
    quantile = quantile,
    parallel_rule = parallel_rule,
    seed = seed,
    fm = fm
  )

  map <- nomo_factors_map(
    corr = corr,
    max_factors = max_factors
  )

  component_values <- eigen(
    corr,
    symmetric = TRUE,
    only.values = TRUE
  )$values

  scree <- tibble::tibble(
    index = seq_along(component_values),
    component_eigenvalue = as.numeric(component_values),
    factor_eigenvalue = as.numeric(observed_fa)
  )

  common_n_available <- missing == "complete" || !anyNA(analysis_data)

  criteria <- nomo_factors_build_criteria(
    criterion_set = criterion_set,
    pa = pa,
    map = map,
    corr = corr,
    analysis_data = analysis_data,
    item_types = item_types,
    correlation_method = method,
    common_n_available = common_n_available,
    max_factors = max_factors,
    n_iter = n_iter,
    quantile = quantile,
    seed = seed,
    guidance = guidance,
    component_values = component_values
  )

  synthesis <- nomo_factors_synthesis(
    evidence = criteria$evidence,
    parallel_n = pa$n_factors,
    status = criteria$status
  )

  decision_log <- nomo_factors_log(
    item_types = item_types,
    requested_correlation = correlation,
    correlation_method = method,
    missing = missing,
    min_pairwise_n = min_pairwise_n,
    smoothed = smoothed,
    original_min_eigen = original_min_eigen,
    kmo = kmo,
    bartlett = bartlett,
    pa = pa,
    map = map,
    criteria = criteria,
    synthesis = synthesis,
    guidance = guidance
  )
  if (all_columns) {
    decision_log <- dplyr::bind_rows(nomo_factors_selection_log(selected), decision_log)
  }

  out <- list(
    call = match.call(),
    n_cases = nrow(analysis_data),
    min_pairwise_n = min_pairwise_n,
    n_items = length(items),
    items = items,
    item_types = item_types,
    modeling_types = item_types,
    correlation_method = method,
    correlation = method,
    correlation_requested = correlation,
    correlation_matrix = corr,
    pairwise_n = pairwise_n,
    missing = missing,
    smoothed = smoothed,
    original_min_eigen = original_min_eigen,
    min_eigen = post_min_eigen,
    kmo = kmo,
    bartlett = bartlett,
    parallel = pa,
    map = map,
    scree = scree,
    criterion_set = criterion_set,
    criterion_status = criteria$status,
    criterion_details = criteria$details,
    evidence = criteria$evidence,
    family_evidence = synthesis$family_evidence,
    concordance = synthesis$concordance,
    family_concordance = synthesis$family_concordance,
    method_concordance = synthesis$method_concordance,
    plausible_factors = synthesis$plausible_factors,
    recommendation = synthesis$text,
    decision_log = decision_log,
    fm = fm,
    seed = seed,
    n_iter = n_iter,
    quantile = quantile,
    parallel_rule = parallel_rule,
    guidance = guidance
  )

  class(out) <- c("nomo_factors", "list")
  out
}


# With `items = NULL`, the log records that every column was analyzed and, as
# nomo_screen() does, names each column that looks like an identifier, a
# demographic, or a grouping variable rather than an item.
nomo_factors_selection_log <- function(selected) {
  log <- nomo_log_add(
    nomo_log_new(),
    stage = "factors",
    object = "item_selection",
    metric = "all_columns_selected",
    value = ncol(selected),
    severity = "info",
    observation = "Because `items = NULL`, all columns in `data` were analyzed as items.",
    recommendation = paste(
      "Verify that identifiers, demographics, grouping variables, and other",
      "non-item columns are not being analyzed as items."
    )
  )
  dplyr::bind_rows(log, nomo_screen_non_item_log(
    selected, "factors", "analyzed",
    "A column that is not an item changes the correlation model and the factor count."
  ))
}


# The error for a correlation matrix that is not positive definite, saying
# what makes it so where that can be seen: the item pairs that correlate above
# .99 in absolute value, for which smoothing would hide a duplicated or
# recoded item rather than remove it, or else the items that carry the
# smallest eigenvalue. `smooth_advice` ends the message when smoothing may be
# justified. A nearly singular matrix is called that, and is not smoothed when
# the researcher asks for it, so its message says what the request does.
nomo_factors_npd_message <- function(corr, smooth_advice) {
  lowest <- min(eigen(corr, symmetric = TRUE, only.values = TRUE)$values)
  state <- "The observed correlation matrix is not positive definite."
  if (lowest >= nomo_factors_smooth_to) {
    state <- "The observed correlation matrix is nearly singular."
    smooth_advice <- paste(
      "With `smooth = TRUE` the analysis uses the matrix as it is, because smoothing",
      "would bring it closer to singular, and the decision log records that."
    )
  }
  r <- corr
  r[lower.tri(r, diag = TRUE)] <- NA
  close <- which(abs(r) > 0.99, arr.ind = TRUE)
  if (nrow(close)) {
    pairs <- sprintf("%s and %s (r = %s)", rownames(corr)[close[, 1L]],
                     colnames(corr)[close[, 2L]], nomo_present_stat(r[close], "r"))
    found <- if (nrow(close) == 1L) {
      sprintf(paste(
        "%s and %s correlate r = %s, above .99 in absolute value, so one nearly",
        "repeats the other."
      ), rownames(corr)[close[, 1L]], colnames(corr)[close[, 2L]],
      nomo_present_stat(r[close], "r"))
    } else {
      sprintf(paste(
        "These pairs correlate above .99 in absolute value, so one item of each",
        "nearly repeats the other: %s."
      ), paste(pairs, collapse = "; "))
    }
    return(paste(
      state, found,
      "Look for a duplicated column or a recoded copy of an item, and name only",
      "one item of each such pair in `items`; `smooth = TRUE` would hide the",
      "redundancy, not remove it."
    ))
  }
  vectors <- eigen(corr, symmetric = TRUE)$vectors
  weight <- abs(vectors[, ncol(vectors)])
  carriers <- order(weight, decreasing = TRUE)
  carriers <- carriers[weight[carriers] >= max(weight) / 2]
  carriers <- utils::head(carriers, 5L)
  paste(
    state,
    sprintf(
      paste(
        "Its smallest eigenvalue is carried mostly by %s; check whether %s a",
        "sum, a copy, or a recode of %s."
      ),
      nomo_present_or(colnames(corr)[carriers], "and"),
      if (length(carriers) == 1L) "it is" else "one of them is",
      if (length(carriers) == 1L) "other items" else "the others"
    ),
    "Inspect redundant items, sparse categories, missingness, or coding.",
    smooth_advice
  )
}


nomo_factors_model_types <- function(selected,
                                     items,
                                     screen_types,
                                     types = NULL) {
  model_type <- vapply(
    screen_types,
    function(x) {
      switch(
        x,
        numeric_continuous = "continuous",
        numeric_discrete = "continuous",
        ordered = "ordinal",
        binary = "binary",
        NA_character_
      )
    },
    character(1)
  )

  source <- ifelse(
    screen_types == "numeric_discrete",
    "conservative_numeric_default",
    "inferred_from_storage"
  )

  if (!is.null(types)) {
    if (
      !is.character(types) ||
        is.null(names(types)) ||
        anyNA(names(types)) ||
        any(names(types) == "") ||
        anyDuplicated(names(types))
    ) {
      stop(
        "`types` must be a named character vector with unique item names.",
        call. = FALSE
      )
    }

    bad_names <- setdiff(names(types), items)
    if (length(bad_names) > 0L) {
      stop(
        sprintf(
          "`types` contains item names not selected for analysis: %s.",
          paste(bad_names, collapse = ", ")
        ),
        call. = FALSE
      )
    }

    allowed <- c("continuous", "ordinal", "binary")
    bad_values <- setdiff(unique(types), allowed)
    if (length(bad_values) > 0L) {
      stop(
        sprintf(
          "Unsupported modeling type%s: %s. Use continuous, ordinal, or binary.",
          if (length(bad_values) == 1L) "" else "s",
          paste(bad_values, collapse = ", ")
        ),
        call. = FALSE
      )
    }

    for (item in names(types)) {
      idx <- match(item, items)
      model_type[[idx]] <- types[[item]]
      source[[idx]] <- "user_override"
    }
  }

  # Only unresolved items are rejected. An explicit, valid `types` declaration
  # is allowed to rescue ambiguous storage, while the storage-compatibility
  # checks below still prevent unsafe coercions.
  invalid <- is.na(model_type)
  if (any(invalid)) {
    stop(
      paste0(
        "Some selected columns do not have a defensible default factor-modeling ",
        "type. Exclude, intentionally recode, or override appropriate columns: ",
        paste(items[invalid], collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  for (i in seq_along(items)) {
    x <- selected[[i]]
    type <- model_type[[i]]
    observed <- x[!is.na(x)]

    if (type == "continuous" && !is.numeric(x)) {
      stop(
        sprintf(
          "`%s` is marked continuous but is not stored numerically.",
          items[[i]]
        ),
        call. = FALSE
      )
    }

    if (type == "ordinal" && !(is.numeric(x) || is.factor(x) || is.logical(x))) {
      stop(
        sprintf(
          "`%s` is marked ordinal but cannot be converted to ordered scores safely.",
          items[[i]]
        ),
        call. = FALSE
      )
    }

    if (type == "binary" && length(unique(observed)) != 2L) {
      stop(
        sprintf(
          "`%s` is marked binary but does not have exactly two observed values.",
          items[[i]]
        ),
        call. = FALSE
      )
    }
  }

  tibble::tibble(
    item = items,
    screen_type = unname(screen_types),
    model_type = unname(model_type),
    source = unname(source)
  )
}


nomo_factors_numeric_data <- function(selected, item_types) {
  out <- lapply(seq_len(ncol(selected)), function(i) {
    x <- selected[[i]]
    type <- item_types$model_type[[i]]

    if (type == "continuous") {
      return(as.numeric(x))
    }

    # An ordinal item keeps its codes (a factor's level positions) here, so a
    # Pearson correlation uses the values supplied; nomo_factors_correlation()
    # ranks them for polychoric and mixed correlations.
    if (type == "ordinal") {
      return(as.numeric(x))
    }

    # A binary item is coded 0/1, which leaves a Pearson correlation unchanged.
    if (type == "binary") {
      return(nomo_factors_rank_codes(x) - 1)
    }

    stop("Unsupported modeling type reached numeric conversion.", call. = FALSE)
  })

  out <- as.data.frame(out, stringsAsFactors = FALSE)
  names(out) <- names(selected)
  out
}


# Polychoric and mixed correlations score ordinal items by the rank of their
# observed values, in numeric order or a factor's level order, and binary items
# are coded 0/1 for every correlation (#145, factors-4). psych counts the
# categories of an item from its lowest to its highest code, so a 5-point item
# coded 0/25/50/75/100, or a factor with a level nobody chose, would otherwise
# be refused or read as having categories it does not have. Ranking keeps the
# order and changes nothing for items coded 1, 2, 3, ... A Pearson correlation
# uses the values as coded, since their spacing is part of what it measures.
nomo_factors_rank_codes <- function(x) {
  codes <- if (is.factor(x)) as.integer(x) else as.numeric(x)
  observed <- sort(unique(codes[!is.na(codes)]))
  as.numeric(match(codes, observed))
}

nomo_factors_rank_ordinal <- function(x, model_types) {
  ordinal <- which(model_types == "ordinal")
  x[ordinal] <- lapply(x[ordinal], nomo_factors_rank_codes)
  x
}


# The extraction methods psych::fa() runs as named. "minrank" needs the Rcsdp
# package, which nomologR does not declare. "alpha" cannot fit the one-factor
# solution the retention eigenvalues come from, so nomo_factors() leaves it out
# and nomo_efa() accepts it for two or more factors. One list for both
# functions (#145, factors-1).
nomo_factors_supported_fm <- function(alpha = TRUE) {
  fm <- c("minres", "uls", "ols", "wls", "gls", "pa", "ml", "minchi", "alpha", "old.min")
  if (isTRUE(alpha)) fm else setdiff(fm, "alpha")
}


# Polychoric correlations, alone or within mixed correlations, model at most 8
# categories in psych. An ordinal item with more is refused here, by name and
# with the alternatives, rather than by psych's "polychoric is probably not
# needed" (#145, factors-4).
nomo_factors_check_categories <- function(x, model_types, method) {
  if (!method %in% c("polychoric", "mixed")) return(invisible(NULL))
  ordinal <- which(model_types == "ordinal")
  n_categories <- vapply(x[ordinal], function(v) length(unique(v[!is.na(v)])), integer(1))
  wide <- names(x)[ordinal][n_categories > 8L]
  if (length(wide)) {
    stop(
      sprintf(
        paste(
          "%s %s more than 8 observed categories, more than %s correlations can",
          "model. Declare %s continuous in `types`, or use `correlation = \"pearson\"`."
        ),
        nomo_present_or(sprintf("`%s`", wide), "and"),
        if (length(wide) == 1L) "has" else "have",
        method,
        if (length(wide) == 1L) "it" else "them"
      ),
      call. = FALSE
    )
  }
  invisible(NULL)
}


# psych::tetrachoric() and psych::mixedCor() write a blank line to the console
# with cat() on every call, which suppressMessages() cannot catch; parallel
# analysis calls them once per null iteration (#145, factors-5).
nomo_factors_quiet <- function(expr) {
  utils::capture.output(value <- suppressWarnings(suppressMessages(expr)))
  value
}


nomo_factors_choose_correlation <- function(requested, model_types) {
  if (requested != "auto") {
    if (requested == "tetrachoric" && !all(model_types == "binary")) {
      stop(
        "`correlation = \"tetrachoric\"` requires all selected items to be binary.",
        call. = FALSE
      )
    }
    if (
      requested == "polychoric" &&
        !all(model_types %in% c("ordinal", "binary"))
    ) {
      stop(
        paste(
          "`correlation = \"polychoric\"` requires ordinal/binary indicators.",
          "Use `types` if numeric Likert items should be modeled as ordinal."
        ),
        call. = FALSE
      )
    }
    return(requested)
  }

  unique_types <- unique(model_types)

  if (all(unique_types == "continuous")) {
    return("pearson")
  }
  if (all(unique_types == "binary")) {
    return("tetrachoric")
  }
  if (all(unique_types %in% c("ordinal", "binary"))) {
    return("polychoric")
  }

  "mixed"
}


# A correlation matrix that is not positive definite, smoothed by
# psych::cor.smooth(). That function acts only when the smallest eigenvalue is
# below about 2e-16. The smallest eigenvalue of a singular matrix is zero apart
# from rounding, which can leave it just above that limit, and the matrix would
# come back unchanged on one computer and smoothed on another. Lowering every
# eigenvalue slightly puts it below the limit. Every caller records the
# smoothing, so psych's warning about it is not passed on to the console.
# psych raises the smallest eigenvalue to `nomo_factors_smooth_to`, so smoothing
# would bring a matrix whose smallest is above that closer to singular. Callers
# use such a matrix as it is.
nomo_factors_smooth_to <- 1e-10

nomo_factors_smooth <- function(corr) {
  smooth <- function(x) suppressWarnings(psych::cor.smooth(x))
  smoothed <- smooth(corr)
  if (identical(smoothed, corr)) {
    lowest <- min(eigen(corr, symmetric = TRUE, only.values = TRUE)$values)
    smoothed <- smooth(stats::cov2cor(corr - diag(lowest + 1e-09, ncol(corr))))
  }
  # Rounding can leave the two halves slightly different, which EFAtools refuses.
  (smoothed + t(smoothed)) / 2
}


nomo_factors_correlation <- function(x, model_types, method, use) {
  use_cor <- if (use == "pairwise") {
    "pairwise.complete.obs"
  } else {
    "complete.obs"
  }
  nomo_factors_check_categories(x, model_types, method)
  if (method != "pearson") {
    x <- nomo_factors_rank_ordinal(x, model_types)
  }

  result <- tryCatch(
    {
      if (method == "pearson") {
        stats::cor(x, use = use_cor)
      } else if (method == "polychoric") {
        nomo_factors_quiet(
          psych::polychoric(
            x,
            correct = 0.5,
            smooth = FALSE,
            global = FALSE
          )$rho
        )
      } else if (method == "tetrachoric") {
        nomo_factors_quiet(
          psych::tetrachoric(
            x,
            correct = 0.5,
            smooth = FALSE
          )$rho
        )
      } else if (method == "mixed") {
        c_idx <- which(model_types == "continuous")
        p_idx <- which(model_types == "ordinal")
        d_idx <- which(model_types == "binary")

        nomo_factors_quiet(
          psych::mixedCor(
            data = x,
            c = if (length(c_idx)) c_idx else NULL,
            p = if (length(p_idx)) p_idx else NULL,
            d = if (length(d_idx)) d_idx else NULL,
            smooth = FALSE,
            correct = 0.5,
            global = FALSE,
            use = use_cor
          )$rho
        )
      } else {
        stop("Unknown correlation method.", call. = FALSE)
      }
    },
    error = function(e) {
      stop(
        sprintf(
          "Could not estimate the %s correlation matrix: %s",
          method,
          conditionMessage(e)
        ),
        call. = FALSE
      )
    }
  )

  result <- as.matrix(result)
  dimnames(result) <- list(names(x), names(x))
  result
}


nomo_factors_pairwise_n <- function(x) {
  observed <- !is.na(as.matrix(x))
  out <- crossprod(observed)
  storage.mode(out) <- "integer"
  dimnames(out) <- list(names(x), names(x))
  out
}


# `np_obs` holds the pairwise Ns. psych::fa() needs them for `fm = "minchi"`:
# given a correlation matrix without them, it quietly fits minres instead.
nomo_factors_factor_eigenvalues <- function(corr, fm, np_obs = NULL) {
  fit <- tryCatch(
    suppressWarnings(
      suppressMessages(
        psych::fa(
          corr,
          nfactors = 1,
          rotate = "none",
          fm = fm,
          np.obs = np_obs,
          warnings = FALSE
        )
      )
    ),
    error = function(e) {
      stop(
        sprintf(
          "Could not obtain common-factor eigenvalues with `fm = \"%s\"`: %s",
          fm,
          conditionMessage(e)
        ),
        call. = FALSE
      )
    }
  )

  as.numeric(fit$values)
}


nomo_factors_parallel <- function(x,
                                  model_types,
                                  method,
                                  use,
                                  observed,
                                  n_iter,
                                  quantile,
                                  parallel_rule,
                                  seed,
                                  fm) {
  # withr sets the seed for the null data and afterwards puts the caller's
  # random-number state back as it was, on a normal return and on an error.
  withr::with_seed(
    seed,
    nomo_factors_parallel_null(
      x = x,
      model_types = model_types,
      method = method,
      use = use,
      observed = observed,
      n_iter = n_iter,
      quantile = quantile,
      parallel_rule = parallel_rule,
      seed = seed,
      fm = fm
    )
  )
}


# Parallel analysis estimates one correlation matrix per null data set. A
# polychoric or mixed matrix can take seconds where a Pearson one takes
# milliseconds, so with ordinal items the loop can run for many minutes with
# no output (#183). A message says so before it starts; suppressMessages()
# silences it.
nomo_factors_parallel_message <- function(method, n_iter, n_items, n_cases) {
  if (!method %in% c("polychoric", "mixed")) return(invisible(NULL))
  message(sprintf(
    "Parallel analysis with %s correlations: %s for %s and %s; this can take several minutes.%s",
    method,
    nomo_present_count(n_iter, "null data set"),
    nomo_present_count(n_items, "item"),
    nomo_present_count(n_cases, "case"),
    # 10 is the fewest `n_iter` allows.
    if (n_iter > 10L) " Lower `n_iter` to shorten it." else ""
  ))
  invisible(NULL)
}


# The null eigenvalues and the retention counts they give. It draws from the
# random-number stream as it stands, so nomo_factors_parallel() seeds it.
nomo_factors_parallel_null <- function(x,
                                       model_types,
                                       method,
                                       use,
                                       observed,
                                       n_iter,
                                       quantile,
                                       parallel_rule,
                                       seed,
                                       fm) {
  p <- ncol(x)
  random_values <- matrix(NA_real_, nrow = n_iter, ncol = p)
  smoothed_null <- 0L
  attempts <- 0L
  accepted <- 0L
  max_attempts <- max(2L * n_iter, n_iter + 10L)
  # A polychoric, tetrachoric, or mixed matrix can take many seconds, so then
  # the bar is drawn before the first null data set is done.
  bar <- nomo_progress_start(n_iter, "Parallel analysis: null data sets",
                             show_now = method != "pearson")

  while (accepted < n_iter && attempts < max_attempts) {
    attempts <- attempts + 1L

    permuted <- as.data.frame(
      lapply(x, function(v) sample(v, length(v), replace = FALSE)),
      stringsAsFactors = FALSE
    )
    names(permuted) <- names(x)

    r_null <- tryCatch(
      nomo_factors_correlation(
        x = permuted,
        model_types = model_types,
        method = method,
        use = use
      ),
      error = function(e) NULL
    )

    if (is.null(r_null) || any(!is.finite(r_null))) {
      next
    }

    eig <- tryCatch(
      eigen(r_null, symmetric = TRUE, only.values = TRUE)$values,
      error = function(e) NULL
    )
    if (is.null(eig)) {
      next
    }

    if (min(eig) < nomo_factors_smooth_to) {
      # The count is recorded in `n_smoothed_null`.
      r_null <- tryCatch(nomo_factors_smooth(r_null), error = function(e) NULL)
      if (is.null(r_null)) {
        next
      }
      smoothed_null <- smoothed_null + 1L
    }

    values <- tryCatch(
      nomo_factors_factor_eigenvalues(
        r_null,
        fm = fm,
        np_obs = if (fm == "minchi") nomo_factors_pairwise_n(permuted)
      ),
      error = function(e) NULL
    )
    if (is.null(values) || length(values) != p || any(!is.finite(values))) {
      next
    }

    accepted <- accepted + 1L
    random_values[accepted, ] <- values
    nomo_progress_tick(bar, set = accepted)
  }
  nomo_progress_done(bar)

  if (accepted < n_iter && accepted > 0L) {
    random_values <- random_values[seq_len(accepted), , drop = FALSE]
  }

  minimum_valid <- max(10L, ceiling(0.80 * n_iter))
  if (accepted < minimum_valid) {
    stop(
      sprintf(
        paste(
          "Parallel analysis produced only %d usable null iterations out of %d.",
          "Inspect sparse categories or correlation instability."
        ),
        accepted,
        n_iter
      ),
      call. = FALSE
    )
  }

  reference_mean <- colMeans(random_values, na.rm = TRUE)
  reference_percentile <- apply(
    random_values,
    2,
    stats::quantile,
    probs = quantile,
    na.rm = TRUE,
    names = FALSE,
    type = 7
  )
  reference_crawford <- reference_mean
  reference_crawford[[1L]] <- reference_percentile[[1L]]

  references <- list(
    mean = as.numeric(reference_mean),
    percentile = as.numeric(reference_percentile),
    crawford = as.numeric(reference_crawford)
  )

  counts <- vapply(references, nomo_factors_stopping_count, integer(1), observed = observed)
  selected_reference <- references[[parallel_rule]]
  n_factors <- counts[[parallel_rule]]
  exceeds_reference <- observed > selected_reference
  retained <- seq_along(exceeds_reference) <= n_factors

  table <- tibble::tibble(
    factor = seq_along(observed),
    observed_eigenvalue = as.numeric(observed),
    random_mean = as.numeric(reference_mean),
    random_percentile = as.numeric(reference_percentile),
    random_crawford = as.numeric(reference_crawford),
    random_reference = as.numeric(selected_reference),
    exceeds_reference = as.logical(exceeds_reference),
    retained = as.logical(retained)
  )

  sensitivity <- tibble::tibble(
    rule = c("percentile", "mean", "crawford"),
    n_factors = as.integer(counts[c("percentile", "mean", "crawford")]),
    selected = c("percentile", "mean", "crawford") == parallel_rule
  )

  list(
    n_factors = as.integer(n_factors),
    rule = parallel_rule,
    sensitivity = sensitivity,
    table = table,
    random_eigenvalues = random_values,
    n_requested = as.integer(n_iter),
    n_valid = as.integer(accepted),
    n_attempted = as.integer(attempts),
    n_smoothed_null = as.integer(smoothed_null),
    quantile = as.numeric(quantile),
    seed = as.integer(seed)
  )
}


# The number of factors parallel analysis retains: those before the first
# eigenvalue that does not exceed its null reference, or all of them when every
# one does. nomo_stability() applies the rule to each resample.
nomo_factors_stopping_count <- function(reference, observed) {
  exceeds <- observed > reference
  first_failure <- which(!exceeds)[1L]
  if (is.na(first_failure)) length(exceeds) else first_failure - 1L
}


nomo_factors_map <- function(corr, max_factors) {
  # Velicer MAP includes m = 0. TR2 is the original average squared partial
  # correlation criterion; TR4 is the revised fourth-power criterion. Both are
  # evaluated over the same sequence of residual partial-correlation matrices.
  p <- ncol(corr)
  max_factors <- min(as.integer(max_factors), p - 1L)

  eig <- eigen(corr, symmetric = TRUE)
  values <- pmax(eig$values, 0)
  loadings <- sweep(eig$vectors, 2, sqrt(values), `*`)

  map_values <- function(partial_corr) {
    # TR2 is algebraically equal to (tr(M^2) - p) / p(p - 1), but
    # calculating it directly from the off-diagonal squared partial
    # correlations avoids subtractive cancellation when correlations are tiny.
    # TR4 is genuinely based on the fourth *matrix* power and is therefore
    # retained in trace form rather than as element-wise fourth powers.
    off_diagonal <- partial_corr[row(partial_corr) != col(partial_corr)]
    m2 <- partial_corr %*% partial_corr
    m4 <- m2 %*% m2
    c(
      tr2 = mean(off_diagonal^2),
      tr4 = (sum(diag(m4)) - p) / (p * (p - 1))
    )
  }

  factor_grid <- 0:max_factors
  criteria <- matrix(
    NA_real_,
    nrow = length(factor_grid),
    ncol = 2L,
    dimnames = list(NULL, c("tr2", "tr4"))
  )
  criteria[1L, ] <- map_values(corr)
  m_last <- 0L

  if (max_factors >= 1L) {
    for (m in seq_len(max_factors)) {
      a_m <- loadings[, seq_len(m), drop = FALSE]
      residual_cov <- corr - tcrossprod(a_m)
      residual_var <- diag(residual_cov)

      if (any(!is.finite(residual_var)) || any(residual_var <= 1e-08)) {
        break
      }

      inv_sd <- 1 / sqrt(residual_var)
      partial_corr <- residual_cov * tcrossprod(inv_sd)
      diag(partial_corr) <- 1
      criteria[m + 1L, ] <- map_values(partial_corr)
      m_last <- m
    }
  }

  # The m = 0 criteria are computed from the already-validated finite
  # correlation matrix, so each criterion always has at least one usable
  # value in supported package flow.
  usable_tr2 <- is.finite(criteria[, "tr2"])
  usable_tr4 <- is.finite(criteria[, "tr4"])

  best_tr2 <- factor_grid[usable_tr2][which.min(criteria[usable_tr2, "tr2"])]
  best_tr4 <- factor_grid[usable_tr4][which.min(criteria[usable_tr4, "tr4"])]

  list(
    n_factors = as.integer(best_tr2),
    n_factors_original = as.integer(best_tr2),
    n_factors_revised = as.integer(best_tr4),
    m_last = as.integer(m_last),
    truncated = m_last < min(max_factors, p - 2L),
    table = tibble::tibble(
      n_factors = as.integer(factor_grid),
      # Backward-compatible aliases from the M2A object schema. `map` and
      # `minimum` always refer to the original TR2 criterion.
      map = as.numeric(criteria[, "tr2"]),
      map_original = as.numeric(criteria[, "tr2"]),
      map_revised = as.numeric(criteria[, "tr4"]),
      minimum = factor_grid == best_tr2,
      minimum_original = factor_grid == best_tr2,
      minimum_revised = factor_grid == best_tr4
    )
  )
}

nomo_factors_kmo <- function(corr, items) {
  # KMO requires an invertible correlation matrix. Avoid calling psych::KMO()
  # when the matrix is singular or numerically near-singular because the engine
  # can emit low-level LAPACK/inversion chatter before nomologR can recover.
  # Returning KMO as unavailable is more transparent than silently repairing a
  # matrix for this supporting diagnostic.
  bad_condition <- any(!is.finite(corr))
  if (!bad_condition) {
    reciprocal_condition <- tryCatch(
      rcond(corr),
      error = function(e) 0
    )
    rank_corr <- tryCatch(
      qr(corr, tol = 1e-10)$rank,
      error = function(e) 0L
    )
    bad_condition <- !is.finite(reciprocal_condition) ||
      reciprocal_condition < 1e-10 ||
      rank_corr < ncol(corr)
  }

  if (bad_condition) {
    return(
      list(
        available = FALSE,
        overall = NA_real_,
        item = tibble::tibble(
          item = items,
          msa = NA_real_
        )
      )
    )
  }

  # psych::KMO() can still print inversion diagnostics for edge-case matrices
  # even when the failure is handled. Capture ordinary output and suppress
  # warnings/messages so nomologR reports through its structured result.
  result <- NULL
  invisible(
    utils::capture.output(
      result <- tryCatch(
        suppressMessages(suppressWarnings(psych::KMO(corr))),
        error = function(e) NULL
      ),
      type = "output"
    )
  )

  if (is.null(result)) {
    return(
      list(
        available = FALSE,
        overall = NA_real_,
        item = tibble::tibble(
          item = items,
          msa = NA_real_
        )
      )
    )
  }

  list(
    available = TRUE,
    overall = as.numeric(result$MSA),
    item = tibble::tibble(
      item = items,
      msa = as.numeric(result$MSAi)
    )
  )
}


nomo_factors_bartlett <- function(corr, n, available, hint = NULL) {
  if (!available) {
    return(
      list(
        available = FALSE,
        chisq = NA_real_,
        df = NA_real_,
        p_value = NA_real_,
        n = NA_integer_,
        reason = paste(
          "Bartlett's test was not computed because pairwise missing-data",
          "handling does not provide one common sample size for the full matrix.",
          hint
        )
      )
    )
  }

  result <- tryCatch(
    suppressWarnings(psych::cortest.bartlett(corr, n = n)),
    error = function(e) NULL
  )

  if (is.null(result)) {
    return(
      list(
        available = FALSE,
        chisq = NA_real_,
        df = NA_real_,
        p_value = NA_real_,
        n = as.integer(n),
        reason = "Bartlett's test could not be computed from this matrix."
      )
    )
  }

  list(
    available = TRUE,
    chisq = as.numeric(result$chisq),
    df = as.numeric(result$df),
    p_value = as.numeric(result$p.value),
    n = as.integer(n),
    reason = ""
  )
}


nomo_factors_log <- function(item_types,
                             requested_correlation,
                             correlation_method,
                             missing,
                             min_pairwise_n,
                             smoothed,
                             original_min_eigen,
                             kmo,
                             bartlett,
                             pa,
                             map,
                             criteria,
                             synthesis,
                             guidance) {
  log <- nomo_log_new()

  log <- nomo_log_add(
    log,
    stage = "factors",
    object = "correlation_matrix",
    metric = "correlation_method",
    value = NA_real_,
    reference = "Indicator type should inform the correlation model",
    severity = "info",
    observation = sprintf(
      "Correlation method: %s%s.",
      correlation_method,
      if (requested_correlation == "auto") " (selected automatically)" else ""
    ),
    recommendation = paste(
      "Confirm that the modeling types reflect the intended measurement level",
      "rather than relying on storage format alone."
    )
  )

  ambiguous <- item_types$item[
    item_types$source == "conservative_numeric_default"
  ]
  if (length(ambiguous) > 0L) {
    log <- nomo_log_add(
      log,
      stage = "factors",
      object = paste(ambiguous, collapse = ", "),
      metric = "numeric_discrete_assumption",
      value = length(ambiguous),
      reference = "Numeric storage does not establish ordinal measurement",
      severity = "review",
      observation = sprintf(
        "%s %s conservatively modeled as continuous: %s.",
        nomo_present_count(length(ambiguous), "numeric-discrete item"),
        nomo_present_noun(length(ambiguous), "was", "were"),
        paste(ambiguous, collapse = ", ")
      ),
      recommendation = paste(
        "If these are Likert/ordered indicators, rerun with `types` marking",
        "them as ordinal and compare the retention evidence."
      )
    )
  }

  overridden <- item_types[item_types$source == "user_override", , drop = FALSE]
  if (nrow(overridden) > 0L) {
    mapping <- paste0(overridden$item, "=", overridden$model_type)
    log <- nomo_log_add(
      log,
      stage = "factors",
      object = paste(overridden$item, collapse = ", "),
      metric = "modeling_type_override",
      value = nrow(overridden),
      reference = "Explicit researcher modeling choice",
      severity = "info",
      observation = sprintf(
        "Explicit modeling-type override%s applied: %s.",
        if (nrow(overridden) == 1L) " was" else "s were",
        paste(mapping, collapse = ", ")
      ),
      recommendation = paste(
        "Verify that the supplied coding supports the declared measurement level.",
        "For factor-coded ordinal items, factor level order is used as the score order;",
        "`types` does not reorder or relabel categories."
      )
    )
  }

  if (missing == "pairwise") {
    log <- nomo_log_add(
      log,
      stage = "factors",
      object = "cases",
      metric = "pairwise_n",
      value = min_pairwise_n,
      reference = "Minimum pairwise N; pairwise deletion yields varying Ns",
      severity = "info",
      observation = sprintf(
        "Pairwise correlations used at least %d jointly observed cases per item pair.",
        min_pairwise_n
      ),
      recommendation = paste(
        "Inspect missingness before treating the resulting correlation matrix",
        "as equivalent to one estimated from a single complete sample."
      )
    )
  }

  small_ref <- nomo_null_default(guidance$factor_small_n_reference, 100L)
  if (min_pairwise_n < small_ref) {
    log <- nomo_log_add(
      log,
      stage = "factors",
      object = "sample",
      metric = "small_sample_prompt",
      value = min_pairwise_n,
      reference = sprintf(
        "%d is a review reference, not a universal factor-analysis minimum",
        small_ref
      ),
      severity = "review",
      observation = sprintf(
        "The effective sample size is below the review reference %d.",
        small_ref
      ),
      recommendation = paste(
        "Interpret retention evidence cautiously and consider stability across",
        "resamples or additional data; adequacy depends on communalities,",
        "loadings, item count, and model complexity."
      )
    )
  }

  if (smoothed) {
    log <- nomo_log_add(
      log,
      stage = "factors",
      object = "correlation_matrix",
      metric = "correlation_smoothing",
      value = original_min_eigen,
      reference = "Smoothing must be explicit; never silently repair the matrix",
      severity = "concern",
      observation = paste(
        "The observed correlation matrix was non-positive-definite and was",
        "smoothed because `smooth = TRUE`."
      ),
      recommendation = paste(
        "Treat factor-retention results as sensitivity evidence and investigate",
        "the source of non-positive-definiteness before substantive modeling."
      )
    )
  } else if (isTRUE(original_min_eigen <= 1e-08)) {
    log <- nomo_log_add(
      log,
      stage = "factors",
      object = "correlation_matrix",
      metric = "correlation_smoothing",
      value = original_min_eigen,
      reference = "Smoothing must be explicit; never silently repair the matrix",
      severity = "concern",
      observation = paste(
        "The observed correlation matrix is nearly singular. `smooth = TRUE` let",
        "the analysis use it as it is, because smoothing would bring it closer to",
        "singular."
      ),
      recommendation = paste(
        "Treat factor-retention results as sensitivity evidence, and look for an",
        "item that is almost a sum or mean of others before substantive modeling."
      )
    )
  }

  if (isTRUE(kmo$available)) {
    review_ref <- nomo_null_default(guidance$factor_kmo_review_reference, 0.60)
    concern_ref <- nomo_null_default(guidance$factor_kmo_concern_reference, 0.50)
    severity <- if (kmo$overall < concern_ref) {
      "concern"
    } else if (kmo$overall < review_ref) {
      "review"
    } else {
      "info"
    }

    log <- nomo_log_add(
      log,
      stage = "factors",
      object = "correlation_matrix",
      metric = "kmo",
      value = kmo$overall,
      reference = sprintf(
        "%s and %s are review and concern references, not universal laws",
        nomo_present_stat(review_ref, "proportion"),
        nomo_present_stat(concern_ref, "proportion")
      ),
      severity = severity,
      # The flag's reference is named, so the row reads on its own in the
      # summary's Flagged section.
      observation = switch(
        severity,
        info = sprintf("Overall KMO = %s.", nomo_present_stat(kmo$overall, "proportion")),
        sprintf(
          "Overall KMO = %s, below the %s %s reference.",
          nomo_present_stat(kmo$overall, "proportion",
                            reference = if (severity == "concern") concern_ref else review_ref),
          nomo_present_stat(if (severity == "concern") concern_ref else review_ref, "proportion"),
          severity
        )
      ),
      recommendation = paste(
        "Use KMO as supporting evidence about shared-factor structure and",
        "inspect each item's measure of sampling adequacy; do not use it to",
        "choose the factor count."
      )
    )
  } else {
    log <- nomo_log_add(
      log,
      stage = "factors",
      object = "correlation_matrix",
      metric = "kmo",
      value = NA_real_,
      reference = "KMO could not be computed",
      severity = "review",
      observation = "KMO sampling adequacy was unavailable for this matrix.",
      recommendation = "Inspect singularity, redundancy, and correlation stability."
    )
  }

  if (isTRUE(bartlett$available)) {
    log <- nomo_log_add(
      log,
      stage = "factors",
      object = "correlation_matrix",
      metric = "bartlett",
      value = bartlett$p_value,
      reference = "Supporting test; strongly sample-size sensitive",
      severity = "info",
      observation = paste0(
        "Bartlett's test: ",
        nomo_present_chisq(bartlett$chisq, bartlett$df, bartlett$p_value),
        ".",
        nomo_factors_bartlett_qualifier(correlation_method, sentence = TRUE)
      ),
      recommendation = paste(
        "Treat this as evidence about whether the matrix differs from an",
        "identity matrix, not as evidence for a particular factor count."
      )
    )
  } else {
    log <- nomo_log_add(
      log,
      stage = "factors",
      object = "correlation_matrix",
      metric = "bartlett",
      value = NA_real_,
      reference = "Requires one common N for the tested matrix",
      severity = "info",
      observation = bartlett$reason,
      recommendation = paste(
        "If Bartlett's test is needed, consider rerunning with",
        "`missing = \"complete\"` and compare conclusions."
      )
    )
  }

  log <- nomo_log_add(
    log,
    stage = "factors",
    object = "retention",
    metric = "parallel_analysis",
    value = pa$n_factors,
    reference = sprintf(
      "Common-factor parallel analysis using the selected %s rule; the %s also retained as sensitivity evidence",
      pa$rule,
      nomo_factors_percentile(pa$quantile)
    ),
    severity = "info",
    observation = sprintf(
      "Parallel analysis (%s rule) suggests investigating %d factor%s.",
      pa$rule,
      pa$n_factors,
      if (pa$n_factors == 1L) "" else "s"
    ),
    recommendation = paste(
      "Use parallel analysis as primary retention evidence and inspect the",
      "mean/percentile/Crawford rule sensitivity before treating the count as stable."
    )
  )

  pa_unique <- length(unique(pa$sensitivity$n_factors))
  log <- nomo_log_add(
    log,
    stage = "factors",
    object = "retention",
    metric = "parallel_rule_sensitivity",
    value = pa_unique,
    reference = "Agreement across parallel-analysis decision rules strengthens rule robustness",
    severity = if (pa_unique == 1L) "info" else "review",
    observation = paste0(
      "The parallel-analysis rules suggest ",
      nomo_present_or(
        sprintf("%d (%s)", pa$sensitivity$n_factors,
                sub("^crawford$", "Crawford", pa$sensitivity$rule)),
        "and"
      ),
      "."
    ),
    recommendation = if (pa_unique == 1L) {
      "The selected parallel-analysis count is insensitive to the three reported decision rules."
    } else {
      paste(
        "Treat the parallel-analysis count as rule-sensitive and compare the competing",
        "factor solutions rather than hiding the analytical choice."
      )
    }
  )

  # Null matrices that had to be smoothed, or null data sets that could not be
  # used, are recorded here rather than left to engine warnings.
  n_smoothed <- nomo_null_default(pa$n_smoothed_null, 0L)
  n_valid <- nomo_null_default(pa$n_valid, pa$n_requested)
  if (isTRUE(n_smoothed > 0L) || isTRUE(n_valid < pa$n_requested)) {
    log <- nomo_log_add(
      log,
      stage = "factors",
      object = "retention",
      metric = "parallel_null_iterations",
      value = n_valid,
      reference = "Each null data set should give a usable, positive-definite correlation matrix",
      severity = "info",
      observation = paste0(
        sprintf("Parallel analysis used %d of %d requested null data sets", n_valid,
                pa$n_requested),
        if (n_smoothed > 0L) {
          sprintf("; %d null correlation %s not positive definite and %s smoothed",
                  n_smoothed, if (n_smoothed == 1L) "matrix was" else "matrices were",
                  if (n_smoothed == 1L) "was" else "were")
        } else {
          ""
        },
        "."
      ),
      recommendation = paste(
        "Sparse categories or missing data can make null correlations unstable;",
        "compare the parallel-analysis count with more null data sets (`n_iter`)."
      )
    )
  }

  log <- nomo_log_add(
    log,
    stage = "factors",
    object = "retention",
    metric = "map_original",
    value = map$n_factors_original,
    reference = "Velicer original MAP (TR2), including m = 0",
    severity = "info",
    observation = sprintf(
      "Original MAP (TR2) reaches its minimum at %d factor%s.",
      map$n_factors_original,
      if (map$n_factors_original == 1L) "" else "s"
    ),
    recommendation = "Treat original MAP as complementary retention evidence."
  )

  # Revised MAP is logged only when the criterion set asked for it (#145,
  # factors-7): "minimal" is parallel analysis and original MAP alone. When
  # the two forms disagree, the row is a review, and its observation says so
  # (#145, out-8).
  if ("map_revised" %in% criteria$plan) {
    agree <- map$n_factors_revised == map$n_factors_original
    revised <- sprintf("%d factor%s", map$n_factors_revised,
                       if (map$n_factors_revised == 1L) "" else "s")
    log <- nomo_log_add(
      log,
      stage = "factors",
      object = "retention",
      metric = "map_revised",
      value = map$n_factors_revised,
      reference = "Velicer revised MAP (TR4), including m = 0",
      severity = if (agree) "info" else "review",
      observation = if (agree) {
        sprintf("Revised MAP (TR4) reaches its minimum at %s, as original MAP (TR2) does.",
                revised)
      } else {
        sprintf(
          "The two MAP forms disagree: revised MAP (TR4) reaches its minimum at %s, original MAP (TR2) at %d.",
          revised, map$n_factors_original
        )
      },
      recommendation = paste(
        "Compare TR2 and TR4. Disagreement is sensitivity evidence, not a reason",
        "to select whichever count is more convenient."
      )
    )
  }

  if (isTRUE(map$truncated)) {
    log <- nomo_log_add(
      log,
      stage = "factors",
      object = "retention",
      metric = "map_truncated",
      value = map$m_last,
      reference = "MAP should be interpreted over the factor counts it could evaluate",
      severity = "review",
      observation = sprintf(
        "MAP could be evaluated only through %d partialled component%s.",
        map$m_last,
        if (map$m_last == 1L) "" else "s"
      ),
      recommendation = paste(
        "Inspect correlation-matrix stability; the minima are over the evaluated",
        "range rather than the full requested grid."
      )
    )
  }

  if (is.data.frame(criteria$status) && nrow(criteria$status) > 0L) {
    extra <- criteria$status[!criteria$status$criterion %in% c("parallel", "map_original", "map_revised"), , drop = FALSE]
    if (nrow(extra) > 0L) {
      for (i in seq_len(nrow(extra))) {
        row_i <- extra[i, , drop = FALSE]
        if (identical(row_i$status[[1L]], "available")) {
          ev <- criteria$evidence[criteria$evidence$criterion == row_i$criterion[[1L]], , drop = FALSE]
          ekc_approx <- identical(row_i$criterion[[1L]], "ekc") &&
            !identical(correlation_method, "pearson")
          severity_i <- if (identical(ev$role[[1L]], "legacy") || ekc_approx) {
            "review"
          } else {
            "info"
          }
          recommendation_i <- if (identical(ev$role[[1L]], "legacy")) {
            "Use this legacy rule for historical context only, not as a recommended retention criterion."
          } else if (ekc_approx) {
            paste(
              "Treat EKC as sensitivity evidence here: its reference distribution is",
              "derived for product-moment correlations, so use with non-Pearson",
              "correlation matrices is approximate."
            )
          } else {
            "Treat this as one additional piece of retention evidence and inspect its assumptions."
          }
          reference_i <- ev$reference[[1L]]
          if (identical(row_i$criterion[[1L]], "comparison_data")) {
            reference_i <- paste0(reference_i, nomo_factors_cd_settings_text(criteria$cd_settings))
          }

          log <- nomo_log_add(
            log,
            stage = "factors",
            object = "retention",
            metric = row_i$criterion[[1L]],
            value = ev$n_factors[[1L]],
            reference = reference_i,
            severity = severity_i,
            observation = sprintf(
              "%s suggests %d factor%s%s.",
              ev$method[[1L]],
              ev$n_factors[[1L]],
              if (ev$n_factors[[1L]] == 1L) "" else "s",
              if (ekc_approx) " (approximate under the current non-Pearson correlation model)" else ""
            ),
            recommendation = recommendation_i
          )
        } else {
          log <- nomo_log_add(
            log,
            stage = "factors",
            object = "retention",
            metric = paste0(row_i$criterion[[1L]], "_skipped"),
            value = NA_real_,
            reference = "Criterion compatibility is checked explicitly",
            severity = "info",
            observation = sprintf("%s was skipped. %s", row_i$method[[1L]], row_i$reason[[1L]]),
            recommendation = "Do not substitute a different correlation or missing-data strategy silently just to force this criterion to run."
          )
        }
      }
    }
  }

  log <- nomo_log_add(
    log,
    stage = "factors",
    object = "retention",
    metric = "retention_family_concordance",
    value = synthesis$support_for_primary,
    reference = "Convergence across criterion families strengthens a candidate; disagreement motivates sensitivity analysis",
    severity = if (synthesis$agreement == "convergent") "info" else "review",
    observation = synthesis$text,
    recommendation = paste(
      "Carry plausible neighboring solutions into EFA when retention evidence",
      "does not converge cleanly."
    )
  )

  log
}


nomo_null_default <- function(x, fallback) {
  if (is.null(x) || length(x) == 0L) fallback else x
}


# The simulation settings comparison data ran with, for its decision-log row:
# the defaults in nomo_defaults() are smaller than EFAtools::efa_cd()'s own
# (#145, factors-12).
nomo_factors_cd_settings_text <- function(settings) {
  if (is.null(settings)) return("")
  sprintf(
    paste0(
      "; simulated with a population of %d cases, %d samples per candidate ",
      "structure, and alpha = %s (EFAtools::efa_cd() defaults to 10000 cases ",
      "and 500 samples)"
    ),
    as.integer(settings$population), as.integer(settings$samples),
    nomo_present_level(settings$alpha)
  )
}


# A quantile as a percentile in words: "95th percentile", "93rd percentile",
# "97.5th percentile" (#145, factors-9).
nomo_factors_percentile <- function(quantile) {
  pct <- 100 * quantile
  if (abs(pct - round(pct)) < 1e-8) {
    return(paste(nomo_present_ordinal(pct), "percentile"))
  }
  paste0(format(signif(pct, 6L)), "th percentile")
}


# Bartlett's test assumes product-moment correlations, as EKC's reference
# series does, so with other correlations it is approximate (#145,
# factors-13). As a sentence for the decision log, or a parenthetical note.
nomo_factors_bartlett_qualifier <- function(correlation_method, sentence = FALSE) {
  if (identical(correlation_method, "pearson") || is.null(correlation_method)) return("")
  if (isTRUE(sentence)) {
    sprintf(
      " The test assumes Pearson correlations, so with %s correlations it is approximate.",
      correlation_method
    )
  } else {
    sprintf(" (approximate for %s correlations)", correlation_method)
  }
}


# The correlation analyzed, as printed: Pearson is a name.
nomo_factors_correlation_label <- function(method) {
  if (identical(method, "pearson")) "Pearson" else as.character(method)
}


# The case count printed by nomo_factors() and nomo_efa(). Under pairwise
# deletion the row count can overstate the information in the correlations,
# so the smallest jointly observed N is shown beside it when the two differ.
nomo_factors_cases_text <- function(n_cases, min_pairwise_n = NULL) {
  text <- sprintf("Cases: %d", as.integer(n_cases))
  if (isTRUE(min_pairwise_n < n_cases)) {
    text <- sprintf(
      "%s (minimum pairwise N: %d)",
      text,
      as.integer(min_pairwise_n)
    )
  }
  text
}
