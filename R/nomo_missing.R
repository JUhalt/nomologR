# Missing-data sensitivity -----------------------------------------------------

# Schafer and Graham (2002, p. 157) treat a bias larger than about half the
# estimate's standard error as practically important, because beyond that it
# noticeably degrades the coverage of 95% confidence intervals. They judged a
# bias, the gap between an estimator's average over simulated samples and the
# true value. Here the same size is a reference for a difference between two
# estimates from one sample, which also holds sampling variability, so it marks
# a difference to review rather than a bias found (#145).
nomo_missing_half_se <- 0.5

# The log's reference for that rule, worded as the adaptation it is.
nomo_missing_half_se_reference <- paste(
  "Half a reference standard error, adapted from Schafer & Graham (2002), who",
  "treat a bias of that size as practically important"
)


#' Missing-data sensitivity: does a result depend on how missing data were handled?
#'
#' `nomo_missing()` refits the same prespecified model under alternative
#' missing-data strategies. It reports whether the cases used, the estimates,
#' fit, reliability, or theory evidence change. It does not choose a strategy
#' and does not change the model.
#'
#' @details
#' **Which strategies.** For continuous indicators, listwise deletion is
#' compared with full-information maximum likelihood (FIML), and FIML is the
#' reference. lavaan does not offer FIML for ordered indicators estimated with
#' WLSMV. For those, listwise deletion is compared with pairwise deletion, and
#' pairwise deletion is the reference. The strategy the model was fitted with is
#' always included.
#'
#' For a `nomo_cfa`, `"mi"` in `strategies` adds multiple imputation, as in
#' `strategies = c("listwise", "ml", "mi")`; see **Multiple imputation** below.
#' FIML is the reference when it was fitted too, and multiple imputation is when
#' it was not, because it asks less of the data than deletion does.
#'
#' Each strategy records what was requested and what lavaan actually used,
#' because the two can differ, and differently across lavaan versions. When
#' `missing = "ml"` is requested with ULS, lavaan 0.7 runs its two-stage method
#' instead, as it does with GLS, while lavaan 0.6-21 refuses; with MLM it is
#' refused. A refused strategy is reported as unavailable, with lavaan's
#' reason. If the reference itself cannot be
#' fitted, another strategy that was fitted becomes the reference, and the
#' decision log says so.
#'
#' **What each strategy assumes.** Listwise and pairwise deletion require data
#' missing completely at random (MCAR). FIML requires data missing at random
#' (MAR). Enders and Bandalos (2001) found all three unbiased under MCAR, with
#' FIML the most efficient. Under MAR, FIML remained unbiased, while listwise
#' and pairwise deletion were biased. FIML also assumes multivariate normality,
#' as complete-data maximum likelihood does. Multiple imputation, like FIML,
#' suits data that are MAR (Jia, 2024), and it also rests on the imputation
#' model. With skewed items, MAR is not always enough for its pooled test; see
#' **Continuous indicators** below.
#'
#' **What a comparison cannot show.** Whether data are MAR cannot in general be
#' tested from the data at hand (Schafer & Graham, 2002). Agreement between
#' strategies shows that a result does not depend on the choice between them.
#' It does not show that either strategy is unbiased; neither is guaranteed to
#' be when data are missing not at random.
#'
#' **When a difference is flagged.** Each estimate is compared with the
#' reference strategy's estimate and expressed in units of the reference
#' standard error. Schafer and Graham (2002) treat a bias larger than about half
#' a standard error as practically important. Beyond that size it noticeably
#' degrades the coverage of confidence intervals. A difference of that size is
#' flagged for review, with three qualifications:
#'
#' * The difference estimates listwise deletion's bias only if the data are MAR
#'   and the model is correct, since only then is FIML consistent. With ordered
#'   indicators, both strategies require MCAR, so a difference cannot be
#'   attributed to either one.
#' * The strategies analyze different cases, so part of any difference is
#'   sampling variability. FIML and multiple imputation analyze the same cases,
#'   unless an auxiliary variable keeps a case that has no item observed.
#' * Schafer and Graham's half a standard error judges a bias, measured over
#'   simulated samples. Here it is applied to a difference within one sample,
#'   so under MCAR, where listwise deletion is unbiased, sampling variability
#'   alone can exceed it, and does so more often the more cases are
#'   incomplete. A flag marks a difference to review, not a bias found.
#'
#' A hypothesis whose concordance with its prediction differs between
#' strategies is also flagged for review.
#'
#' **The flagging rule** is adapted from Schafer and Graham (2002, p. 157): a
#' bias beyond about half a standard error is practically important, because it
#' degrades interval coverage. Separating sampling variability from bias would
#' be new output, added alongside this rule rather than replacing it.
#'
#' **What lavaan estimated.** A strategy is labeled by the method lavaan used.
#' When lavaan substitutes one method for another, as it runs two-stage ML when
#' FIML is requested with ULS, the label names both, such as "Two-stage ML
#' (requested FIML)", and a difference from it is attributed to no strategy.
#'
#' `print()` shows the missingness, the strategies compared, the largest
#' differences from the reference, and each flag's observation; `summary()`
#' adds missing values by variable, fit and reliability by strategy, every
#' difference, and each recorded decision with its recommendation. With more
#' than one comparison strategy, each strategy's differences and coefficients
#' are a table of their own. `plot()` draws each difference from the reference
#' in reference standard errors.
#'
#' **Not implemented.** Mean substitution is not offered. It understates
#' variances and distorts covariances. Schafer and Graham (2002) show that even
#' under MCAR it narrows confidence intervals below their nominal coverage.
#' Models for data missing not at random are outside this function, and so are
#' multilevel imputation, the imputation of scale scores rather than items, and
#' multiple imputation for a `nomo_network`.
#'
#' **Progress.** A long run shows a progress bar counting the refits. Multiple
#' imputation has bars of its own, which count the imputations and the fits.
#' `options(nomologR.progress = FALSE)` turns bars off; **Progress bars** in
#' [nomologR-package] says when a bar is shown.
#'
#' @section Multiple imputation:
#' **Experimental.** This strategy is experimental. Its arguments and output may
#' change during 1.x, without a deprecation period, as it is tried on more kinds
#' of data. Any change will be described in NEWS; see the package help page,
#' `?nomologR`, for the stability policy. The other strategies are covered by it.
#'
#' Multiple imputation needs two suggested packages: mice (van Buuren &
#' Groothuis-Oudshoorn, 2011) imputes the values, and lavaan.mi (Jorgensen,
#' 2026) fits the model to each imputed data set and pools the test. Attach the
#' second with `library(lavaan.mi)` first, as its author asks. Multiple
#' imputation also needs lavaan 0.7-4 or later, a newer version than nomologR
#' itself asks for. Estimates and standard errors are pooled by Rubin's (1987)
#' rules. The `imputation` table records the settings, and the decision log gives
#' the reason for each.
#'
#' **The imputation model** holds the model's items and the columns named in
#' `auxiliary`, and no other column of `data`. Auxiliary variables do not enter
#' the fitted model. They make it more plausible that the data are MAR (Collins
#' et al., 2001, as Sriutaisuk et al., 2025, report). Items that are not ordered
#' are imputed with mice's `"norm"`, normal-theory imputation. With predictive
#' mean matching, mice's default, Jia (2024) found that the pooled test often
#' rejected a correct model too rarely, depending on the estimator and on why
#' values were missing. With MLMV its error rate was near zero, which suggests
#' little power to detect misfit. Jia imputed from a joint normal model;
#' `"norm"` is its counterpart for one variable at a time and was not evaluated
#' itself. It can impute values outside an item's response range, and the model
#' is fitted to them as they are. Ordered items are imputed with `"polr"`, or
#' `"logreg"` when they have two categories. `"polr"` draws categories but not
#' the regression's own coefficients, which can understate the variance between
#' imputed data sets.
#'
#' mice leaves out a variable that is constant or that correlates .999 or more
#' with another. The output names an auxiliary variable it left out. When mice
#' would not impute an item for that reason, as beside a fuller copy of it in
#' `auxiliary`, the strategy is reported as unavailable and the two are named,
#' because lavaan would delete the cases in which the item is still missing.
#'
#' **Iterations.** mice runs 50 iterations for each data set when the items are
#' continuous, as Grund et al. (2023) did for a factor model, and 20 when they
#' are ordered, because categories take much longer to impute. Jia (2024) ran
#' mice with 20. mice's default of 5 is too few when the items of a scale are
#' missing for the same cases, as after dropout or a skipped page. In nomologR's
#' own checks, with simulated continuous data that fitted the model, the mean
#' correlation with that factor came out up to 2.1 standard errors below FIML's
#' after 5 iterations, 0.4 after 20, and 0.2 after 50. It was lowest with strong
#' loadings or a long scale. With ordered items such a correlation can therefore
#' still be somewhat low.
#'
#' **Continuous indicators.** A model fitted with ML is fitted to the imputed
#' data with ML. One fitted with MLR is fitted with MLM: the imputed data sets
#' are complete, so MLR's handling of missing values brings nothing, and Jia
#' (2024) found that with nonnormal items its test rejected a correct model too
#' often even with complete data. Jia et al. (2026) recommend MLM or MLMV, and
#' not MLR, after imputation. The test is pooled with D4 (Chan & Meng, 2022),
#' which Grund et al. (2023) found at least as reliable as D3. A robust
#' statistic is computed from the pooled one with the average scaling.
#'
#' Jia et al. (2026) evaluated this with nonnormal continuous items and one
#' three-factor model. D4 and D3 performed alike, and their tests kept closer to
#' the nominal error rate than D2's, with somewhat less power in smaller samples.
#' Two of their results call for caution:
#'
#' * When the values most likely to be missing were those in the long tail of a
#'   skewed item, the test rejected a correct model too often, and more often in
#'   larger samples, although the data were MAR.
#' * For a misspecified model, RMSEA was too low on average, so it can make fit
#'   look better than it is. This was worst with few cases and many missing
#'   values. CFI was closer to its population value in most conditions.
#'
#' Both held whichever method pooled the test. In their example RMSEA was lower
#' after imputation than with robust FIML, so a lower RMSEA under multiple
#' imputation is not by itself a sign of better fit.
#'
#' **Ordered indicators.** The model keeps its own estimator, and the test is
#' pooled with D2, the only one of these methods that does not need maximum
#' likelihood. It is pooled from the scaled statistics, as Liu and Sriutaisuk
#' (2020) did with ordinal items; they tentatively prefer those of WLSMV and
#' ULSMV to those of WLSM and ULSM. lavaan.mi's manual otherwise recommends
#' pooling the unscaled ones. Sriutaisuk et al. (2025) report the same
#' conclusions about D2 for both versions. Its p value is from an F distribution,
#' whose denominator degrees of freedom the decision log gives.
#'
#' D2 can be too liberal or too conservative. What mattered most in Liu and
#' Sriutaisuk's (2020) simulations, which had 10% to 30% missing values, was how
#' many of the model's items were incomplete and how much was missing:
#'
#' * When every item had missing values, D2 often rejected a correct model too
#'   often, mostly with 20% or more missing, and most severely with two
#'   categories.
#' * When the model also held complete items that correlate with the incomplete
#'   ones, the error rate was mostly near the nominal one or below it, with
#'   exceptions at 20% to 30% missing.
#'
#' They conclude that D2 may be reasonable when the fitted model also holds
#' variables with little or no missing data that correlate with the incomplete
#' items. Variables named in `auxiliary` do not serve that purpose, because they
#' are not in the fitted model. D2 also has little power when much is missing:
#' Sriutaisuk et al. (2025) found it conservative, with low power at 40% missing
#' data.
#'
#' CFI, TLI, and RMSEA are computed from the same pooled statistic, so they too
#' may make fit look better or worse than it is. RMSEA in particular can look too
#' good: D2 lowers the statistic when much information is missing, while RMSEA
#' still counts every case. The indices can also look too bad: when every item
#' was incomplete and much was missing, D2 was too high on average for a correct
#' model (Liu & Sriutaisuk, 2020, who did not study the indices themselves). The
#' output therefore also gives the mean of each index over the imputed data sets.
#' Shi, Lee, et al. (2020, as Shi et al., 2024, report) found such means of CFI
#' and TLI generally close to the complete-data values with ordinal items, and
#' the mean RMSEA generally too high. lavaan does not compute robust CFI and TLI
#' from pooled statistics with ordered items, so the fit table gives the scaled
#' versions, for every strategy compared. [nomo_cfa()] reports the robust
#' versions.
#'
#' **Number of imputations.** By default a pilot of 20 imputed data sets
#' estimates the largest fraction of missing information among the free
#' parameters. von Hippel's (2020) rule then sets the number, \eqn{1 +
#' \frac{1}{2}(\gamma / CV)^2}{1 + (1/2)(gamma/CV)^2}, where \eqn{\gamma}{gamma}
#' is the upper limit of the fraction's 95% interval and CV, the coefficient of
#' variation allowed in a standard error over repeated imputations, is .05. The
#' number is never below 20, the least Grund et al. (2023) recommend. The
#' pilot's imputed data sets are kept and the others are added to them, and the
#' model is fitted to all of them. With much missing data this takes minutes.
#' Ordered items are the slowest to impute.
#'
#' **Imputed data sets without a usable solution**, where the model did not
#' converge or had no standard errors, are left out and counted. Others are not
#' imputed in their place, because that would select the imputed data sets the
#' model fits easily. With fewer than 2 usable ones the strategy is reported as
#' unavailable. With fewer than 80% usable, a convention of nomologR, the pooled
#' results are shown, marked as not converged, and flagged for review.
#'
#' **What differs from lavaan.mi's own summary.** Each standard error adds the
#' parameter's own variance between imputed data sets, as Rubin's rule does for a
#' single parameter; lavaan.mi by default applies one average increase to all
#' parameters. SRMR is the mean over the imputed data sets. So is each
#' reliability coefficient, which has no interval. With ordered items the p value
#' is from D2's F distribution. lavaan.mi's fit measures use the chi-square
#' distribution, which makes it too small with few imputations or much missing
#' information. Pooled with D4, the p value is from the chi-square distribution,
#' as in lavaan.mi's fit measures.
#'
#' **When multiple imputation and FIML disagree**, the output names what may be
#' the cause. FIML does not use auxiliary variables, so when they predict the
#' missing values the difference may show what FIML lacked. Without them, the
#' cause may be misfit of the model rather than the missing data: FIML handles
#' missing values through the fitted model, and the imputations come from a model
#' without its factor structure. With few imputations, random variation between
#' them adds to the difference.
#'
#' @param fit A `nomo_cfa` or `nomo_network` object.
#' @param data The data the model was fitted to, including any cases listwise
#'   deletion removed. For a network fitted to a `nomo_split`, supply the same
#'   `nomo_split`; the comparison uses its calibration sample. `data` is checked
#'   by refitting the original strategy, which must reproduce the fitted model.
#' @param strategies Optional character vector of lavaan `missing` options to
#'   compare. The default compares listwise deletion with FIML for continuous
#'   indicators, and with pairwise deletion for ordered indicators. lavaan's
#'   aliases `"fiml"` and `"direct"` are treated as `"ml"`. For a `nomo_cfa`,
#'   `"mi"`, which is not a lavaan option, adds multiple imputation.
#' @param reliability For a `nomo_cfa`, whether to compare reliability across
#'   strategies with [nomo_reliability()]. Default `TRUE`. Reliability for
#'   ordered indicators is slow to compute, so `FALSE` is useful when only the
#'   estimates are of interest.
#' @param imputations,auxiliary,seed Settings of multiple imputation, used only
#'   when `strategies` names `"mi"`. `imputations` is the number of imputed data
#'   sets, at least 2; `NULL`, the default, sets it with the two-stage rule.
#'   `auxiliary` names columns of `data` that are not in the model and inform
#'   the imputations only; they must be numeric, logical, or factors. `seed` is
#'   one whole number that makes the imputations repeatable; `NULL` draws one
#'   from the session's random numbers. The seed used is recorded, and the
#'   session's random-number state is put back afterwards.
#' @param ... Unused.
#'
#' @return A `nomo_missing` object. The fields to read are:
#'
#'   * `reference` and `fitted_as`: the strategy the others are compared with,
#'     and the strategy the supplied model was fitted with, each named by its
#'     lavaan `missing` option, such as `"ml"` or `"listwise"`, or `"mi"` for
#'     multiple imputation.
#'   * `pattern`: missingness in the modeled variables. `pct_incomplete` is a
#'     proportion, from 0 to 1.
#'   * `variables`: missing values per variable. `pct_missing` is a proportion.
#'   * `strategies`: one row per strategy.
#'   * `fit`: fit indices by strategy.
#'   * `estimates`: standardized loadings and factor correlations for a
#'     `nomo_cfa`, or hypothesis estimates for a `nomo_network`, compared with
#'     the reference.
#'   * `reliability`: for a `nomo_cfa`, reliability by strategy, unless
#'     `reliability = FALSE`.
#'   * `decision_log`.
#'   * `imputation` and `imputation_variables`: only when multiple imputation was
#'     carried out. The first has one row, with the number of imputed data sets,
#'     how it was set, the pilot's fraction of missing information, the
#'     iterations of mice, how many imputed data sets were pooled and left out,
#'     the estimator, the pooling method, the seed, and the versions of mice and
#'     lavaan.mi. With ordered items it also has D2's denominator degrees of
#'     freedom (`pool_df2`) and the means of CFI, TLI, and RMSEA over the imputed
#'     data sets. The second has a row for each variable of the imputation model,
#'     with its role, its missing values, mice's method, and whether mice used
#'     it.
#'
#'   Other fields record the call, the class of the model compared (`object`),
#'   whether its indicators are ordered (`ordered`), and the refitted models
#'   (`fits`); `fits$mi` holds lavaan.mi's fit and mice's imputed data sets. They
#'   may change between releases and are not part of the stable interface (see
#'   `?nomologR`).
#'
#' `pct_incomplete` in `pattern` and `pct_missing` in `variables` are
#' proportions between 0 and 1, not percentages. See **Conventions in returned
#' tables** in `?nomologR`.
#'
#' @references
#' Chan, K. W., & Meng, X.-L. (2022). Multiple improvements of multiple
#' imputation likelihood ratio tests. *Statistica Sinica, 32*, 1489-1514.
#' \doi{10.5705/ss.202019.0314}
#'
#' Collins, L. M., Schafer, J. L., & Kam, C.-M. (2001). A comparison of inclusive
#' and restrictive strategies in modern missing data procedures. *Psychological
#' Methods, 6*(4), 330-351. \doi{10.1037/1082-989X.6.4.330}
#'
#' Enders, C. K., & Bandalos, D. L. (2001). The relative performance of full
#' information maximum likelihood estimation for missing data in structural
#' equation models. *Structural Equation Modeling, 8*(3), 430-457.
#' \doi{10.1207/S15328007SEM0803_5}
#'
#' Grund, S., Lüdtke, O., & Robitzsch, A. (2023). Pooling methods for likelihood
#' ratio tests in multiply imputed data sets. *Psychological Methods, 28*(5),
#' 1207-1221. \doi{10.1037/met0000556}
#'
#' Jia, F. (2024). Pooling test statistics across multiply imputed datasets for
#' nonnormal items. *Behavior Research Methods, 56*(3), 1229-1243.
#' \doi{10.3758/s13428-023-02088-3}
#'
#' Jia, F., Jorgensen, T. D., & Wu, W. (2026). Obtaining robust practical fit
#' indices with multiply imputed nonnormal data in structural equation modeling.
#' *Behavior Research Methods, 58*(5), Article 113.
#' \doi{10.3758/s13428-026-02974-6}
#'
#' Jorgensen, T. D. (2026). *lavaan.mi: Fit structural equation models to
#' multiply imputed data* (Version 0.1-1) \[Computer software\].
#' \doi{10.32614/CRAN.package.lavaan.mi}
#'
#' Liu, Y., & Sriutaisuk, S. (2020). Evaluation of model fit in structural
#' equation models with ordinal missing data: An examination of the D2 method.
#' *Structural Equation Modeling, 27*(4), 561-583.
#' \doi{10.1080/10705511.2019.1662307}
#'
#' Rubin, D. B. (1987). *Multiple imputation for nonresponse in surveys*. Wiley.
#' \doi{10.1002/9780470316696}
#'
#' Schafer, J. L., & Graham, J. W. (2002). Missing data: Our view of the state
#' of the art. *Psychological Methods, 7*(2), 147-177.
#' \doi{10.1037/1082-989X.7.2.147}
#'
#' Shi, D., Zhang, B., Liu, R., & Jiang, Z. (2024). Evaluating close fit in
#' ordinal factor analysis models with multiply imputed data. *Educational and
#' Psychological Measurement, 84*(1), 171-189. \doi{10.1177/00131644231158854}
#'
#' Sriutaisuk, S., Liu, Y., Chung, S., Kim, H., & Gu, F. (2025). Evaluating
#' imputation-based fit statistics in structural equation modeling with ordinal
#' data: The MI2S approach. *Educational and Psychological Measurement, 85*(1),
#' 82-113. \doi{10.1177/00131644241261271}
#'
#' van Buuren, S., & Groothuis-Oudshoorn, K. (2011). mice: Multivariate
#' imputation by chained equations in R. *Journal of Statistical Software,
#' 45*(3), 1-67. \doi{10.18637/jss.v045.i03}
#'
#' von Hippel, P. T. (2020). How many imputations do you need? A two-stage
#' calculation using a quadratic rule. *Sociological Methods & Research, 49*(3),
#' 699-718. \doi{10.1177/0049124117747303}
#'
#' @seealso [nomo_cfa()], [nomo_network()], and [nomo_screen()] for describing
#'   missingness before a model is fitted.
#'
#' @examples
#' model <- "A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3 + b4 + b5"
#' fit <- nomo_cfa(model, data = nomo_demo_continuous)
#'
#' sensitivity <- nomo_missing(fit, data = nomo_demo_continuous, reliability = FALSE)
#' sensitivity
#' nomo_table(sensitivity, "strategies")
#'
#' \donttest{
#' # Multiple imputation beside FIML. Leave `imputations` out to have the
#' # two-stage rule set the number.
#' if (requireNamespace("mice", quietly = TRUE) &&
#'     requireNamespace("lavaan.mi", quietly = TRUE) &&
#'     utils::packageVersion("lavaan") >= "0.7-4") {
#'   library(lavaan.mi)
#'   imputed <- nomo_missing(fit, data = nomo_demo_continuous,
#'                           strategies = c("ml", "mi"), reliability = FALSE,
#'                           imputations = 5, seed = 2026)
#'   print(imputed)
#'   nomo_table(imputed, "imputation")
#' }
#' }
#' @family confirmatory measurement model
#' @export
nomo_missing <- function(fit, data, strategies = NULL, ...) {
  UseMethod("nomo_missing")
}


#' @export
nomo_missing.default <- function(fit, data, strategies = NULL, ...) {
  stop(
    "`nomo_missing()` supports `nomo_cfa` and `nomo_network` objects.",
    call. = FALSE
  )
}


#' @rdname nomo_missing
#' @export
nomo_missing.nomo_cfa <- function(fit, data, strategies = NULL, reliability = TRUE,
                                  imputations = NULL, auxiliary = NULL, seed = NULL,
                                  ...) {
  if (!is.logical(reliability) || length(reliability) != 1L || is.na(reliability)) {
    stop("`reliability` must be TRUE or FALSE.", call. = FALSE)
  }
  data <- nomo_missing_check_data(data, fit$data_n)
  guidance <- fit$guidance
  ordered <- length(fit$ordered) > 0L
  imputation <- nomo_missing_mi_request(
    fit, data, strategies, imputations, auxiliary, seed, reliability
  )

  refit <- function(strategy) {
    tryCatch(
      nomo_cfa(
        fit$model,
        data = data,
        ordered = if (ordered) fit$ordered else NULL,
        estimator = if (identical(fit$estimator_source, "researcher")) fit$estimator else NULL,
        missing = strategy,
        std.lv = fit$std.lv,
        control = fit$control,
        modification_indices = FALSE,
        guidance = guidance
      ),
      error = function(e) nomo_missing_failure(e)
    )
  }

  nomo_missing_run(
    x = fit,
    lavaan_fit = fit$fit,
    data = data,
    ordered = ordered,
    strategies = strategies,
    refit = refit,
    fit_of = function(obj) obj$fit,
    estimates_of = nomo_missing_cfa_estimates,
    fit_evidence_of = function(obj) obj$fit_evidence,
    reliability_of = if (reliability) {
      function(obj) nomo_missing_reliability(obj, guidance)
    },
    kind = "nomo_cfa",
    call = match.call(),
    impute = function() nomo_missing_mi_run(data, imputation)
  )
}


#' @rdname nomo_missing
#' @export
nomo_missing.nomo_network <- function(fit, data, strategies = NULL, ...) {
  asked <- c(
    if (nomo_missing_asks_mi(strategies)) "\"mi\" in `strategies`",
    sprintf("`%s`", intersect(c("imputations", "auxiliary", "seed"), names(list(...))))
  )
  if (length(asked)) {
    stop(
      sprintf(
        paste(
          "Multiple imputation is available for `nomo_cfa` objects, not for a",
          "`nomo_network`. Compare the measurement model, or leave out %s."
        ),
        nomo_present_or(asked, "and")
      ),
      call. = FALSE
    )
  }
  if (inherits(data, "nomo_split")) data <- data$calibration
  data <- nomo_missing_check_data(data, fit$data_n)
  ordered <- length(fit$ordered) > 0L

  refit <- function(strategy) {
    tryCatch(
      nomo_network_fit_once(
        model_fitted = fit$model_fitted,
        model_relations = fit$model_relations,
        hypotheses = fit$hypotheses,
        data = data,
        ordered = fit$ordered,
        estimator_requested = if (is.na(fit$estimator)) NULL else fit$estimator,
        estimator_source = fit$estimator_source,
        missing = strategy,
        std.lv = fit$std.lv,
        control = fit$control,
        guidance = fit$guidance,
        equivalence_alpha = fit$equivalence_alpha,
        sample_role = fit$sample_role
      ),
      error = function(e) nomo_missing_failure(e)
    )
  }

  nomo_missing_run(
    x = fit,
    lavaan_fit = fit$fit,
    data = data,
    ordered = ordered,
    strategies = strategies,
    refit = refit,
    fit_of = function(obj) obj$fit,
    estimates_of = nomo_missing_network_estimates,
    fit_evidence_of = function(obj) nomo_missing_network_fit(obj$fit_evidence),
    reliability_of = NULL,
    kind = "nomo_network",
    call = match.call()
  )
}


# Engine -----------------------------------------------------------------------

nomo_missing_run <- function(x, lavaan_fit, data, ordered, strategies, refit,
                             fit_of, estimates_of, fit_evidence_of,
                             reliability_of, kind, call, impute = NULL) {
  variables <- tryCatch(
    as.character(lavaan::lavNames(lavaan_fit, type = "ov")),
    error = function(e) character()
  )
  absent <- setdiff(variables, names(data))
  if (length(absent)) {
    stop(
      sprintf(
        "`data` does not contain the modeled variable(s): %s.",
        paste(absent, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  fitted_as <- nomo_missing_normalize(
    tryCatch(
      as.character(lavaan::lavInspect(lavaan_fit, "options")$missing)[1L],
      error = function(e) NA_character_
    )
  )
  plan <- nomo_missing_plan(strategies, fitted_as, ordered)
  pattern <- nomo_missing_pattern(data, variables)

  # The original strategy is refitted first. It must reproduce the fitted model
  # exactly, which confirms that `data` is the data the model was fitted to.
  # The progress bar counts the refits: that one, and with values missing, one
  # for each other strategy. A refit can take minutes, so the bar is drawn
  # before the first one ends. Multiple imputation ("mi") runs after the
  # refits and draws its own bars.
  refitted <- setdiff(plan$strategies, "mi")
  bar <- nomo_progress_start(
    1L + (pattern$summary$n_incomplete > 0L) * sum(refitted != fitted_as),
    "Missing-data sensitivity: refits",
    show_now = TRUE
  )
  refit <- nomo_progress_counting(bar, refit)
  original <- refit(fitted_as)
  nomo_missing_verify(original, fit_of, lavaan_fit)

  any_missing <- pattern$summary$n_incomplete > 0L
  fits <- stats::setNames(vector("list", length(plan$strategies)), plan$strategies)
  # With no missing values every strategy analyzes the same cases, so only the
  # original is kept. `[<-` with list(NULL) keeps the slot; `[[<-` would drop it.
  for (s in refitted) {
    fits[s] <- list(if (identical(s, fitted_as)) {
      original
    } else if (any_missing) {
      refit(s)
    } else {
      NULL
    })
  }
  nomo_progress_done(bar)
  if (any_missing && "mi" %in% plan$strategies) fits[["mi"]] <- impute()
  # The tables read multiple imputation's pooled results as they are, and every
  # other strategy's from its refitted model.
  estimates_of <- nomo_missing_mi_reader(estimates_of, "estimates")
  fit_evidence_of <- nomo_missing_mi_evidence(fit_evidence_of, fits[["mi"]])

  strategy_table <- nomo_missing_strategy_table(
    plan, fits, fit_of, fitted_as, pattern, any_missing
  )
  usable <- strategy_table$strategy[strategy_table$available]

  # A reference that could not be fitted leaves nothing to compare against, so
  # the next preferred strategy that was fitted takes its place, and the log
  # says so.
  intended_reference <- plan$reference
  if (any_missing && !plan$reference %in% usable) {
    preferred <- c("ml", "ml.x", "mi", "pairwise", fitted_as)
    plan$reference <- preferred[preferred %in% usable][1L]
    strategy_table$role <- ifelse(
      strategy_table$strategy == plan$reference, "reference", "comparison"
    )
  }

  estimates <- nomo_missing_compare(
    dplyr::bind_rows(lapply(usable, function(s) {
      out <- estimates_of(fits[[s]])
      if (nrow(out)) out$strategy <- s
      out
    })),
    reference = plan$reference,
    strategies = plan$strategies
  )

  fit_table <- nomo_missing_fit_table(usable, fits, fit_evidence_of)

  reliability <- if (is.null(reliability_of)) {
    NULL
  } else {
    reliability_of <- nomo_missing_mi_reader(reliability_of, "reliability")
    nomo_missing_compare_reliability(
      dplyr::bind_rows(lapply(usable, function(s) {
        out <- reliability_of(fits[[s]])
        if (nrow(out)) out$strategy <- s
        out
      })),
      reference = plan$reference,
      strategies = plan$strategies
    )
  }

  decision_log <- nomo_missing_log(
    pattern = pattern,
    strategies = strategy_table,
    estimates = estimates,
    reference = plan$reference,
    ordered = ordered,
    kind = kind,
    fits = fits
  )
  if (!identical(intended_reference, plan$reference)) {
    decision_log <- nomo_missing_reference_log(
      decision_log, intended_reference, plan$reference, kind,
      engine = strategy_table$lavaan_missing[strategy_table$strategy == plan$reference]
    )
  }

  out <- list(
    call = call,
    object = kind,
    reference = plan$reference,
    fitted_as = fitted_as,
    ordered = ordered,
    pattern = pattern$summary,
    variables = pattern$variables,
    strategies = strategy_table,
    fit = fit_table,
    estimates = estimates,
    reliability = reliability,
    decision_log = decision_log,
    fits = fits
  )
  # These tables exist only when multiple imputation was carried out.
  if ("mi" %in% usable) {
    out <- c(out, fits[["mi"]][c("imputation", "imputation_variables")])
  }
  class(out) <- c("nomo_missing", "list")
  out
}


# Records that the intended reference could not be fitted and which strategy
# took its place. Whether a difference still estimates bias depends on what the
# replacement assumes, so the recommendation says which case this is.
nomo_missing_reference_log <- function(log, intended, actual, kind, engine = actual) {
  nomo_log_add(
    log, stage = "missing_data",
    object = if (identical(kind, "nomo_network")) "network" else "cfa",
    metric = "reference_substituted", severity = "info",
    observation = sprintf(
      "%s could not be fitted, so %s is the reference instead.",
      nomo_missing_label(intended), nomo_missing_inline(nomo_missing_engine_label(actual, engine))
    ),
    recommendation = if (identical(nomo_missing_requires(intended), "MAR") &&
                         identical(nomo_missing_requires(engine), "MCAR")) {
      sprintf(
        paste(
          "The reference now requires data missing completely at random, a",
          "stronger assumption than %s's, so a difference from it no longer",
          "estimates the bias of the other strategy."
        ),
        if (identical(intended, "mi")) "multiple imputation" else "FIML"
      )
    } else {
      "Differences are measured from this strategy instead."
    }
  )
}


nomo_missing_check_data <- function(data, expected_n) {
  if (!is.data.frame(data) || nrow(data) < 1L) {
    stop("`data` must be the non-empty data frame the model was fitted to.", call. = FALSE)
  }
  if (length(expected_n) == 1L && is.finite(expected_n) && nrow(data) != expected_n) {
    stop(
      sprintf(
        paste(
          "`data` has %d rows, but the model was fitted to %d. Supply the data",
          "the model was fitted to, including any cases listwise deletion removed."
        ),
        nrow(data), as.integer(expected_n)
      ),
      call. = FALSE
    )
  }
  data
}


nomo_missing_failure <- function(e) {
  message <- gsub("\\s+", " ", trimws(conditionMessage(e)))
  # A copy of lavaan.mi built with an earlier lavaan, whose fitMeasures() had
  # other arguments, stops with R's message about a method that no longer fits.
  if (grepl("in environment of the generic function", message, fixed = TRUE)) {
    message <- paste(
      "The installed lavaan.mi was built with another version of lavaan.",
      "Reinstall it with install.packages(\"lavaan.mi\", type = \"source\"),",
      "then restart R."
    )
  }
  structure(
    list(message = message),
    class = "nomo_missing_failure"
  )
}


nomo_missing_verify <- function(original, fit_of, lavaan_fit) {
  if (inherits(original, "nomo_missing_failure")) {
    stop(
      paste0(
        "Refitting the model with its original missing-data strategy failed, ",
        "so `data` could not be confirmed: ", original$message
      ),
      call. = FALSE
    )
  }
  a <- tryCatch(lavaan::coef(fit_of(original)), error = function(e) NULL)
  b <- tryCatch(lavaan::coef(lavaan_fit), error = function(e) NULL)
  same <- !is.null(a) && !is.null(b) && identical(names(a), names(b)) &&
    isTRUE(all.equal(unname(as.numeric(a)), unname(as.numeric(b)), tolerance = 1e-6))
  if (!same) {
    stop(
      paste(
        "Refitting the model to `data` with its original missing-data strategy",
        "does not reproduce the fitted model. Supply the data the model was",
        "fitted to."
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}


# lavaan treats "fiml" and "direct" as "ml", and a missing option as listwise.
nomo_missing_normalize <- function(missing) {
  if (!length(missing) || is.na(missing[[1L]]) || !nzchar(trimws(missing[[1L]]))) {
    return("listwise")
  }
  m <- tolower(trimws(missing[[1L]]))
  if (m %in% c("fiml", "direct")) m <- "ml"
  if (identical(m, "fiml.x")) m <- "ml.x"
  m
}


nomo_missing_plan <- function(strategies, fitted_as, ordered) {
  if (is.null(strategies)) {
    reference <- if (ordered) "pairwise" else "ml"
    requested <- c("listwise", reference)
  } else {
    if (!is.character(strategies) || !length(strategies) || anyNA(strategies) ||
        any(!nzchar(trimws(strategies)))) {
      stop("`strategies` must be NULL or a character vector of lavaan `missing` options.", call. = FALSE)
    }
    requested <- vapply(strategies, nomo_missing_normalize, character(1), USE.NAMES = FALSE)
    reference <- NULL
  }
  all <- unique(c(requested, fitted_as))
  if (is.null(reference)) {
    preferred <- c("ml", "ml.x", "mi", "pairwise")
    reference <- if (any(preferred %in% all)) preferred[preferred %in% all][1L] else fitted_as
  }
  list(strategies = all, reference = reference)
}


nomo_missing_label <- function(strategy) {
  labels <- c(
    listwise = "Listwise deletion",
    ml = "FIML",
    ml.x = "FIML (ml.x)",
    pairwise = "Pairwise deletion",
    two.stage = "Two-stage ML",
    robust.two.stage = "Robust two-stage ML",
    mi = "Multiple imputation"
  )
  out <- unname(labels[strategy])
  ifelse(is.na(out), paste0("lavaan missing = \"", strategy, "\""), out)
}


# The same label for use inside a sentence: "listwise deletion", but "FIML".
nomo_missing_label_inline <- function(strategy) {
  nomo_missing_inline(nomo_missing_label(strategy))
}

nomo_missing_inline <- function(label) {
  ifelse(grepl("^[A-Z][a-z]", label), paste0(tolower(substr(label, 1L, 1L)), substring(label, 2L)), label)
}


# A strategy is labeled by the method lavaan used, and by the one requested
# too when lavaan substituted another: "Two-stage ML (requested FIML)" (#145).
nomo_missing_engine_label <- function(strategy, engine) {
  substituted <- !is.na(engine) & engine != strategy
  out <- nomo_missing_label(strategy)
  out[substituted] <- paste0(
    nomo_missing_label(engine[substituted]), " (requested ",
    nomo_missing_label_inline(strategy[substituted]), ")"
  )
  out
}


# A strategy's label as its row of the strategies table gives it.
nomo_missing_table_label <- function(strategy, strategies) {
  strategies$label[match(strategy, strategies$strategy)]
}


# The mechanism each strategy requires, as Enders and Bandalos (2001) state it
# for deletion and FIML, and Jia (2024) for multiple imputation. Strategies
# neither studied are left unstated rather than guessed.
nomo_missing_requires <- function(strategy) {
  out <- rep(NA_character_, length(strategy))
  out[strategy %in% c("listwise", "pairwise")] <- "MCAR"
  out[strategy %in% c("ml", "ml.x", "mi")] <- "MAR"
  out
}


nomo_missing_pattern <- function(data, variables) {
  d <- data[, variables, drop = FALSE]
  observed <- !is.na(d)
  n <- nrow(d)
  n_observed <- rowSums(observed)
  complete <- n_observed == length(variables)

  coverage <- crossprod(observed * 1) / n
  low <- which(coverage == min(coverage), arr.ind = TRUE)[1L, ]
  low_pair <- if (low[[1L]] == low[[2L]]) {
    variables[low[[1L]]]
  } else {
    paste(variables[sort(low)], collapse = ", ")
  }

  summary <- tibble::tibble(
    n_cases = n,
    n_complete = sum(complete),
    n_incomplete = sum(!complete),
    pct_incomplete = mean(!complete),
    n_no_data = sum(n_observed == 0L),
    n_patterns = length(unique(apply(observed * 1L, 1L, paste, collapse = ""))),
    min_coverage = min(coverage),
    min_coverage_variables = low_pair
  )
  per_variable <- tibble::tibble(
    variable = variables,
    n_missing = as.integer(colSums(!observed)),
    pct_missing = colMeans(!observed)
  )
  list(summary = summary, variables = per_variable)
}


nomo_missing_strategy_table <- function(plan, fits, fit_of, fitted_as, pattern,
                                        any_missing) {
  rows <- lapply(plan$strategies, function(s) {
    obj <- fits[[s]]
    if (inherits(obj, "nomo_missing_mi")) {
      return(nomo_missing_mi_row(obj, plan, pattern$summary$n_cases))
    }
    failed <- inherits(obj, "nomo_missing_failure")
    skipped <- is.null(obj)
    fit <- if (failed || skipped) NULL else fit_of(obj)

    engine <- if (is.null(fit)) {
      NA_character_
    } else {
      nomo_missing_normalize(tryCatch(
        as.character(lavaan::lavInspect(fit, "options")$missing)[1L],
        error = function(e) NA_character_
      ))
    }
    n_used <- if (is.null(fit)) {
      NA_real_
    } else {
      suppressWarnings(sum(as.numeric(unlist(tryCatch(
        lavaan::lavInspect(fit, "nobs"), error = function(e) NA_real_
      ))), na.rm = TRUE))
    }
    converged <- if (is.null(fit)) NA else isTRUE(tryCatch(
      lavaan::lavInspect(fit, "converged"), error = function(e) FALSE
    ))
    admissible <- if (is.null(fit)) NA else isTRUE(tryCatch(
      suppressWarnings(lavaan::lavInspect(fit, "post.check")),
      error = function(e) FALSE
    ))

    note <- if (failed) {
      obj$message
    } else if (skipped) {
      "Not fitted: no modeled variable has missing values."
    } else if (!identical(engine, s)) {
      sprintf("lavaan used missing = \"%s\" when \"%s\" was requested.", engine, s)
    } else {
      ""
    }

    tibble::tibble(
      strategy = s,
      label = nomo_missing_engine_label(s, engine),
      lavaan_missing = engine,
      requires = nomo_missing_requires(if (is.na(engine)) s else engine),
      role = if (identical(s, plan$reference)) "reference" else "comparison",
      as_fitted = identical(s, fitted_as),
      available = !failed && !skipped,
      converged = converged,
      admissible = admissible,
      n_used = n_used,
      n_discarded = if (is.finite(n_used)) pattern$summary$n_cases - n_used else NA_real_,
      note = note
    )
  })
  dplyr::bind_rows(rows)
}


nomo_missing_cfa_estimates <- function(obj) {
  loadings <- obj$standardized_loadings
  correlations <- obj$factor_correlations
  out <- list()
  if (is.data.frame(loadings) && nrow(loadings)) {
    out[[length(out) + 1L]] <- tibble::tibble(
      type = "loading",
      parameter = paste(loadings$factor, "=~", loadings$item),
      estimate = loadings$loading,
      se = loadings$se
    )
  }
  if (is.data.frame(correlations) && nrow(correlations)) {
    out[[length(out) + 1L]] <- tibble::tibble(
      type = "factor_correlation",
      parameter = paste(correlations$factor1, "~~", correlations$factor2),
      estimate = correlations$correlation,
      se = correlations$se
    )
  }
  dplyr::bind_rows(out)
}


# A network's fit evidence is one wide row (chisq, df, ..., srmr), unlike a
# nomo_cfa's long metric/value table. Reshaped here so the fit comparison reads
# both the same way.
nomo_missing_network_fit <- function(fe) {
  columns <- c(
    chi_square = "chisq", df = "df", p_value = "pvalue", CFI = "cfi",
    TLI = "tli", RMSEA = "rmsea", SRMR = "srmr"
  )
  tibble::tibble(
    metric = names(columns),
    value = vapply(columns, function(column) {
      if (column %in% names(fe)) as.numeric(fe[[column]][[1L]]) else NA_real_
    }, numeric(1), USE.NAMES = FALSE)
  )
}


# A network always carries its hypotheses' evidence, so there is always a row.
nomo_missing_network_estimates <- function(obj) {
  h <- obj$hypothesis_evidence
  tibble::tibble(
    type = "hypothesis",
    parameter = h$id,
    relation = h$relation,
    estimate = h$estimate,
    se = h$se,
    ci_lower = h$ci_lower,
    ci_upper = h$ci_upper,
    concordance = h$concordance
  )
}


nomo_missing_compare <- function(long, reference, strategies) {
  ref <- long[long$strategy == reference, c("type", "parameter", "estimate", "se"), drop = FALSE]
  names(ref) <- c("type", "parameter", "reference_estimate", "reference_se")
  if ("concordance" %in% names(long)) {
    ref$reference_concordance <- long$concordance[long$strategy == reference]
  }

  out <- dplyr::left_join(long, ref, by = c("type", "parameter"))
  is_ref <- out$strategy == reference
  out$role <- ifelse(is_ref, "reference", "comparison")
  out$difference <- ifelse(is_ref, NA_real_, out$estimate - out$reference_estimate)
  out$difference_in_se <- out$difference / out$reference_se
  out$beyond_half_se <- abs(out$difference_in_se) > nomo_missing_half_se
  if ("reference_concordance" %in% names(out)) {
    out$concordance_changed <- ifelse(
      is_ref, NA, out$concordance != out$reference_concordance
    )
  }

  # Parameters in model order, strategies in the order they were compared.
  out <- out[order(
    match(out$parameter, unique(long$parameter)),
    match(out$strategy, strategies)
  ), , drop = FALSE]
  front <- c("type", "parameter", "strategy", "role")
  tibble::as_tibble(out[, c(front, setdiff(names(out), front)), drop = FALSE])
}


nomo_missing_reliability <- function(obj, guidance) {
  rel <- tryCatch(nomo_reliability(obj, guidance = guidance), error = function(e) NULL)
  if (is.null(rel)) return(tibble::tibble())
  parts <- list(rel$omega, rel$alpha)
  parts <- parts[vapply(parts, function(p) is.data.frame(p) && nrow(p) > 0L, logical(1))]
  if (!length(parts)) return(tibble::tibble())
  out <- dplyr::bind_rows(parts)
  tibble::tibble(
    construct = out$construct,
    block = out$block,
    metric = out$metric,
    estimate = out$estimate
  )
}


nomo_missing_compare_reliability <- function(long, reference, strategies) {
  if (!nrow(long)) return(tibble::tibble())
  key <- c("construct", "block", "metric")
  ref <- long[long$strategy == reference, c(key, "estimate"), drop = FALSE]
  names(ref)[names(ref) == "estimate"] <- "reference_estimate"
  out <- dplyr::left_join(long, ref, by = key)
  is_ref <- out$strategy == reference
  out$role <- ifelse(is_ref, "reference", "comparison")
  out$difference <- ifelse(is_ref, NA_real_, out$estimate - out$reference_estimate)
  out <- out[order(
    match(paste(out$construct, out$block, out$metric), unique(paste(long$construct, long$block, long$metric))),
    match(out$strategy, strategies)
  ), , drop = FALSE]
  tibble::as_tibble(out[, c(key, "strategy", "role", "estimate", "reference_estimate", "difference")])
}


nomo_missing_fit_table <- function(usable, fits, fit_evidence_of) {
  keep <- c("chi_square", "df", "p_value", "CFI", "TLI", "RMSEA", "SRMR")
  rows <- lapply(usable, function(s) {
    ev <- fit_evidence_of(fits[[s]])
    values <- stats::setNames(rep(NA_real_, length(keep)), keep)
    if (is.data.frame(ev) && all(c("metric", "value") %in% names(ev))) {
      present <- intersect(keep, ev$metric)
      values[present] <- ev$value[match(present, ev$metric)]
    }
    tibble::as_tibble(c(list(strategy = s), as.list(values)))
  })
  dplyr::bind_rows(rows)
}


# Decision log -----------------------------------------------------------------

nomo_missing_log <- function(pattern, strategies, estimates, reference, ordered,
                             kind, fits = list()) {
  log <- nomo_log_new()
  s <- pattern$summary
  object <- if (identical(kind, "nomo_network")) "network" else "cfa"
  ref_label <- nomo_missing_inline(nomo_missing_table_label(reference, strategies))

  if (s$n_incomplete == 0L) {
    return(nomo_log_add(
      log, stage = "missing_data", object = object, metric = "no_missing",
      value = 0, severity = "info",
      observation = sprintf(
        "None of the %d cases is missing a modeled variable.", s$n_cases
      ),
      recommendation = paste(
        "Every strategy analyzes the same cases, so the choice of missing-data",
        "strategy cannot change these results and there is nothing to compare."
      )
    ))
  }

  log <- nomo_log_add(
    log, stage = "missing_data", object = object, metric = "missing_mechanism",
    value = s$pct_incomplete,
    reference = "Enders & Bandalos (2001); Schafer & Graham (2002)",
    severity = "info",
    observation = sprintf(
      "%d of %d cases (%s) are missing at least one modeled variable, in %s.",
      s$n_incomplete, s$n_cases, nomo_present_percent(s$pct_incomplete, base = s$n_cases),
      nomo_present_count(s$n_patterns, "pattern")
    ),
    recommendation = paste(c(
      "Which strategy is appropriate depends on why the data are missing.",
      "Listwise and pairwise deletion require data missing completely at",
      "random (MCAR); FIML requires data missing at random (MAR) (Enders &",
      "Bandalos, 2001).",
      if ("mi" %in% strategies$strategy) {
        "Multiple imputation, like FIML, suits data that are MAR (Jia, 2024)."
      },
      "Whether data are MAR cannot in general be tested from",
      "the data at hand (Schafer & Graham, 2002), so this comparison shows",
      "whether a result depends on the strategy, not which strategy is right."
    ), collapse = " ")
  )

  for (i in seq_len(nrow(strategies))) {
    row <- strategies[i, ]
    if (!row$available) {
      if (!startsWith(row$note, "Not fitted")) {
        log <- nomo_log_add(
          log, stage = "missing_data", object = object,
          metric = "strategy_unavailable", severity = "info",
          observation = sprintf("%s could not be fitted: %s", row$label, row$note),
          recommendation = "The comparison reports the strategies that could be fitted."
        )
      }
      next
    }
    if (identical(row$strategy, "mi")) {
      log <- nomo_missing_mi_log(log, fits[["mi"]], s$n_cases)
      next
    }
    if (!identical(row$lavaan_missing, row$strategy)) {
      log <- nomo_log_add(
        log, stage = "missing_data", object = object,
        metric = "strategy_substituted", severity = "info",
        observation = row$note,
        recommendation = paste(
          "Results under this strategy are what lavaan estimated, not what was",
          "requested; interpret them by the method lavaan used."
        )
      )
    }
    if (identical(row$strategy, "listwise") && isTRUE(row$n_discarded > 0)) {
      log <- nomo_log_add(
        log, stage = "missing_data", object = object,
        metric = "cases_discarded", value = row$n_discarded, severity = "info",
        observation = sprintf(
          "Listwise deletion analyzes %d of %d cases, discarding %d (%s).",
          as.integer(row$n_used), s$n_cases, as.integer(row$n_discarded),
          nomo_present_percent(row$n_discarded / s$n_cases, base = s$n_cases)
        ),
        recommendation = paste(
          "Under MCAR, discarding cases costs efficiency rather than accuracy;",
          "under MAR, the complete cases can be unrepresentative and the",
          "estimates biased (Enders & Bandalos, 2001; Schafer & Graham, 2002)."
        )
      )
    }
    if (isFALSE(row$converged) || isFALSE(row$admissible)) {
      log <- nomo_log_add(
        log, stage = "missing_data", object = object,
        metric = if (isFALSE(row$converged)) "nonconvergence" else "inadmissible_solution",
        severity = "review",
        observation = sprintf(
          "Under %s the model %s.", row$label,
          if (isFALSE(row$converged)) "did not converge" else
            "has an inadmissible solution (a negative variance or a covariance matrix that is not positive definite)"
        ),
        recommendation = paste(
          "Estimates under this strategy are not a sound basis for comparison.",
          "Enders and Bandalos (2001) found nonconvergence under listwise",
          "deletion to rise with the proportion of missing data, as the",
          "analyzed sample shrinks."
        )
      )
    }
  }

  if (any(strategies$available & strategies$lavaan_missing %in% c("ml", "ml.x"))) {
    log <- nomo_log_add(
      log, stage = "missing_data", object = object, metric = "fiml_normality",
      reference = "Enders & Bandalos (2001)", severity = "info",
      observation = "FIML was fitted.",
      recommendation = paste(
        "FIML assumes multivariate normality, as complete-data maximum",
        "likelihood does (Enders & Bandalos, 2001)."
      )
    )
  }

  log <- nomo_missing_difference_log(
    log, estimates, strategies, reference, ref_label, object, fits
  )

  if (identical(kind, "nomo_network") && "concordance_changed" %in% names(estimates)) {
    changed <- estimates[nomo_missing_true(estimates$concordance_changed), , drop = FALSE]
    for (i in seq_len(nrow(changed))) {
      row <- changed[i, ]
      log <- nomo_log_add(
        log, stage = "missing_data", object = object,
        metric = "concordance_changed", severity = "review",
        observation = sprintf(
          "%s (%s) is %s under %s and %s under %s.",
          row$parameter, row$relation,
          row$reference_concordance, ref_label,
          row$concordance, nomo_missing_inline(nomo_missing_table_label(row$strategy, strategies))
        ),
        recommendation = paste(
          "The theory evidence for this hypothesis depends on how missing data",
          "were handled. Report it under the strategy chosen in advance,",
          "together with this sensitivity."
        )
      )
    }
  }

  log
}


nomo_missing_true <- function(x) !is.na(x) & x


# The kind of nomo_present_stat() an estimate of each type takes, as the
# component's own tables show it (#145): standardized loadings keep their
# leading zero, and factor correlations drop it. A network hypothesis drops it
# when it is a standardized association, as the network's hypotheses table
# does, and otherwise keeps it, since a standardized regression coefficient
# can exceed 1. The hypotheses' scale and relation type are read from
# `hypotheses`, the refitted network's hypothesis evidence; without it, a
# hypothesis keeps the zero.
nomo_missing_estimate_kind <- function(type, parameter, hypotheses = NULL) {
  kind <- ifelse(type == "loading", "loading", ifelse(type == "factor_correlation", "r", "estimate"))
  he <- as.data.frame(hypotheses, stringsAsFactors = FALSE)
  hypothesis <- type %in% "hypothesis" & parameter %in% he$id &
    all(c("scale", "relation_type") %in% names(he))
  i <- match(parameter[hypothesis], he$id)
  kind[hypothesis] <- nomo_network_kind(he$scale[i], he$relation_type[i])
  kind
}


# The hypothesis evidence of a refitted network: kept by a summary itself, or
# found among the refits (`fits`) of a result; NULL for a CFA.
nomo_missing_hypotheses <- function(x) {
  fit <- Find(function(f) is.data.frame(f[["hypothesis_evidence"]]), c(list(x), x[["fits"]]))
  fit[["hypothesis_evidence"]]
}

# Estimates compared across strategies differ by fractions of a standard error
# and often agree to two decimals, so they are shown with three, in the log and
# in print() alike: one precision for the quantity in the output.
nomo_missing_estimate_digits <- 3L


nomo_missing_difference_log <- function(log, estimates, strategies, reference,
                                        ref_label, object, fits = list()) {
  comparisons <- setdiff(unique(estimates$strategy), reference)
  n_cases <- max(strategies$n_used, na.rm = TRUE)

  # What each strategy's estimates rest on is what lavaan estimated, which can
  # differ from what was requested (#145).
  engine_of <- function(strategy) {
    engine <- strategies$lavaan_missing[match(strategy, strategies$strategy)]
    ifelse(is.na(engine), strategy, engine)
  }
  ref_engine <- engine_of(reference)

  for (s in comparisons) {
    rows <- estimates[estimates$strategy == s & is.finite(estimates$difference_in_se), , drop = FALSE]
    if (!nrow(rows)) next
    label <- nomo_missing_table_label(s, strategies)
    inline <- nomo_missing_inline(label)
    ref_inline <- ref_label
    worst <- rows[which.max(abs(rows$difference_in_se)), ]
    flagged <- nomo_missing_true(rows$beyond_half_se)
    # Each estimate in its own kind: a loading keeps its leading zero, and a
    # correlation, a standardized association among them, does not.
    kind <- nomo_missing_estimate_kind(worst$type, worst$parameter,
                                       nomo_missing_hypotheses(list(fits = fits)))
    largest <- sprintf(
      "%s, %s against %s (%s SE)", worst$parameter,
      nomo_present_stat(worst$estimate, kind, digits = nomo_missing_estimate_digits,
                        reference = worst$reference_estimate),
      nomo_present_stat(worst$reference_estimate, kind, digits = nomo_missing_estimate_digits),
      nomo_present_stat(worst$difference_in_se, "stat", signed = TRUE)
    )

    # How many fewer cases this strategy analyzed than the fullest one. The
    # more cases a strategy discards, the larger the differences that sampling
    # variability alone produces, so the note says how many.
    n_here <- strategies$n_used[strategies$strategy == s]
    shared <- nomo_missing_mi_cases(
      c(engine_of(s), ref_engine),
      c(n_here, strategies$n_used[strategies$strategy == reference]), c(inline, ref_label)
    )
    sampling <- if (length(n_here) == 1L && is.finite(n_here) && n_here < n_cases) {
      sprintf(
        paste(
          "%s analyzes %d fewer cases than the fullest strategy (%s), and",
          "the more cases a strategy discards, the larger the differences that",
          "sampling variability alone produces."
        ),
        label, as.integer(n_cases - n_here),
        nomo_present_percent((n_cases - n_here) / n_cases, base = n_cases)
      )
    } else if (!is.null(shared)) {
      shared
    } else {
      "The strategies analyze different cases, so part of any difference is sampling variability."
    }

    if (any(flagged)) {
      imputed <- nomo_missing_mi_attribution(inline, engine_of(s), ref_engine, fits[["mi"]])
      attribution <- if (!is.null(imputed)) {
        imputed
      } else if (ref_engine %in% c("ml", "ml.x")) {
        paste(
          "If the data are MAR and the model is correct, FIML is consistent and",
          "this difference estimates the bias", inline, "introduces, together",
          "with sampling variability. Half a standard error is the size of bias",
          "Schafer and Graham (2002) treat as practically important; applied to",
          "a difference within one sample it is a reference for review, which",
          "sampling variability alone can exceed when data are MCAR."
        )
      } else if (identical(ref_engine, "pairwise") && identical(engine_of(s), "listwise")) {
        paste(
          "Listwise and pairwise deletion both require MCAR (Enders & Bandalos,",
          "2001), so this difference cannot be attributed to either; it shows",
          "that the result depends on the choice between them."
        )
      } else {
        "The difference shows that the result depends on the choice of strategy."
      }
      log <- nomo_log_add(
        log, stage = "missing_data", object = object,
        metric = "estimate_difference",
        value = abs(worst$difference_in_se),
        reference = nomo_missing_half_se_reference,
        severity = "review",
        observation = sprintf(
          "%d of %d %s under %s %s from the %s estimate by more than half its standard error. Largest: %s.",
          sum(flagged), nrow(rows), nomo_present_noun(nrow(rows), "estimate", "estimates"),
          inline, nomo_present_noun(sum(flagged), "differs", "differ"), ref_inline, largest
        ),
        recommendation = paste(
          attribution, sampling,
          "Report which strategy the results rest on and why."
        )
      )
    } else {
      log <- nomo_log_add(
        log, stage = "missing_data", object = object,
        metric = "estimates_agree",
        value = abs(worst$difference_in_se),
        reference = nomo_missing_half_se_reference,
        severity = "info",
        observation = sprintf(
          "No estimate under %s differs from the %s estimate by more than half its standard error. Largest: %s.",
          inline, ref_inline, largest
        ),
        recommendation = paste(
          "These results do not depend on the choice between the two",
          "strategies. That does not show either is unbiased: neither is",
          "guaranteed to be when data are missing not at random."
        )
      )
    }
  }
  log
}
