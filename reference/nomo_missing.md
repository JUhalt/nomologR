# Missing-data sensitivity: does a result depend on how missing data were handled?

`nomo_missing()` refits the same prespecified model under alternative
missing-data strategies. It reports whether the cases used, the
estimates, fit, reliability, or theory evidence change. It does not
choose a strategy and does not change the model.

## Usage

``` r
nomo_missing(fit, data, strategies = NULL, ...)

# S3 method for class 'nomo_cfa'
nomo_missing(
  fit,
  data,
  strategies = NULL,
  reliability = TRUE,
  imputations = NULL,
  auxiliary = NULL,
  seed = NULL,
  ...
)

# S3 method for class 'nomo_network'
nomo_missing(fit, data, strategies = NULL, ...)
```

## Arguments

- fit:

  A `nomo_cfa` or `nomo_network` object.

- data:

  The data the model was fitted to, including any cases listwise
  deletion removed. For a network fitted to a `nomo_split`, supply the
  same `nomo_split`; the comparison uses its calibration sample. `data`
  is checked by refitting the original strategy, which must reproduce
  the fitted model.

- strategies:

  Optional character vector of lavaan `missing` options to compare. The
  default compares listwise deletion with FIML for continuous
  indicators, and with pairwise deletion for ordered indicators.
  lavaan's aliases `"fiml"` and `"direct"` are treated as `"ml"`. For a
  `nomo_cfa`, `"mi"`, which is not a lavaan option, adds multiple
  imputation.

- ...:

  Unused.

- reliability:

  For a `nomo_cfa`, whether to compare reliability across strategies
  with
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md).
  Default `TRUE`. Reliability for ordered indicators is slow to compute,
  so `FALSE` is useful when only the estimates are of interest.

- imputations, auxiliary, seed:

  Settings of multiple imputation, used only when `strategies` names
  `"mi"`. `imputations` is the number of imputed data sets, at least 2;
  `NULL`, the default, sets it with the two-stage rule. `auxiliary`
  names columns of `data` that are not in the model and inform the
  imputations only; they must be numeric, logical, or factors. `seed` is
  one whole number that makes the imputations repeatable; `NULL` draws
  one from the session's random numbers. The seed used is recorded, and
  the session's random-number state is put back afterwards.

## Value

A `nomo_missing` object. The fields to read are:

- `reference` and `fitted_as`: the strategy the others are compared
  with, and the strategy the supplied model was fitted with, each named
  by its lavaan `missing` option, such as `"ml"` or `"listwise"`, or
  `"mi"` for multiple imputation.

- `pattern`: missingness in the modeled variables. `pct_incomplete` is a
  proportion, from 0 to 1.

- `variables`: missing values per variable. `pct_missing` is a
  proportion.

- `strategies`: one row per strategy.

- `fit`: fit indices by strategy.

- `estimates`: standardized loadings and factor correlations for a
  `nomo_cfa`, or hypothesis estimates for a `nomo_network`, compared
  with the reference.

- `reliability`: for a `nomo_cfa`, reliability by strategy, unless
  `reliability = FALSE`.

- `decision_log`.

- `imputation` and `imputation_variables`: only when multiple imputation
  was carried out. The first has one row, with the number of imputed
  data sets, how it was set, the pilot's fraction of missing
  information, the iterations of mice, how many imputed data sets were
  pooled and left out, the estimator, the pooling method, the seed, and
  the versions of mice and lavaan.mi. With ordered items it also has
  D2's denominator degrees of freedom (`pool_df2`) and the means of CFI,
  TLI, and RMSEA over the imputed data sets. The second has a row for
  each variable of the imputation model, with its role, its missing
  values, mice's method, and whether mice used it.

Other fields record the call, the class of the model compared
(`object`), whether its indicators are ordered (`ordered`), and the
refitted models (`fits`); `fits$mi` holds lavaan.mi's fit and mice's
imputed data sets. They may change between releases and are not part of
the stable interface (see
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)).

`pct_incomplete` in `pattern` and `pct_missing` in `variables` are
proportions between 0 and 1, not percentages. See **Conventions in
returned tables** in
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md).

## Details

**Which strategies.** For continuous indicators, listwise deletion is
compared with full-information maximum likelihood (FIML), and FIML is
the reference. lavaan does not offer FIML for ordered indicators
estimated with WLSMV. For those, listwise deletion is compared with
pairwise deletion, and pairwise deletion is the reference. The strategy
the model was fitted with is always included.

For a `nomo_cfa`, `"mi"` in `strategies` adds multiple imputation, as in
`strategies = c("listwise", "ml", "mi")`; see **Multiple imputation**
below. FIML is the reference when it was fitted too, and multiple
imputation is when it was not, because it asks less of the data than
deletion does.

Each strategy records what was requested and what lavaan actually used,
because the two can differ, and differently across lavaan versions. When
`missing = "ml"` is requested with ULS, lavaan 0.7 runs its two-stage
method instead, as it does with GLS, while lavaan 0.6-21 refuses; with
MLM it is refused. A refused strategy is reported as unavailable, with
lavaan's reason. If the reference itself cannot be fitted, another
strategy that was fitted becomes the reference, and the decision log
says so.

**What each strategy assumes.** Listwise and pairwise deletion require
data missing completely at random (MCAR). FIML requires data missing at
random (MAR). Enders and Bandalos (2001) found all three unbiased under
MCAR, with FIML the most efficient. Under MAR, FIML remained unbiased,
while listwise and pairwise deletion were biased. FIML also assumes
multivariate normality, as complete-data maximum likelihood does.
Multiple imputation, like FIML, suits data that are MAR (Jia, 2024), and
it also rests on the imputation model. With skewed items, MAR is not
always enough for its pooled test; see **Continuous indicators** below.

**What a comparison cannot show.** Whether data are MAR cannot in
general be tested from the data at hand (Schafer & Graham, 2002).
Agreement between strategies shows that a result does not depend on the
choice between them. It does not show that either strategy is unbiased;
neither is guaranteed to be when data are missing not at random.

**When a difference is flagged.** Each estimate is compared with the
reference strategy's estimate and expressed in units of the reference
standard error. Schafer and Graham (2002) treat a bias larger than about
half a standard error as practically important. Beyond that size it
noticeably degrades the coverage of confidence intervals. A difference
of that size is flagged for review, with three qualifications:

- The difference estimates listwise deletion's bias only if the data are
  MAR and the model is correct, since only then is FIML consistent. With
  ordered indicators, both strategies require MCAR, so a difference
  cannot be attributed to either one.

- The strategies analyze different cases, so part of any difference is
  sampling variability. FIML and multiple imputation analyze the same
  cases, unless an auxiliary variable keeps a case that has no item
  observed.

- Schafer and Graham's half a standard error judges a bias, measured
  over simulated samples. Here it is applied to a difference within one
  sample, so under MCAR, where listwise deletion is unbiased, sampling
  variability alone can exceed it, and does so more often the more cases
  are incomplete. A flag marks a difference to review, not a bias found.

A hypothesis whose concordance with its prediction differs between
strategies is also flagged for review.

**The flagging rule** is adapted from Schafer and Graham (2002, p. 157):
a bias beyond about half a standard error is practically important,
because it degrades interval coverage. Separating sampling variability
from bias would be new output, added alongside this rule rather than
replacing it.

**What lavaan estimated.** A strategy is labeled by the method lavaan
used. When lavaan substitutes one method for another, as it runs
two-stage ML when FIML is requested with ULS, the label names both, such
as "Two-stage ML (requested FIML)", and a difference from it is
attributed to no strategy.

[`print()`](https://rdrr.io/r/base/print.html) shows the missingness,
the strategies compared, the largest differences from the reference, and
each flag's observation;
[`summary()`](https://rdrr.io/r/base/summary.html) adds missing values
by variable, fit and reliability by strategy, every difference, and each
recorded decision with its recommendation. With more than one comparison
strategy, each strategy's differences and coefficients are a table of
their own. [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
draws each difference from the reference in reference standard errors.

**Not implemented.** Mean substitution is not offered. It understates
variances and distorts covariances. Schafer and Graham (2002) show that
even under MCAR it narrows confidence intervals below their nominal
coverage. Models for data missing not at random are outside this
function, and so are multilevel imputation, the imputation of scale
scores rather than items, and multiple imputation for a `nomo_network`.

**Progress.** A long run shows a progress bar counting the refits.
Multiple imputation has bars of its own, which count the imputations and
the fits. `options(nomologR.progress = FALSE)` turns bars off;
**Progress bars** in
[nomologR-package](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
says when a bar is shown.

## Multiple imputation

**Experimental.** This strategy is experimental. Its arguments and
output may change during 1.x, without a deprecation period, as it is
tried on more kinds of data. Any change will be described in NEWS; see
the package help page,
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md),
for the stability policy. The other strategies are covered by it.

Multiple imputation needs two suggested packages: mice (van Buuren &
Groothuis-Oudshoorn, 2011) imputes the values, and lavaan.mi (Jorgensen,
2026) fits the model to each imputed data set and pools the test. Attach
the second with
[`library(lavaan.mi)`](https://github.com/TDJorgensen/lavaan.mi) first,
as its author asks. Multiple imputation also needs lavaan 0.7-4 or
later, a newer version than nomologR itself asks for. Estimates and
standard errors are pooled by Rubin's (1987) rules. The `imputation`
table records the settings, and the decision log gives the reason for
each.

**The imputation model** holds the model's items and the columns named
in `auxiliary`, and no other column of `data`. Auxiliary variables do
not enter the fitted model. They make it more plausible that the data
are MAR (Collins et al., 2001, as Sriutaisuk et al., 2025, report).
Items that are not ordered are imputed with mice's `"norm"`,
normal-theory imputation. With predictive mean matching, mice's default,
Jia (2024) found that the pooled test often rejected a correct model too
rarely, depending on the estimator and on why values were missing. With
MLMV its error rate was near zero, which suggests little power to detect
misfit. Jia imputed from a joint normal model; `"norm"` is its
counterpart for one variable at a time and was not evaluated itself. It
can impute values outside an item's response range, and the model is
fitted to them as they are. Ordered items are imputed with `"polr"`, or
`"logreg"` when they have two categories. `"polr"` draws categories but
not the regression's own coefficients, which can understate the variance
between imputed data sets.

mice leaves out a variable that is constant or that correlates .999 or
more with another. The output names an auxiliary variable it left out.
When mice would not impute an item for that reason, as beside a fuller
copy of it in `auxiliary`, the strategy is reported as unavailable and
the two are named, because lavaan would delete the cases in which the
item is still missing.

**Iterations.** mice runs 50 iterations for each data set when the items
are continuous, as Grund et al. (2023) did for a factor model, and 20
when they are ordered, because categories take much longer to impute.
Jia (2024) ran mice with 20. mice's default of 5 is too few when the
items of a scale are missing for the same cases, as after dropout or a
skipped page. In nomologR's own checks, with simulated continuous data
that fitted the model, the mean correlation with that factor came out up
to 2.1 standard errors below FIML's after 5 iterations, 0.4 after 20,
and 0.2 after 50. It was lowest with strong loadings or a long scale.
With ordered items such a correlation can therefore still be somewhat
low.

**Continuous indicators.** A model fitted with ML is fitted to the
imputed data with ML. One fitted with MLR is fitted with MLM: the
imputed data sets are complete, so MLR's handling of missing values
brings nothing, and Jia (2024) found that with nonnormal items its test
rejected a correct model too often even with complete data. Jia et al.
(2026) recommend MLM or MLMV, and not MLR, after imputation. The test is
pooled with D4 (Chan & Meng, 2022), which Grund et al. (2023) found at
least as reliable as D3. A robust statistic is computed from the pooled
one with the average scaling.

Jia et al. (2026) evaluated this with nonnormal continuous items and one
three-factor model. D4 and D3 performed alike, and their tests kept
closer to the nominal error rate than D2's, with somewhat less power in
smaller samples. Two of their results call for caution:

- When the values most likely to be missing were those in the long tail
  of a skewed item, the test rejected a correct model too often, and
  more often in larger samples, although the data were MAR.

- For a misspecified model, RMSEA was too low on average, so it can make
  fit look better than it is. This was worst with few cases and many
  missing values. CFI was closer to its population value in most
  conditions.

Both held whichever method pooled the test. In their example RMSEA was
lower after imputation than with robust FIML, so a lower RMSEA under
multiple imputation is not by itself a sign of better fit.

**Ordered indicators.** The model keeps its own estimator, and the test
is pooled with D2, the only one of these methods that does not need
maximum likelihood. It is pooled from the scaled statistics, as Liu and
Sriutaisuk (2020) did with ordinal items; they tentatively prefer those
of WLSMV and ULSMV to those of WLSM and ULSM. lavaan.mi's manual
otherwise recommends pooling the unscaled ones. Sriutaisuk et al. (2025)
report the same conclusions about D2 for both versions. Its p value is
from an F distribution, whose denominator degrees of freedom the
decision log gives.

D2 can be too liberal or too conservative. What mattered most in Liu and
Sriutaisuk's (2020) simulations, which had 10% to 30% missing values,
was how many of the model's items were incomplete and how much was
missing:

- When every item had missing values, D2 often rejected a correct model
  too often, mostly with 20% or more missing, and most severely with two
  categories.

- When the model also held complete items that correlate with the
  incomplete ones, the error rate was mostly near the nominal one or
  below it, with exceptions at 20% to 30% missing.

They conclude that D2 may be reasonable when the fitted model also holds
variables with little or no missing data that correlate with the
incomplete items. Variables named in `auxiliary` do not serve that
purpose, because they are not in the fitted model. D2 also has little
power when much is missing: Sriutaisuk et al. (2025) found it
conservative, with low power at 40% missing data.

CFI, TLI, and RMSEA are computed from the same pooled statistic, so they
too may make fit look better or worse than it is. RMSEA in particular
can look too good: D2 lowers the statistic when much information is
missing, while RMSEA still counts every case. The indices can also look
too bad: when every item was incomplete and much was missing, D2 was too
high on average for a correct model (Liu & Sriutaisuk, 2020, who did not
study the indices themselves). The output therefore also gives the mean
of each index over the imputed data sets. Shi, Lee, et al. (2020, as Shi
et al., 2024, report) found such means of CFI and TLI generally close to
the complete-data values with ordinal items, and the mean RMSEA
generally too high. lavaan does not compute robust CFI and TLI from
pooled statistics with ordered items, so the fit table gives the scaled
versions, for every strategy compared.
[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
reports the robust versions.

**Number of imputations.** By default a pilot of 20 imputed data sets
estimates the largest fraction of missing information among the free
parameters. von Hippel's (2020) rule then sets the number, \\1 +
\frac{1}{2}(\gamma / CV)^2\\, where \\\gamma\\ is the upper limit of the
fraction's 95% interval and CV, the coefficient of variation allowed in
a standard error over repeated imputations, is .05. The number is never
below 20, the least Grund et al. (2023) recommend. The pilot's imputed
data sets are kept and the others are added to them, and the model is
fitted to all of them. With much missing data this takes minutes.
Ordered items are the slowest to impute.

**Imputed data sets without a usable solution**, where the model did not
converge or had no standard errors, are left out and counted. Others are
not imputed in their place, because that would select the imputed data
sets the model fits easily. With fewer than 2 usable ones the strategy
is reported as unavailable. With fewer than 80% usable, a convention of
nomologR, the pooled results are shown, marked as not converged, and
flagged for review.

**What differs from lavaan.mi's own summary.** Each standard error adds
the parameter's own variance between imputed data sets, as Rubin's rule
does for a single parameter; lavaan.mi by default applies one average
increase to all parameters. SRMR is the mean over the imputed data sets.
So is each reliability coefficient, which has no interval. With ordered
items the p value is from D2's F distribution. lavaan.mi's fit measures
use the chi-square distribution, which makes it too small with few
imputations or much missing information. Pooled with D4, the p value is
from the chi-square distribution, as in lavaan.mi's fit measures.

**When multiple imputation and FIML disagree**, the output names what
may be the cause. FIML does not use auxiliary variables, so when they
predict the missing values the difference may show what FIML lacked.
Without them, the cause may be misfit of the model rather than the
missing data: FIML handles missing values through the fitted model, and
the imputations come from a model without its factor structure. With few
imputations, random variation between them adds to the difference.

## References

Chan, K. W., & Meng, X.-L. (2022). Multiple improvements of multiple
imputation likelihood ratio tests. *Statistica Sinica, 32*, 1489-1514.
[doi:10.5705/ss.202019.0314](https://doi.org/10.5705/ss.202019.0314)

Collins, L. M., Schafer, J. L., & Kam, C.-M. (2001). A comparison of
inclusive and restrictive strategies in modern missing data procedures.
*Psychological Methods, 6*(4), 330-351.
[doi:10.1037/1082-989X.6.4.330](https://doi.org/10.1037/1082-989X.6.4.330)

Enders, C. K., & Bandalos, D. L. (2001). The relative performance of
full information maximum likelihood estimation for missing data in
structural equation models. *Structural Equation Modeling, 8*(3),
430-457.
[doi:10.1207/S15328007SEM0803_5](https://doi.org/10.1207/S15328007SEM0803_5)

Grund, S., Lüdtke, O., & Robitzsch, A. (2023). Pooling methods for
likelihood ratio tests in multiply imputed data sets. *Psychological
Methods, 28*(5), 1207-1221.
[doi:10.1037/met0000556](https://doi.org/10.1037/met0000556)

Jia, F. (2024). Pooling test statistics across multiply imputed datasets
for nonnormal items. *Behavior Research Methods, 56*(3), 1229-1243.
[doi:10.3758/s13428-023-02088-3](https://doi.org/10.3758/s13428-023-02088-3)

Jia, F., Jorgensen, T. D., & Wu, W. (2026). Obtaining robust practical
fit indices with multiply imputed nonnormal data in structural equation
modeling. *Behavior Research Methods, 58*(5), Article 113.
[doi:10.3758/s13428-026-02974-6](https://doi.org/10.3758/s13428-026-02974-6)

Jorgensen, T. D. (2026). *lavaan.mi: Fit structural equation models to
multiply imputed data* (Version 0.1-1) \[Computer software\].
[doi:10.32614/CRAN.package.lavaan.mi](https://doi.org/10.32614/CRAN.package.lavaan.mi)

Liu, Y., & Sriutaisuk, S. (2020). Evaluation of model fit in structural
equation models with ordinal missing data: An examination of the D2
method. *Structural Equation Modeling, 27*(4), 561-583.
[doi:10.1080/10705511.2019.1662307](https://doi.org/10.1080/10705511.2019.1662307)

Rubin, D. B. (1987). *Multiple imputation for nonresponse in surveys*.
Wiley.
[doi:10.1002/9780470316696](https://doi.org/10.1002/9780470316696)

Schafer, J. L., & Graham, J. W. (2002). Missing data: Our view of the
state of the art. *Psychological Methods, 7*(2), 147-177.
[doi:10.1037/1082-989X.7.2.147](https://doi.org/10.1037/1082-989X.7.2.147)

Shi, D., Zhang, B., Liu, R., & Jiang, Z. (2024). Evaluating close fit in
ordinal factor analysis models with multiply imputed data. *Educational
and Psychological Measurement, 84*(1), 171-189.
[doi:10.1177/00131644231158854](https://doi.org/10.1177/00131644231158854)

Sriutaisuk, S., Liu, Y., Chung, S., Kim, H., & Gu, F. (2025). Evaluating
imputation-based fit statistics in structural equation modeling with
ordinal data: The MI2S approach. *Educational and Psychological
Measurement, 85*(1), 82-113.
[doi:10.1177/00131644241261271](https://doi.org/10.1177/00131644241261271)

van Buuren, S., & Groothuis-Oudshoorn, K. (2011). mice: Multivariate
imputation by chained equations in R. *Journal of Statistical Software,
45*(3), 1-67.
[doi:10.18637/jss.v045.i03](https://doi.org/10.18637/jss.v045.i03)

von Hippel, P. T. (2020). How many imputations do you need? A two-stage
calculation using a quadratic rule. *Sociological Methods & Research,
49*(3), 699-718.
[doi:10.1177/0049124117747303](https://doi.org/10.1177/0049124117747303)

## See also

[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
[`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
and
[`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
for describing missingness before a model is fitted.

Other confirmatory measurement model:
[`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md),
[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
[`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md),
[`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md),
[`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md),
[`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md),
[`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md),
[`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md),
[`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md),
[`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)

## Examples

``` r
model <- "A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3 + b4 + b5"
fit <- nomo_cfa(model, data = nomo_demo_continuous)

sensitivity <- nomo_missing(fit, data = nomo_demo_continuous, reliability = FALSE)
sensitivity
#> <nomo_missing> Missing-data sensitivity
#> Model: CFA | Reference: FIML | Fitted with: Listwise deletion
#> Cases: 27 of 500 incomplete (5.4%) | Patterns: 3
#> Lowest covariance coverage: .95 (a2, b3)
#> 
#> Strategies
#>   Strategy           lavaan    Needs  Role          N  Converged  Admissible
#>   Listwise deletion  listwise  MCAR   comparison  473  yes        yes
#>   FIML               ml        MAR    reference   500  yes        yes
#> 
#> Largest differences from the reference (standardized estimates)
#>   Parameter  Strategy           Estimate  Reference  Difference (SE)
#>   A ~~ B     Listwise deletion      .499       .480            +0.45
#>   B =~ b5    Listwise deletion     0.337      0.353            -0.37
#>   A =~ a5    Listwise deletion     0.598      0.590            +0.23
#>   A =~ a3    Listwise deletion     0.669      0.675            -0.21
#>   B =~ b3    Listwise deletion     0.757      0.762            -0.17
#> 
#> What these terms mean
#>   CFA -- Confirmatory factor analysis.
#>   FIML -- Full-information maximum likelihood.
#>   Needs -- What the strategy requires of the missing data: MCAR, missing
#>       completely at random, or MAR, missing at random; -- where no requirement
#>       is stated for the method lavaan used.
#>   N -- Cases the strategy analyzed.
#>   Covariance coverage -- Proportion of cases with both variables of a pair
#>       observed; the lowest pair is shown.
#>   Difference (SE) -- The estimate minus the reference strategy's estimate, in
#>       the reference standard error (SE); beyond half of one is flagged for
#>       review.
#> 
#> Whether data are missing at random cannot be tested from these data, and
#> agreement between strategies does not show that either is unbiased.
#> 
#> See summary(x) for every difference and each recommendation and
#> nomo_table(x, "decision_log") for every recorded decision.
nomo_table(sensitivity, "strategies")
#> # A tibble: 2 × 12
#>   strategy label     lavaan_missing requires role  as_fitted available converged
#>   <chr>    <chr>     <chr>          <chr>    <chr> <lgl>     <lgl>     <lgl>    
#> 1 listwise Listwise… listwise       MCAR     comp… TRUE      TRUE      TRUE     
#> 2 ml       FIML      ml             MAR      refe… FALSE     TRUE      TRUE     
#> # ℹ 4 more variables: admissible <lgl>, n_used <dbl>, n_discarded <dbl>,
#> #   note <chr>

# \donttest{
# Multiple imputation beside FIML. Leave `imputations` out to have the
# two-stage rule set the number.
if (requireNamespace("mice", quietly = TRUE) &&
    requireNamespace("lavaan.mi", quietly = TRUE) &&
    utils::packageVersion("lavaan") >= "0.7-4") {
  library(lavaan.mi)
  imputed <- nomo_missing(fit, data = nomo_demo_continuous,
                          strategies = c("ml", "mi"), reliability = FALSE,
                          imputations = 5, seed = 2026)
  print(imputed)
  nomo_table(imputed, "imputation")
}
#> Loading required package: lavaan
#> This is lavaan 0.7-4
#> lavaan is FREE software! Please report any bugs.
#>  
#> ###################################################################
#> This is lavaan.mi 0.1-1
#> See the README file on github.com/TDJorgensen/lavaan.mi
#> for a table comparing it with deprecated semTools features.
#> ###################################################################
#> <nomo_missing> Missing-data sensitivity
#> Model: CFA | Reference: FIML | Fitted with: Listwise deletion
#> Cases: 27 of 500 incomplete (5.4%) | Patterns: 3
#> Lowest covariance coverage: .95 (a2, b3)
#> 
#> Strategies
#>   Strategy            lavaan   Needs Role       Available Converged Admissible
#>   FIML                ml       MAR   reference  yes       yes       yes
#>   Multiple imputation --       MAR   comparison no        --        --
#>   Listwise deletion   listwise MCAR  comparison yes       yes       yes
#>   Not shown for width: N. See nomo_table(x, "strategies") for every column.
#>   - Multiple imputation: The installed lavaan.mi was built with another
#>     version of lavaan. Reinstall it with install.packages("lavaan.mi",
#>     type = "source"), then restart R.
#> 
#> Largest differences from the reference (standardized estimates)
#>   Parameter  Strategy           Estimate  Reference  Difference (SE)
#>   A ~~ B     Listwise deletion      .499       .480            +0.45
#>   B =~ b5    Listwise deletion     0.337      0.353            -0.37
#>   A =~ a5    Listwise deletion     0.598      0.590            +0.23
#>   A =~ a3    Listwise deletion     0.669      0.675            -0.21
#>   B =~ b3    Listwise deletion     0.757      0.762            -0.17
#> 
#> What these terms mean
#>   CFA -- Confirmatory factor analysis.
#>   FIML -- Full-information maximum likelihood.
#>   Needs -- What the strategy requires of the missing data: MCAR, missing
#>       completely at random, or MAR, missing at random; -- where no requirement
#>       is stated for the method lavaan used.
#>   N -- Cases the strategy analyzed.
#>   Covariance coverage -- Proportion of cases with both variables of a pair
#>       observed; the lowest pair is shown.
#>   Difference (SE) -- The estimate minus the reference strategy's estimate, in
#>       the reference standard error (SE); beyond half of one is flagged for
#>       review.
#> 
#> Whether data are missing at random cannot be tested from these data, and
#> agreement between strategies does not show that either is unbiased.
#> 
#> See summary(x) for every difference and each recommendation and
#> nomo_table(x, "decision_log") for every recorded decision.
#> Error: No multiple imputation was carried out. Ask for it with "mi" in `strategies`; with no missing values, or when it failed, there is no table.
# }
```
