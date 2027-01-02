# nomologR

[![R-CMD-check](https://github.com/JUhalt/nomologR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/JUhalt/nomologR/actions/workflows/R-CMD-check.yaml)
[![test-coverage](https://github.com/JUhalt/nomologR/actions/workflows/test-coverage.yaml/badge.svg)](https://github.com/JUhalt/nomologR/actions/workflows/test-coverage.yaml)

**Current stable release: `1.1.0`.**

`nomologR` is a guided, evidence-based workflow for **empirical scale
development and construct validation**. It coordinates established R
engines while adding transparent diagnostics, literature-linked
explanations, decision logging, and theory-aware guidance.

> **Core rule:** Flag, explain, and document. Never silently delete.

[Documentation](https://juhalt.github.io/nomologR/) ·
[Roadmap](https://github.com/JUhalt/nomologR/blob/master/ROADMAP.md) ·
[Release notes](https://juhalt.github.io/nomologR/news/index.html) ·
[Open issues](https://github.com/JUhalt/nomologR/issues)

## Installation

From version 1.0.1, `nomologR` requires R 4.5.0 or later. On an older R,
install 1.0.0 from GitHub with `pak::pak("JUhalt/nomologR@v1.0.0")`.

Install the stable release from the JUhalt R-universe:

``` r

install.packages(
  "nomologR",
  repos = c(
    "https://juhalt.r-universe.dev",
    "https://cloud.r-project.org"
  )
)
```

To install the current GitHub version:

``` r

# install.packages("pak")
pak::pak("JUhalt/nomologR")
```

`nomologR` is distributed through R-universe, which builds each GitHub
release, usually within a few hours. It is not on CRAN yet: CRAN
returned `v0.3.0` with two requests, both since met
([\#39](https://github.com/JUhalt/nomologR/issues/39)), and `1.0.1` was
submitted on 2026-12-21. Until CRAN accepts it, install from R-universe
or GitHub.

The R-universe build is the current stable release, `1.1.0`. This README
and the [website](https://juhalt.github.io/nomologR/) describe the
GitHub version. A change made after a release reaches GitHub first, and
`NEWS.md` lists it under the version that will contain it.

## Who it is for

`nomologR` is written for **graduate students** (master’s and doctoral)
learning scale development and construct validation, for the **faculty
and advisors** who teach them, and for **researchers** who need a
defensible, reproducible measurement workflow. Methods are documented
from historical to contemporary practice, with literature references in
every analysis function’s help page.

## Learning resources

- [Get
  started](https://juhalt.github.io/nomologR/articles/nomologR.html) —
  the workflow at a glance and a suggested learning path.
- [Research
  basis](https://juhalt.github.io/nomologR/articles/research-basis.html)
  — where each method came from, what current literature recommends, and
  what `nomologR` implements.
- The learning path, articles that run on simulated teaching data with
  known answers:
  1.  [From item audit to exploratory
      structure](https://juhalt.github.io/nomologR/articles/exploratory-workflow.html)
  2.  [From CFA to a defensible measurement
      model](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.html)
  3.  [Total and subscale scores: bifactor and higher-order
      models](https://juhalt.github.io/nomologR/articles/hierarchical-models.html)
  4.  [Scoring a measurement model with
      nomo_scores()](https://juhalt.github.io/nomologR/articles/scoring.html)
  5.  [Measurement
      invariance](https://juhalt.github.io/nomologR/articles/measurement-invariance.html)
  6.  [Theory-specified nomological
      networks](https://juhalt.github.io/nomologR/articles/nomological-network.html)
  7.  [Guided workflow with
      nomo_run()](https://juhalt.github.io/nomologR/articles/guided-workflow.html)
  8.  [From content review to empirical
      screening](https://juhalt.github.io/nomologR/articles/content-review.html)
  9.  [Archiving a nomologR workflow with
      nomo_report()](https://juhalt.github.io/nomologR/articles/reproducible-report.html)
  10. [Teaching with
      nomologR](https://juhalt.github.io/nomologR/articles/teaching.html),
      exercises for a course whose answers come from the teaching data.

The teaching datasets are:

- `nomo_demo_continuous`: two correlated factors, with a cross-loading
  item, a weak item, and missing data;
- `nomo_demo_ordinal`: the same structure as five-category ordered
  items;
- `nomo_demo_network`: three constructs, an observed outcome, and two
  groups with a known source of non-invariance;
- `nomo_demo_walkthrough`: twelve items reviewed by an expert panel in
  `contentvalidR`, built so that content review and the empirical screen
  disagree;
- `nomo_demo_longitudinal`: four items answered by the same people on
  three occasions, with a rising latent mean and one item whose
  intercept drifts after the first occasion.

``` r

library(nomologR)

scr <- nomo_screen(nomo_demo_continuous)
fac <- nomo_factors(nomo_demo_continuous, seed = 2026)
efa <- nomo_efa(nomo_demo_continuous, factors = fac)
efa$item_summary
```

## Where nomologR fits

For new measures,
[`contentvalidR`](https://github.com/JUhalt/contentvalidR) is the
natural upstream companion: it addresses conceptual/content
representation and substantive validity. `nomologR` begins when
item-level empirical data are available and follows the measure through
dimensionality, measurement modeling, reliability, construct-validity
evidence, invariance, and theory-specified nomological networks.

The two meet at a handoff. `contentvalidR`’s `content_handoff()` records
which items content review carried forward, why each held-back item was
held back, and under which rule. `nomo_screen(data, items = handoff)`
and `nomo_run(data, scales = handoff)` take it directly, so the reasons
travel with the items:

``` r

# The handoff from contentvalidR's walkthrough, which nomologR ships, and the
# walkthrough's responses
handoff <- readRDS(
  system.file("extdata", "content-handoff-walkthrough.rds", package = "nomologR")
)
run <- nomo_run(nomo_demo_walkthrough, scales = handoff)
```

Only carried items are analyzed. Held-back items are reported in
`contentvalidR`’s own words, and a report from the run opens with the
content review. Neither package depends on the other.

The two packages share a walkthrough on the same simulated item set. The
content-review half is `contentvalidR`’s [One item set, both
stages](https://juhalt.github.io/contentvalidR/articles/one-item-set-both-stages.html).
The empirical half is this package’s [From content review to empirical
screening](https://juhalt.github.io/nomologR/articles/content-review.html),
which shows items that pass one stage and fail the other.

## What the package does

### 1. `nomo_screen()` — data and item audit

[`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
audits candidate items **without modifying the supplied data**.
Screening includes item/case missingness, response distributions,
category use, zero/near-zero variance, concentration, corrected
item-rest and inter-item relationships, reverse-key/coding review
signals, optional continuous-like shape summaries, integrated review
tables, and five diagnostic plot views.

``` r

items <- data.frame(
  item1 = c(1, 2, 3, 4, 5, 5),
  item2 = c(1, 2, 3, 4, 4, 5),
  item3 = c(5, 4, 3, 2, 1, 1),
  item4 = c(1, 2, NA, 4, 5, 5)
)

scr <- nomo_screen(items)
summary(scr)
plot(scr)
```

The package flags reasons to inspect an item; it does not automatically
reverse-score, delete, collapse, or recode it.

### 2. `nomo_factors()` — factor-retention evidence

Factor retention asks a different question:

> **How many latent dimensions deserve investigation?**

The default `core` workflow triangulates four pieces of retention
evidence:

- common-factor parallel analysis (primary);
- Velicer original MAP / TR2;
- Velicer revised MAP / TR4;
- empirical Kaiser criterion (EKC).

Scree information, KMO/MSA, and Bartlett’s test are kept as supporting
evidence rather than factor-count decision rules.

``` r

set.seed(42)
f <- rnorm(300)

dat <- data.frame(
  i1 = 0.8 * f + rnorm(300, sd = 0.6),
  i2 = 0.8 * f + rnorm(300, sd = 0.6),
  i3 = 0.7 * f + rnorm(300, sd = 0.7),
  i4 = 0.7 * f + rnorm(300, sd = 0.7),
  i5 = 0.8 * f + rnorm(300, sd = 0.6)
)

fac <- nomo_factors(dat, seed = 2026)
fac
summary(fac)
```

#### Criterion bundles

Different jobs need different amounts of computation and triangulation:

``` r

nomo_factors(dat, criterion_set = "minimal")
nomo_factors(dat, criterion_set = "core")       # default
nomo_factors(dat, criterion_set = "extended")
nomo_factors(dat, criterion_set = "all")
```

- `minimal`: parallel analysis + original MAP (TR2)
- `core`: adds revised MAP (TR4) + EKC
- `extended`: adds NEST + Hull (CAF) when their assumptions are
  supported
- `all`: adds comparison data + legacy Kaiser-Guttman (\> 1)

The legacy Kaiser-Guttman result is displayed for historical context but
is **excluded from the synthesis**. If a requested method is
incompatible with the current indicator/correlation/missing-data setup,
it is marked `skipped` with a reason rather than being silently replaced
by another analysis.

#### Parallel-analysis sensitivity

Parallel analysis itself contains analytical choices. `nomologR`
computes three rules from the same null simulations:

``` r

fac$parallel$sensitivity

nomo_factors(dat, parallel_rule = "percentile")  # default
nomo_factors(dat, parallel_rule = "mean")
nomo_factors(dat, parallel_rule = "crawford")
```

The selected rule drives the primary PA suggestion; the other rules
remain visible as sensitivity evidence.

#### Retention plots

``` r

plot(fac)                            # observed vs selected PA null reference
plot(fac, type = "parallel_rules")   # PA decision-rule sensitivity
plot(fac, type = "scree")            # component + common-factor scree
plot(fac, type = "map")              # original TR2 + revised TR4 MAP curves
plot(fac, type = "evidence")         # criterion-by-criterion suggestions
plot(fac, type = "concordance")      # where recommended evidence clusters
plot(fac, type = "kmo")              # item-level MSA
```

The concordance view first groups closely related variants into
**criterion families** (for example, original and revised MAP belong to
one MAP family). This avoids making two variants of the same criterion
look like two independent votes. Internally split families remain
visible rather than being forced into a single count. A synthesis may
say:

> “Parallel analysis suggests 2 factors, and 4 of 5 available criterion
> families point to that same count. At the criterion-family level, MAP
> points to 1. Compare the plausible neighboring solutions in EFA.”

It should never say:

> “The scale has exactly 2 factors.”

#### Correlation choice is explicit

Under `correlation = "auto"`, continuous, binary, ordinal, and genuinely
mixed item sets are routed to Pearson, tetrachoric, polychoric, or mixed
correlations as appropriate. The selected method and modeling
assumptions are also exposed through the fields `fac$correlation_method`
and `fac$item_types`.

When EKC is used with a non-Pearson correlation matrix, `nomologR` keeps
the criterion available but surfaces an explicit qualification that its
reference series is approximate under that correlation model.

Numeric-discrete storage is deliberately **not** treated as proof of
ordinal measurement. For numeric Likert items, make the modeling choice
explicitly:

``` r

# nomo_demo_ordinal stores ordered factors; stored as integers, its items look
# like numeric Likert data.
likert <- as.data.frame(lapply(nomo_demo_ordinal, as.integer))
ordinal_types <- setNames(rep("ordinal", ncol(likert)), names(likert))

fac_ord <- nomo_factors(likert, types = ordinal_types, seed = 2026)
fac_ord$item_types
```

Parallel analysis then estimates one polychoric matrix for each of its
`n_iter` null data sets (100 by default), which can take many minutes
for a large item set;
[`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
says so in a message, and a smaller `n_iter` shortens it. In an
interactive console, this and the package’s other long analyses show a
progress bar with the time left; `options(nomologR.progress = FALSE)`
turns the bars off.

#### Researcher control with documented guardrails

`types` is an explicit researcher decision, not a request for `nomologR`
to guess. A valid override is applied **before** default-type rejection,
which means an otherwise ambiguous storage format can be used when the
researcher has encoded it intentionally. The override is recorded in the
decision log.

For example, an ordinary R factor is nominal by default. If its factor
levels already encode the intended response order, the researcher can
declare those items ordinal:

``` r

# dat_factor stands for your own data: items q1 to q4 stored as R factors.
response_levels <- c(
  "Strongly disagree",
  "Disagree",
  "Agree",
  "Strongly agree"
)

dat_factor$q1 <- factor(dat_factor$q1, levels = response_levels)
dat_factor$q2 <- factor(dat_factor$q2, levels = response_levels)

fac_factor <- nomo_factors(
  dat_factor,
  items = c("q1", "q2", "q3", "q4"),
  types = c(
    q1 = "ordinal", q2 = "ordinal",
    q3 = "ordinal", q4 = "ordinal"
  )
)

fac_factor$item_types
fac_factor$decision_log
```

The control is deliberately bounded by storage-safety checks:

- `types = "ordinal"` **does not reorder categories**. For factor-coded
  items, the existing factor-level order is used. Set that order
  intentionally first.
- Character/text columns are not silently converted to ordered scores.
  Recode them deliberately to numeric/factor/ordered storage before
  modeling.
- `types = "continuous"` requires numeric storage.
- `types = "binary"` requires exactly two observed response values.
- Constant or all-missing items fail first with a direct data-quality
  error; an override cannot manufacture variance that is not present.

This is the intended balance in `nomologR`: researchers retain control
over substantive modeling choices, while consequential assumptions
remain visible, documented, and protected from silent coercion.

### 3. `nomo_efa()` — exploratory structure without automatic purification

[`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
turns a researcher-controlled factor count into a transparent
common-factor exploratory model. The default uses MINRES with oblimin
rotation, keeps factor correlations visible, and reports evidence that
may deserve review without silently deleting indicators or refitting a
different model.

The cleanest handoff is directly from
[`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md):

``` r

set.seed(2026)

f1 <- rnorm(500)
f2 <- 0.35 * f1 + sqrt(1 - 0.35^2) * rnorm(500)

dat2 <- data.frame(
  A1 = .82 * f1 + rnorm(500, sd = .55),
  A2 = .78 * f1 + rnorm(500, sd = .60),
  A3 = .75 * f1 + rnorm(500, sd = .62),
  A4 = .80 * f1 + rnorm(500, sd = .58),
  B1 = .82 * f2 + rnorm(500, sd = .55),
  B2 = .78 * f2 + rnorm(500, sd = .60),
  B3 = .75 * f2 + rnorm(500, sd = .62),
  B4 = .80 * f2 + rnorm(500, sd = .58)
)

scr <- nomo_screen(dat2)
fac <- nomo_factors(dat2, criterion_set = "core", seed = 2026)
efa <- nomo_efa(dat2, factors = fac)

summary(efa)
efa$item_summary
```

Passing a `nomo_factors` object carries forward its item set,
modeling-type decisions, correlation model, missing-data strategy, and
explicit smoothing choice where applicable. Those decisions are recorded
as **inherited**, not misrepresented as new EFA-stage researcher
overrides.

#### What `nomo_efa()` returns

The public result keeps the exploratory evidence reproducible and
inspectable:

- neutral factor labels (`F1`, `F2`, …), while the underlying engine
  object remains available in `efa$fit`;
- pattern and structure matrices;
- communalities, uniquenesses, and loading complexity;
- primary/secondary loading diagnostics and loading gaps;
- factor correlations;
- reproduced and residual correlation matrices;
- ranked localized residual pairs and off-diagonal RMSR;
- KMO/Bartlett supporting adequacy evidence where available;
- a structured decision log.

Item-level numerical references are intentionally framed as review
prompts:

- primary loading around `.40`;
- secondary/cross-loading around `.30`;
- communality around `.40`.

Each item receives `KEEP`, `REVIEW`, or `STRONG REVIEW`, which
[`print()`](https://rdrr.io/r/base/print.html) and
[`summary()`](https://rdrr.io/r/base/summary.html) show as no flag,
review, and concern. `KEEP` means no configured numeric EFA flag fired;
it is **not** a declaration that theory, content coverage, wording,
redundancy, or later validity evidence has approved the item.

#### EFA plots

``` r

plot(efa, type = "pattern")
plot(efa, type = "items")
plot(efa, type = "residuals")
plot(efa, type = "factor_correlations")
```

The pattern heatmap preserves loading sign; the loading plot
distinguishes primary from secondary loadings and displays both review
references; residual and factor-correlation plots show unique matrix
information rather than duplicating symmetric cells.

#### Researcher control remains visible

A factor count may also be supplied directly:

``` r

efa2 <- nomo_efa(dat2, factors = 2)
```

Alternative common-factor extraction and rotation choices remain
explicit. An orthogonal rotation is allowed but logged as a choice
requiring substantive justification. A non-positive-definite correlation
matrix stops by default; `smooth = TRUE` makes any smoothing
intervention explicit and records it.

For numeric Likert indicators, modeling level should be declared rather
than inferred from integer storage alone:

``` r

efa_ord <- nomo_efa(likert, factors = 2, types = ordinal_types)
```

#### How much the result depends on these cases

[`nomo_stability()`](https://juhalt.github.io/nomologR/reference/nomo_stability.md)
draws new samples from your cases, with replacement, and repeats the
analysis on each. It reports how often each criterion suggests each
number of factors, how often each item keeps its primary factor, and the
standard error of every loading.

``` r

stability <- nomo_stability(dat2, efa, counts = fac, seed = 2026)   # 200 resamples
stability
plot(stability)
```

Use the shares to see which items and factors hold up less well than the
others. A share is not the chance that a new sample would agree with
yours, and none is called stable or unstable. The function is
experimental.

The full walkthrough is [From item audit to exploratory
structure](https://juhalt.github.io/nomologR/articles/exploratory-workflow.html).

### 4. `nomo_cfa()` — confirmatory measurement-model evidence

[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
adds a guided CFA layer around
[`lavaan::cfa()`](https://rdrr.io/pkg/lavaan/man/cfa.html). The
underlying `lavaan` fit is retained in `cfa$fit`; `nomologR` adds
diagnostics, literature-linked review references, plots, and decision
logging without silently changing the researcher-specified model.

``` r

model <- nomo_model(list(
  F1 = c("A1", "A2", "A3", "A4"),
  F2 = c("B1", "B2", "B3", "B4")
))

cfa <- nomo_cfa(
  model,
  data = dat2
)

cfa
summary(cfa)
```

The CFA layer reports convergence and captured engine warnings, cases
used, standardized loadings with uncertainty, factor correlations,
chi-square, CFI, TLI, RMSEA with confidence interval, SRMR, localized
residual correlations, and Heywood/improper-solution diagnostics.

Modification indices are available as **post hoc diagnostics only**:

``` r

head(cfa$top_modification_indices)
```

They never free parameters or trigger automatic respecification.

#### CFA plots

``` r

plot(cfa, type = "loadings")
plot(cfa, type = "fit")
plot(cfa, type = "residuals")
plot(cfa, type = "modification_indices")
```

Fit-index references are prompts for review rather than pass/fail laws.
The package deliberately asks users to interpret global fit, localized
strain, parameter estimates, estimator, sample characteristics, and
theory together.

#### Continuous, robust, and ordinal estimation

For continuous indicators, leaving `estimator = NULL` preserves lavaan’s
ordinary continuous-data default. Robust ML estimators such as `"MLR"`
remain explicit researcher choices.

Declared ordered indicators request WLSMV by default:

``` r

ordinal_model <- nomo_model(list(
  A = c("a1", "a2", "a3", "a4", "a5"),
  B = c("b1", "b2", "b3", "b4", "b5")
))

cfa_ord <- nomo_cfa(
  ordinal_model,
  data = nomo_demo_ordinal,
  ordered = names(nomo_demo_ordinal)
)
```

Incompatible ordered-indicator ML/FIML combinations stop with an
explanation rather than being silently substituted.

#### Does a result depend on missing-data handling?

[`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
refits the same model under listwise deletion and FIML, or under
listwise and pairwise deletion for ordered indicators. It reports where
the estimates, reliability, or theory evidence differ:

``` r

# nomo_demo_continuous has missing values in a2 and b3.
demo_cfa <- nomo_cfa(
  "A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3 + b4 + b5",
  data = nomo_demo_continuous
)
nomo_missing(demo_cfa, data = nomo_demo_continuous)
```

Listwise and pairwise deletion require data missing completely at
random, and FIML requires data missing at random (Enders & Bandalos,
2001). A difference larger than half the reference standard error is
flagged for review, a reference adapted from the size of bias Schafer
and Graham (2002) treat as practically important; within one sample,
sampling variability alone can exceed it. The flag comes with the caveat
that the difference estimates bias only if the data are missing at
random. That assumption cannot in general be tested from the data at
hand, so agreement is reported as insensitivity to the choice, never as
proof that either strategy is unbiased. See [From CFA to a defensible
measurement
model](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.html).

Multiple imputation can join the comparison. It needs the suggested
packages `mice` and `lavaan.mi` and lavaan 0.7-4 or later, and
`auxiliary` names columns that help to predict the missing values
without entering the model:

``` r

library(lavaan.mi)
nomo_missing(
  demo_cfa, data = nomo_demo_continuous,
  strategies = c("ml", "mi"), seed = 195
)
```

The output records how the values were imputed, how many imputed data
sets were used and why, and how many were left out because the model did
not converge. Multiple imputation is experimental.

#### Calibration and validation samples

[`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)
supports a reproducible exploratory/confirmatory split when the gain in
independence justifies the loss of precision:

``` r

s <- nomo_split(
  dat2,
  validation_prop = .50,
  seed = 2026
)

fac_cal <- nomo_factors(s$calibration, seed = 2026)
efa_cal <- nomo_efa(s$calibration, factors = fac_cal)
cfa_val <- nomo_cfa(model, data = s$validation)
```

The split is explicit, reproducible, and logged as a design choice; no
split ratio is presented as universally optimal.
[`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
also takes a split as its `data`, as the [calibration and validation
example](https://juhalt.github.io/nomologR/articles/guided-workflow.html#a-calibration-and-validation-design)
shows.

#### Comparing measurement models

[`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
places fitted CFA models side by side. When the models are nested
(checked automatically), it reports the difference test that matches the
estimator; it also reports changes in fit indices, AIC and BIC when they
are defined, and side-by-side loadings, reliability, and
construct-separation evidence. A rationale is required, and no model is
selected automatically.

``` r

full <- nomo_cfa(
  "A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3 + b4 + b5",
  data = nomo_demo_continuous
)
no_b5 <- nomo_cfa(
  "A =~ a1 + a2 + a3 + a4 + a5\nB =~ b1 + b2 + b3 + b4 + 0*b5",
  data = nomo_demo_continuous
)

cmp <- nomo_compare(
  full = full,
  no_b5 = no_b5,
  rationale = "Does the weakly loading item b5 contribute to factor B?"
)
cmp
summary(cmp)
```

To test whether an item is needed, fix its loading to zero instead of
dropping the column: models with different observed variables describe
different data, so they receive descriptive evidence only.

#### Every cross-loading at once: ESEM

[`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md)
fits the same factors as exploratory structural equation modeling (ESEM)
beside the CFA. Every item may load on every factor, so the
cross-loadings a CFA fixes at zero are estimated, and fit and standard
errors remain available (Asparouhov & Muthén, 2009). By default the
rotation targets the prespecified structure, as Marsh, Morin, Parker,
and Kaur (2014) recommend:

``` r

esem <- nomo_esem(model, data = dat2)
summary(esem)
nomo_table(esem, "factor_correlations")  # ESEM and CFA side by side
```

The two models are compared on TLI and RMSEA, which penalize the ESEM’s
extra parameters, and by their likelihood-ratio test. Lower ESEM factor
correlations show that the CFA’s zero cross-loadings are inflating them.
Flagged cross-loadings are evidence about items, not instructions.

#### Method variance from a marker variable

[`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
follows Williams, Hartman, and Cavazotte’s (2010) comprehensive CFA
marker technique. The marker should be theoretically unrelated to the
constructs and tap the biases of the measurement context. Given its
indicators, the function tests whether marker-based method variance is
present, whether its effects are equal, and whether it biases the
substantive correlations. It then splits each factor’s reliability into
substantive and method parts, and refits with the method loadings at the
upper ends of their intervals. Here the social-desirability items of
`nomo_demo_network` serve as the marker for Agency and Persistence:

``` r

mv <- nomo_method_variance(
  "Agency =~ ag1 + ag2 + ag3 + ag4\nPersistence =~ pe1 + pe2 + pe3 + pe4",
  data = nomo_demo_network,
  marker = c("sd1", "sd2", "sd3")
)
mv
nomo_table(mv, "reliability")
```

No method variance was built into `nomo_demo_network`, and the
comparisons find none. The results describe the method variance this
marker captures; they are not corrected estimates. With a nonideal
marker the technique can find method variance that is absent
(Richardson, Simmering, & Sturman, 2009).
[`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
is experimental and stays so after 1.0.0.

#### Fit cutoffs for your own model

Fixed cutoffs, such as an RMSEA of .06, come from a simulation of one
kind of model and need not hold for yours.
[`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md)
simulates your fitted model twice over, as if it were correct and as if
it left out something of a known size, and gives the SRMR, RMSEA, and
CFI that tell the two apart (McNeish & Wolf, 2023).

``` r

cutoffs <- nomo_fit_cutoffs(cfa, seed = 2026)   # 500 samples per level
cutoffs
plot(cutoffs)
```

The levels say how large the misfit is, not what causes it, and none is
a pass mark. The function covers continuous items fitted by maximum
likelihood to complete data in one group. It is experimental.

#### A Bayesian fit beside maximum likelihood

[`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md)
refits the model with `blavaan` under three sets of priors and shows the
posterior estimates beside the maximum likelihood ones, with the
diagnostics that say whether the sampling worked. An estimate that moves
between the priors is flagged, and given
[`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md)
it reports the posterior probability of each predicted region.

``` r

h <- nomo_hypotheses("F1 <-> F2" = positive(min = .20))
bayes <- nomo_bayes_cfa(cfa, hypotheses = h, seed = 2026)   # needs blavaan
bayes
```

It is experimental, needs `blavaan` and `rstan`, and covers continuous
items in one group with complete data.

#### Planning the sample size

[`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md)
gives the power of MacCallum, Browne, and Sugawara’s (1996) RMSEA tests
of close, not-close, and exact fit, or the smallest N that reaches a
target power. It depends mostly on the model’s degrees of freedom.
[`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)
answers a different question, following Muthén and Muthén (2002): it
generates data from a population model, fits the analysis model at each
N, and reports convergence, bias, coverage, and power for the parameters
that matter.

``` r

nomo_power_rmsea(model)                     # test of close fit; N for power .80
nomo_power_rmsea(model, n = c(100, 200, 400), test = "not_close")

population <- "
  F1 =~ 0.7*A1 + 0.7*A2 + 0.6*A3 + 0.5*A4
  F2 =~ 0.7*B1 + 0.6*B2 + 0.6*B3 + 0.5*B4
  F1 ~~ 0.3*F2
"
nomo_power_simulate(population, n = c(100, 200, 300), focus = "F1~~F2",
                    seed = 2026)
```

The N a model needs ranges widely with its structure, so no rule of
thumb replaces the simulation (Wolf, Harrington, Clark, & Miller, 2013).
[`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)
is experimental and stays so after 1.0.0.

### 5. `nomo_reliability()` + `nomo_validity()` — measurement evidence beyond model fit

Reliability and validity evidence complete the confirmatory measurement
model. They keep **score reliability**, **convergent evidence**, and
**construct-separation evidence** separate rather than collapsing them
into one validity verdict.

``` r

rel <- nomo_reliability(cfa)
val <- nomo_validity(cfa, htmt = "both")

summary(rel)
summary(val)

plot(rel)
plot(val, type = "ave")
plot(val, type = "discriminant")
```

#### Reliability is model-based and score-specific

[`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
uses current
[`semTools::compRelSEM()`](https://rdrr.io/pkg/semTools/man/compRelSEM.html)
infrastructure. Model-based omega/composite reliability is primary for
the congeneric CFA workflow. Coefficient alpha is retained as a familiar
secondary statistic and is explicitly qualified by its stronger
assumptions.

For ordered indicators, the requested score scale remains visible.
Observed ordinal-score omega is supported; observed-scale alpha is not
silently replaced with a different latent-response or numeric-score
estimand.

Sampling uncertainty can be requested explicitly:

``` r

rel_ci <- nomo_reliability(
  cfa,
  ci = "bootstrap",
  ci_boot = 1000,
  ci_seed = 2026
)

summary(rel_ci)
plot(rel_ci)
```

Bootstrap intervals are optional because they require repeated CFA
refitting. Point estimates remain the original reliability estimates;
the bootstrap adds uncertainty rather than substituting a new estimand.

#### Stability across occasions

When the same people answer the measure again,
[`nomo_retest()`](https://juhalt.github.io/nomologR/reference/nomo_retest.md)
estimates each composite’s test-retest reliability as ICC(A,1), the
two-way mixed-effects, absolute-agreement form Koo and Li (2016)
recommend, and describes its interval in their terms. The consistency
form, ICC(C,1), and the mean change are reported beside it, because a
systematic shift counts as disagreement:

``` r

# Wellbeing scores on the first two occasions of nomo_demo_longitudinal
wellbeing <- nomo_demo_longitudinal
wellbeing$wellbeing_t1 <- rowMeans(wellbeing[paste0("w", 1:4, "_t1")])
wellbeing$wellbeing_t2 <- rowMeans(wellbeing[paste0("w", 1:4, "_t2")])

rt <- nomo_retest(
  wellbeing,
  scores = list(Wellbeing = c("wellbeing_t1", "wellbeing_t2"))
)

summary(rt)
nomo_table(rt, "reliable_change")
```

`interval` records the time between occasions with the results, because
a test-retest reliability depends on it. The teaching data state no
interval, so the summary prints “Interval: not recorded”; with your own
data, set it, as in `interval = "two weeks"`.

[`nomo_retest()`](https://juhalt.github.io/nomologR/reference/nomo_retest.md)
also reports the standard error of measurement, the smallest detectable
change (Weir, 2005), and each person’s reliable change index (Jacobson &
Truax, 1991). A reliable change is not necessarily a meaningful one.

#### Convergent evidence is not reliability

[`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
keeps standardized loading evidence connected to the fitted CFA and uses
average variance extracted (AVE) as convergent evidence. AVE is
deliberately **not** reported as a reliability coefficient.

The familiar AVE reference around `.50` is a review prompt. A value
above or below it does not, by itself, declare a construct valid or
invalid.

#### Construct separation uses multiple pieces of evidence

For multi-construct models,
[`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
aligns:

- latent-factor correlations, including available CFA uncertainty;
- HTMT2 as the preferred congeneric-oriented construct-separation
  statistic;
- original HTMT as a comparison;
- optional Fornell-Larcker output as legacy/supporting evidence.

``` r

val <- nomo_validity(
  cfa,
  htmt = "both",
  fornell_larcker = TRUE
)

summary(val)
```

Values above the configured HTMT-family review reference prompt
investigation of theoretical distinctiveness, item wording/content,
cross-loadings, and construct overlap. They do **not** automatically
merge constructs or delete indicators.

HTMT2 and HTMT can have bootstrap intervals, as reliability can:

``` r

val_ci <- nomo_validity(cfa, ci = "bootstrap", ci_boot = 1000, ci_seed = 2026)
```

The estimate alone still decides whether a pair is flagged. The interval
is shown beside it, and the output says whether its upper limit is below
the reference.

The package also refuses to manufacture simple-structure evidence when
the estimand is ambiguous. Cross-loaded models, mixed indicator
composites, and multi-group/multilevel HTMT requests are surfaced with
explicit limitations rather than silently pooled or redefined.

#### Why the evidence is kept separate

A model can reproduce the covariance structure well while its indicators
still provide weak reliability and convergent evidence. Conversely, two
constructs can each show strong loadings, omega, and AVE while remaining
empirically difficult to distinguish from one another.

That is the central lesson of the confirmatory stage:

> Good global fit, high reliability, convergent evidence, and construct
> separation answer different measurement questions.

The full walkthrough is [From CFA to a defensible measurement
model](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.html).

#### Total and subscale scores

When a scale reports a total score and subscale scores,
[`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md)
writes higher-order and bifactor structures, and
[`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md)
reports how much of each score reflects the general factor:

``` r

# Simulated data: twelve items in three subscales, each item reflecting a
# general factor and its subscale's group factor
set.seed(2026)
general <- rnorm(600)
group_factors <- matrix(rnorm(600 * 3), 600, 3)
scale_items <- as.data.frame(sapply(1:12, function(i) {
  0.60 * general + 0.40 * group_factors[, (i - 1) %/% 4 + 1] +
    rnorm(600, sd = sqrt(1 - 0.60^2 - 0.40^2))
}))
names(scale_items) <- paste0("x", 1:12)

subscales <- list(
  Focus = paste0("x", 1:4),
  Drive = paste0("x", 5:8),
  Poise = paste0("x", 9:12)
)

bifactor <- nomo_cfa(nomo_model(subscales, structure = "bifactor"), data = scale_items)
h <- nomo_hierarchical(bifactor)

nomo_table(h, "indices")    # omega total, omega hierarchical, ECV, PUC
nomo_table(h, "subscales")  # what each subscale adds beyond the general factor
```

The indices carry their estimands and no pass/fail thresholds. A
bifactor model usually fits at least as well as the alternatives even
when it did not generate the data, so `nomologR` compares structures
with
[`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
but does not choose between them. See [Total and subscale scores:
bifactor and higher-order
models](https://juhalt.github.io/nomologR/articles/hierarchical-models.html).

### `nomo_scores()` — scoring is a modeling decision

Once a measurement model is established,
[`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
produces sum, mean, regression, or Bartlett scores and reports what they
are and are not.

``` r

scored <- nomo_scores(cfa, method = "sum")
nomo_table(scored, "diagnostics")
```

Adding items is not arithmetic: it assumes a parallel model, with equal
unstandardized loadings and equal residual variances, so for
unit-weighted scores that constrained model is fitted and compared with
the model you supplied. Every method reports Grice’s three criteria —
validity, univocality, and correlational accuracy.

The third matters before scores are used in later analyses. Correlations
among scores do not reproduce correlations among the factors, and the
direction of the discrepancy depends on the scoring method and the model
rather than being a constant that could be corrected for, so `nomologR`
reports it rather than adjusting for it. Where a question can be asked
of the latent variables instead, asking it of scores replaces an
unbiased answer with a biased one.

One design is an established exception. For a linear regression among
factors, Skrondal and Laake (2001) proved that regression-method scores
for the predictors and Bartlett scores for the outcome, each block
scored from a measurement model of its own, give consistent
coefficients. The article applies it next to the two ways of getting it
wrong. See [Scoring a measurement model with
nomo_scores()](https://juhalt.github.io/nomologR/articles/scoring.html),
which also shows how to put scores back with the data when the model
dropped incomplete cases.

### 6. `nomo_hypotheses()` + `nomo_network()` — theory specified before evidence

[`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
makes the nomological network an explicit theory test rather than a post
hoc collection of correlations. Predictions are machine-readable before
the model is interpreted:

``` r

net_model <- nomo_model(list(
  Agency = c("ag1", "ag2", "ag3", "ag4"),
  Persistence = c("pe1", "pe2", "pe3", "pe4"),
  SocialDesirability = c("sd1", "sd2", "sd3")
))

h <- nomo_hypotheses(
  "Agency -> Persistence" = positive(min = .20),
  "Agency <-> SocialDesirability" = negligible(within = c(-.15, .15)),
  "Agency -> Performance" = positive()
)

net_split <- nomo_split(nomo_demo_network, validation_prop = .40, seed = 2026)

net <- nomo_network(
  net_model,
  data = net_split$calibration,
  hypotheses = h,
  validation_data = net_split$validation
)

net
nomo_table(net, "relations")
nomo_table(net, "replication")

plot(net, type = "effects")
plot(net, type = "replication")
```

[`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
keeps theory concordance, uncertainty, measurement context, a priori or
post hoc provenance, and replication separate. A non-significant p value
never establishes negligibility; quantified negligible predictions
require a researcher-specified equivalence region.

When a validation sample is supplied, the exact same prespecified fitted
model is used again. The package does not respecify the validation model
from the primary-sample results.

#### Observed composites as single indicators

A scale mean carries the measurement error of its items, which
attenuates the relations it enters. Named in `single_indicators`, a
composite becomes the one indicator of a latent variable whose error
variance is fixed at (1 − reliability) × its variance, the idea behind
Spearman’s (1904) correction for attenuation.
[`nomo_single_indicator()`](https://juhalt.github.io/nomologR/reference/nomo_single_indicator.md)
records the reliability, here omega from the composite’s own measurement
model:

``` r

net_data <- nomo_demo_network
net_data$persistence <- rowMeans(net_data[c("pe1", "pe2", "pe3", "pe4")])
pe_rel <- nomo_reliability(nomo_cfa("Persistence =~ pe1 + pe2 + pe3 + pe4", net_data))

net_si <- nomo_network(
  "Agency =~ ag1 + ag2 + ag3 + ag4",
  data = net_data,
  hypotheses = nomo_hypotheses("Agency -> persistence" = positive(min = .20)),
  single_indicators = list(persistence = nomo_single_indicator(pe_rel))
)

nomo_table(net_si, "single_indicators")
nomo_table(net_si, "sensitivity")
```

A correction is only as good as its reliability, so the network is
refitted with the reliability .05 and .10 lower and higher, and a
hypothesis whose concordance changes across that range is flagged. When
the reliability’s standard error is known, its uncertainty is added to
the standard errors (Oberski & Satorra, 2013).

### 7. `nomo_invariance()` — identification-aware generalizability evidence

[`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
evaluates equality constraints without treating one fit-change cutoff as
a universal law. In `nomo_demo_network`, the `ag3` intercept is higher
in the `paper` group, a known source of non-invariance:

``` r

inv <- nomo_invariance(
  "Agency =~ ag1 + ag2 + ag3 + ag4",
  data = nomo_demo_network,
  group = "group",
  levels = c("configural", "metric", "scalar"),
  localize = TRUE
)

inv
nomo_table(inv, "fit")
plot(inv, type = "change")
plot(inv, type = "local_strain")
```

Continuous and ordered indicators use identification-appropriate
sequences. For categorical models, binary, three-category, and 4+
category structures are handled differently where identification
requires it.

Partial invariance remains an explicit researcher decision:

``` r

release <- nomo_partial(
  level = "scalar",
  syntax = "ag3 ~ 1",
  rationale = "The ag3 wording was expected to read differently on paper forms."
)

inv_partial <- nomo_invariance(
  "Agency =~ ag1 + ag2 + ag3 + ag4",
  data = nomo_demo_network,
  group = "group",
  levels = c("configural", "metric", "scalar"),
  partial = release
)
```

Localized score diagnostics can identify where equality constraints are
strained, but `nomologR` never searches until it finds a
partial-invariance solution that “passes.”

#### Latent means as known-groups evidence

At each level that holds intercepts equal,
[`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
also reports each group’s latent means relative to the reference group,
in the reference group’s latent standard deviations, with intervals
(Hancock, 2001). A difference that theory predicts is known-groups
evidence, but only once the intercepts are invariant, fully or
partially:

``` r

nomo_table(inv_partial, "latent_means")
```

A group difference computed before the intercepts are examined can be
item bias, which is why the means are reported level by level.

#### Across occasions

[`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md)
runs the same sequence across occasions for repeated measures, with each
item’s residuals correlated over time and latent change reported once
intercepts are invariant, fully or partially. The model is written for
one occasion, and `columns` (default `"{item}_{occasion}"`) names each
item’s column on each occasion:

``` r

long <- nomo_invariance_longitudinal(
  "Wellbeing =~ w1 + w2 + w3 + w4",
  data = nomo_demo_longitudinal,
  occasions = c("t1", "t2", "t3"),
  levels = c("configural", "metric", "scalar")
)

summary(long)
```

In these data the `w3` intercept drifts upward after the first occasion,
and the score diagnostics in the summary point to it. Held equal, it
inflates the latent change, so the change is read after releasing it, a
documented decision as across groups:

``` r

long_partial <- nomo_invariance_longitudinal(
  "Wellbeing =~ w1 + w2 + w3 + w4",
  data = nomo_demo_longitudinal,
  occasions = c("t1", "t2", "t3"),
  levels = c("configural", "metric", "scalar"),
  partial = nomo_partial(
    level = "scalar",
    syntax = "w3 ~ 1",
    rationale = "The score diagnostics point to the w3 intercept."
  )
)

nomo_table(long_partial, "latent_means")  # change in first-occasion SDs
```

The release frees the `w3` intercept on every occasion, so the change is
carried by the other three items. With real data it still needs a reason
beyond the diagnostics.

The full walkthroughs are [Theory-specified nomological
networks](https://juhalt.github.io/nomologR/articles/nomological-network.html)
and [Measurement
invariance](https://juhalt.github.io/nomologR/articles/measurement-invariance.html).

### 8. `nomo_run()` — guided orchestration without hidden decisions

[`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
connects the package components into a resumable workflow while keeping
consequential choices explicit.

``` r

run <- nomo_run(
  data = nomo_demo_network,
  scales = list(Agency = c("ag1", "ag2", "ag3", "ag4"))
)

run <- nomo_run(
  resume = run,
  decisions = list(factor_count = 1L)
)

run <- nomo_run(
  resume = run,
  decisions = list(
    cfa_model = list(
      value = "Agency =~ ag1 + ag2 + ag3 + ag4",
      rationale = "Prespecified one-factor measurement model."
    )
  )
)
```

The guided object retains completed component results, sample roles,
stage settings, explicit researcher decisions/rationales, and component
evidence logs. Optional invariance and theory-specified network branches
can be added for future stages without recomputing completed work.

Teaching mode presents consequential pauses as **Observation / Reason /
Options / Consequence**. Research mode provides a compact view of the
same underlying analysis.

[`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
never silently deletes items, creates a CFA model from EFA, frees
invariance constraints, respecifies a model, or declares a construct
valid/invalid.

If the measurement evidence prompts a change,
[`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md)
creates a child workflow that keeps the parent as its documented
ancestor:

``` r

revised <- nomo_revise(
  run,
  cfa_model = "Agency =~ ag1 + ag2 + ag3 + ag4\nag1 ~~ ag2",
  rationale = "Items ag1 and ag2 use nearly identical wording.",
  origin = "post_hoc"
)

nomo_table(revised, "lineage")
```

The revision records what changed, why, and whether the change was
prespecified or post hoc; compares the parent and revised models with
[`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md);
and recommends confirming a post hoc revision in independent data.
Revisions chain, so `$lineage` and the report keep the whole history.

The full walkthrough is [Guided workflow with
nomo_run()](https://juhalt.github.io/nomologR/articles/guided-workflow.html).

### 9. `nomo_report()` — reproducible reporting

[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
creates an archival report from a guided workflow, including methods,
evidence, researcher decisions, deviations, citations, and session
information: a self-contained HTML file, or a Word document when `file`
ends in `.docx`. See the [reproducible reporting
walkthrough](https://juhalt.github.io/nomologR/articles/reproducible-report.html)
for the documented inputs and limitations.

`file` is required.
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
has no default path, so a report is written only where you ask:

``` r

nomo_report(run, file = "construct-validation-report.html")
```

The report cites the methods the workflow actually used, not every
method the package offers. The same information is available directly:

``` r

nomo_methods(run)                     # methods this workflow used
nomo_methods(lineage = "historical")  # shown for recognition, and why
nomo_methods(run, references = TRUE)  # a reference list with DOIs
```

Each method records its stage, whether it is historical, contemporary,
or emerging practice, how the package uses it, its estimand and
assumptions, and DOI-verified references. The [research
basis](https://juhalt.github.io/nomologR/articles/research-basis.html)
article explains the lineage labels.

For a thesis or manuscript,
[`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
formats a result as an APA 7 table — a bold number, an italic title, no
vertical rules, and notes below — that knits directly into R Markdown or
Quarto:

``` r

nomo_apa_table(cfa, "loadings", number = 1)
nomo_apa_table(rel, number = 2)
nomo_apa_table(val, "discriminant", number = 3)
nomo_apa_table(net, number = 4)
```

Leading zeros follow APA: reliability, correlations, CFI, and *p* lose
theirs because they cannot exceed 1, and standardized loadings and paths
lose theirs as in APA’s own sample tables, while TLI, RMSEA, SRMR, and
HTMT keep theirs. No table labels a result as passing or failing. The
discriminant table gives each pair of constructs its latent correlation
with a confidence interval beside HTMT2 and HTMT, rather than the
Fornell-Larcker matrix.

`nomo_report(run, file = "report.html", apa_tables = TRUE)` appends the
same tables for every result a guided run holds, numbered in order, as a
*Manuscript tables* appendix. Knitted to HTML, a table carries APA’s
rules in any theme. For Word, the package ships a reference document
that draws them;
[`?nomo_apa_table`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
shows how to use it.

## Development path

The detailed release plan lives in
[`ROADMAP.md`](https://github.com/JUhalt/nomologR/blob/master/ROADMAP.md).

### Current release: `v1.1.0`

`v1.1.0`, released on GitHub and R-universe on 2027-01-02, adds:

- bootstrap stability of the number of factors and the exploratory
  structure, with
  [`nomo_stability()`](https://juhalt.github.io/nomologR/reference/nomo_stability.md)
  ([\#196](https://github.com/JUhalt/nomologR/issues/196));
- bootstrap intervals for HTMT2 and HTMT in
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  ([\#203](https://github.com/JUhalt/nomologR/issues/203));
- fit cutoffs simulated for your own model, with
  [`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md)
  ([\#23](https://github.com/JUhalt/nomologR/issues/23));
- a Bayesian CFA beside maximum likelihood, with
  [`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md)
  ([\#192](https://github.com/JUhalt/nomologR/issues/192));
- progress bars for long runs
  ([\#186](https://github.com/JUhalt/nomologR/issues/186)).

Fit indices now print with two decimals
([\#201](https://github.com/JUhalt/nomologR/pull/201)), and tables
follow one rule on a narrow console
([\#198](https://github.com/JUhalt/nomologR/issues/198)). The three new
functions are experimental, as [Stability](#stability) describes.

### The version submitted to CRAN: `v1.0.1`

`v1.0.1` is a patch release, submitted to CRAN on 2026-12-21. It fixes
the findings of two audits
([\#145](https://github.com/JUhalt/nomologR/issues/145),
[\#183](https://github.com/JUhalt/nomologR/issues/183)): the analyses
say more about problems in the data and the model, APA tables follow APA
7 more closely, and the help pages and articles are clearer. No estimate
changes. It requires R 4.5.0 or later. The [release
notes](https://juhalt.github.io/nomologR/news/index.html) list every
change.

### The stable release: `v1.0.0`

`v1.0.0` is the joint stable release with
[`contentvalidR`](https://github.com/JUhalt/contentvalidR), the
package’s content-validity counterpart
([\#53](https://github.com/JUhalt/nomologR/issues/53)), released on the
same day as `contentvalidR` 1.0.0. It is the stability promise: from it,
existing behavior changes only after a deprecation period, as
[Stability](#stability) describes. Its scope was set in
[\#113](https://github.com/JUhalt/nomologR/issues/113).

`v1.0.0` contains everything in `v0.9.0` and closes the gaps
social-science scale developers meet most often, each method taken from
its literature ([\#129](https://github.com/JUhalt/nomologR/issues/129)):
ESEM beside its CFA
([`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md));
measurement invariance across occasions, with latent change
([`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md)
and the `nomo_demo_longitudinal` teaching data); latent means as
known-groups evidence in
[`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md);
test-retest reliability, measurement error, and reliable change
([`nomo_retest()`](https://juhalt.github.io/nomologR/reference/nomo_retest.md));
reliability-corrected single indicators for observed composites
([`nomo_single_indicator()`](https://juhalt.github.io/nomologR/reference/nomo_single_indicator.md)
and `nomo_network(single_indicators = )`); common method variance by the
comprehensive CFA marker technique
([`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md));
and sample-size planning by RMSEA power and Monte Carlo simulation
([`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md),
[`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)).
All are additive.
[`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
and
[`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)
stay experimental after 1.0.0; the rest fall under the stability
promise.

The release candidate, `v1.0.0-rc.1`, was planned for 2026-11-24
together with `contentvalidR`’s, or earlier if both packages were ready.
Both packages tagged it on 2026-11-21, and its tag was the interface
freeze. `v1.0.0` is released on GitHub and R-universe first; the version
submitted to CRAN is `v1.0.1`.

### Next: `1.x`

Merged on `master` and not yet released: multiple imputation in
[`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
([\#195](https://github.com/JUhalt/nomologR/issues/195)).

Extensions such as content-informed priors
([\#49](https://github.com/JUhalt/nomologR/issues/49)), IRT/DIF,
Bayesian estimates for the paths of a network, and formative models, are
candidates for `1.x`. They are additive, so they can arrive within the
stability promise. None was rejected, and none is a commitment until
selected.

### Earlier releases

`v0.1.0`, the first stable public release, completed the staged workflow
from the item audit through factor retention, EFA, CFA, reliability and
validity, invariance, and the nomological network to the guided run and
its report. `v0.2.0` and `v0.2.1` added the research basis and the
methods registry, model comparison and revision, bifactor and
higher-order models, scores, careless-responding indices, APA tables,
and missing-data sensitivity. `v0.3.0` added the `contentvalidR` handoff
and the stability policy, and `v0.9.0` redesigned the console output,
plots, and report tables and added the teaching articles. The [release
notes](https://juhalt.github.io/nomologR/news/index.html) describe each
release in full.

## The handoff from contentvalidR

[`contentvalidR`](https://github.com/JUhalt/contentvalidR) is the
partner package for content validity. Its `content_handoff()` records
which items passed content review and why the others were held back, and
nomologR reads that record so the empirical stage starts from those
decisions without retyping anything. A handoff brings:

- the items carried forward, and the items held back. Each held-back
  item’s status and recommendation are quoted in the decision log.
  nomologR never reinstates it; doing so is a researcher decision to
  record.
- the scales, which become the run’s scales;
- the declared keying and the response scale, which the keying notes and
  the careless-responding indices use. The data are never recoded.

The example is the item sort from the joint walkthrough, in which items
`EF2` and `TF2` are reverse-worded. `contentvalidR` makes the handoff:

``` r

library(contentvalidR)
sorted <- read.csv(system.file("extdata", "walkthrough_sort.csv", package = "contentvalidR"))
h <- content_handoff(sort_validity(sorted),
                     reverse_keyed = c("EF2", "TF2"), response_scale = c(1, 5))
```

nomologR ships that handoff, made by `contentvalidR` 1.0.0, and the
walkthrough’s responses as `nomo_demo_walkthrough`, so the rest runs
without `contentvalidR` installed:

``` r

h <- readRDS(system.file("extdata", "content-handoff-walkthrough.rds", package = "nomologR"))
h$items
```

``` R
##  [1] "EF1" "EF2" "EF3" "EF4" "EF6" "TF1" "TF2" "TF3" "TF4" "TF6"
```

``` r

h$scales
```

``` R
## $EF
## [1] "EF1" "EF2" "EF3" "EF4" "EF6"
## 
## $TF
## [1] "TF1" "TF2" "TF3" "TF4" "TF6"
```

Pass the handoff itself, not `h$items`, so everything it records travels
with the items:

``` r

nomo_screen(nomo_demo_walkthrough, items = h)  # screens the carried items
nomo_run(nomo_demo_walkthrough, scales = h)    # runs the empirical stage on the handoff's scales
```

**How nomologR reads a handoff.**

- Each item’s decision comes from `carried`, which says whether it
  travels, and `status`, which says why.
- `recommendation` states the same decision in the workflow’s own words.
  Like `rule`, it is prose, so nomologR quotes it and never matches on
  it.
- A decision is never re-derived by comparing a statistic with its
  criterion, or by branching on the version that produced the handoff.
- A `keying` of `NA` means nobody said, never that an item is
  forward-worded.

**Versions.** The handoff is schema version 1. Within it, fields are
only added, and nomologR ignores fields it does not know. A column added
after a handoff was written is treated as absent in it, never as an
error: the 0.6.0 handoffs have no `note`, `keying`, `response_min`, or
`response_max`. A schema version nomologR does not read is refused, with
both packages’ versions named. The reader is tested against handoffs
from `contentvalidR` 0.6.0 through 1.0.0 and from 1.4.0,
`contentvalidR`’s own output stored with the commit each was made from
and its checksum. Every 1.x release of `contentvalidR` through 1.4.0
keeps schema version 1 and the same fields and columns. From 1.3.0,
`interval_method` can also read “Jeffreys”; from 1.4.0, a Delphi with a
two-sided rule can recommend “Consensus against”, and such an item is
held back. Neither package depends on the other.

| nomologR          | Handoff it reads                                   |
|-------------------|----------------------------------------------------|
| 1.x               | schema version 1, which `contentvalidR` 1.x writes |
| 0.3.0 to 0.99.0   | schema version 1                                   |
| 0.2.1 and earlier | none: the reader was added in 0.3.0                |

The README of `contentvalidR` gives the writing side. A congruence
handoff made by `contentvalidR` 0.10.1 or earlier should be made again
from a new fit with 1.0 or later. Its `target IOC` held a mean rating,
not the index of item-objective congruence, and without a target mapping
it had one row per objective, which nomologR refuses.

For more, see:

- [`vignette("content-review")`](https://juhalt.github.io/nomologR/articles/content-review.md),
  which carries one reviewed item set through the screen;
- `contentvalidR`’s [handoff
  guide](https://juhalt.github.io/contentvalidR/articles/handoff-to-empirical-validation.html)
  and its [joint
  walkthrough](https://juhalt.github.io/contentvalidR/articles/one-item-set-both-stages.html).

## Stability

From `v1.0.0`, nomologR’s public interface changes only after a
deprecation period, so code written against one release keeps working in
the next.

- **What it covers.** The exported functions, their documented arguments
  and defaults, the documented fields of returned objects,
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  types, and decision-log columns.
- **Deprecation.** A breaking change, including a changed default that
  changes results, is deprecated for at least one minor release first.
  The deprecated form keeps working, warns once per session, and is
  listed in NEWS.
- **Additions.** New functions, arguments, fields, and log rows can
  arrive in any release, so address fields by name.
- **APA formatting.**
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)’s
  types and returned structure are covered; a table’s formatting may
  still be corrected toward APA style.
- **Experimental.**
  [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md),
  [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md),
  [`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md),
  [`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md),
  [`nomo_stability()`](https://juhalt.github.io/nomologR/reference/nomo_stability.md),
  and multiple imputation in
  [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
  are experimental and may change during 1.x without a deprecation
  period, with changes listed in NEWS.

The full policy is on the package help page,
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md).
The `contentvalidR` handoff is versioned by schema. Within a version,
fields are only added, and anything else is a new version agreed between
the two packages ([\#46](https://github.com/JUhalt/nomologR/issues/46)).

## Design principles

- Measurement before structure.
- Evidence accumulates; validity is not a single statistical test.
- Cutoffs are reference points, not universal laws.
- Estimator and correlation choices should respect item type.
- Modification indices do not authorize automatic model respecification.
- Nomological evidence begins with explicit theoretical predictions.
- Null predictions require evidence beyond `p > .05`.
- Consequential decisions should be visible and reproducible.

## Citation

Use `citation("nomologR")` for the installed package version. The
default-branch
[`CITATION.cff`](https://github.com/JUhalt/nomologR/blob/master/CITATION.cff)
describes the current stable release; each release tag retains the
citation metadata appropriate to that release.

## License

The current development source is licensed under the **GNU General
Public License, version 3 only (SPDX: GPL-3.0-only)**. See
[LICENSE.md](https://github.com/JUhalt/nomologR/blob/master/LICENSE.md)
and the preserved attribution in
[inst/NOTICE](https://github.com/JUhalt/nomologR/blob/master/inst/NOTICE).

Releases from `0.2.0` on, including the current stable release, carry
GPL version 3 only, as the `License: GPL-3` field in `DESCRIPTION`
records. The published `0.1.0` release retains its original MIT license;
the change of license does not relabel existing tags or release
artifacts.
