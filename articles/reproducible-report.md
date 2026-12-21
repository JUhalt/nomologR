# Archiving a nomologR workflow with nomo_report()

[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
is the final presentation and provenance layer in the `nomologR`
workflow.

It does **not** rerun the analyses. It renders the evidence and
researcher decisions already stored in a `nomo_run` object.

## A workflow to archive

This example uses `nomo_demo_network` and supplies every consequential
decision up front, as a researcher following a preregistered plan might:

``` r

scales <- list(
  Agency = c("ag1", "ag2", "ag3", "ag4"),
  Persistence = c("pe1", "pe2", "pe3", "pe4")
)

h <- nomo_hypotheses(
  "Agency -> Persistence" = positive(min = .20),
  "Agency -> Performance" = positive()
)

run <- nomo_run(
  data = nomo_demo_network,
  scales = scales,
  mode = "research",
  decisions = list(
    factor_count = list(
      value = c(Agency = 1, Persistence = 1),
      rationale = "Each scale was written to measure one construct."
    ),
    cfa_model = list(
      value = nomo_model(scales),
      rationale = "Prespecified two-construct measurement model."
    ),
    measurement_model = list(
      value = "proceed",
      rationale = "Measurement evidence reviewed before planned downstream tests."
    )
  ),
  settings = list(
    factors = list(n_iter = 20, seed = 2026),
    invariance = list(group = "group", levels = c("configural", "metric", "scalar")),
    network = list(hypotheses = h)
  )
)

nomo_table(run, "stages")
#> # A tibble: 8 × 3
#>   stage       status    detail                                                  
#>   <chr>       <chr>     <chr>                                                   
#> 1 screen      completed Candidate items audited exactly as supplied; no data or…
#> 2 factors     completed Factor-retention evidence computed; no factor count was…
#> 3 efa         completed EFA fitted using explicit researcher factor-count decis…
#> 4 cfa         completed Researcher-specified CFA estimated; the model was not r…
#> 5 reliability completed Reliability evidence computed from the retained CFA mod…
#> 6 validity    completed Convergent/discriminant evidence computed; no valid/inv…
#> 7 invariance  completed Requested invariance evidence computed; diagnostics did…
#> 8 network     completed Theory-specified network evidence computed without a on…
nomo_table(run, "decisions")
#> # A tibble: 8 × 10
#>   id       stage scope observation reason options consequence decision rationale
#>   <chr>    <chr> <chr> <chr>       <chr>  <chr>   <chr>       <chr>    <chr>    
#> 1 sample_… desi… samp… 800 rows a… Sampl… Contin… Later CFA … "same_s… ""       
#> 2 scale_d… desi… Agen… Scale `Age… Item … Review… Screening,… "ag1, a… ""       
#> 3 scale_d… desi… Pers… Scale `Per… Item … Review… Screening,… "pe1, p… ""       
#> 4 factor_… efa   Agen… Parallel a… The E… Inspec… A 1-factor… "1"      "Each sc…
#> 5 factor_… efa   Pers… Parallel a… The E… Inspec… A 1-factor… "1"      "Each sc…
#> 6 cfa_mod… cfa   meas… EFA has co… CFA s… Inspec… The CFA wi… "Agency… "Prespec…
#> 7 measure… meas… meas… CFA conver… Invar… Choose… Proceeding… "procee… "Measure…
#> 8 workflo… work… pipe… All reques… The p… Inspec… No additio… "comple… ""       
#> # ℹ 1 more variable: source <chr>
```

`n_iter = 20` keeps this article quick: parallel analysis draws 20 null
data sets instead of the default 100. A reported analysis should keep
the default or use more.

## Render a report

``` r

report_file <- nomo_report(
  run,
  file = file.path(report_dir, "construct-validation-report.html"),
  title = "Construct validation audit: Agency and Persistence"
)

file.exists(report_file)
#> [1] TRUE
```

The HTML file is self-contained, so it can be archived, attached to a
project record or thesis appendix, or shared with a collaborator without
a separate figures directory or a network dependency. The `title`
argument becomes the document title.

`file` is required.
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
has no default path, so a report is written only where you ask, and a
call without `file` stops with an error that says so. This article
writes its reports to a temporary directory.

For a thesis committee or a collaborator who works in Word, give the
file a `.docx` extension instead:

``` r

nomo_report(run, file = file.path(report_dir, "construct-validation-report.docx"))
```

The Word document carries the same tables, figures, and interpretation
contract as the HTML report. Sections that collapse in HTML, such as the
full evidence trace, are shown expanded. It uses pandoc’s default Word
styles, except that its tables are ruled as APA sets a table (see
“Tables for a manuscript” below).

[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
works the same from the console, a script, or a chunk inside your own R
Markdown or Quarto document, such as a thesis chapter. This article
renders reports from its own chunks and needs no special setup.

Rendering a report from inside another document nests two renders that
share knitr’s state, so
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
isolates them: the report is rendered with knitr’s default chunk
options, which its template then sets for itself, and your document’s
options are restored afterwards. Your chunk options therefore do not
change the report, and rendering the report does not change your
document.

## Tables for a manuscript

A report archives a workflow. A thesis or manuscript needs tables.
[`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
formats the evidence in a result as a table in APA 7 style — a bold
number, an italic title, no vertical rules, and notes below — which
knits directly into an R Markdown or Quarto document:

``` r

nomo_apa_table(run$results$cfa, "loadings", number = 1)
```

**Table 1**

*Standardized Factor Loadings*

| Item | Agency | Persistence |
|------|--------|-------------|
| ag1  | .82    |             |
| ag2  | .75    |             |
| ag3  | .71    |             |
| ag4  | .78    |             |
| pe1  |        | .77         |
| pe2  |        | .70         |
| pe3  |        | .74         |
| pe4  |        | .69         |

*Note.* Standardized loadings from a confirmatory factor analysis.
Estimated with maximum likelihood (ML); *N* = 800. Blank cells are
loadings fixed to zero by the model.

``` r

nomo_apa_table(run$results$cfa, "fit", number = 2)
```

**Table 2**

*Model Fit*

| Model             | χ²    | *df* | *p*  | CFI   | TLI   | RMSEA \[90% CI\]       | SRMR  |
|-------------------|-------|------|------|-------|-------|------------------------|-------|
| Measurement model | 18.52 | 19   | .488 | 1.000 | 1.000 | 0.000 \[0.000, 0.030\] | 0.015 |

*Note.* CFI = comparative fit index; TLI = Tucker-Lewis index; RMSEA =
root mean square error of approximation; CI = confidence interval; SRMR
= standardized root mean square residual. Estimated with maximum
likelihood (ML); *N* = 800. Fit indices are reported as evidence, not
against fixed cutoffs.

``` r

nomo_apa_table(run$results$reliability, number = 3)
```

**Table 3**

*Reliability Estimates*

| Construct   | ω   | α   |
|-------------|-----|-----|
| Agency      | .85 | .85 |
| Persistence | .82 | .82 |

*Note.* ω = coefficient omega; α = coefficient alpha. Estimated with
maximum likelihood (ML); *N* = 800. Coefficient alpha assumes equal
loadings and is reported alongside omega for comparison with published
work.

``` r

nomo_apa_table(run$results$validity, "convergent", number = 4)
```

**Table 4**

*Average Variance Extracted*

| Construct   | *k* | AVE |
|-------------|-----|-----|
| Agency      | 4   | .59 |
| Persistence | 4   | .53 |

*Note.* *k* = number of indicators; AVE = average variance extracted
(Fornell & Larcker, 1981), the average proportion of indicator variance
the construct explains. The review reference is .50; a value below it
prompts a look at the loadings and content coverage. AVE is convergent
evidence and is not a reliability coefficient. Estimated with maximum
likelihood (ML); *N* = 800.

``` r

nomo_apa_table(run$results$validity, "discriminant", number = 5)
```

**Table 5**

*Construct Correlations and Heterotrait-Monotrait Ratios*

| Construct               | *r* \[95% CI\]   | HTMT2 | HTMT |
|-------------------------|------------------|-------|------|
| Agency with Persistence | .46 \[.39, .53\] | 0.45  | 0.46 |

*Note.* *r* = latent correlation from the confirmatory factor analysis;
CI = confidence interval, whose upper limit shows how high the
correlation plausibly is (Rönkkö & Cho, 2022). HTMT2 =
heterotrait-monotrait ratio based on geometric means, suited to
indicators with unequal loadings (Roemer et al., 2021). HTMT =
heterotrait-monotrait ratio (Henseler et al., 2015). Estimated with
maximum likelihood (ML); *N* = 800. The review reference for the ratios
is 0.85. A ratio below it adds evidence that the constructs are
empirically distinct; it does not by itself establish discriminant
validity.

``` r

nomo_apa_table(run$results$invariance, number = 6)
```

**Table 6**

*Measurement Invariance Across Groups*

| Model      | χ²     | *df* | CFI   | RMSEA | SRMR  | ΔCFI  | ΔRMSEA | Δχ² (Δ*df*) | *p*    |
|------------|--------|------|-------|-------|-------|-------|--------|-------------|--------|
| Configural | 32.75  | 38   | 1.000 | 0.000 | 0.017 |       |        |             |        |
| Metric     | 41.15  | 44   | 1.000 | 0.000 | 0.027 | .000  | 0.000  | 8.40 (6)    | .210   |
| Scalar     | 106.08 | 50   | .977  | 0.053 | 0.044 | −.023 | 0.053  | 64.92 (6)   | \<.001 |

*Note.* CFI = comparative fit index; RMSEA = root mean square error of
approximation; SRMR = standardized root mean square residual; Δ = change
from the model above. Grouping variable: group, with *n* = 400 (online)
and *n* = 400 (paper). Estimated with maximum likelihood (ML); *N* =
800. Each model adds constraints to the one above it. Changes in fit are
reported as evidence and are not compared with fixed cutoffs.

``` r

nomo_apa_table(run$results$network, number = 7)
```

**Table 7**

*Theory-Specified Relations*

| Hypothesis                 | Prediction      | Estimate \[95% CI\] | Evidence   |
|----------------------------|-----------------|---------------------|------------|
| H1: Agency -\> Persistence | Positive, ≥ .20 | .46 \[.39, .53\]    | Concordant |
| H2: Agency -\> Performance | Positive        | .39 \[.32, .45\]    | Concordant |

*Note.* CI = confidence interval. Estimates are standardized. Estimated
with maximum likelihood (ML); *N* = 800. Evidence describes how each
estimate relates to the prediction registered for it; it is evidence
about the prediction, not a verdict on the measure. Concordant = the
interval lies inside the predicted region.

Notice the leading zeros. APA 7 drops the zero before a decimal point
for a statistic that cannot exceed 1, so the rule follows the statistic
rather than the value it happens to take. Reliability coefficients,
correlations, CFI, and *p* values lose it; TLI, RMSEA, SRMR, and the
heterotrait-monotrait ratios keep it, because each can exceed 1.
Standardized loadings and standardized path coefficients are written
without the zero, as APA’s own sample tables write them. A standardized
value of 1 or more, which only an improper solution gives, keeps its
integer digit. Unstandardized estimates keep the zero. A *p* value below
.001 reads `<.001` in a table cell, without a space, as APA writes it in
tables; running text keeps the spaces, *p* \< .001. A negative value is
written with a true minus sign rather than a hyphen, in the cells and in
the notes.

Knitted to HTML, as here, each table carries its own style sheet, so it
has APA’s rules in any HTML document: one above the table, one beneath
the column headings, one below it, and none between rows. A Word
document takes a table’s rules from its reference document. The package
ships one that draws the same three rules and is otherwise pandoc’s
default:

``` yaml
output:
  word_document:
    reference_docx: !expr system.file("rmarkdown", "nomo-apa-reference.docx", package = "nomologR")
```

A Word report from
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
uses it too.

The notes keep the package’s reference-value language. Fit indices are
reported as evidence rather than against fixed cutoffs, and the
hypotheses table describes how each estimate relates to its prediction
without calling any of them a pass or a fail. A hypothesis specified
after the data were seen is marked with a note saying it is exploratory.

The discriminant table is not the familiar matrix of correlations with
the square root of AVE on its diagonal. That Fornell-Larcker comparison
often misses constructs that are not distinct (Henseler et al., 2015).
Instead, each pair of constructs gets one row: its latent correlation
with a confidence interval, whose upper limit shows how high the
correlation plausibly is (Rönkkö & Cho, 2022), beside the
heterotrait-monotrait ratios HTMT2 and HTMT. AVE is convergent evidence,
so it has a table of its own.

To collect them in one place,
`nomo_report(run, file = "report.html", apa_tables = TRUE)` appends a
*Manuscript tables* appendix. It holds the tables for every result the
run has, numbered in the order the report presents them. A table that
does not apply, such as the construct pairs of a one-construct model, is
left out.

## What the report contains

The report follows the guided workflow. Its main sections are:

1.  researcher inputs and data/sample roles;
2.  item audit;
3.  factor-retention evidence;
4.  EFA;
5.  CFA;
6.  reliability;
7.  convergent/discriminant evidence;
8.  scores and their properties, if requested with `settings$scores`;
9.  invariance, if requested;
10. nomological-network evidence, if requested;
11. missing-data sensitivity, if requested with `settings$missing`;
12. the decision log: workflow decisions, outstanding decisions, and the
    evidence flagged for review or concern;
13. the revision lineage: each revision made with
    [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md),
    with what changed, whether it was prespecified or post hoc, its
    rationale, and the comparison of the two models, or a note that the
    run is not a revision;
14. deviations and post hoc decisions;
15. methods and citations: the methods this workflow actually used, each
    with its lineage and role, a reference list for those methods, and
    software citations;
16. the manuscript tables, with `apa_tables = TRUE`;
17. reproducibility information: the workflow’s calls, package versions,
    the full evidence trace, and session details;
18. abbreviations: a table that defines every abbreviation the report
    shows.

The run above requests neither scores nor the missing-data comparison.
The [calibration and validation
example](https://juhalt.github.io/nomologR/articles/guided-workflow.html#a-calibration-and-validation-design)
in [Guided workflow with
nomo_run()](https://juhalt.github.io/nomologR/articles/guided-workflow.md)
requests both, with an estimator and a missing-data strategy for the
CFA.

The methods table is built from `nomo_methods(run)`, which returns only
the methods the run used; a method the package offers but the workflow
did not use is not cited. The [research
basis](https://juhalt.github.io/nomologR/articles/research-basis.md)
article explains the lineage labels.

The full evidence trace keeps each autogenerated recommendation on the
same row as the component, metric, reference, severity, and observation
that produced it.

## Reports from incomplete workflows

A report can also be rendered from a paused or blocked workflow:

``` r

paused_run <- nomo_run(
  data = nomo_demo_network,
  scales = scales,
  settings = list(factors = list(n_iter = 20, seed = 2026))
)

nomo_table(paused_run, "stages")
#> # A tibble: 8 × 3
#>   stage       status            detail                                          
#>   <chr>       <chr>             <chr>                                           
#> 1 screen      completed         "Candidate items audited exactly as supplied; n…
#> 2 factors     completed         "Factor-retention evidence computed; no factor …
#> 3 efa         awaiting_decision "Explicit researcher factor-count decisions are…
#> 4 cfa         not_started       ""                                              
#> 5 reliability not_started       ""                                              
#> 6 validity    not_started       ""                                              
#> 7 invariance  not_started       ""                                              
#> 8 network     not_started       ""
```

It renders the same way as a complete run. This article renders only the
report above, so the call is shown, not run:

``` r

nomo_report(
  paused_run,
  file = file.path(report_dir, "paused-workflow-audit.html"),
  include_plots = FALSE
)
```

Missing stages are labeled as incomplete or not requested rather than
silently disappearing. This is useful when a researcher wants to archive
why an analysis stopped or which consequential decision remained
unresolved.

## Plots and session information

The default includes a compact, nonredundant set of plots and full
[`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html) output. The
paused report above turned the plots off; both can be turned off:

``` r

nomo_report(
  run,
  file = file.path(report_dir, "compact-report.html"),
  include_plots = FALSE,
  include_session = FALSE
)
```

## Overwriting is explicit

Existing reports are protected. Rendering to a file that already exists
stops with an error unless `overwrite = TRUE` is supplied. Here the
error is caught so that its message can be shown:

``` r

refusal <- tryCatch(
  nomo_report(run, file = report_file),
  error = function(e) conditionMessage(e)
)

# This article writes its reports to a temporary directory, shown here as
# <report_dir> so that the message reads the same on every computer.
cat(gsub(dirname(report_file), "<report_dir>", refusal, fixed = TRUE))
#> Report file already exists: <report_dir>/construct-validation-report.html. Use `overwrite = TRUE` to replace it.
```

The existing report is left as it was. As elsewhere in `nomologR`,
consequential or destructive behavior is not silently assumed.

## Reporting a validation study

The report archives the workflow. A manuscript reports it, and the run
holds what its method and results sections need.

**The decisions.** `nomo_table(run, "decisions")`, shown at the top of
this article, lists each researcher decision with its rationale and
source. A revision made with
[`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md)
also records whether it was prespecified or post hoc, and the report’s
section on deviations and post hoc decisions collects them. A post hoc
change should be reported as one.

**The flagged evidence.** Each component’s decision log gives every
observation a severity: `info` records a result with no flag, `review`
asks for a second look, and `concern` is the stronger flag. Neither
means “delete”
([`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
sets out the wording). The flagged rows belong in the results section:

``` r

component_log <- nomo_table(run, "component_log")
flagged <- component_log$severity %in% c("review", "concern")
component_log[flagged, c("pipeline_scope", "stage", "object", "severity")]
#> # A tibble: 1 × 4
#>   pipeline_scope stage   object    severity
#>   <chr>          <chr>   <chr>     <chr>   
#> 1 Persistence    factors retention review
```

The `observation`, `reference`, and `recommendation` columns explain
each row.
[`?nomo_run`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
defines the workflow log’s columns, and
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
the columns of each component’s log. The component log adds two of its
own: `pipeline_component` names the analysis that wrote the row, such as
`screen` or `cfa`, and `pipeline_scope` names the scale or part of the
workflow it covers. A row without a flag can belong there too: no flag
means that no review reference fired, not that the result needs no
report. The invariance sequence above, for one, is reported whether or
not a row is flagged.

**The methods and their references.** `nomo_methods(run)` lists the
methods this workflow used, with short citations, and
`nomo_methods(run, references = TRUE)` expands them into a reference
list. They are the basis of a methods paragraph:

``` r

used <- nomo_methods(run)
nrow(used)
#> [1] 40
head(used[, c("stage", "method", "references")], 6)
#> # A tibble: 6 × 3
#>   stage   method                                             references         
#>   <chr>   <chr>                                              <chr>              
#> 1 screen  Item and case missingness audit                    Clark & Watson (20…
#> 2 screen  Response distribution and category-use audit       Clark & Watson (20…
#> 3 screen  Corrected item-rest correlation                    Clark & Watson (20…
#> 4 screen  Fixed item-total correlation reference (about .30) Nunnally & Bernste…
#> 5 screen  Near-zero-variance screening                       Kuhn & Johnson (20…
#> 6 factors Common-factor parallel analysis                    Horn (1965); Crawf…
```

**The software.** Cite `nomologR` and the engines that computed the
results. `citation("nomologR")` gives the package’s citation, and the
report’s Software section gives those of `psych`, `lavaan`, `semTools`,
and `EFAtools` for the versions that rendered it.

**The tables.**
[`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md),
shown above, formats each result as an APA table, and
`apa_tables = TRUE` collects them in the report.

**Your own data.** The articles use simulated teaching data, but a study
starts from a file. Arrange it with one row per respondent and one
column per item. Code a missing response as `NA`: a code such as `-99`
is otherwise analyzed as a response. Recode reverse-worded items
yourself, as [From content review to empirical
screening](https://juhalt.github.io/nomologR/articles/content-review.md)
does, because `nomologR` never recodes data. Store items that are
ordinal, rather than continuous, as ordered factors. This chunk is a
template for your own file, so it is shown, not run:

``` r

responses <- read.csv("my-study.csv")            # your data: one row per respondent
responses[responses == -99] <- NA                # your missing-response code
responses$item2 <- 6 - responses$item2           # a reverse-worded item on a 1-to-5 scale

run <- nomo_run(
  responses,
  scales = list(MyScale = c("item1", "item2", "item3", "item4"))
)
```
