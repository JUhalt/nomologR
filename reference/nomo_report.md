# Render a reproducible nomologR analysis report

`nomo_report()` renders a self-contained HTML document from a `nomo_run`
object. The report archives researcher inputs, sample roles, item and
factor evidence, EFA/CFA results, reliability, convergent/discriminant
evidence, optional scores, invariance, nomological-network, and
missing-data sensitivity results, researcher decisions, the revision
lineage, deviations and post hoc decisions, method citations, an
evidence trace, and session information.

## Usage

``` r
nomo_report(
  x,
  file,
  title = "nomologR reproducible analysis report",
  include_plots = TRUE,
  include_session = TRUE,
  max_table_rows = 50L,
  overwrite = FALSE,
  quiet = TRUE,
  apa_tables = FALSE
)
```

## Arguments

- x:

  An object created by
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md).

- file:

  Output path. Required: `nomo_report()` has no default path, so it
  writes a report only where you ask, and stops with an error when
  `file` is not given. The extension chooses the format: `.html` or
  `.htm` for a self-contained HTML report, `.docx` for a Word document.
  The Word report carries the same tables, figures, and interpretation
  contract as the HTML one; collapsible sections are shown expanded. It
  uses pandoc's default Word styles, except that its tables are ruled as
  APA sets a table (see
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)).

- title:

  Report title.

- include_plots:

  Logical; include a compact set of component plots when those plots are
  available.

- include_session:

  Logical; include full
  [`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html) output.

- max_table_rows:

  Positive integer used for ordinary display tables. The full evidence
  trace, in the reproducibility section, is not truncated.

- overwrite:

  Logical; replace an existing `file`.

- quiet:

  Logical passed to
  [`rmarkdown::render()`](https://pkgs.rstudio.com/rmarkdown/reference/render.html).

- apa_tables:

  Logical; if `TRUE`, append a *Manuscript tables* appendix with the
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  tables for the results the run holds. These are the CFA loadings and
  fit; reliability; the validity stage's average variance extracted and
  construct pairs (without a validity stage, the CFA factor correlations
  take the pairs' place, after the fit); and, when present, invariance
  and the network's hypotheses and fit. They are numbered in that order.
  Default `FALSE`, which leaves the report unchanged.

## Value

The normalized report file path, invisibly.

## Details

The report is a presentation and provenance layer. It does not refit
models, alter data, free parameters, remove items, or manufacture
additional statistical conclusions.

Its tables are the ones
[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
returns, with values rounded for display by the rules printed output
follows (p values to three decimals and "\< .001" below that,
proportions stored as `pct_*` shown as percentages, counts as whole
numbers), flags in the shared wording ("Review", "Concern", "Not
computed", blank for no flag), and each cell shown exactly as written,
so lavaan syntax such as `~~` and `a*x1` survives. The workflow's calls
are printed as R code, and a table at the end defines every abbreviation
the report shows.

Reports can be rendered from complete, paused, or blocked `nomo_run`
objects. Incomplete stages are labeled as such rather than silently
omitted.

`nomo_report()` writes one file, the report named by `file`, and creates
that file's directory when it does not exist; a directory it created is
removed again if the render stops before the report is written. The
working files of the render (the copy of the template, the intermediate
files, and the figures) are written to a temporary directory under
[`tempdir()`](https://rdrr.io/r/base/tempfile.html) and removed when the
call returns, whether or not it succeeds. The working directory, the
options, and the graphics device are left as they were. The report is
rendered in an environment of its own, so objects in the global
environment are neither read nor changed.

`nomo_report()` behaves the same from the console, a script, or a chunk
inside another R Markdown or Quarto document, such as a thesis chapter.
Rendering from inside a document nests two renders that share knitr's
global state, so the report is rendered with knitr's default chunk
options, which its own template then sets, and the calling document's
options are restored afterwards. The calling document's chunk options
therefore cannot change the report, and rendering the report does not
change the calling document.

## References

Flake, J. K., & Fried, E. I. (2020). Measurement schmeasurement:
Questionable measurement practices and how to avoid them. *Advances in
Methods and Practices in Psychological Science, 3*(4), 456-465.
[doi:10.1177/2515245920952393](https://doi.org/10.1177/2515245920952393)

Wicherts, J. M., Veldkamp, C. L. S., Augusteijn, H. E. M., Bakker, M.,
van Aert, R. C. M., & van Assen, M. A. L. M. (2016). Degrees of freedom
in planning, running, analyzing, and reporting psychological studies: A
checklist to avoid p-hacking. *Frontiers in Psychology, 7*, 1832.
[doi:10.3389/fpsyg.2016.01832](https://doi.org/10.3389/fpsyg.2016.01832)

## See also

Other guided workflow and reporting:
[`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md),
[`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md),
[`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md),
[`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md),
[`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md),
[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)

## Examples

``` r
# \donttest{
# Rendering requires the rmarkdown package and pandoc, which RStudio and
# Quarto installations include.
if (requireNamespace("rmarkdown", quietly = TRUE) &&
    rmarkdown::pandoc_available()) {
  run <- nomo_run(
    data = nomo_demo_network,
    scales = list(Agency = c("ag1", "ag2", "ag3", "ag4")),
    settings = list(factors = list(n_iter = 20, seed = 2026)),
    decisions = list(
      factor_count = 1L,
      cfa_model = "Agency =~ ag1 + ag2 + ag3 + ag4",
      measurement_model = "proceed"
    )
  )

  report_file <- nomo_report(
    run,
    file = tempfile(fileext = ".html")
  )
  file.exists(report_file)
  DONTSHOW({unlink(report_file)})
}
#> Estimating factor-retention evidence for `Agency`...
#> Fitting the CFA model...
# }
```
