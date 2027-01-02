# Manuscript-ready tables in APA style

Formats the evidence in a `nomologR` result as a table ready for a
thesis, dissertation, or manuscript, following APA 7 conventions: a bold
table number, an italic title, no vertical rules, and notes below the
table in the order general, specific, probability.

## Usage

``` r
nomo_apa_table(x, type = NULL, number = NULL, title = NULL, ...)
```

## Arguments

- x:

  A result object: `nomo_cfa`, `nomo_reliability`, `nomo_retest`,
  `nomo_validity`, `nomo_invariance`, or `nomo_network`.

- type:

  Which table to build. For `nomo_cfa`: `"loadings"`, `"fit"`, or
  `"factor_correlations"`. For `nomo_validity`: `"discriminant"` or
  `"convergent"`. For `nomo_network`: `"hypotheses"` or `"fit"`. Other
  objects have one table each, so `type` is left `NULL` for them; any
  other value is an error.

- number:

  Optional table number, printed in bold as "Table 1". Without one, the
  number line is left out, for the document to supply.

- title:

  Optional title, one string; a descriptive default is supplied.

- ...:

  Unused.

## Value

A `nomo_apa_table` object, which prints in the console and renders as a
formatted table, with its title and notes, when knitted. The fields to
read are:

- `number`: the table number, an integer, or `NULL` when none was given.

- `title`: the table title.

- `body`: a data frame of formatted cells, all character. Its column
  names are the column headings.

- `stub`: the name of the stub column, the first column of `body`, which
  says what each row describes.

- `notes`: a list of three character vectors, `general`, `specific`, and
  `probability`, the three kinds of APA table note in the order they are
  printed. Any of them may be empty.

- `source`: the class of the result the table was built from, such as
  `"nomo_cfa"`.

Headings, cells, and notes are written in Markdown, as pandoc reads it:
italics as `*p*` and a superscript as `^a^`. A name you gave, such as a
group's, is the exception: it is shown as written, whatever characters
it holds. Knitted to HTML, only italics and superscripts are read as
Markdown; other Markdown added to a table, such as `**bold**`, shows as
written. [`print()`](https://rdrr.io/r/base/print.html) shows the table
as aligned text under its number and title, with its notes, the italics
dropped, and a note marker written `(a)`; a table wider than the console
wraps its long headings and text cells, and names any column it still
cannot fit.

## Details

**Leading zeros follow the statistic, not the value.** APA 7 drops the
leading zero for statistics that cannot exceed 1. So *p* values,
correlations, reliability coefficients, and CFI are written `.95`, while
TLI, RMSEA, SRMR, and heterotrait-monotrait ratios keep it, `0.95`,
because each can exceed 1. Standardized loadings and standardized path
coefficients are written without the zero, `.82`, as APA's own sample
tables write them. A standardized value of 1 or more, as in an improper
(Heywood) solution, keeps its integer digit, `1.04`. Unstandardized
estimates keep the zero.

***p* values.** A *p* cell gives the exact value to three decimals,
`.015`. Below .001 it reads `<.001`, and a value that would round to 1
reads `>.999`, written without a space as APA writes them in tables.
Running text and notes keep the spaces, "*p* \< .001".

**Minus signs.** A negative number in a cell or a note is written with a
true minus sign (U+2212), as APA sets it, not a hyphen: `-.12` becomes
the minus sign followed by `.12`. Only a hyphen that starts a number
changes, so "Tucker-Lewis" and a range such as "1-2" keep theirs, and
the stub and the names of groups, in a column or a note, are left as
written. The returned table holds the minus sign whatever the locale.
[`print()`](https://rdrr.io/r/base/print.html) shows a hyphen instead in
a session whose locale is not UTF-8, and in a document being knitted to
PDF. A knitted table keeps the minus sign in HTML and Word, and writes
it as TeX math for a PDF. The console printouts of the results
themselves, their decision logs, and their numeric columns keep the
hyphen.

**No verdicts.** Table notes keep the package's reference-value
language. No cell reads PASS or FAIL, and fit indices are not labeled
good or poor.

**Notes say what the table shows.** The general note defines each
abbreviation, gives the estimator and the number of cases analyzed, says
when full-information maximum likelihood handled missing values, and
says when the chi-square is a scaled test statistic and the fit indices
are robust or scaled values. For a network's hypotheses it also defines
each evidence label the table shows, such as "Concordant", and each
prediction is given with the region it names. An interval's heading
carries its level, such as "90% CI" for a reliability interval
bootstrapped at that level. A cell left empty is an em dash, explained
in the note; a cell that does not apply, such as the change in fit of
the first invariance model, is blank. Specific notes, marked with
superscript letters, name the parameters a partial invariance model
frees, the hypotheses specified post hoc, the estimates whose interval
is the equivalence interval a
[`negligible()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md)
prediction is judged on, and the estimates on another scale than the
rest. A correlation the model fixes, such as the zero correlations of a
bifactor model, is not tabled as an estimate. Degrees of freedom that
are not whole, as for a mean- and variance-adjusted test, are given to
two decimals. When the solution did not pass lavaan's admissibility
check, as with a negative variance estimate, the note of a CFA,
reliability, or validity table says so; its values are shown as
estimated.

**Discriminant evidence without the Fornell-Larcker matrix.** For a
`nomo_validity` result, the `"discriminant"` table gives each pair of
constructs one row: the latent correlation with its 95% confidence
interval (Rönkkö & Cho, 2022), and the heterotrait-monotrait ratios
HTMT2 (Roemer et al., 2021) and HTMT (Henseler et al., 2015) when they
were computed, with their bootstrap intervals when
[`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
was asked for them. It does not print the correlation matrix with the
square root of AVE on its diagonal, because that comparison often misses
discriminant-validity problems (Henseler et al., 2015). AVE is
convergent evidence and has its own `"convergent"` table.

**Knitting.** In an R Markdown or Quarto document the table renders as a
table with its number, title, and notes, ruled as APA sets a table: a
rule above it, one beneath the column headings, and one below it, and
none between rows. Knitted to HTML, the table is written as HTML with
its own style sheet, so the rules hold in any HTML document, whatever
its theme. Knitted to Word or PDF, each column's share of the page
follows its widest entry. Knitted to PDF, the Greek letters and math
symbols are written as TeX math, so the default `pdflatex` engine
compiles them.

**Word.** A Word document draws a table's rules from its reference
document's table style, and pandoc's default draws only the rule beneath
the headings. The package ships a reference document whose table style
draws all three APA rules and nothing between rows; it is otherwise
pandoc's default, and
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
uses it for a Word report. To use it in your own document, name it as
the reference document in the YAML header:

    output:
      word_document:
        reference_docx: !expr system.file("rmarkdown", "nomo-apa-reference.docx", package = "nomologR")

or in R:

    rmarkdown::word_document(reference_docx = system.file(
      "rmarkdown", "nomo-apa-reference.docx", package = "nomologR"
    ))

Every table in the document then takes these rules. A reference document
of your own, such as a journal's, can be given the same rules by editing
its "Table" style in Word.

The rules come from the *Publication Manual of the American
Psychological Association* (7th ed.), checked against Purdue OWL's APA 7
guides. Journal-specific templates are out of scope.

**Stability.** The `type` values and the structure of the returned
object follow the stability policy in
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md).
Formatting may still be corrected where it departs from APA style, with
the correction described in NEWS.

## References

American Psychological Association. (2020). *Publication manual of the
American Psychological Association* (7th ed.).
[doi:10.1037/0000165-000](https://doi.org/10.1037/0000165-000)

Fornell, C., & Larcker, D. F. (1981). Evaluating structural equation
models with unobservable variables and measurement error. *Journal of
Marketing Research, 18*(1), 39-50.
[doi:10.2307/3151312](https://doi.org/10.2307/3151312)

Green, S. B., & Yang, Y. (2009). Reliability of summed item scores using
structural equation modeling: An alternative to coefficient alpha.
*Psychometrika, 74*(1), 155-167.
[doi:10.1007/s11336-008-9099-3](https://doi.org/10.1007/s11336-008-9099-3)

Henseler, J., Ringle, C. M., & Sarstedt, M. (2015). A new criterion for
assessing discriminant validity in variance-based structural equation
modeling. *Journal of the Academy of Marketing Science, 43*(1), 115-135.
[doi:10.1007/s11747-014-0403-8](https://doi.org/10.1007/s11747-014-0403-8)

Roemer, E., Schuberth, F., & Henseler, J. (2021). HTMT2–An improved
criterion for assessing discriminant validity in structural equation
modeling. *Industrial Management & Data Systems, 121*(12), 2637-2650.
[doi:10.1108/IMDS-02-2021-0082](https://doi.org/10.1108/IMDS-02-2021-0082)

Rönkkö, M., & Cho, E. (2022). An updated guideline for assessing
discriminant validity. *Organizational Research Methods, 25*(1), 6-47.
[doi:10.1177/1094428120968614](https://doi.org/10.1177/1094428120968614)

## See also

Other guided workflow and reporting:
[`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md),
[`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md),
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md),
[`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md),
[`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md),
[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)

## Examples

``` r
model <- '
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
'
cfa <- nomo_cfa(model, data = lavaan::HolzingerSwineford1939)

nomo_apa_table(cfa, "loadings", number = 1)
#> <nomo_apa_table> Manuscript table in APA style
#> 
#> Table 1
#> Standardized Factor Loadings
#> ----------------------------
#> Item  visual  textual  speed
#> ----------------------------
#> x1       .77
#> x2       .42
#> x3       .58
#> x4                .85
#> x5                .86
#> x6                .84
#> x7                       .57
#> x8                       .72
#> x9                       .67
#> ----------------------------
#> Note. Standardized loadings from a confirmatory factor analysis. Estimated
#> with maximum likelihood (ML); N = 301. Blank cells are loadings fixed to zero
#> by the model.
#> 
#> See x$body for the cells and knitr::knit_print(x) for the table a knitted
#> document renders.
nomo_apa_table(cfa, "fit", number = 2)
#> <nomo_apa_table> Manuscript table in APA style
#> 
#> Table 2
#> Model Fit
#> -----------------------------------------------------------------------
#> Model                 χ²  df      p  CFI   TLI     RMSEA [90% CI]  SRMR
#> -----------------------------------------------------------------------
#> Measurement model  85.31  24  <.001  .93  0.90  0.09 [0.07, 0.11]  0.07
#> -----------------------------------------------------------------------
#> Note. CFI = comparative fit index; TLI = Tucker-Lewis index; RMSEA = root mean
#> square error of approximation; CI = confidence interval; SRMR = standardized
#> root mean square residual. Estimated with maximum likelihood (ML); N = 301.
#> Fit indices are reported as evidence, not against fixed cutoffs.
#> 
#> See x$body for the cells and knitr::knit_print(x) for the table a knitted
#> document renders.
nomo_apa_table(nomo_reliability(cfa), number = 3)
#> <nomo_apa_table> Manuscript table in APA style
#> 
#> Table 3
#> Reliability Estimates
#> -------------------
#> Construct    ω    α
#> -------------------
#> visual     .61  .63
#> textual    .89  .88
#> speed      .69  .69
#> -------------------
#> Note. ω = coefficient omega; α = coefficient alpha. Estimated with maximum
#> likelihood (ML); N = 301. Coefficient alpha assumes equal loadings and is
#> reported alongside omega for comparison with published work.
#> 
#> See x$body for the cells and knitr::knit_print(x) for the table a knitted
#> document renders.
```
