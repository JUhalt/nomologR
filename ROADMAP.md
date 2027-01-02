# nomologR Roadmap

> **Mission:** Make rigorous construct validation easier to learn,
> easier to execute, and easier to defend.
>
> `nomologR` is a guided, evidence-based workflow for empirical scale
> development and construct validation. It coordinates established R
> engines (primarily `psych`, `EFAtools`, `lavaan`, and `semTools`)
> while adding transparent diagnostics, literature-linked explanations,
> decision logging, and theory-aware guidance.
>
> **Audience:** graduate students (master’s and doctoral) learning these
> techniques, the faculty who teach and advise them, and researchers who
> apply them.
>
> **Core principle:** Flag, explain, and document. Never silently
> delete.

**Current stable release:**
[1.1.0](https://github.com/JUhalt/nomologR/releases/tag/v1.1.0) (January
2, 2027), GPL-3.0-only — the first minor release after 1.0.0, on GitHub
and R-universe; see [v1.1.0](#v110--stability-intervals-and-fit-cutoffs)
below. It follows
[1.0.1](https://github.com/JUhalt/nomologR/releases/tag/v1.0.1)
(December 21, 2026), a patch release that fixes the findings of two
audits, submitted to CRAN the same day; see
[v1.0.1](#v101--patch-release-and-first-cran-version) below. It follows
[1.0.0](https://github.com/JUhalt/nomologR/releases/tag/v1.0.0)
(November 21, 2026), the joint stable release with `contentvalidR`
([\#53](https://github.com/JUhalt/nomologR/issues/53)), released the
same day as `contentvalidR` 1.0.0, and the first release under the
stability policy in
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md).
It adds the methods of the gap review
([\#129](https://github.com/JUhalt/nomologR/issues/129)) and the fixes
of the audit before the freeze
([\#145](https://github.com/JUhalt/nomologR/issues/145)); see
[v1.0.0](#v100--joint-stable-release-with-contentvalidr) below. It
follows [0.9.0](https://github.com/JUhalt/nomologR/releases/tag/v0.9.0)
(September 28, 2026), the last minor release before 1.0.0, which
redesigned console output, plots, and report tables, recorded in
[`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
how practice changed, added the teaching and content-review articles and
APA tables for validity evidence, and named the returned fields in every
help page;
[0.3.0](https://github.com/JUhalt/nomologR/releases/tag/v0.3.0)
(September 26, 2026), the first release submitted to CRAN, which CRAN
returned on 2026-10-08 with two requests, both since met;
[0.2.1](https://github.com/JUhalt/nomologR/releases/tag/v0.2.1)
(September 23, 2026); and
[0.2.0](https://github.com/JUhalt/nomologR/releases/tag/v0.2.0)
(September 19, 2026). The earlier
[0.1.0](https://github.com/JUhalt/nomologR/releases/tag/v0.1.0) release
(September 9, 2026) keeps its original MIT license. **Next release:** a
1.x release. Its candidates, all additive apart from one fix, are under
[1.x](#id_1x--modern-extensions) below. **Distribution:**
[R-universe](https://juhalt.r-universe.dev), which builds each GitHub
release. The package is not on CRAN yet: CRAN returned `v0.3.0` with two
requests, both since met
([\#39](https://github.com/JUhalt/nomologR/issues/39)), and 1.0.1 was
submitted on 2026-12-21
([\#175](https://github.com/JUhalt/nomologR/issues/175)); see
[v1.0.1](#v101--patch-release-and-first-cran-version) below.

The complete v0.1 milestone specifications, exit gates, and
certification records are preserved verbatim in
[`dev/roadmap-v0.1-record.md`](https://github.com/JUhalt/nomologR/blob/master/dev/roadmap-v0.1-record.md).
Those records are historical; they are not new verification results.

------------------------------------------------------------------------

## 1. Package Boundary

The JUhalt measurement/design ecosystem should remain intentionally
modular:

- **`contentvalidR`** — conceptual/content evidence before or during
  item development: construct definition, item generation,
  substantive/content validity, expert/sorter judgments.
- **`nomologR`** — empirical measurement and construct-validity
  evidence: item/data audit, dimensionality, EFA, CFA, reliability,
  convergent/discriminant evidence, measurement invariance, and
  theory-specified nomological networks.
- **`solomonR`** — Solomon four-group experimental design analysis:
  pretest sensitization, treatment effects, combination procedures,
  robust alternatives.

### Natural handoff

`contentvalidR` → `nomologR` → substantive/experimental research  
`solomonR` is invoked only when the substantive study uses a Solomon
four-group design.

### Partners, and a separate project

`nomologR` and `contentvalidR` are partners: one workflow from content
review to empirical validation, joined by the handoff
([\#46](https://github.com/JUhalt/nomologR/issues/46)). They are kept on
the same page about the handoff before and after 1.0, released 1.0.0
together ([\#53](https://github.com/JUhalt/nomologR/issues/53)), and
move major versions together whenever the shared contract changes.
`solomonR` is a separate project: it takes no part in the handoff or the
joint release, and neither package depends on it. \*\*\* \## 2. Design
Principles

Every public function and report should follow these principles.

1.  **Measurement before structure.**
2.  **Evidence accumulates; validity is not a single test.**
3.  **Cutoffs are reference points, not universal laws.**
4.  **No automatic item deletion.**
5.  **Estimator/correlation choices must respect item type.**
6.  **Modification indices never authorize changes by themselves.**
7.  **Nomological evidence must begin with explicit theoretical
    expectations.**
8.  **A null prediction is not supported merely because p \> .05.**
9.  **Every recommendation should state why it was made.**
10. **Every consequential user decision should be recordable in a
    decision log.**
11. **The teaching layer should be separable from the statistical
    engine.**
12. **Reproducibility is a release requirement, not an optional
    feature.**
13. **Methods are research-backed and situated from historical to
    contemporary practice.** Historical techniques may appear as labeled
    context; they are never silently substituted for contemporary
    evidence.
14. **Teaching surfaces run on data with a known answer.** Examples and
    vignettes use the simulated teaching datasets so learners can
    compare evidence with the truth.

See [`VISION.md`](https://juhalt.github.io/nomologR/VISION.md) for the
audience, recommendation standard, and standard for methods.

------------------------------------------------------------------------

# v0.1.0 — Minimum Useful Construct-Validation Workflow

**Status:** Complete — released September 9, 2026 ([release
record](https://github.com/JUhalt/nomologR/releases/tag/v0.1.0);
closeout issues \#12–#16; release PR \#18; closeout PR \#21).

| Milestone | Scope | Functions |
|----|----|----|
| M0 | Foundation reset | — |
| M1 | Data and item audit | [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md), [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md) |
| M2 | Factor-retention evidence | [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md) |
| M3 | Exploratory factor analysis (Checkpoint A) | [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md) |
| M4 | Confirmatory factor analysis | [`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md), [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md), [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md) |
| M5 | Reliability and convergent/discriminant evidence (Checkpoint B) | [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md), [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md) |
| M6 | Theory-specified nomological network | [`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md), [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md) |
| M7 | Measurement invariance (Checkpoint C) | [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md), [`nomo_partial()`](https://juhalt.github.io/nomologR/reference/nomo_partial.md), [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md) |
| M8 | One-stop guided pipeline | [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md) |
| M9 | Reproducible report | [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md) |

Detailed scope, tests, coverage closeouts, and exit gates for each
milestone are in
[`dev/roadmap-v0.1-record.md`](https://github.com/JUhalt/nomologR/blob/master/dev/roadmap-v0.1-record.md).

------------------------------------------------------------------------

# v0.2.0 — Research-Backed, Usable Measurement Workflows

**Status:** Released September 19, 2026. Scope selected in
[\#22](https://github.com/JUhalt/nomologR/issues/22). Every Core
workstream shipped; six Planned workstreams moved to
[v0.2.1](https://github.com/JUhalt/nomologR/milestone/4) at
certification, each with its reason recorded on the issue.

**Goals.** Make `nomologR`:

1.  **useful to graduate students and researchers** applying
    scale-development and construct-validation techniques;
2.  **backed by research**, covering techniques from historical to
    contemporary practice with verifiable references; and
3.  **usable and informative**, with runnable examples, walkthroughs on
    data with known answers, and output that explains its reasoning.

**Core** workstreams must ship in v0.2.0. **Planned** workstreams are in
scope but may move to a later release with a recorded rationale. Each
issue records the user problem, historical-to-contemporary lineage,
estimand, assumptions and unsupported cases, validation plan, and exit
criteria.

## Core workstreams

[\#25](https://github.com/JUhalt/nomologR/issues/25) Learning
foundations — teaching datasets, runnable vignettes and examples, site
navigation (completed in
[\#41](https://github.com/JUhalt/nomologR/pull/41)).

[\#26](https://github.com/JUhalt/nomologR/issues/26) Research basis —
historical-to-contemporary methods documentation, verified references,
methods registry. References and the research-basis article shipped in
[\#41](https://github.com/JUhalt/nomologR/pull/41);
[`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md),
report-level citations of the methods a run used, and release-time DOI
verification completed the workstream.

[\#27](https://github.com/JUhalt/nomologR/issues/27) Model comparison —
[`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
for nested and non-nested measurement models.

[\#28](https://github.com/JUhalt/nomologR/issues/28) Revision lineage —
auditable revise-and-compare cycles in
[`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md).

[\#29](https://github.com/JUhalt/nomologR/issues/29) Bifactor and
higher-order measurement models —
[`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md)
structures and
[`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md)
indices.

[\#30](https://github.com/JUhalt/nomologR/issues/30) Replication-status
language for near-zero sign changes — a sign change is a reversal only
when both confidence intervals exclude zero on opposite sides.

[\#37](https://github.com/JUhalt/nomologR/issues/37) Release
certification, CRAN-readiness gate, and R-universe publication.

## Planned workstreams

[\#31](https://github.com/JUhalt/nomologR/issues/31) Human-readable
invariance local-strain labels (completed in
[\#41](https://github.com/JUhalt/nomologR/pull/41)).

[\#32](https://github.com/JUhalt/nomologR/issues/32) Missing-data
sensitivity across measurement stages. **Moved to v0.2.1; shipped
there.**

[\#33](https://github.com/JUhalt/nomologR/issues/33) Score guidance —
[`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
for sum and factor scores. **Moved to v0.2.1; shipped there.**

[\#34](https://github.com/JUhalt/nomologR/issues/34) Insufficient-effort
responding screen in
[`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md).
**Moved to v0.2.1; shipped there.**

[\#35](https://github.com/JUhalt/nomologR/issues/35) Manuscript-ready
tables and Word report output. **Moved to v0.2.1; shipped there.**

[\#36](https://github.com/JUhalt/nomologR/issues/36) Maintenance — test
organization, `nomo_run.R` modularization, minimum-dependency CI.

[\#40](https://github.com/JUhalt/nomologR/issues/40)
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
rendering from inside R Markdown or Quarto documents. **Moved to v0.2.1;
shipped there.**

[\#42](https://github.com/JUhalt/nomologR/issues/42) Optional parallel
bootstrap for reliability confidence intervals. **Moved to v0.2.1;
shipped there.**

## Suggested sequence

1.  **Foundations (done):** \#25 and \#31, with \#26 maintained
    alongside every later workstream.
2.  **Safe structure for revision work:** \#36 (done), then \#27 (done),
    then \#28 (done).
3.  **Broader measurement models and interpretation:** \#29 (builds on
    \#27) and \#30.
4.  **Usability extensions:** \#32, \#33, \#34, \#35, \#40, \#42 — moved
    to v0.2.1 at certification and shipped in 0.2.1.
5.  **Release:** \#37, including the license/version/date gate carried
    from \#22 and the CRAN-readiness gate.

## Deferred from v0.2 scope selection

Tracked for v0.3 scope selection in
[\#38](https://github.com/JUhalt/nomologR/issues/38), each with a
rationale: ESEM; longitudinal invariance; multiple-imputation
integration; bootstrap stability summaries; CFA/SEM sample-size and
power planning; criterion/predictive evidence beyond network outcomes;
and research proposal
[\#23](https://github.com/JUhalt/nomologR/issues/23) (model-specific fit
diagnostics). None were rejected.

------------------------------------------------------------------------

# v0.2.1 — Completing the v0.2 Workflow

**Status:** Released September 23, 2026 ([v0.2.1
milestone](https://github.com/JUhalt/nomologR/milestone/4)). The six
Planned workstreams moved at v0.2.0 certification all shipped, with
three workstreams opened during the cycle. Certification is recorded in
[\#70](https://github.com/JUhalt/nomologR/issues/70).

[\#40](https://github.com/JUhalt/nomologR/issues/40)
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
renders from inside R Markdown and Quarto documents.

[\#54](https://github.com/JUhalt/nomologR/issues/54) Full test coverage
of the
[`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
failure guards.

[\#56](https://github.com/JUhalt/nomologR/issues/56) Factor determinacy
and construct replicability in
[`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md),
reproducing Rodriguez, Reise, and Haviland (2016).

[\#33](https://github.com/JUhalt/nomologR/issues/33)
[`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md):
scores with Grice’s criteria and the parallel model that unit weighting
assumes.

[\#34](https://github.com/JUhalt/nomologR/issues/34) Careless-responding
indices in
[`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md),
reproducing Curran (2016).

[\#62](https://github.com/JUhalt/nomologR/issues/62) Disclosure of
relationships estimated between observed variables, naming
[`lavaan::sam()`](https://rdrr.io/pkg/lavaan/man/sam.html) and Skrondal
and Laake’s (2001) scoring design.

[\#42](https://github.com/JUhalt/nomologR/issues/42) Optional parallel
bootstrap for reliability intervals.

[\#35](https://github.com/JUhalt/nomologR/issues/35)
[`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
and Word output from
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md).

[\#32](https://github.com/JUhalt/nomologR/issues/32)
[`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md):
listwise deletion against FIML, or pairwise deletion for ordered
indicators.

[\#70](https://github.com/JUhalt/nomologR/issues/70) Release
certification and R-universe publication.

------------------------------------------------------------------------

# v0.3.0 — First CRAN Submission

**Status:** Released September 26, 2026 ([v0.3.0
milestone](https://github.com/JUhalt/nomologR/milestone/3)), with scope
selected on September 23, 2026, in
[\#38](https://github.com/JUhalt/nomologR/issues/38). The scope is
deliberately lean: v0.3.0 carries the first CRAN submission, so it
selects only what makes that submission complete, stable, and well
tested. Certification is recorded in
[\#75](https://github.com/JUhalt/nomologR/issues/75). CRAN returned the
submission on 2026-10-08 with two requests, recorded in
[\#39](https://github.com/JUhalt/nomologR/issues/39).

[\#39](https://github.com/JUhalt/nomologR/issues/39) First CRAN
submission; see
[Distribution](#distribution--r-universe-and-cran-after-100) below.
Spelling, URLs, build exclusions, and test time under CRAN conditions
were done for 0.3.0. CRAN returned it with two requests, both since met,
and \#39 was closed on 2026-11-20. The resubmission is
[\#175](https://github.com/JUhalt/nomologR/issues/175), listed under
v1.0.0.

[\#46](https://github.com/JUhalt/nomologR/issues/46) A `contentvalidR`
handoff reader. It is tested against stored producer fixtures from
contentvalidR 0.6.0 and 0.7.0, and neither package depends on the other.

[\#72](https://github.com/JUhalt/nomologR/issues/72) Restore full test
coverage after v0.2.1. Reviewing each uncovered line found four defects,
now fixed.

[\#73](https://github.com/JUhalt/nomologR/issues/73) The guided workflow
and report carry scores, careless-responding screens, missing-data
sensitivity, and APA tables.

[\#74](https://github.com/JUhalt/nomologR/issues/74) A written
API-stability and deprecation policy, which the joint 1.0 release
requires ([\#53](https://github.com/JUhalt/nomologR/issues/53)).

[\#75](https://github.com/JUhalt/nomologR/issues/75) Release
certification and CRAN submission.

# v0.9.0 — Before 1.0: Presentation, the Historical Record, and Teaching

**Status:** Released 2026-09-28, with the maintainer’s approval. It
carries the 1.0 scope selected in
[\#113](https://github.com/JUhalt/nomologR/issues/113) up to that date.

[\#89](https://github.com/JUhalt/nomologR/issues/89) Console output,
plots, and report tables redesigned.

[\#113](https://github.com/JUhalt/nomologR/issues/113) The historical
record in
[`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
and the research-basis timeline (#116, \#119); within-scale item review
(#123, \#127); APA tables for validity evidence (#124).

[\#60](https://github.com/JUhalt/nomologR/issues/60) “From content
review to empirical screening” and `nomo_demo_walkthrough` (#112);
“Teaching with nomologR” (#118).

[\#114](https://github.com/JUhalt/nomologR/issues/114) Returned fields
named in every help page (#115); `nomo_missing(fit)` (#122).

# v1.0.0 — Joint Stable Release with contentvalidR

**Status:** Released 2026-11-21, the same day as `contentvalidR` 1.0.0.
The release candidate was planned for 2026-11-24, together with
`contentvalidR`’s, or earlier if both packages were ready (date set by
the maintainer on 2026-11-20). Both packages tagged it `v1.0.0-rc.1` on
2026-11-21, and its tag was the interface freeze. 1.0.0 followed the
same day: the candidate with its version changed, tested against
`contentvalidR` 1.0.0’s handoffs. It is released on GitHub and
R-universe first. The CRAN submission came after that, with 1.0.1 on
2026-12-21, once the findings of the audit that 1.0.0 left open were
fixed (decided by the maintainer on 2026-11-21). The scope is set in
[\#113](https://github.com/JUhalt/nomologR/issues/113), where the
maintainer delegated decisions to what the literature says. On
2026-09-28 the maintainer asked that the gaps social-science scale
developers meet be closed before the candidate, starting with
reliability-corrected single indicators. The release sequence is in
[\#53](https://github.com/JUhalt/nomologR/issues/53).

1.0.0 is the stability promise in
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md).
After it, changes to existing behavior need a deprecation cycle, and
additions stay free. So anything that would change existing behavior was
decided before the freeze. Anything additive can wait for 1.x.

[\#60](https://github.com/JUhalt/nomologR/issues/60) The companion
article “From content review to empirical screening”, on the shared
walkthrough data.

[\#89](https://github.com/JUhalt/nomologR/issues/89) The presentation
pass for console output, plots, and reports. The output gallery reports
no faults across 35 console outputs and 33 plots.

[\#114](https://github.com/JUhalt/nomologR/issues/114) An API audit
before the freeze: returned fields named in every help page (#115), and
[`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
takes `fit` like the other post-fit functions (#122).

[\#113](https://github.com/JUhalt/nomologR/issues/113) The historical
record: when each method was introduced, and what replaced each
historical one, drawn into a timeline in the research-basis article
(#116, \#119).

[\#113](https://github.com/JUhalt/nomologR/issues/113) Decisions before
the freeze, made on the literature:

- Both returned flag vocabularies are kept; the display wording is
  already unified.
- With two or more declared scales, the item audit reads each item’s
  item-rest correlation within its own scale (#123).
- Declared keying stays as coded.
- [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)’s
  flag rule and
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)’s
  layouts become stable at the release candidate.

[\#113](https://github.com/JUhalt/nomologR/issues/113) APA tables for
convergent and discriminant evidence (#124).

[\#129](https://github.com/JUhalt/nomologR/issues/129) The gap review:
what social-science scale developers need before 1.0, each method taken
from its literature. All are additive.

Reliability-corrected single indicators for observed composites (#131).

Test-retest reliability, measurement error, and reliable change (#132).

Latent means as known-groups evidence (#133).

Common method variance: the comprehensive CFA marker technique (#134).

ESEM beside its CFA (#136).

Sample-size planning: RMSEA power and Monte Carlo power (#135).

Longitudinal measurement invariance and latent change (#137).

A scope note: every analysis assumes reflective measurement.

[\#175](https://github.com/JUhalt/nomologR/issues/175) The CRAN
resubmission. CRAN returned 0.3.0 on 2026-10-08 with two requests
([\#39](https://github.com/JUhalt/nomologR/issues/39), now closed): no
default write paths, and no changes to the global environment. Both are
met. The version submitted, on 2026-12-21, is 1.0.1 (see
[v1.0.1](#v101--patch-release-and-first-cran-version)). The resubmission
is 1.0.0 or later, after its release on GitHub and R-universe, on the
maintainer’s go-ahead. It waited until every finding of the audit
([\#145](https://github.com/JUhalt/nomologR/issues/145)) that 1.0.0 left
open was fixed, so that the first version CRAN accepts has none of them
(decided 2026-11-21).

[\#53](https://github.com/JUhalt/nomologR/issues/53) Release candidates,
fixtures from contentvalidR’s RC, the compatibility table, and a
same-day release with release notes linking each other. The candidate
was tagged `v1.0.0-rc.1` in both packages on 2026-11-21, and its
fixtures and then 1.0.0’s were tested before each tag; both READMEs give
their side of the compatibility table, with the walkthrough-sort handoff
as the shared example. Both packages number a candidate the same way
(decided 2026-09-28): DESCRIPTION `0.99.0` and a git tag `v1.0.0-rc.N`,
as a tag only, with no GitHub release, so R-universe does not publish
it. 1.0.0 itself is a GitHub release, which R-universe builds; the CRAN
submission follows it, on the maintainer’s go-ahead (decided
2026-11-16). Nothing merges unless CI is green, R CMD check gives no
NOTE, and every file in `R/` is at 100% line coverage as covr 4.0.0
counts it (decided 2026-11-20).

# v1.0.1 — Patch Release and First CRAN Version

**Status:** Released 2026-12-21
([\#184](https://github.com/JUhalt/nomologR/pull/184)). 1.0.1 is the
version submitted to CRAN, on 2026-12-21, on the maintainer’s go-ahead
([\#175](https://github.com/JUhalt/nomologR/issues/175)). Every change
fits a 1.0.x patch under the stability policy in
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md):
no estimate changes, and an analysis that said nothing about a problem
now says so. 1.0.0 stays on GitHub for R 4.2 to 4.4.

[\#145](https://github.com/JUhalt/nomologR/issues/145) The findings of
the audit before the freeze that 1.0.0 left open: APA table formatting,
with the minus sign `contentvalidR` uses; cases in printouts; one plot
design for global fit; citations, with each factor-score reference
credited to the work that states it.

[\#183](https://github.com/JUhalt/nomologR/issues/183) The fresh audit
of 1.0.0: help pages, articles and README, and use on real data. 53 of
its 54 findings are fixed in 1.0.1. The issue stays open for the last:
the README names CRAN as an install route once CRAN accepts the package.

[\#185](https://github.com/JUhalt/nomologR/issues/185) R 4.5.0 or later,
the minimum for every R package by the same maintainer (decided
2026-12-20), with a CI job on R 4.5.0.

Release on GitHub and R-universe. The submission is tracked in
[\#175](https://github.com/JUhalt/nomologR/issues/175).

Progress bars for long runs were prepared for 1.0.1 and moved to the 1.x
candidates ([\#186](https://github.com/JUhalt/nomologR/issues/186))
under the rule for scope creep: they are a new feature, and 1.0.1
answers the audit’s finding with messages that say when a long step
starts. They were merged on `master` on 2026-12-24
([\#188](https://github.com/JUhalt/nomologR/pull/188)) and released in
1.1.0.

# v1.1.0 — Stability, Intervals, and Fit Cutoffs

**Status:** Released 2027-01-02 on GitHub and R-universe. It is not
submitted to CRAN while 1.0.1 is there. Everything is additive under the
stability policy in
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md),
apart from how some numbers and tables print and one fix.

Bootstrap stability of the number of factors and the EFA structure,
[`nomo_stability()`](https://juhalt.github.io/nomologR/reference/nomo_stability.md)
([\#196](https://github.com/JUhalt/nomologR/issues/196)).

Bootstrap intervals for HTMT2 and HTMT in
[`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
([\#203](https://github.com/JUhalt/nomologR/issues/203)).

Model-specific fit cutoffs,
[`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md),
for continuous items
([\#23](https://github.com/JUhalt/nomologR/issues/23)).

Bayesian CFA beside ML,
[`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md),
with prior sensitivity and the posterior probability of predicted factor
correlations ([\#192](https://github.com/JUhalt/nomologR/issues/192)).

Progress bars for long runs
([\#186](https://github.com/JUhalt/nomologR/issues/186)).

Tables on a narrow console follow one rule shared with `contentvalidR`
([\#198](https://github.com/JUhalt/nomologR/issues/198)).

Fit indices print with two decimals, and changes in fit with three
([\#201](https://github.com/JUhalt/nomologR/pull/201)).

With `smooth = TRUE`, a singular correlation matrix is always smoothed
([\#205](https://github.com/JUhalt/nomologR/pull/205)).

# 1.x — Modern Extensions

**Status:** Candidates for releases after 1.0.0, all additive apart from
one fix ([\#207](https://github.com/JUhalt/nomologR/issues/207)). They
were deferred from v0.3.0
([\#38](https://github.com/JUhalt/nomologR/issues/38)) and again from
1.0.0 ([\#113](https://github.com/JUhalt/nomologR/issues/113)). None was
rejected. Candidates are not commitments until selected. ESEM,
longitudinal invariance, and sample-size planning moved into 1.0.0 with
the gap review ([\#129](https://github.com/JUhalt/nomologR/issues/129)),
which also added formative models, measurement invariance by alignment,
latent interactions, and multitrait-multimethod models to this list.
What was finished since is under
[v1.1.0](#v110--stability-intervals-and-fit-cutoffs).

Multiple-imputation integration
([\#195](https://github.com/JUhalt/nomologR/issues/195)).
[`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
covers listwise, FIML, and pairwise sensitivity meanwhile.

No HTMT value for a pair of constructs with two items that no case
answered together
([\#207](https://github.com/JUhalt/nomologR/issues/207)), a fix.

Criterion/predictive evidence beyond network outcomes.

IRT as a complementary item-level framework, and DIF.

Content-validity evidence as informative priors
([\#49](https://github.com/JUhalt/nomologR/issues/49)), stage 3 of the
Bayesian plan in [\#192](https://github.com/JUhalt/nomologR/issues/192);
it starts with the simulation study whose design is posted in \#49. Also
Bayesian estimates for the directed paths of
[`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
which
[`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md)
leaves out.

Additional equivalence/SESOI functionality beyond v0.1’s
researcher-specified negligible regions. No SESOI is invented by the
package.

Formative (causal-indicator) measurement models. Until then, the scope
note in Get started says why the reflective tools do not apply to them.

Measurement invariance across many groups by alignment.

Latent interactions.

Multitrait-multimethod models.

------------------------------------------------------------------------

# Distribution — R-universe, and CRAN after 1.0.0

Stable releases are published as GitHub releases.
[R-universe](https://juhalt.r-universe.dev) builds each release, usually
within a few hours.

`v0.2.0` certification
([\#37](https://github.com/JUhalt/nomologR/issues/37)) includes a
CRAN-readiness gate: `R CMD check --as-cran` clean on win-builder, the
macOS builder, and R-hub; long-running tests skipped on CRAN; fast
examples and vignettes.

First CRAN submission with `v0.3.0`
([\#39](https://github.com/JUhalt/nomologR/issues/39), closed
2026-11-20). Decision recorded September 15, 2026: submitting after the
v0.2 functions have been used on R-universe avoids repeated CRAN
resubmissions while the API is still growing. CRAN returned 0.3.0 on
2026-10-08 with two requests: no default write paths, and no changes to
the global environment. Both are met.

CRAN resubmission with 1.0.0 or later
([\#175](https://github.com/JUhalt/nomologR/issues/175)); 1.0.1 was
submitted on 2026-12-21, and the box is ticked when CRAN accepts it.
Decision recorded 2026-11-16: 1.0.0 is released on GitHub and R-universe
first, and the CRAN submission follows it, on the maintainer’s go-ahead.
On 2026-11-21 the maintainer added that it waits until every open
finding of the audit before the freeze
([\#145](https://github.com/JUhalt/nomologR/issues/145)) is fixed. The
cran-conditions workflow checks each pull request and each push to
`master` as CRAN does, with `NOT_CRAN` unset, and reports how long the
check takes; `cran-comments.md` takes its figures from it.

------------------------------------------------------------------------

# Long-Term Research Program

Potential research contributions arising from `nomologR` itself:

1.  **Decision stability**
    - How often do common scale-development heuristics lead researchers
      to different item sets?
2.  **Cutoff sensitivity**
    - How sensitive are substantive conclusions to common loading, AVE,
      HTMT, and fit-index cutoffs?
    - Model-specific CFA fit cutoffs with reproducible simulation
      provenance ([\#23](https://github.com/JUhalt/nomologR/issues/23)),
      following McNeish and Wolf (2023),
      [doi:10.1037/met0000425](https://doi.org/10.1037/met0000425), are
      merged as
      [`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md),
      which is experimental. This extends the teaching layer; it is not
      an automatic validity verdict.
3.  **Nomological concordance**
    - Develop formal summaries of how well an empirical structural
      network matches an a priori theoretical network.
4.  **Researcher degrees of freedom**
    - Quantify the decision tree generated by item removal, residual
      correlations, estimator choices, and model respecification.
5.  **Bayesian nomological evidence**
    - Posterior probability that predicted path direction/magnitude
      satisfies a prespecified theoretical region.
6.  **Teaching outcomes**
    - Test whether guided `nomologR` reports improve methodological
      understanding relative to conventional software output.

------------------------------------------------------------------------

# Development Workflow / Checkpoint Discipline

For every workstream:

1.  Open an issue defining scope, historical-to-contemporary lineage,
    and exit criteria.

2.  Implement on a feature branch.

3.  Add tests before or alongside substantive code, including
    known-answer checks on teaching or simulated data.

4.  Add DOI-verified references and update the reference documentation,
    relevant vignette, and [research
    basis](https://juhalt.github.io/nomologR/articles/research-basis.html)
    article.

5.  Run:

    ``` r

    devtools::document()
    devtools::test()
    devtools::check()
    ```

6.  Push and require GitHub Actions to pass.

7.  Review API/output for teaching clarity.

8.  Merge only after exit criteria are satisfied.

9.  Update `NEWS.md` and check off roadmap items.

10. Tag a release candidate when appropriate.

## Rule for scope creep

A feature may enter the current release only if it is necessary for: -
statistical correctness, - reproducibility, - documentation, - or the
release’s stated goals.

Otherwise it goes into the next-version candidate list.

------------------------------------------------------------------------

# Definition of Success

`nomologR` succeeds if a graduate student or applied researcher can
start with a candidate measure and finish with:

- a defensible measurement model,
- transparent evidence about reliability and construct validity,
- a theory-specified nomological network,
- a record of every important analytic decision,
- reproducible R code,
- an understanding of where each method came from and what current
  research recommends,
- and an explanation of **why** each step was taken.

The package should make the process cleaner without making it more
automatic than the science allows.
