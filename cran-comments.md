## Resubmission

TODO (maintainer, before submission): fill the two paragraphs marked TODO
below from win-builder (R-devel) and the macOS builder, and delete this one. If a later
version than 1.0.1 is submitted, change the version in the next paragraph and
the figures.

This is a resubmission. nomologR is not on CRAN yet. Version 0.3.0 was
reviewed on 2026-10-08 and returned with two requests, which are answered
below. This submission is version 1.0.1. Version 1.0.0, the package's first
stable release, was published on GitHub and R-universe first; 1.0.1 fixes what
two audits of it found. Development went on while
0.3.0 was under review; `NEWS.md` lists the changes.

> Please ensure that your functions do not write by default or in your
> examples/vignettes/tests in the user's home filespace (including the
> package directory and getwd()). [...] Please omit any default path in
> writing functions.

* `nomo_report()` is the only function in the package that writes a file
  outside `tempdir()`. In 0.3.0 its `file` argument had the default
  `"nomologR-report.html"`, a path in the working directory. The default is
  removed: `file` is required, and `nomo_report()` stops with an error that
  names the argument when it is not given. An existing file is replaced only
  with `overwrite = TRUE`.
* Examples, tests, and vignettes write only under `tempdir()`. The
  `nomo_report()` example writes to `tempfile()`. Tests create their files
  and directories with `tempfile()`, `withr::local_tempfile()`, or
  `withr::local_tempdir()`. The vignette that renders reports writes them to
  a directory it creates under `tempdir()` and removes at its end.
* The test suite sets its default graphics device to one with no file
  (`grDevices::pdf(file = NULL)`), so a plot drawn by a test cannot create
  `Rplots.pdf`.

> Please do not modify the .GlobalEnv.

* In 0.3.0, `nomo_factors()` and `nomo_split()` saved the user's
  `.Random.seed` before setting a seed and put it back on exit with `assign()`
  and `rm()` on `.GlobalEnv`. That code is removed. The four functions that
  take a seed now set it with `withr::with_seed()`, and withr is in `Imports`:
  `nomo_factors()`, `nomo_split()`, `nomo_power_simulate()` (new since 0.3.0),
  and `nomo_reliability()`.
* `nomo_reliability()` had no such code of its own. It passes its `ci_seed`
  to `lavaan::bootstrapLavaan()` as `iseed`, and that call now runs inside
  `withr::with_seed()` as well, so the user's random-number state is put back
  whatever the installed version of lavaan does, also when the bootstrap
  fails.
* The package's functions name neither `.GlobalEnv` nor `globalenv()`, and
  none calls `set.seed()`, `assign()`, or `rm()`. The report template is
  evaluated in a new environment whose parent is the base environment
  (`new.env(parent = baseenv())`). Every `<<-` in the package sets a variable
  of an enclosing function.
* No test calls `assign()` or `rm()` on the global environment any more. The
  tests of the restore run inside `withr::with_seed()` and compare the
  random-number state read before a seeded call with the state read after it.
  A session that has no random-number state is tested in a fresh R process.
  Test fixtures that simulate data are still seeded with `set.seed()`, as are
  the simulated data in two examples (`nomo_hierarchical()`, `nomo_retest()`).
* A test now fails if a file in `R/` names `.GlobalEnv`, calls `set.seed()`,
  uses `globalenv()` for anything but the parent of a new environment, or uses
  `<<-` on a variable that no enclosing function holds.

## R CMD check results

`R CMD check --as-cran` on version 1.0.1, R 4.6.2:

* win-builder (R release): 0 errors, 0 warnings, 1 note (new submission, with
  the words below).
* GitHub Actions, Windows Server, `NOT_CRAN` unset: 0 errors, 0 warnings, 1 note
  (new submission).
* GitHub Actions, Ubuntu, `NOT_CRAN` unset: 0 errors, 0 warnings, 2 notes. The
  second, "Examples with CPU time > 2.5 times elapsed time", comes from that
  machine's multi-threaded OpenBLAS; with `OPENBLAS_NUM_THREADS=1` it is not
  given. No example starts parallel workers.

TODO (maintainer, before submission): add win-builder's R-devel result line.

* This is a new submission.
* win-builder lists possibly misspelled words in DESCRIPTION. Cronbach, Meehl,
  Hehman, and Pek are surnames of the authors cited there (Cronbach & Meehl,
  1955; Flake, Pek, & Hehman, 2017). "Nomological" is the technical term, as in
  a nomological network, that the package is named for. All are spelled
  correctly.

## Test environments

* win-builder: R 4.6.2, Windows Server 2022: as above.
* GitHub Actions, `--as-cran` with `NOT_CRAN` unset: Windows Server and Ubuntu,
  R 4.6.2, as above.
* GitHub Actions, with all tests: macOS, Windows, and Ubuntu with R 4.6.2;
  Ubuntu with R-devel, R 4.5 (oldrel), and R 4.5.0, the minimum version; and
  Ubuntu with the minimum versions declared in `Imports`: Status OK.
* R-hub, R-devel: Linux, Windows, and macOS (arm64): Status OK.

TODO (maintainer, before submission): add win-builder (R-devel) and, if its
server answers, the macOS builder.

## Notes for the reviewer

* Check time. Tests that fit many models (simulations, full guided workflows,
  and rendered reports) are skipped on CRAN with `testthat::skip_on_cran()`,
  and so are tests that replace a function of another package for the length
  of the test. They run in continuous integration, whose coverage job fails
  when a line in `R/` is not covered. Tests that check the package against
  lavaan's own estimates run on CRAN.
  On the released version every line in `R/` was covered.
  The whole check took 7.7 and 10.4 minutes in two runs on Windows (tests 3.1
  and 4.2, vignettes 1.6 and 2.0) and 7.0 on Ubuntu (tests 2.7, vignettes 1.3).
  On win-builder (R release) the tests took 4.1 minutes, the vignettes 1.8, and
  the examples 0.5; the whole check took about 9.
* Examples. Every exported function has examples that run in the ordinary
  check, except `nomo_report()` and `nomo_revise()`, whose examples are
  wrapped whole in `\donttest{}`. The first renders a report, which needs
  pandoc. The second runs a guided workflow twice, once for the parent and
  once for the revision, and no smaller call shows it. The other examples in
  `\donttest{}` follow a quick example that runs, and show slower uses: a
  Monte Carlo simulation, bootstrap intervals, ordered indicators with
  polychoric correlations, partial and longitudinal invariance, a model
  comparison, a replication in split samples, a composite corrected for its
  unreliability, and the later steps of a guided workflow. Each is fully
  runnable, and all pass under `--run-donttest`.
* Files. `nomo_report()` is the only function that writes a file outside
  `tempdir()`, and only when given a path: its `file` argument is required
  and has no default.
* Random numbers. Each of the four functions that take a seed sets it with
  `withr::with_seed()`, which leaves the user's random-number state as it was.
  The package's own code does not write to the global environment.

## Downstream dependencies

None: this is a new package.
