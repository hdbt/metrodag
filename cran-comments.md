## Resubmission

metrodag is not yet on CRAN. Version 0.3.0 was submitted on 2026-11-25.
This version, 0.3.1, supersedes it; please review 0.3.1 in its place.
[If CRAN has replied about 0.3.0, say here how 0.3.1 responds.]

Version 0.3.1 fixes problems found since 0.3.0 and adds no new functions.
Among the fixes, layouts with `align` and the "metro" line colours no longer
depend on the collation locale, node names such as 100000 are no longer
written as "1e+05", and EPS export without Cairo now works. Unrecognised
values in an igraph `role` vertex attribute or a tidygraph `role` column,
which were drawn as observed without a message, now give a warning, as do
node names that differ only by white space at their ends and over-adjustment
in `highlight_paths(paths = "biasing")`. The only new dependency is rlang in
Suggests, which one test calls behind `skip_if_not_installed()`.

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.
* [Keep if the incoming checks report it] Possibly misspelled words in
  DESCRIPTION: "DAGs" abbreviates directed acyclic graphs; Sugiyama, Tagawa,
  Toda and Textor are authors of the cited papers; "et al." belongs to a
  citation. The Description field is unchanged since 0.3.0.

## Test environments

* Local: Windows 11, R 4.5.1 (x86_64-w64-mingw32), ggplot2 4.0.3.
  `R CMD check --as-cran` on the built tarball, with the remote CRAN incoming
  checks and the PDF manual: 0 errors, 0 warnings, and besides the new
  submission one note, "unable to verify current time", from the check's
  clock lookup on that machine. ggdag and tidygraph are not installed there,
  so the check ran with `_R_CHECK_FORCE_SUGGESTS_=false` and their tests
  skip. The full regression suite with `NOT_CRAN=true`: [full suite results].
* GitHub Actions, on the release commit: [results]
  * `R CMD check --as-cran` with the full regression suite (`NOT_CRAN=true`):
    Ubuntu latest with R release, and with R oldrel-1, ggplot2 3.4.4 and
    patchwork 1.2.0; Windows latest and macOS latest (arm64, with XQuartz)
    with R release.
  * `R CMD check --as-cran` with the CRAN incoming checks and the CRAN test
    selection: Ubuntu latest with R-devel.
  * `R CMD check --as-cran` with the CRAN test selection and only the packages
    in Depends and Imports (and testthat) installed, as in the noSuggests
    checks, without the vignettes: Ubuntu latest with R release.
  * `R CMD check` with the CRAN test selection on R 4.1, the declared minimum,
    with packages from a CRAN snapshot of 2024-02-15 (ggplot2 3.4.4) and only
    the packages in Depends and Imports (and testthat) installed, without the
    vignettes: Ubuntu 22.04.
* win-builder: R-devel [results].

## Tests

On CRAN, `tests/testthat.R` runs a selection of test files that covers
the public workflows (graph inputs, examples, analysis views, diagnostics,
styles, compositions and export) and the main routing checks. The complete
regression suite, which includes a geometry snapshot of the drawings, runs
when `NOT_CRAN=true` is set.
testthat runs the test files in parallel with its default of two worker
processes, so the tests use at most two cores.

The code, examples, tests and vignettes use the optional packages dagitty,
ggdag, tidygraph, svglite and patchwork only behind `requireNamespace()` or
`skip_if_not_installed()`, and one test uses rlang behind
`skip_if_not_installed()`. knitr and rmarkdown build the vignettes; the tests
that knit documents skip without them.

## Random numbers

`metrodag_examples("random")` generates a random DAG from its `seed`
argument with R's default generator, whatever generator the session uses,
and restores the caller's random-number state, generator included, on exit.

## Downstream dependencies

There are currently no downstream dependencies for this package.
