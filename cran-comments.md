## Update

This is an update of metrodag 0.3.0, which CRAN published on 2026-12-19.

Version 0.4.0 adds one function, `fit_metro_dag()`, and new arguments to
existing functions. It draws arrows with fewer crossings, refuses to export
figures that would mislead their readers, and fixes bugs found since 0.3.0. No
exported function or argument was removed. Some figures change as a result;
NEWS.md lists how under "Changes to figures".

The title has changed from "Monotone Schematic Layouts for Directed Acyclic
Graphs" to "Publication-Ready Causal Diagrams in a Metro-Map Style", because the
new one says what the package is for. The Description field is unchanged.

Imports now require igraph 2.0.1 and gtable 0.3.4 or later. systemfonts and
rlang are new in Suggests: the package calls systemfonts only behind
`requireNamespace()`, and one test calls rlang behind
`skip_if_not_installed()`.

## R CMD check results

[win-builder R-devel, on the submitted tarball: n errors | n warnings | n notes]

* [Keep if R-devel reports it] Possibly misspelled words in
  DESCRIPTION: "DAGs" abbreviates directed acyclic graphs; Sugiyama, Tagawa,
  Toda and Textor are authors of the cited papers; "et al." belongs to a
  citation.

The check takes [n] minutes on win-builder. Two things keep it short: CRAN runs
a selection of the tests, described under "Tests", and the four vignettes write
no figure files while R CMD check re-builds them. They still run all of their
code there, and the built vignettes in the tarball have all their figures.

## Test environments

* Local: Windows 11, R 4.5.1 (x86_64-w64-mingw32), ggplot2 4.0.3.
  `R CMD check --as-cran` on the built tarball, with the remote CRAN incoming
  checks and the PDF manual: [n errors | n warnings | n notes]. ggdag and
  tidygraph are not installed there, so the check ran with
  `_R_CHECK_FORCE_SUGGESTS_=false` and their tests skip.
* GitHub Actions, on the release commit: every job passed with
  0 errors | 0 warnings. R 4.1 gave 1 note (suggested packages deliberately
  not installed); the other jobs gave no notes. [These are the results of
  2026-12-29. Run the jobs again on the day of submission.]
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
styles, compositions, fitting and export) and the main routing checks. Slow
parts of these files, such as loops over every direction and file format, are
skipped there. The complete regression suite, which includes a geometry
snapshot of the drawings, runs when `NOT_CRAN=true` is set.
testthat runs the test files in parallel with its default of two worker
processes, so the tests use at most two cores.

The code, examples, tests and vignettes use the optional packages dagitty,
ggdag, tidygraph, svglite, systemfonts and patchwork only behind
`requireNamespace()` or `skip_if_not_installed()`, and one test uses rlang
behind `skip_if_not_installed()`. knitr and rmarkdown build the vignettes; the
tests that knit documents skip without them.

## Random numbers

`metrodag_examples("random")` generates a random DAG from its `seed`
argument with R's default generator, whatever generator the session uses,
and restores the caller's random-number state, generator included, on exit.

## Downstream dependencies

There are currently no downstream dependencies for this package.
