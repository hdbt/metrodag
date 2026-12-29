# Notes for coding agents

metrodag is an R package that draws causal DAGs as publication figures in a
metro-map style. Human contributor guidance is in `CONTRIBUTING.md`; the
design history and release steps are in `DEVELOPMENT.md`. This file lists what
an automated agent needs most often.

## Commands

Run from the repository root.

```sh
Rscript -e 'devtools::document()'          # after editing roxygen comments
R CMD INSTALL .
cd tests && Rscript --no-init-file testthat.R                     # CRAN selection, ~2 min
cd tests && NOT_CRAN=true TESTTHAT_CPUS=4 Rscript --no-init-file testthat.R   # full suite, ~8 min
R CMD build . && R CMD check --as-cran metrodag_*.tar.gz
Rscript -e 'pkgdown::build_site(devel = FALSE, preview = FALSE)'  # site in _site/, incl. llms.txt
Rscript data-raw/annotated_gallery.R       # regenerate gallery after geometry changes
```

Tests run against the installed package, so reinstall before running them.
The CRAN test selection is the `cran_tests` list in `tests/testthat.R`; add a
new test file there only if it is fast and covers a public workflow. Put the
slow parts of these files after `skip_on_cran()` or behind `.test_on_cran()`:
CRAN allows a check about ten minutes.

## Invariants

- **Deterministic layout.** The same graph and arguments must give the same
  geometry on every platform. No unseeded randomness; `metrodag_examples()`
  must preserve the caller's RNG state.
- **Annotations never change geometry.** Roles, labels, styles, estimands,
  node groups and text on arrows are drawn on a fixed layout; they must not
  move nodes or routes.
- **A stored layout is identical to a new one.** `layout_metro_dag()` keeps
  recent layouts for the session. Anything new that can change a layout
  belongs in `.metro_layout_key()` (`R/layout-cache.R`). The tests compute
  every layout, except in `test-layout-cache.R`.
- **Nothing causal is inferred.** Roles come only from the caller; plotting
  never runs dagitty checks implicitly.
- **Fail loudly on export.** `save_metro_dag()` refuses to write a figure that
  cannot fit every arrow and station, whose text runs off the page, or that
  has a label nearer another station than its own, an arrow that touches a
  station it does not belong to, text on an arrow without a clear place,
  characters that the device is certain to lose, or a legend over the drawing,
  unless `on_error = "warn"`.
- **ggplot2 >= 3.4.0 is supported.** Run the CRAN selection against ggplot2
  3.4.4 before merging (see `CONTRIBUTING.md`).
- **Layout tests assert invariants** (crossings, bends, clearances,
  identities) rather than exact coordinates where possible.

## Documentation

- The README, the `?metrodag` help page (`R/metrodag-package.R`) and the
  pkgdown home page (`pkgdown/index.md`) are the summary documentation. pkgdown
  builds the site's `llms.txt` from the home page plus the reference and
  article indexes in `_pkgdown.yml`.
- `tests/testthat/test-documentation-coverage.R` checks that the README and
  the help page name every exported function and no unexported one, and runs
  the README and home page code. `R CMD check` skips the README and home page
  tests because `.Rbuildignore` drops those files; the Ubuntu release CI job
  runs them from the checkout with `METRODAG_SOURCE_TESTS=true`, which turns a
  missing file into a failure. Update these files when the API changes.
- README links must be absolute URLs: many repository files are excluded from
  the source package by `.Rbuildignore`.
- Add a bullet of one to three sentences to `NEWS.md` for user-visible changes.
  Put measurements and reasons in `DEVELOPMENT.md`.
