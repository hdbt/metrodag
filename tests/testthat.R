library(testthat)
library(metrodag)

if (isTRUE(as.logical(Sys.getenv("NOT_CRAN")))) {
  test_check("metrodag")
} else {
  # Cover the public workflows on CRAN: graph inputs, DAGitty code, DAGitty, ggdag and
  # tidygraph objects, examples and their seeded random graphs, diagnostics,
  # analysis views, causal safety, components, styles and the checks of their
  # arguments, compositions, export (paths, units, scale and keeping an
  # existing figure when an export fails), fitting a figure to a width, text
  # on arrows, the half-grid route pass, stored layouts and the messages for
  # common mistakes. Their exhaustive loops, and the full routing and
  # rendering regression suite, run with NOT_CRAN=true in GitHub CI.
  cran_tests <- c(
    "adjustment-views", "api-safety", "argument-checks", "causal-safety", "comparison-nudges", "components",
    "composition", "conventions", "crossing-input-regressions", "dagitty", "dagitty-code",
    "documentation-coverage",
    "diagnostics", "edge-labels", "examples", "export-path-scale-regressions", "fit",
    "ggdag-compatibility", "graph-inputs", "layout", "layout-cache", "node-groups",
    "route-resolution", "style", "tidygraph-compatibility", "user-errors",
    "waypoint-order-regressions", "wrap-generation-regressions"
  )
  # A misspelt name would silently drop its file from the selection.
  unknown <- cran_tests[!file.exists(file.path("testthat", paste0("test-", cran_tests, ".R")))]
  if (length(unknown))
    stop("`cran_tests` names files that do not exist: ", paste(unknown, collapse = ", "), call. = FALSE)
  test_check("metrodag", filter = paste0("^(", paste(cran_tests, collapse = "|"), ")$"))
}
