# Messages for common mistakes that no other test reaches. The file is part
# of the CRAN selection, so keep it fast.

.user_errors_plot <- function() metro_dag(data.frame(from = c("C", "C", "X"),
  to = c("X", "Y", "Y")), exposure = "X", outcome = "Y", labels = FALSE, legend = FALSE)

test_that("a missing optional package is named with what it is needed for", {
  p <- .user_errors_plot()
  testthat::local_mocked_bindings(.metro_has_namespace = function(package) FALSE,
    .package = "metrodag")
  dagitty <- "Install the optional 'dagitty' package to import DAGitty graphs or check adjustment sets."
  expect_error(check_metro_adjustment(p, adjusted = "C"), dagitty, fixed = TRUE)
  expect_error(highlight_paths(p), dagitty, fixed = TRUE)
  # The class alone decides how a graph is read, so these stand-ins need
  # neither package.
  expect_error(metro_dag(structure(list(), class = "dagitty")), dagitty, fixed = TRUE)
  expect_error(layout_metro_dag(structure(list(), class = "tidy_dagitty")),
    "Install the optional 'ggdag' package to import tidy_dagitty objects.", fixed = TRUE)
})

test_that("the adjustment check asks for an exposure and an outcome", {
  skip_if_not_installed("dagitty")
  edges <- data.frame(from = c("C", "C", "X"), to = c("X", "Y", "Y"))
  message <- "Specify at least one exposure and outcome for the total-effect check."
  expect_error(check_metro_adjustment(edges, outcome = "Y", adjusted = "C"), message, fixed = TRUE)
  expect_error(check_metro_adjustment(edges, exposure = "X", adjusted = "C"), message, fixed = TRUE)
})

test_that("diagnostics refuse an output path or filename", {
  p <- .user_errors_plot()
  message <- "Diagnostics do not accept an output path or filename."
  expect_error(diagnose_metro_dag(p, filename = "figure.pdf"), message, fixed = TRUE)
  expect_error(diagnose_metro_dag(p, path = tempdir()), message, fixed = TRUE)
})

test_that("an export that cannot stage its figure keeps the existing file", {
  # Where the directory name has a percent sign, the figure is drawn in the
  # session's temporary directory and then copied beside the target. Drawing
  # nothing leaves nothing to copy.
  directory <- paste0(tempfile(), "%03d")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  file <- file.path(directory, "figure.pdf")
  original <- charToRaw("existing figure")
  writeBin(original, file)
  p <- .user_errors_plot()
  testthat::local_mocked_bindings(.metro_draw_collected = function(...) invisible(NULL),
    .package = "metrodag")
  expect_error(save_metro_dag(file, p, width = 85),
    "Could not stage the completed figure in the output directory.", fixed = TRUE)
  expect_identical(readBin(file, "raw", n = 100L), original)
  expect_identical(list.files(directory, all.files = TRUE, no.. = TRUE), "figure.pdf")
})
