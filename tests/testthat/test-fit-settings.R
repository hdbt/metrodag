# The settings that fit_metro_dag() changes in a finished plot must draw what a
# new call with these settings draws, whatever was added to the plot.

# The SVG in which `plot` is exported, whatever problems it has.
.test_svg <- function(plot, width = 85) {
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file))
  suppressWarnings(save_metro_dag(file, plot, width = width, on_error = "warn"))
  readLines(file)
}

test_that("a changed plot draws what a new call with its settings draws", {
  skip_if_not_installed("svglite")
  headers <- paste("Rank", seq_along(unique(.test_fit_layout()$nodes$layer)))
  add <- function(p) p + ggplot2::labs(title = "A title", caption = "A caption") +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 8))
  same <- function(settings, ..., add = identity) {
    changed <- .metro_change_settings(add(.test_fit_plot(...)), settings)
    new <- add(do.call(.test_fit_plot, c(list(...), settings)))
    expect_identical(.test_svg(changed), .test_svg(new))
    for (name in c("metrodag_extent", "metrodag_codes", "metrodag_annotation_height"))
      expect_equal(attr(changed, name), attr(new, name), info = name)
  }
  same(list(row_spacing = 1.5), add = add)
  same(list(label_size = 2.5), rank_labels = headers)
  same(list(row_spacing = 2, label_size = 2.5, codes = "numbers"), legend = FALSE)
  down <- .test_layouts_by_direction(metrodag_examples("causal"))$down
  same(list(label_size = 2.5, codes = TRUE), layout = down, style = "metro", rank_labels = headers)
})

test_that("what was added to a plot stays where it would override an argument", {
  settings <- list(row_spacing = 1.5, label_size = 2.5, codes = "numbers")
  # A subtitle, a text size of the key and a scale of the caller's own.
  p <- suppressMessages(.test_fit_plot() + ggplot2::labs(subtitle = "Mine") +
    ggplot2::theme(legend.text = ggplot2::element_text(size = 6)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(add = 4)))
  changed <- .metro_change_settings(p, settings)
  expect_identical(changed$labels$subtitle, "Mine")
  expect_equal(changed$theme$legend.text$size, 6)
  expect_identical(changed$scales$get_scales("y")$expand, ggplot2::expansion(add = 4))
  # The subtitle of the adjustment set gives the codes.
  expect_match(.metro_change_settings(.test_fit_plot(), settings)$labels$subtitle, "Educational attainment \\([0-9]\\)")
  # Rows are not spread in coordinates of the caller's own, or down the page.
  fixed <- suppressMessages(.test_fit_plot(on_error = "warn") + ggplot2::coord_fixed(ratio = 1.2, clip = "off"))
  expect_false(.metro_own_coordinates(fixed))
  expect_true(.metro_own_coordinates(.test_fit_plot(row_spacing = 1.5)))
  down <- .test_fit_plot(layout = .test_layouts_by_direction(metrodag_examples("causal"))$down, on_error = "warn")
  for (plot in list(fixed, down)) {
    fitted <- suppressMessages(suppressWarnings(fit_metro_dag(plot, width = 85, label_size = NULL, codes = FALSE)))
    expect_identical(attr(fitted, "metrodag_fit")$row_spacing, 1)
  }
})

test_that("all panels of a comparison, its legend and its key have the settings", {
  skip_if_not_installed("svglite")
  views <- list(Crude = list(exposure = "X", outcome = "Y", unadjusted = TRUE),
    Adjusted = list(exposure = "X", outcome = "Y", adjusted = c("C", "S")))
  compared <- function(...) compare_metro_dags(.test_fit_layout(), views, labels = .test_fit_labels, ...)
  settings <- list(ncol = 1L, row_spacing = 1.5, label_size = 2.5, codes = "letters")
  expect_identical(.test_svg(.metro_change_settings(compared(), settings)), .test_svg(do.call(compared, settings)))
})
