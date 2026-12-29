# The room beside thin right and left drawings: .metro_fit_padding() and
# .metro_fill_padding() in R/export.R.

.side_edges <- data.frame(from = c("C", "C", "X"), to = c("X", "Y", "Y"))
.side_layout <- .test_once(function() layout_metro_dag(.side_edges))
.side_labels <- c(C = "Socioeconomic position", X = "Physical activity", Y = "Cardiovascular disease")
.side_plot <- function(..., labels = .side_labels) metro_dag(.side_layout(), labels = labels, ...)
# The same plot with five units beside the drawing, set by a scale.
.side_five <- function(p) suppressMessages(p + ggplot2::scale_y_continuous(expand = ggplot2::expansion(add = 5)))

# The grid units that a plot has above and below its drawing (`y`), or on its
# left and right (`x`), in a figure `width` mm wide. An infinite `height`
# asks for the room that the labels need; NULL is the automatic height.
.side_units <- function(p, width = 90, height = Inf, axis = "y") {
  grDevices::pdf(NULL, width = 10, height = 10)
  on.exit(grDevices::dev.off(), add = TRUE)
  expand <- .metro_prepare_plot(p, width, height = height)$plot$scales$get_scales(axis)$expand
  expect_identical(expand[2L], expand[4L])
  expand[2L]
}

test_that("thin right and left drawings have the room beside them that their labels need", {
  # Labels on one line need less than the two units of other drawings.
  short <- c(C = "Age", X = "Diet", Y = "Stroke")
  expect_identical(.side_units(.side_plot(labels = short), 180), 2)
  expect_identical(.side_units(.side_plot(labels = short), 180, axis = "x"), 5)
  units <- .side_units(.side_plot())
  expect_gt(units, 2)
  # Longer labels, larger stations and nudged labels need more, and labels
  # above any number of lines keep the five units at most.
  long <- sub("^", "Moderate to severe ", .side_labels); names(long) <- names(.side_labels)
  expect_gt(.side_units(.side_plot(labels = long)), units)
  expect_gt(.side_units(.side_plot(node_size = 6)), units)
  expect_gt(.side_units(.side_plot(label_nudge = list(C = c(0, -3)))), units)
  expect_identical(.side_units(.side_plot(labels = c(C = paste(1:12, collapse = "\n"), X = "X", Y = "Y"))), 5)
  # The room in millimetres does not depend on the distance between rows.
  expect_equal(1.5 * .side_units(.side_plot(row_spacing = 1.5)), units)
  left <- metro_dag(.side_edges, direction = "left", labels = .side_labels)
  expect_identical(.side_units(left), units)
  # A figure is at least 45 mm tall, and the labels get what that leaves.
  expect_gt(.side_units(.side_plot(), height = NULL), units)
})

test_that("other drawings keep their padding", {
  down <- metro_dag(.side_edges, direction = "down", labels = .side_labels)
  expect_identical(c(.side_units(down), .side_units(down, axis = "x")), c(5, 5))
  wide <- metro_dag(metrodag_examples("causal"))
  expect_identical(c(.side_units(wide), .side_units(wide, axis = "x")), c(2, 5))
  p <- .side_plot()
  expect_identical(.side_units(suppressMessages(p + ggplot2::coord_flip())), 5)
  # A scale sets its own padding, unless it is given that of the plot.
  three <- ggplot2::scale_y_continuous(expand = ggplot2::expansion(add = 3))
  expect_identical(.side_units(suppressMessages(p + three)), 3)
  upside <- ggplot2::scale_y_reverse(expand = ggplot2::layer_scales(p)$y$expand)
  expect_identical(.side_units(suppressMessages(p + upside)), .side_units(p))
  # Layers that widen the drawing do not change the room beside it.
  expect_equal(.side_units(p + ggplot2::annotate("point", x = 1, y = 9)), .side_units(p))
})

test_that("a tall page draws a thin drawing as five units do, and a short one draws it larger", {
  skip_if_not_installed("svglite")
  draw <- function(p, height) {
    file <- tempfile(fileext = ".svg")
    on.exit(unlink(file), add = TRUE)
    svglite::svglite(file, width = 120 / 25.4, height = height / 25.4)
    tryCatch(print(p), finally = grDevices::dev.off())
    readLines(file, warn = FALSE)
  }
  stations <- function(svg) {
    x <- as.numeric(sub(".* cx='([^']*)'.*", "\\1", grep("<circle ", svg, value = TRUE, fixed = TRUE)))
    diff(range(x))
  }
  p <- .side_plot(); five <- .side_five(p)
  expect_identical(draw(p, 160), draw(five, 160))
  expect_gt(stations(draw(p, 60)), 1.2 * stations(draw(five, 60)))
  # In between, the drawing is as wide as the page allows and has the room
  # that is left.
  height <- mean(c(diagnose_metro_dag(p, 120)$dimensions[["height"]], diagnose_metro_dag(five, 120)$dimensions[["height"]]))
  units <- .side_units(p, 120, height)
  expect_true(units > .side_units(p, 120, NULL) && units < 5)
  expect_equal(stations(draw(p, height)), stations(draw(five, 160)), tolerance = 1e-3)
})

test_that("exports of thin drawings are shorter and keep their labels clear", {
  skip_if_not_installed("svglite")
  p <- .side_plot(exposure = "X", outcome = "Y", adjusted = "C", estimand = "Total effect")
  for (width in c(85, 120, 180)) {
    report <- diagnose_metro_dag(p, width)
    expect_identical(nrow(report$issues), 0L, info = width)
    expect_lt(report$dimensions[["height"]], 0.85 * diagnose_metro_dag(.side_five(p), width)$dimensions[["height"]])
  }
  # Nothing comes between the labels and the title but their usual distance:
  # the plot's margin of 5 mm, or 14 points.
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  save_metro_dag(file, p, width = 85)
  text <- .svg_text_bounds(file)$text
  value <- function(pattern, lines) as.numeric(sub(pattern, "\\1", lines))
  top <- value(".* y='([^']+)'.*", text) - 0.75 * value(".*font-size: *([0-9.]+)px.*", text)
  labels <- grepl(paste(unlist(strsplit(.side_labels, " ")), collapse = "|"), text)
  subtitle <- text[grepl("Adjusted for", text, fixed = TRUE)]
  expect_gt(min(top[labels & text != subtitle]), value(".* y='([^']+)'.*", subtitle) + 14)
})

test_that("a legend on the left or right of a thin drawing, or inside it, keeps its room", {
  skip_if_not_installed("svglite")
  beside <- .side_plot(exposure = "X", outcome = "Y", adjusted = "C", style = metro_style(legend_position = "right"))
  # Three keys of 16 mm need more height than the labels do, and less than
  # the five units give. The export would stop if a key were off the page.
  tall <- beside + ggplot2::theme(legend.key.height = grid::unit(16, "mm"))
  report <- diagnose_metro_dag(tall, 180)
  expect_identical(nrow(report$issues), 0L)
  expect_gt(report$panels$height, 3 * 16 - 0.5)
  expect_lt(report$dimensions[["height"]], diagnose_metro_dag(.side_five(tall), 180)$dimensions[["height"]])
  expect_gt(.side_units(tall, 180, NULL), .side_units(beside, 180, NULL))
  # Even taller ones get the five units, and on a page of a given height the
  # legend does not make the drawing smaller.
  taller <- beside + ggplot2::theme(legend.key.height = grid::unit(40, "mm"))
  expect_identical(.side_units(taller, 180, NULL), 5)
  expect_identical(.side_units(taller, 180, 50), .side_units(beside, 180, 50))
  # A legend inside the panel may stand in the room beside the drawing.
  inside <- if (utils::packageVersion("ggplot2") < "3.5.0") ggplot2::theme(legend.position = c(0.1, 0.9)) else
    ggplot2::theme(legend.position = "inside", legend.position.inside = c(0.1, 0.9))
  expect_identical(.side_units(beside + inside, 180), 5)
})

test_that("the room beside a drawing sets no width, unless an axis stands there", {
  grDevices::pdf(NULL, width = 10, height = 10)
  on.exit(grDevices::dev.off(), add = TRUE)
  plots <- list(.side_plot(exposure = "X", outcome = "Y", style = metro_style(legend_position = "right")),
    .side_plot() + ggplot2::theme(axis.text.y = ggplot2::element_text()))
  expect_identical(vapply(plots, function(p) .metro_axis_beside(ggplot2::ggplotGrob(p)), NA), c(FALSE, TRUE))
  # Without such an axis, a plot is not built again once its room is known,
  # and comes out as if it were.
  prepared <- function() lapply(plots, function(p) {
    made <- .metro_prepare_plot(p, 120)
    list(grid::convertWidth(made$table$widths, "mm", valueOnly = TRUE), made$plot$labels,
      made$plot$scales$get_scales("y")$expand, attr(made$plot, "metrodag_extent"))
  })
  once <- prepared()
  testthat::local_mocked_bindings(.metro_axis_beside = function(table) TRUE, .package = "metrodag")
  expect_identical(prepared(), once)
})

test_that("the panels of a comparison have the same room", {
  views <- compare_metro_dags(.side_layout(), labels = .side_labels, ncol = 2,
    views = list(Crude = list(exposure = "X", outcome = "Y"),
      `Adjusted for socioeconomic position in childhood and in adult life` = list(exposure = "X", outcome = "Y", adjusted = "C")))
  grDevices::pdf(NULL, width = 10, height = 10)
  on.exit(grDevices::dev.off(), add = TRUE)
  units <- function(height) {
    measured <- .metro_measure_comparison(views, 180, height)
    room <- vapply(measured$plots, function(p) p$scales$get_scales("y")$expand[2L], numeric(1))
    expect_identical(room[[1L]], room[[2L]])
    c(room[[1L]], measured$height)
  }
  automatic <- units(NULL)
  expect_true(automatic[1L] > 2 && automatic[1L] < 5)
  # A tall page gives back the five units and does not change the height at
  # which the comparison would be exported.
  expect_equal(units(200), c(5, automatic[2L]))
  expect_gt(units(automatic[2L] + 8)[1L], automatic[1L])
})
