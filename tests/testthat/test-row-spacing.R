# `row_spacing` draws the rows of a finished layout further apart or closer
# together. The layout, and everything measured in millimetres, stays as it is.

.test_rows_layout <- .test_once(function() layout_metro_dag(metrodag_examples("causal")))
.test_rows_plot <- function(...) metro_dag(.test_rows_layout(), ...)
.test_size <- function(p, ...) diagnose_metro_dag(p, ...)$dimensions

# Station centres of a drawing without annotations, in the units of its SVG.
.test_station_centres <- function(p, width = 120) {
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  save_metro_dag(file, p, width = width)
  circles <- .svg_primitives(file, "circle")
  value <- function(key) as.numeric(sub(sprintf(".* %s='([^']*)'.*", key), "\\1", circles))
  cbind(x = value("cx"), y = value("cy"))
}

test_that("row_spacing moves the rows apart and leaves the layout alone", {
  skip_if_not_installed("svglite")
  plain <- .test_rows_plot(labels = FALSE)
  spread <- .test_rows_plot(labels = FALSE, row_spacing = 1.5)
  expect_identical(attr(spread, "metrodag_layout"), attr(plain, "metrodag_layout"))
  # Stations keep their ranks to the hundredth of a point; their rows are 1.5
  # times as far apart.
  at <- .test_station_centres(plain); wide <- .test_station_centres(spread)
  expect_equal(nrow(at), 6L)
  expect_equal(wide[, "x"], at[, "x"], tolerance = 1e-3)
  expect_gt(diff(range(at[, "y"])), 0)
  expect_equal(wide[, "y"] - wide[1L, "y"], 1.5 * (at[, "y"] - at[1L, "y"]), tolerance = 1e-3)
  # The room above and below the drawing stays the same, so the height grows
  # by the rows alone.
  heights <- vapply(c(1, 1.5, 2), function(k)
    .test_size(.test_rows_plot(labels = FALSE, row_spacing = k), width = 120)[["height"]], numeric(1))
  expect_gt(heights[2L], heights[1L] + 5)
  # A PDF page measures a whole number of points, 0.35 mm each.
  expect_lt(abs(diff(diff(heights))), 0.8)
  # The default draws what it drew before the argument existed.
  expect_equal(.test_station_centres(.test_rows_plot(labels = FALSE, row_spacing = 1)), at)
  expect_identical(plain$coordinates$ratio, 1)
})

test_that("rows are the ranks of a vertical drawing, and one row has none to spread", {
  layouts <- .test_layouts_by_direction(metrodag_examples("causal"))
  size <- lapply(layouts, function(l) vapply(c(0.7, 1), function(k)
    .test_size(metro_dag(l, labels = FALSE, row_spacing = k), width = 100), numeric(2)))
  for (d in .test_directions) {
    expect_equal(unname(size[[d]]["width", ]), c(100, 100), tolerance = 0.01, info = d)
    expect_lt(size[[d]]["height", 1L], size[[d]]["height", 2L])
  }
  expect_equal(size$up, size$down)
  expect_equal(size$left, size$right)
  # Ranks 0.7 times as far apart shorten a vertical figure far more than
  # its few rows shorten a horizontal one.
  shorter <- function(d) size[[d]]["height", 2L] - size[[d]]["height", 1L]
  expect_gt(shorter("down"), 2 * shorter("right"))
  # At 180 mm the height of a chain is its own, not the 45 mm minimum.
  chain <- layout_metro_dag(metrodag_examples("chain"))
  expect_equal(diff(range(chain$nodes$y)), 0)
  expect_equal(.test_size(metro_dag(chain, labels = FALSE, row_spacing = 2), width = 180),
    .test_size(metro_dag(chain, labels = FALSE), width = 180))
})

test_that("every function that draws a layout takes row_spacing", {
  layout <- .test_rows_layout()
  ratio <- function(p) p$coordinates$ratio
  expect_identical(ratio(plot_metro_dag(layout, row_spacing = 1.5)), 1.5)
  expect_identical(ratio(metro_dag(metrodag_examples("fork"), row_spacing = 1.5)), 1.5)
  expect_identical(ratio(ggplot2::autoplot(layout, row_spacing = 1.5)), 1.5)
  views <- list(Crude = list(exposure = "X", outcome = "Y", unadjusted = TRUE),
    Adjusted = list(exposure = "X", outcome = "Y", adjusted = c("C", "S")))
  compared <- compare_metro_dags(layout, views, labels = FALSE, row_spacing = 1.5)
  expect_identical(unname(vapply(compared$plots, ratio, numeric(1))), c(1.5, 1.5))
  expect_gt(.test_size(compared)[["height"]],
    .test_size(compare_metro_dags(layout, views, labels = FALSE))[["height"]] + 5)
  # Rank headers are placed on the same axis.
  headed <- .test_rows_plot(labels = FALSE, row_spacing = 1.5,
    rank_labels = as.character(seq_along(unique(layout$nodes$layer))))
  expect_identical(nrow(diagnose_metro_dag(headed, width = 120)$issues), 0L)
  skip_if_not_installed("dagitty")
  adjusted <- .test_rows_plot(exposure = "X", outcome = "Y", adjusted = "C", row_spacing = 1.5)
  expect_identical(ratio(highlight_paths(adjusted, paths = "open")), 1.5)
})

test_that("row_spacing has to be one positive number", {
  for (value in list(0, -1, "2", c(1, 2), NULL, TRUE))
    expect_error(.test_rows_plot(row_spacing = value), "`row_spacing` must be a positive number.",
      fixed = TRUE)
  for (value in list(NA_real_, Inf))
    expect_error(.test_rows_plot(row_spacing = value), "`row_spacing` must be a finite positive number.",
      fixed = TRUE)
  expect_error(.test_rows_plot(rowspacing = 2), "Did you mean `row_spacing`?", fixed = TRUE)
})

test_that("wider rows are advised only where they give a crowded drawing room", {
  # A panel of 79 x 56 mm in a figure 85 mm wide, with 6 x 14 mm of titles
  # and margins around it.
  config <- list(rows = TRUE, row_spacing = 1, limiting = "width",
    figure_size = c(85, 70), available = c(79, 56), export = list(automatic_height = TRUE))
  with <- function(...) utils::modifyList(config, list(...))
  expect_identical(.metro_wider_rows(config, c(79, 56)), 1.5)
  expect_identical(local({
    old <- options(OutDec = ","); on.exit(options(old))
    .metro_rows_advice(1.5)
  }), "spread the rows (`row_spacing = 1.5`)")
  expect_identical(.metro_wider_rows(with(row_spacing = 0.8), c(79, 56)), 1.5)
  expect_identical(.metro_wider_rows(with(row_spacing = 1.5), c(79, 56)), 2)
  expect_null(.metro_wider_rows(with(row_spacing = 2), c(79, 56)))
  # An automatic height stops at 220 mm, which leaves this panel 206 mm.
  expect_identical(.metro_wider_rows(with(available = c(79, 156), figure_size = c(85, 170)),
    c(79, 156)), 1.3)
  expect_null(.metro_wider_rows(with(available = c(79, 186), figure_size = c(85, 200)), c(79, 186)))
  # A height given by the caller stays: 106 mm leave room, 61 mm do not.
  given <- list(automatic_height = FALSE)
  expect_identical(.metro_wider_rows(with(available = c(79, 106), figure_size = c(85, 120),
    export = given), c(79, 56)), 1.5)
  expect_null(.metro_wider_rows(with(available = c(79, 61), figure_size = c(85, 75),
    export = given), c(79, 56)))
  # Two rows of panels share the 220 mm: (220 - 12 - 4) / 2 - 14 = 88 mm each.
  stacked <- list(columns = 2L, rows = 2L, gap = 4, legend = 12, panels = 4L)
  expect_identical(.metro_wider_rows(with(comparison = stacked), c(79, 56)), 1.5)
  expect_identical(.metro_wider_rows(with(comparison = stacked, available = c(79, 66),
    figure_size = c(85, 80)), c(79, 66)), 1.3)
  # Not where the height limits the panel, in a vertical drawing or one with
  # a single row, or in a panel that does not know its figure's size.
  expect_null(.metro_wider_rows(with(limiting = "height"), c(79, 56)))
  expect_null(.metro_wider_rows(with(rows = FALSE), c(79, 56)))
  expect_null(.metro_wider_rows(config[setdiff(names(config), "figure_size")], c(79, 56)))
  expect_null(.metro_wider_rows(config[setdiff(names(config), "rows")], c(79, 56)))
})

test_that("only horizontal drawings with several rows and their own coordinates ask for wider rows", {
  asks <- function(p) {
    built <- ggplot2::ggplot_build(p)
    panel <- Find(function(g) inherits(g, "metrodag_grob"),
      unlist(lapply(ggplot2::ggplot_gtable(built)$grobs, function(g)
        if (inherits(g, "gTree")) c(list(g), g$children, unlist(lapply(g$children, function(k)
          if (inherits(k, "gTree")) k$children), recursive = FALSE)) else list(g)), recursive = FALSE))
    panel$config$rows
  }
  layouts <- .test_layouts_by_direction(metrodag_examples("causal"))
  expect_identical(vapply(layouts, function(l) asks(metro_dag(l)), logical(1)),
    c(down = FALSE, up = FALSE, right = TRUE, left = TRUE))
  expect_false(asks(metro_dag(metrodag_examples("chain"))))
  p <- .test_rows_plot(row_spacing = 1.5)
  expect_true(asks(p))
  # Coordinates added later replace the ones that row_spacing sets.
  expect_false(asks(suppressMessages(p + ggplot2::coord_equal(clip = "off"))))
  expect_false(asks(suppressMessages(p + ggplot2::coord_cartesian(clip = "off"))))
})

test_that("crowded labels at one column suggest wider rows, which draw them clear", {
  # Drawn on base pdf(), with the same font metrics everywhere.
  testthat::local_mocked_bindings(.metro_cairo_available = function() FALSE, .package = "metrodag")
  labels <- c(U = "Childhood circumstances", C = "Educational attainment", S = "Smoking history",
    X = "Physical activity", M = "Systolic blood pressure", Y = "Cardiovascular disease")
  report <- function(spacing = 1, ...) {
    p <- .test_rows_plot(labels = labels, exposure = "X", outcome = "Y", row_spacing = spacing)
    issues <- diagnose_metro_dag(p, ..., device = "pdf")$issues
    issues[startsWith(issues$type, "label_"), ]
  }
  advised <- report(width = 85)
  expect_gt(nrow(advised), 0L)
  expect_true(all(endsWith(advised$message,
    "Increase the export width, spread the rows (`row_spacing = 1.5`), or shorten labels.")))
  expect_true(all(startsWith(advised$suggestion,
    "Increase width/height, spread the rows (`row_spacing = 1.5`), shorten labels, or ")))
  expect_identical(nrow(report(1.5, width = 85)), 0L)
  # A given height that leaves no room for wider rows gets the advice it had.
  height <- .test_size(.test_rows_plot(labels = labels, exposure = "X", outcome = "Y"),
    width = 85, device = "pdf")[["height"]]
  fixed <- report(width = 85, height = height + 1)
  expect_gt(nrow(fixed), 0L)
  expect_false(any(grepl("row_spacing", c(fixed$message, fixed$suggestion), fixed = TRUE)))
  expect_true(all(endsWith(fixed$message, "Increase the export width or shorten labels.")))
})

test_that("an arrow too close to a station suggests wider rows only if they clear it", {
  # A straight arrow A -> B, eight steps long, and a station C beside its
  # middle. At 40 mm a row is about 1.8 mm, and the arrow needs 2.1 mm.
  graph <- igraph::graph_from_data_frame(data.frame(from = "A", to = "B"),
    vertices = c("A", "B", "C"))
  layout <- layout_metro_dag(graph)
  layout$edges <- layout$edges[1L, , drop = FALSE]
  layout$edges$segment <- 1L
  layout$edges$bend <- FALSE
  layout$edges[c("x", "y", "xend", "yend")] <- list(0, 0, 8, 0)
  layout$nodes$x <- layout$nodes$label_x <- c(0, 8, 4)
  report <- function(rows, ...) {
    layout$nodes$y <- layout$nodes$label_y <- c(0, 0, rows)
    diagnose_metro_dag(metro_dag(layout, labels = FALSE, ...), width = 40)
  }
  close <- report(1)$issues
  expect_identical(close$type, "edge_station")
  expect_true(endsWith(close$message, " wide, spread the rows (`row_spacing = 1.5`), or reduce `node_size`."))
  expect_identical(close$suggestion,
    "Increase the export width, spread the rows (`row_spacing = 1.5`), or reduce node_size.")
  expect_true(report(1, row_spacing = 1.5)$ok)
  # Half a row away, or on the arrow, C needs more than that.
  for (rows in c(0.5, 0)) {
    closer <- report(rows)$issues
    expect_identical(closer$type, "edge_station")
    expect_false(grepl("row_spacing", paste(closer$message, closer$suggestion), fixed = TRUE))
    expect_false(report(rows, row_spacing = 1.5)$ok)
  }
})
