# Text on arrows (`edge_labels`): how it is given, that it moves nothing, that
# it stands clear of everything else in the drawing, and that an export stops
# where it has no such place.

.arrow_text_edges <- data.frame(from = c("X", "X", "M", "C", "C", "C"), to = c("M", "Y", "Y", "X", "M", "Y"))
.arrow_text_layout <- .test_once(function() layout_metro_dag(.arrow_text_edges))
.arrow_text_names <- c(X = "Physical activity", M = "Body mass index", Y = "Type 2 diabetes", C = "Age and sex")
.arrow_text_numbers <- c("X->M" = "-0.42", "X->Y" = "-0.10", "M->Y" = "0.31", "C->X" = "-0.18", "C->M" = "0.12",
  "C->Y" = "0.25")
.arrow_text_plot <- function(...) plot_metro_dag(.arrow_text_layout(), labels = .arrow_text_names, exposure = "X",
  outcome = "Y", adjusted = "C", ...)
.arrow_text_chain <- .test_once(function() layout_metro_dag(metrodag_examples("chain")))

# What `plot` draws in a panel of `width` by `height` mm: the `edge_labels`, a
# data frame with a row for each text, the `routes`, `nodes` and `label_boxes`,
# in mm from the corner of the panel.
.arrow_text_drawn <- function(plot, width = 160, height = 90) {
  file <- tempfile(fileext = ".svg")
  svglite::svglite(file, width = width / 25.4, height = height / 25.4)
  on.exit({ grDevices::dev.off(); unlink(file) }, add = TRUE)
  table <- .metro_plot_gtable(plot)
  panel <- table$grobs[[which(table$layout$name == "panel")]]
  grob <- Filter(function(child) inherits(child, "metrodag_grob"), panel$children)[[1L]]
  suppressWarnings(grid::makeContent(grob)$diagnostics)
}

# The line `xy` as points at most `by` apart.
.arrow_text_points <- function(xy, by = 0.1) {
  step <- sqrt(rowSums(diff(xy)^2))
  do.call(rbind, lapply(which(step > 0), function(i) {
    t <- seq(0, 1, length.out = ceiling(step[i] / by) + 1L)
    cbind(xy[i, 1L] + t * (xy[i + 1L, 1L] - xy[i, 1L]), xy[i, 2L] + t * (xy[i + 1L, 2L] - xy[i, 2L]))
  }))
}

# How far each of the points `at` is from the box of the text `text`.
.arrow_text_distance <- function(text, at) sqrt(pmax(0, abs(at[, 1L] - text$x) - text$half)^2 +
  pmax(0, at[, 2L] - text$y - text$up, text$y - text$down - at[, 2L])^2)

# Check that every text in `drawn` stands at its own arrow and clear of the
# rest of the drawing. Nothing here uses the code that places the texts.
.expect_clear_arrow_text <- function(drawn) {
  texts <- drawn$edge_labels
  routes <- lapply(split(drawn$routes, paste(drawn$routes$from, drawn$routes$to)), function(r)
    .arrow_text_points(as.matrix(r[order(r$point), c("x", "y")])))
  boxes <- drawn$label_boxes[!is.na(drawn$label_boxes[, 1L]), , drop = FALSE]
  nodes <- as.matrix(drawn$nodes[c("x", "y")])
  for (i in seq_len(nrow(texts))) {
    text <- texts[i, ]
    info <- paste(text$from, "->", text$to)
    away <- vapply(routes, function(at) min(.arrow_text_distance(text, at)), numeric(1))
    own <- away[[paste(text$from, text$to)]]
    others <- min(Inf, away[names(away) != paste(text$from, text$to)])
    # Another line is at least 1 mm away, and that of a text beside its own
    # line more than twice as far as its own.
    testthat::expect_gt(others, 1)
    if (text$beside) {
      testthat::expect_gt(own, 0.4, label = info)
      testthat::expect_gt(others, 2 * own)
      # Its own line is the nearest to its middle too.
      middle <- vapply(routes, function(at) min(sqrt((at[, 1L] - text$x)^2 + (at[, 2L] - text$y)^2)), numeric(1))
      testthat::expect_identical(names(which.min(middle)), paste(text$from, text$to))
    } else testthat::expect_equal(own, 0, info = info)
    testthat::expect_gt(min(.arrow_text_distance(text, nodes)), 1.7, label = info)
    if (nrow(boxes)) testthat::expect_true(all(boxes[, 1L] > text$x + text$half | boxes[, 2L] < text$x - text$half |
      boxes[, 3L] > text$y + text$up | boxes[, 4L] < text$y - text$down), info = info)
    rest <- texts[-i, ]
    testthat::expect_true(all(abs(rest$x - text$x) > rest$half + text$half | rest$y - rest$down > text$y + text$up |
      rest$y + rest$up < text$y - text$down), info = info)
  }
  invisible(texts)
}

test_that("text on arrows is given as a named vector or as a table", {
  read <- function(x, edges = .arrow_text_edges) .metro_edge_label_table(x, edges)
  table <- read(c("X->M" = "a", "M->Y" = "b"))
  expect_identical(table, data.frame(from = c("X", "M"), to = c("M", "Y"), label = c("a", "b")))
  # Spaces around the arrow, a factor and further columns make no difference.
  expect_identical(read(c("X -> M" = "a", "M  ->Y" = "b")), table)
  expect_identical(read(data.frame(p = 1:2, label = factor(c("a", "b")), to = c("M", "Y"), from = c("X", "M"))), table)
  # Arrows without text are left out, and no text at all is as NULL.
  expect_identical(read(c("X->M" = "a", "C->X" = NA, "C->Y" = " ", "M->Y" = "b", "C->M" = "")), table)
  expect_null(read(NULL))
  expect_null(read(character()))
  expect_null(read(c("X->M" = NA, "M->Y" = NA)))
  expect_null(read(data.frame(from = "X", to = "M", label = "")))
  # A name that holds "->" is told apart by the arrows of the graph.
  odd <- data.frame(from = c("a->b", "a"), to = c("c", "d"))
  expect_identical(read(c("a->b->c" = "x"), odd)[c("from", "to")], data.frame(from = "a->b", to = "c"))
  # Numbered nodes, as from a numeric edge list.
  expect_identical(read(data.frame(from = 1, to = 2, label = "a"), data.frame(from = "1", to = "2"))$from, "1")
  # Both forms draw the same figure.
  expect_identical(ggplot2::get_alt_text(plot_metro_dag(.arrow_text_layout(), edge_labels = table)),
    ggplot2::get_alt_text(plot_metro_dag(.arrow_text_layout(), edge_labels = c("X->M" = "a", "M->Y" = "b"))))
})

test_that("mistakes in edge_labels are errors that say how to put them right", {
  draw <- function(x) plot_metro_dag(.arrow_text_layout(), edge_labels = x)
  expect_error(draw(c("X->Z" = "a")), "`edge_labels` names an arrow not in the graph: `X -> Z`.", fixed = TRUE)
  expect_error(draw(c("M->X" = "a")), "The graph has `X -> M`", fixed = TRUE)
  expect_error(draw(data.frame(from = "M", to = "X", label = "a")), "The graph has `X -> M`", fixed = TRUE)
  expect_error(draw(c("X->M" = "a", "X -> M" = "b")),
    "`edge_labels` names each arrow at most once, but gives `X -> M` more than once.", fixed = TRUE)
  expect_error(draw(c("X" = "a")), "`edge_labels` key \"X\" must name one arrow as \"from->to\".", fixed = TRUE)
  expect_error(draw(c("X<->M" = "a")), "`edge_labels` key \"X<->M\" names a bidirected arc", fixed = TRUE)
  expect_error(draw("a"), "`edge_labels` must be named by arrow, for example c(\"X->Y\" = \"0.42\").", fixed = TRUE)
  expect_error(draw(c("X->M" = "a", "b")), "Every text in `edge_labels` needs a name", fixed = TRUE)
  # Only the caller knows how many digits to show.
  expect_error(draw(c("X->M" = 0.4)), "formatC(x, format = \"f\", digits = 2), which keeps the names", fixed = TRUE)
  expect_error(draw(data.frame(from = "X", to = "M", label = 0.4)), "`edge_labels` must be text.", fixed = TRUE)
  expect_error(draw(list("X->M" = "a")), "`edge_labels` must be a character vector named \"from->to\".*not a list")
  expect_error(draw(c("X->M" = TRUE)), "not a logical vector", fixed = TRUE)
  expect_error(draw(data.frame(from = "X", to = "M", text = "a")),
    "An `edge_labels` data frame needs `from`, `to` and `label` columns.", fixed = TRUE)
  invalid <- "\xff"
  Encoding(invalid) <- "UTF-8"
  expect_error(draw(c("X->M" = invalid)), "`edge_labels` has text that is not valid in its encoding", fixed = TRUE)
  # Names that such arguments have elsewhere lead to this one.
  expect_error(plot_metro_dag(.arrow_text_layout(), arrow_labels = c("X->M" = "a")), "edge_labels", fixed = TRUE)
  expect_error(plot_metro_dag(.arrow_text_layout(), coefficients = c("X->M" = "a")), "edge_labels", fixed = TRUE)
})

test_that("text on arrows moves no station, arrow or label", {
  skip_if_not_installed("svglite")
  geometry <- function(drawn) drawn[c("nodes", "routes", "label_boxes", "label_centers")]
  # CRAN draws one style at one width.
  for (style in if (.test_on_cran()) "publication" else c("publication", "metro")) {
    plain <- .arrow_text_plot(style = style)
    written <- .arrow_text_plot(style = style, edge_labels = .arrow_text_numbers)
    expect_identical(attr(written, "metrodag_layout"), attr(plain, "metrodag_layout"))
    for (width in if (.test_on_cran()) 160 else c(160, 70))
      expect_identical(geometry(.arrow_text_drawn(written, width)), geometry(.arrow_text_drawn(plain, width)))
  }
  # Without text, the figure is the one drawn without the argument.
  expect_null(.arrow_text_drawn(plain)$edge_labels)
  expect_identical(.arrow_text_plot(edge_labels = c("X->M" = NA))$layers[[1L]]$geom_params$edges,
    .arrow_text_plot()$layers[[1L]]$geom_params$edges)
})

test_that("every text stands on its own arrow, clear of the rest of the drawing", {
  skip_if_not_installed("svglite")
  texts <- .expect_clear_arrow_text(.arrow_text_drawn(.arrow_text_plot(edge_labels = .arrow_text_numbers), 180, 110))
  expect_identical(stats::setNames(texts$label, paste0(texts$from, "->", texts$to))[names(.arrow_text_numbers)],
    .arrow_text_numbers)
  expect_true(all(texts$crowding <= 1))
})

test_that("text stands clear on arrows of every kind and direction", {
  skip_on_cran()
  skip_if_not_installed("svglite")
  # Text of several lines, a wide arrow and a dashed one, a drawing that runs
  # down, and one without arrowheads, station labels or legend.
  .expect_clear_arrow_text(.arrow_text_drawn(.arrow_text_plot(edge_labels = c("X->M" = "a\nb", "C->Y" = "0.25\n(p)"),
    edge_style = list("X->M" = list(width = 1.2), "C->Y" = list(linetype = "dashed"))), 180, 110))
  down <- metro_dag(.arrow_text_edges, direction = "down", labels = .arrow_text_names, edge_labels = .arrow_text_numbers)
  .expect_clear_arrow_text(.arrow_text_drawn(down, 160, 200))
  bare <- plot_metro_dag(.arrow_text_layout(), labels = FALSE, arrows = FALSE, legend = FALSE,
    edge_labels = .arrow_text_numbers)
  .expect_clear_arrow_text(.arrow_text_drawn(bare, 160, 90))
})

test_that("texts in crowded drawings are clear wherever they are not reported", {
  skip_on_cran()
  skip_if_not_installed("svglite")
  for (name in c("causal", "dense")) {
    graph <- metrodag_examples(name)
    edges <- igraph::as_data_frame(graph, "edges")[c("from", "to")]
    layout <- layout_metro_dag(graph)
    for (label in c("-0.42 (0.1)", "+")) for (width in c(85, 160)) {
      drawn <- .arrow_text_drawn(plot_metro_dag(layout, edge_labels = cbind(edges, label = label)), width, 0.7 * width)
      expect_identical(nrow(drawn$edge_labels), length(unique(paste(drawn$routes$from, drawn$routes$to))))
      drawn$edge_labels <- drawn$edge_labels[drawn$edge_labels$crowding <= 1, ]
      .expect_clear_arrow_text(drawn)
    }
  }
})

test_that("a long text beside a short piece of line is not next to another arrow", {
  skip_if_not_installed("svglite")
  # X -> M turns down to M under X -> Y. Above X -> Y there is room for a long
  # text, but it would be read as the text of X -> Y.
  drawn <- .arrow_text_drawn(.arrow_text_plot(edge_labels = c("X->M" = "-0.42 (-0.50, -0.34)")), 85, 60)
  if (drawn$edge_labels$crowding <= 1) .expect_clear_arrow_text(drawn)
  route <- function(to) drawn$routes[drawn$routes$from == "X" & drawn$routes$to == to, ]
  expect_lt(drawn$edge_labels$y, max(route("Y")$y))
})

test_that("a sign stands beside its arrow, where a minus is no piece of the line", {
  skip_if_not_installed("svglite")
  signs <- c("+", "-", "\u2212", "\u2013", "+/-", "\u00b1", "- -")
  expect_true(all(.metro_is_sign(signs)))
  expect_false(any(.metro_is_sign(c("-1", "a", "0.4", "+a", "?", "\u2191"))))
  texts <- .expect_clear_arrow_text(.arrow_text_drawn(.arrow_text_plot(edge_labels = c("X->M" = "-", "M->Y" = "+",
    "X->Y" = "-", "C->X" = "+", "C->M" = "0.1", "C->Y" = "+")), 180, 110))
  expect_identical(texts$beside, texts$label != "0.1")
})

test_that("the line of an arrow stops on both sides of its text", {
  skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  lines <- function(...) {
    save_metro_dag(file, .arrow_text_plot(legend = FALSE, ...), width = 180)
    .svg_primitives(file, "polyline")
  }
  plain <- lines()
  arrowheads <- .svg_arrowheads(file)
  styles <- list(NULL, list("X->M" = list(width = 1.2), "C->Y" = list(linetype = "dotted")))
  # CRAN draws the arrows of different widths.
  for (style in if (.test_on_cran()) styles[2L] else styles) {
    drawn <- lines(edge_labels = .arrow_text_numbers, edge_style = style)
    # The line and the background under it are each in two pieces.
    expect_length(drawn, 2L * length(plain))
    expect_identical(.svg_arrowheads(file), arrowheads)
    texts <- .svg_text_bounds(file)
    texts <- texts[grepl("[0-9]</text>$", texts$text) & !grepl("Type", texts$text, fixed = TRUE), ]
    expect_identical(nrow(texts), length(.arrow_text_numbers))
    baseline <- as.numeric(sub(".* y='([^']+)'.*", "\\1", texts$text))
    points <- do.call(rbind, lapply(strsplit(trimws(sub(".* points='([^']*)'.*", "\\1", drawn)), "[ ,]+"), function(xy)
      .arrow_text_points(matrix(as.numeric(xy), ncol = 2L, byrow = TRUE), 0.2)))
    # The lines are up to 1.2 mm wide, 3.4 points, and digits about 5 points high.
    for (i in seq_len(nrow(texts))) expect_false(any(points[, 1L] > texts$left[i] - 1 & points[, 1L] < texts$right[i] + 1 &
      points[, 2L] < baseline[i] + 0.5 & points[, 2L] > baseline[i] - 5.5))
  }
  skip_on_cran()
  # The same call gives the same file.
  first <- readLines(file)
  lines(edge_labels = .arrow_text_numbers, edge_style = style)
  expect_identical(readLines(file), first)
})

test_that("an export refuses text on an arrow that has no clear place", {
  skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  writeLines("existing", file)
  crowded <- .arrow_text_plot(edge_labels = c("M->Y" = "0.31 (95% CI 0.22, 0.40)", "X->Y" = "b"))
  error <- expect_error(save_metro_dag(file, crowded, width = 85), class = "metrodag_render_error")
  expect_match(conditionMessage(error), paste("^Arrow M -> Y has no clear place for its text at this size\\.",
    "Export at least about [0-9]+ mm wide, spread the rows \\(`row_spacing = 1.5`\\), or shorten the text\\.$"))
  expect_identical(unlist(error$issues[c("type", "severity", "from", "to")], use.names = FALSE),
    c("edge_label_room", "error", "M", "Y"))
  expect_identical(readLines(file), "existing")
  skip_on_cran()
  # The text is drawn where it has the most room, and the figure is complete.
  warning <- expect_warning(save_metro_dag(file, crowded, width = 85, on_error = "warn"),
    class = "metrodag_render_warning")
  expect_match(conditionMessage(warning), paste("1 drawing problem at this size; the figure was drawn as it is",
    "(on_error = \"warn\"). First: Arrow M -> Y has no clear place"), fixed = TRUE)
  drawn <- readLines(file, warn = FALSE)
  expect_true(any(grepl("(95% CI 0.22, 0.40)", drawn, fixed = TRUE)))
  expect_false(any(grepl("Incomplete", drawn, fixed = TRUE)))
  # A printed figure only warns.
  issues <- NULL
  grDevices::pdf(NULL, width = 85 / 25.4, height = 90 / 25.4)
  on.exit(grDevices::dev.off(), add = TRUE)
  withCallingHandlers(print(crowded), warning = function(w) {
    if (!is.null(w$issues)) issues <<- rbind(issues, w$issues)
    invokeRestart("muffleWarning")
  })
  expect_identical(issues$severity[issues$type == "edge_label_room"], "warning")
})

test_that("several arrows whose text lacks room are one problem that names them", {
  skip_on_cran()
  skip_if_not_installed("svglite")
  long <- stats::setNames(rep("-0.42 (-0.50, -0.34)", 6L), names(.arrow_text_numbers))
  report <- diagnose_metro_dag(.arrow_text_plot(edge_labels = long), width = 85, device = "svg")
  rows <- report$issues[report$issues$type == "edge_label_room", ]
  expect_gt(nrow(rows), 1L)
  expect_match(rows$message, sprintf("^%d arrows have no clear place for their text \\(.*M -> Y.*\\) at this size", nrow(rows)))
  expect_identical(length(unique(rows$message)), 1L)
  expect_match(rows$suggestion, "^Increase the export width, spread the rows .*, or shorten the text\\.$")
  # The sizes named lead to one with room.
  expect_false(report$ok)
  width <- 85
  for (i in 1:4) if (!report$ok) {
    expect_gt(report$min_size[["width"]], width)
    width <- report$min_size[["width"]]
    report <- diagnose_metro_dag(.arrow_text_plot(edge_labels = long), width = width, device = "svg")
  }
  expect_true(report$ok)
  expect_lt(width, 260)
})

test_that("fit_metro_dag() finds settings with which every text has room", {
  skip_on_cran()
  skip_if_not_installed("svglite")
  crowded <- .arrow_text_plot(edge_labels = stats::setNames(letters[1:6], names(.arrow_text_numbers)))
  fitted <- suppressMessages(fit_metro_dag(crowded, width = "single"))
  report <- diagnose_metro_dag(fitted, width = "single")
  expect_true(report$ok)
  expect_false("edge_label_room" %in% report$issues$type)
  expect_match(ggplot2::get_alt_text(fitted), "Text on arrows: ", fixed = TRUE)
})

test_that("a legend over the text of an arrow is a legend over the arrow", {
  skip_on_cran()
  skip_if_not_installed("svglite")
  # The text of B -> C reaches about 5 mm above its line, and the legend begins
  # 2 mm above it.
  figure <- function(text) {
    p <- metro_dag(.arrow_text_chain(), exposure = "A", outcome = "D", labels = FALSE, edge_labels = text) +
      ggplot2::theme(legend.margin = ggplot2::margin(0, 0, 0, 0), legend.justification = c(0.5, 0))
    p + if (utils::packageVersion("ggplot2") < "3.5.0") ggplot2::theme(legend.position = c(0.5, 0.53)) else
      ggplot2::theme(legend.position = "inside", legend.position.inside = c(0.5, 0.53),
        legend.justification.inside = c(0.5, 0))
  }
  covered <- function(text) {
    issues <- diagnose_metro_dag(figure(text), width = 120, height = 80, device = "svg")$issues
    issues <- issues[issues$type == "legend_overlap", ]
    paste(issues$from, issues$to)
  }
  expect_identical(covered(NULL), character())
  expect_identical(covered(c("B->C" = "1\n2\n3\n4\n5")), "B C")
})

test_that("the alt text gives the text on arrows by display label", {
  alt <- function(...) ggplot2::get_alt_text(plot_metro_dag(.arrow_text_layout(), ...))
  expect_identical(alt(edge_labels = c("M->Y" = "0.31", "X->M" = "-0.42\n(-0.50, -0.34)"), labels = .arrow_text_names),
    paste("Directed acyclic graph with 4 variables and 6 arrows. Text on arrows: 0.31 from Body mass index to Type 2",
      "diabetes and -0.42 (-0.50, -0.34) from Physical activity to Body mass index."))
  expect_match(alt(edge_labels = .arrow_text_numbers), "0.12 from C to M and 1 more.", fixed = TRUE)
  expect_identical(alt(edge_labels = NULL), "Directed acyclic graph with 4 variables and 6 arrows.")
})

test_that("comparisons, grobs and highlighted paths keep the text", {
  skip_on_cran()
  skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  count <- function() sum(grepl(">0.31</text>", readLines(file, warn = FALSE), fixed = TRUE))
  written <- function(plot, ...) {
    save_metro_dag(file, plot, width = 180, ...)
    count()
  }
  layout <- .arrow_text_layout()
  plot <- .arrow_text_plot(edge_labels = .arrow_text_numbers)
  expect_identical(written(compare_metro_dags(layout, list(Crude = list(adjusted = character()),
    Adjusted = list(adjusted = "C")), ncol = 1, edge_labels = .arrow_text_numbers)), 2L)
  # A view can have its own, in place of the text of all panels.
  views <- list(Crude = list(exposure = "X", edge_labels = c("X->Y" = "0.5")), Adjusted = list(exposure = "X"),
    Bare = list(exposure = "X", edge_labels = NULL))
  panels <- compare_metro_dags(layout, views, edge_labels = c("X->Y" = "0.3"))$plots
  expect_identical(unname(sub("^.*Exposure: X\\.", "", vapply(panels, ggplot2::get_alt_text, character(1)))),
    c(" Text on arrows: 0.5 from X to Y.", " Text on arrows: 0.3 from X to Y.", ""))
  views$Crude$edge_labels <- c("Y->X" = "0.5")
  expect_error(compare_metro_dags(layout, views), "View \"Crude\": `edge_labels` names an arrow not in the graph",
    fixed = TRUE)
  svglite::svglite(file, width = 180 / 25.4, height = 90 / 25.4)
  grid::grid.draw(as_metro_grob(plot))
  grDevices::dev.off()
  expect_identical(count(), 1L)
  skip_if_not_installed("dagitty")
  highlighted <- highlight_paths(plot, paths = "causal")
  expect_identical(written(highlighted), 1L)
  .expect_clear_arrow_text(.arrow_text_drawn(highlighted, 180, 110))
})

test_that("a patchwork composition draws and checks the text of its plots", {
  skip_on_cran()
  skip_if_not_installed("svglite")
  skip_if_not_installed("patchwork")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  plot <- .arrow_text_plot(edge_labels = .arrow_text_numbers)
  save_metro_dag(file, patchwork::wrap_plots(plot, plot, ncol = 1), width = 180, height = 200)
  expect_identical(sum(grepl(">0.31</text>", readLines(file, warn = FALSE), fixed = TRUE)), 2L)
  # A panel whose text has no room stops the export.
  crowded <- .arrow_text_plot(edge_labels = c("M->Y" = "0.31 (95% CI 0.22, 0.40)"))
  error <- expect_error(save_metro_dag(file, patchwork::wrap_plots(plot, crowded, ncol = 1), width = 85, height = 240),
    class = "metrodag_render_error")
  expect_true(any(error$issues$type == "edge_label_room" & error$issues$from == "M" & error$issues$to == "Y"))
})

test_that("text on arrows is checked for characters that the device loses", {
  skip_if_not_installed("svglite")
  # A device whose font has no character outside Latin-1.
  testthat::local_mocked_bindings(.metro_device_without_fallback = function(...) "cairo_pdf",
    .metro_font_glyphs = function(codes, family, face = 1L) rep(FALSE, length(codes)), .package = "metrodag")
  report <- diagnose_metro_dag(plot_metro_dag(.arrow_text_chain(), legend = FALSE,
    edge_labels = c("A->B" = "\u03b2")), width = 120, device = "svg")
  rows <- report$issues[report$issues$type == "text_glyph", ]
  expect_identical(rows$severity, "error")
  expect_match(rows$message, "U+03B2", fixed = TRUE)
})

test_that("the text is a little smaller than the labels, but no smaller than 7 points", {
  expect_equal(.metro_edge_label_size(3.2), 2.56)
  expect_equal(.metro_edge_label_size(5), 4)
  expect_equal(.metro_edge_label_size(2.8), 2.5)
  expect_equal(.metro_edge_label_size(2), 2)
})

test_that("the gap beside a dashed line is wider than the spaces between its dashes", {
  expect_identical(.metro_dash_space("solid", 0.45), 0)
  # Four widths of the line, less its two round ends.
  expect_equal(.metro_dash_space("dashed", 0.45), 3 * 0.45)
  expect_equal(.metro_dash_space("44", 0.45), 3 * 0.45)
  expect_equal(.metro_dash_space("A1", 0.45), 0)
  # A line thinner than 1/96 inch has the dashes of one that wide.
  expect_equal(.metro_dash_space("dotted", 0.1), 3 * 25.4 / 96 - 0.1)
  for (linetype in c("dashed", "dotted", "dotdash", "longdash", "twodash"))
    expect_gt(.metro_edge_label_gap(0.45, linetype)[1L] - 0.45 / 2, .metro_dash_space(linetype, 0.45))
  # The round end of a line reaches half its width into the gap.
  expect_equal(.metro_edge_label_gap(1.4, "solid") - .metro_edge_label_gap(0.4, "solid"), c(0.5, 0.5))
})

test_that("a line is cut where it runs through the box of its text", {
  size <- function(pieces) sum(vapply(pieces, function(xy) sum(sqrt(rowSums(diff(xy)^2))), numeric(1)))
  level <- cbind(c(0, 10), c(0, 0))
  pieces <- .metro_cut_path(level, c(4, 6, -1, 1))
  expect_equal(pieces, list(cbind(c(4, 0), c(0, 0)), cbind(c(6, 10), c(0, 0))))
  # Around a bend, and where the line leaves the box and enters it again.
  bent <- cbind(c(0, 5, 5), c(0, 0, 5))
  pieces <- .metro_cut_path(bent, c(4, 6, -1, 1))
  expect_equal(pieces, list(cbind(c(4, 0), c(0, 0)), cbind(c(5, 5), c(1, 5))))
  fold <- cbind(c(0, 5, 10), c(0, 3, 0))
  pieces <- .metro_cut_path(fold, c(2.5, 7.5, 0, 2))
  expect_length(pieces, 3L)
  inside <- .arrow_text_points(fold, 0.001)
  inside <- mean(inside[, 1L] > 2.5 & inside[, 1L] < 7.5 & inside[, 2L] > 0 & inside[, 2L] < 2)
  expect_equal(size(pieces), (1 - inside) * size(list(fold)), tolerance = 0.001)
  # A box beside the line, and pieces too short to show.
  expect_equal(size(.metro_cut_path(level, c(4, 6, 1, 2))), 10)
  expect_length(.metro_cut_path(level, c(0.1, 6, -1, 1)), 1L)
  expect_length(.metro_cut_path(level, c(-1, 11, -1, 1)), 0L)
})

test_that("crowding is the growth with which a text has room", {
  # Lines, a box and a round and a square station, measured point by point.
  nodes <- data.frame(x = c(2, 14), y = c(3, 9), shape = c(21L, 22L))
  line <- cbind(c(0, 6, 12), c(8, 8, 2))
  obstacles <- rbind(.metro_obstacle_stations(nodes, c(1.5, 1.5), 0.5), .metro_obstacle_boxes(cbind(8, 11, 10, 12), 0.2),
    .metro_obstacle_lines(line, 0.7))
  half <- 1.2; up <- 0.9; down <- 1.1
  slowly <- function(x, y) {
    points <- .arrow_text_points(line, 0.002)
    dx <- abs(points[, 1L] - x) / (half + 0.7)
    dy <- ifelse(points[, 2L] > y, (points[, 2L] - y) / (up + 0.7), (y - points[, 2L]) / (down + 0.7))
    near <- min(pmax(dx, dy))
    box <- max(abs(9.5 - x) / (half + 1.5 + 0.2), if (11 > y) (11 - y) / (up + 1.2) else (y - 11) / (down + 1.2))
    square <- max(abs(14 - x) / (half + 2), if (9 > y) (9 - y) / (up + 2) else (y - 9) / (down + 2))
    turn <- pi * (0:4) / 8
    round <- min(pmax(abs(2 - x) / (half + 1.5 * cos(turn) + 0.5),
      if (3 > y) (3 - y) / (up + 1.5 * sin(turn) + 0.5) else (y - 3) / (down + 1.5 * sin(turn) + 0.5)))
    1 / min(near, box, square, round)
  }
  at <- cbind(c(4, 5, 9, 12, 3, 13, 7), c(5, 8, 7, 5, 11, 6, 13))
  expected <- mapply(slowly, at[, 1L], at[, 2L])
  crowding <- .metro_crowding(at, half, up, down, obstacles, c(-100, 100, -100, 100))
  # Obstacles that are half as far away again as they have to be do not count,
  # and a text on an obstacle has no room at any size.
  near <- expected > 1 / 1.5
  expect_gt(sum(near), 3L)
  expect_equal(crowding[near], pmin(expected[near], 1e6), tolerance = 0.001)
  expect_true(all(crowding[!near] < 1 / 1.4))
  # The edge of the drawing.
  expect_equal(.metro_crowding(cbind(2, 50), half, up, down, obstacles, c(0, 100, 0, 100)), half / 2)
})
