# Figures that look finished but mislead their readers: a label at another
# station than its own, an arrow that touches a station it does not belong
# to, a character that the device loses, and a legend over the drawing. An
# export refuses them, as it does text off the page (see test-text-bounds.R),
# and writes them as drawn with on_error = "warn"; a printed plot only warns.
# The characters are tested in test-text-glyphs.R.

.mislead_chain <- .test_once(function() layout_metro_dag(metrodag_examples("chain")))

# The chain with the label of A moved to beside station B, which stands
# `step` mm to its right in an export 120 mm wide. That distance does not
# depend on fonts.
.mislead_step <- .test_once(function() {
  routes <- diagnose_metro_dag(metro_dag(.mislead_chain(), legend = FALSE), width = 120)$routes
  start <- function(from) routes$x[routes$from == from & routes$point == 1L]
  start("B") - start("A")
})
.mislead_label <- function(..., also = list()) metro_dag(.mislead_chain(), legend = FALSE,
  label_nudge = c(list(A = c(.mislead_step() - 5, 0)), also), ...)

# The chain with its legend inside the panel, centred at 50% of its width and
# `y` of its height. At `y` = 0.54 the entries, which stand in the lower half
# of the legend's box, run across the chain, which is in the middle of the
# panel, and one of them stands between B and C.
.mislead_legend <- function(y = 0.54) metro_dag(.mislead_chain(), exposure = "A", outcome = "D") +
  if (utils::packageVersion("ggplot2") < "3.5.0") ggplot2::theme(legend.position = c(0.5, y)) else
    ggplot2::theme(legend.position = "inside", legend.position.inside = c(0.5, y))

# An arrow from A to B, eight steps long, on the layout of a graph with the
# further stations C, D, ... at `x` and `y`, in steps from A.
.mislead_arrow_layout <- .test_once(function() {
  graph <- igraph::graph_from_data_frame(data.frame(from = "A", to = "B"), vertices = LETTERS[1:4])
  layout <- layout_metro_dag(graph)
  layout$edges <- layout$edges[1L, , drop = FALSE]
  layout$edges$segment <- 1L
  layout$edges$bend <- FALSE
  layout
})
.mislead_arrow <- function(x, y, to = c(8, 0), ...) {
  layout <- .mislead_arrow_layout()
  layout$nodes <- layout$nodes[seq_len(2L + length(x)), , drop = FALSE]
  layout$graph <- igraph::induced_subgraph(layout$graph, layout$nodes$node)
  layout$edges[c("x", "y", "xend", "yend")] <- list(0, 0, to[1L], to[2L])
  layout$nodes$x <- layout$nodes$label_x <- c(0, to[1L], x)
  layout$nodes$y <- layout$nodes$label_y <- c(0, to[2L], y)
  metro_dag(layout, labels = FALSE, legend = FALSE, ...)
}
# The length (mm) of a step in an export of it 40 mm wide, and in one of an
# arrow that rises six steps to B at 45 degrees.
.mislead_arrow_steps <- .test_once(function() {
  units <- function(to) diff(ggplot2::ggplot_build(.mislead_arrow(4, 2, to = to))$layout$panel_params[[1L]]$x.range)
  diagnose_metro_dag(.mislead_arrow(4, 2), width = 40)$panels$width / c(level = units(c(8, 0)), rising = units(c(6, 6)))
})
# How far (mm) the middle of its line is from the centre of a station that it
# passes with `gap` mm in view: the station's reach towards the line (its
# radius, if it is round), half its outline and half the line.
.mislead_arrow_apart <- function(gap, reach = 1.5) reach + 0.18 + 0.225 + gap
# The level arrow with C above its middle, and the rising one past the corner
# of C, which is drawn as a square because it is adjusted for.
.mislead_arrow_beside <- function(gap)
  .mislead_arrow(4, .mislead_arrow_apart(gap) / .mislead_arrow_steps()[["level"]])
.mislead_arrow_past <- function(gap) {
  apart <- .mislead_arrow_apart(gap, 1.5 * sqrt(2)) / .mislead_arrow_steps()[["rising"]] / sqrt(2)
  .mislead_arrow(3 + apart, 3 - apart, to = c(6, 6), adjusted = "C")
}

# The error of a PDF export of `p` 120 mm wide. Without Cairo there is a
# warning too.
.mislead_error <- function(p, width = 120) {
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  suppressWarnings(tryCatch(save_metro_dag(file, p, width = width), error = function(e) e))
}

# The types of the errors that stop an export of `p` 40 mm wide.
.mislead_types <- function(p) {
  error <- .mislead_error(p, width = 40)
  if (inherits(error, "error")) unique(error$issues$type) else character()
}

# The issues of the warnings given while `code` runs, with their messages.
.mislead_warned <- function(code) {
  issues <- NULL
  withCallingHandlers(code, warning = function(w) {
    if (!is.null(w$issues)) issues <<- rbind(issues, w$issues)
    invokeRestart("muffleWarning")
  })
  issues
}

# Save `p` as an SVG file `width` mm wide in place of an existing file:
# refused, with that file left alone, and then written as drawn with
# on_error = "warn", without the mark of an incomplete figure. The error.
.mislead_refused <- function(p, ...) {
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  writeLines("existing", file)
  error <- tryCatch(save_metro_dag(file, p, ...), error = function(e) e)
  testthat::expect_s3_class(error, "metrodag_render_error")
  testthat::expect_identical(readLines(file), "existing")
  warnings <- character()
  withCallingHandlers(save_metro_dag(file, p, ..., on_error = "warn"), metrodag_render_warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  testthat::expect_true(any(startsWith(warnings, paste("1 drawing problem at this size; the figure was drawn",
    "as it is (on_error = \"warn\"). First: ")) & endsWith(warnings, conditionMessage(error))))
  drawn <- readLines(file, warn = FALSE)
  testthat::expect_true(any(grepl("<svg ", drawn, fixed = TRUE)))
  testthat::expect_false(any(grepl("Incomplete", drawn, fixed = TRUE)))
  error
}

test_that("an export refuses a label at another station than its own", {
  skip_if_not_installed("svglite")
  error <- .mislead_refused(.mislead_label(), width = 120)
  expect_match(conditionMessage(error), paste("^The label of A is nearer station B than its own station;",
    "readers may attach it to the wrong variable\\. Increase the export width, .*or use label_nudge\\.$"))
  expect_identical(unlist(error$issues[c("type", "severity", "node", "other_node")], use.names = FALSE),
    c("label_association", "error", "A", "B"))
  # Printing only warns, so that a crowded preview still shows the figure.
  grDevices::pdf(NULL, width = 120 / 25.4, height = 3)
  on.exit(grDevices::dev.off(), add = TRUE)
  printed <- .mislead_warned(print(.mislead_label()))
  expect_identical(unlist(printed[c("type", "severity", "node", "other_node")], use.names = FALSE),
    c("label_association", "warning", "A", "B"))
})

test_that("the error counts the labels at other stations and is one problem", {
  error <- .mislead_error(.mislead_label(also = list(D = c(5 - .mislead_step(), 0))))
  expect_match(conditionMessage(error), paste("^The label of A is nearer station B than its own station;",
    "2 labels are affected, and readers may attach them to the wrong variable\\. "))
  expect_identical(error$issues$node, c("A", "D"))
  expect_identical(error$issues$other_node, c("B", "C"))
})

test_that("a label names the nearest of the stations that it is nearer than its own", {
  nodes <- data.frame(node = c("A", "B", "C"), x = c(0, 20, 27), y = 0, shape = 21L)
  # The label of A, 4 mm wide, stands above C; the others at their stations.
  boxes <- rbind(c(24.5, 28.5, 3, 6), c(18, 22, 3, 6), c(25, 29, -6, -3))
  found <- .metro_label_ambiguity(nodes, boxes, 1.5)
  expect_identical(found$other_node[found$node == "A" & found$relation == "nearer"], c("C", "B"))
})

test_that("codes are advised for labels that they shorten", {
  nodes <- data.frame(node = c("A", "B"), label = c("Alcohol consumption", "B"))
  # `keyed` says whether metrodag draws a key; NULL in a composition, where
  # it cannot draw one.
  expect_true(.metro_shorter_codes(list(keyed = FALSE), nodes))
  expect_false(.metro_shorter_codes(list(), nodes))
  expect_false(.metro_shorter_codes(list(keyed = FALSE), data.frame(node = c("A", "B"), label = c("PA", "CVD"))))
  expect_false(.metro_shorter_codes(list(keyed = TRUE), cbind(nodes, code = c("1", "2"))))
  message <- function(...) conditionMessage(.mislead_error(.mislead_label(...)))
  codes <- "draw codes with a key (`codes = TRUE`), shorten labels, or use label_nudge."
  expect_match(message(labels = c(C = "Alcohol consumption")), codes, fixed = TRUE)
  expect_false(grepl("codes", message(), fixed = TRUE))
})

test_that("a label only cut off, or near another station's label, does not stop an export", {
  nodes <- data.frame(node = c("A", "B"), x = c(0, 20), y = 0, shape = 21L)
  # The label of B is farther from B than the label of A is, but that one is
  # nearer its own station still.
  boxes <- rbind(c(4, 10, 3, 6), c(17, 23, 12, 15))
  expect_identical(.metro_label_ambiguity(nodes, boxes, 1.5)$relation, "closer")
  report <- with_mocked_bindings(diagnose_metro_dag(metro_dag(.mislead_chain(), legend = FALSE), width = 120),
    .metro_label_ambiguity = function(...) data.frame(node = c("A", "B"), other_node = c("B", NA),
      relation = c("closer", "cut off"), from = c(NA, "C"), to = c(NA, "D")))
  expect_true(report$ok)
  issues <- report$issues[report$issues$type == "label_association", ]
  expect_identical(issues$severity, c("warning", "warning"))
  expect_match(issues$message, paste("^The label of A is nearer station B than that station's own label;",
    "2 labels are affected, and readers may attach them"))
})

test_that("an export refuses an arrow that touches an unrelated station", {
  skip_if_not_installed("svglite")
  touching <- .mislead_arrow_beside(0.2)
  error <- .mislead_refused(touching, width = 40)
  expect_match(conditionMessage(error), paste("^Edge A -> B passes within 0\\.4 mm of unrelated station C;",
    "readers may take it to start or end there\\. Export at least about 45 mm wide,",
    "spread the rows \\(`row_spacing = 1\\.5`\\), or reduce `node_size`\\.$"))
  expect_identical(unlist(error$issues[c("type", "severity", "node", "from", "to")], use.names = FALSE),
    c("edge_touch", "error", "C", "A", "B"))
  expect_identical(error$issues$suggestion,
    "Increase the export width, spread the rows (`row_spacing = 1.5`), or reduce node_size.")
  # Printing only warns.
  grDevices::pdf(NULL, width = 40 / 25.4, height = 45 / 25.4)
  on.exit(grDevices::dev.off(), add = TRUE)
  printed <- .mislead_warned(print(touching))
  expect_identical(unlist(printed[c("type", "severity", "node")], use.names = FALSE), c("edge_touch", "warning", "C"))
  # The arrow is drawn, and the width that the error names clears it.
  report <- diagnose_metro_dag(touching, width = 40)
  expect_identical(unique(report$routes$from), "A")
  expect_identical(report$min_size[["width"]], 45)
})

test_that("an arrow needs 0.4 mm in view beside another station, round or square", {
  expect_identical(.mislead_types(.mislead_arrow_beside(-0.02)), "edge_station")
  expect_identical(.mislead_types(.mislead_arrow_beside(0.02)), "edge_touch")
  expect_identical(.mislead_types(.mislead_arrow_beside(0.38)), "edge_touch")
  expect_identical(.mislead_types(.mislead_arrow_beside(0.42)), character())
  # A square reaches further at its corners than along its sides.
  expect_identical(.mislead_types(.mislead_arrow_past(-0.02)), "edge_station")
  expect_identical(.mislead_types(.mislead_arrow_past(0.38)), "edge_touch")
  expect_identical(.mislead_types(.mislead_arrow_past(0.42)), character())
})

test_that("an arrowhead needs that gap too, and its own stations need none", {
  # C stands beside the corner of the head at B, 3.84 mm before the centre of
  # B and 0.85 mm above the line.
  step <- .mislead_arrow_steps()[["level"]]
  beside <- function(gap, ...)
    .mislead_types(.mislead_arrow(8 - 3.84 / step, (.mislead_arrow_apart(gap) + 0.85) / step, ...))
  expect_identical(beside(0.3), "edge_touch")
  expect_identical(beside(0.3, arrows = FALSE), character())
  expect_identical(beside(0.5), character())
  # An arrow drawn as a plain line needs it as well.
  expect_identical(.mislead_types(.mislead_arrow(4, .mislead_arrow_apart(0.2) / step, arrows = FALSE)), "edge_touch")
  # The line ends 0.125 mm from the outlines of A and B, and as near to a
  # station that overlaps one of them, which is a problem of its own.
  expect_identical(.mislead_types(.mislead_arrow(numeric(), numeric())), character())
  expect_identical(.mislead_types(.mislead_arrow(8, 0.5)), "station_overlap")
})

test_that("an arrow that touches two stations is one problem", {
  apart <- .mislead_arrow_apart(0.2) / .mislead_arrow_steps()[["level"]]
  error <- .mislead_error(.mislead_arrow(c(3, 4), c(apart, -apart)), width = 40)
  expect_match(conditionMessage(error), "^Edge A -> B passes within 0.4 mm of unrelated stations C and D; readers")
  expect_false(grepl("Altogether", conditionMessage(error), fixed = TRUE))
  expect_identical(error$issues$node, c("C", "D"))
})

test_that("a plot that something else draws counts its touching arrows in one warning", {
  dense <- metro_dag(metrodag_examples("dense"), labels = FALSE, legend = FALSE)
  # The warnings about touching arrows of a drawing on a page 40 mm square,
  # where other arrows do not fit and are left out.
  touching <- function(draw) {
    grDevices::pdf(NULL, width = 40 / 25.4, height = 40 / 25.4)
    on.exit(grDevices::dev.off())
    warnings <- list()
    withCallingHandlers(tryCatch(draw(), metrodag_render_error = function(e) NULL), warning = function(w) {
      if ("edge_touch" %in% w$issues$type) warnings[[length(warnings) + 1L]] <<- w
      invokeRestart("muffleWarning")
    })
    warnings
  }
  printed <- touching(function() print(dense))
  # patchwork, cowplot and gridExtra draw the plot from its gtable.
  placed <- touching(function() grid::grid.draw(ggplot2::ggplotGrob(dense)))
  expect_length(printed, 1L)
  expect_length(placed, 1L)
  arrows <- function(warning) unlist(warning$issues[c("type", "node", "from", "to")], use.names = FALSE)
  expect_identical(arrows(placed[[1L]]), arrows(printed[[1L]]))
  count <- nrow(unique(placed[[1L]]$issues[c("from", "to")]))
  expect_gt(count, 1L)
  expect_match(conditionMessage(placed[[1L]]), paste0("^", count, " drawing warnings at this size\\. First: ",
    "Edge [A-H] -> [A-H] passes within 0\\.4 mm of unrelated station"))
})

test_that("the size named for an arrow past the corner of a square clears it", {
  # From the radius alone this arrow would seem to have room enough.
  report <- diagnose_metro_dag(.mislead_arrow_past(0.2), width = 40)
  expect_identical(report$issues$type, "edge_touch")
  expect_match(report$issues$message, "Export at least about 45 mm wide", fixed = TRUE)
  expect_identical(report$min_size[["width"]], 45)
  nodes <- data.frame(x = 0, y = 0, shape = c(21L, 22L))
  side <- .metro_station_distances(rbind(c(-9, 3), c(9, 3)), nodes, c(2, 2), 1:2, 0.5)
  expect_equal(side, list(distance = c(3, 3), needed = c(2.5, 2.5)))
  corner <- .metro_station_distances(rbind(c(-5, 9), c(9, -5)), nodes, c(2, 2), 1:2, 0.5)
  expect_equal(corner, list(distance = rep(2 * sqrt(2), 2L), needed = c(2.5, 2 * sqrt(2) + 0.5)))
  # A line that runs 2.4 mm beside the centre and then turns to pass the
  # corner 2.6 mm from it leaves a round station the least room beside it, and
  # a square one at the corner.
  bent <- .metro_station_distances(rbind(c(-2.4, -6), c(-2.4, 2.6 * sqrt(2) - 2.4), c(3, 2.6 * sqrt(2) + 3)),
    nodes, c(2, 2), 1:2, 0.5)
  expect_equal(bent, list(distance = c(2.4, 2.6), needed = c(2.5, 2 * sqrt(2) + 0.5)))
})

test_that("fitting moves on to wider rows for an arrow that touches a station", {
  expect_message(fitted <- fit_metro_dag(.mislead_arrow_beside(0.2), width = 40),
    "Fitted with `row_spacing = 1.5`", fixed = TRUE)
  expect_identical(attr(fitted, "metrodag_fit")[c("row_spacing", "errors", "chosen")],
    data.frame(row_spacing = c(1, 1.5), errors = 1:0, chosen = c(FALSE, TRUE)))
  expect_identical(.mislead_types(fitted), character())
})

test_that("a condition gives the most serious problem first", {
  types <- c("label_route", "text_bounds", "text_glyph", "legend_overlap", "label_association", "edge_short",
    "station_overlap", "label_association", "edge_touch")
  issues <- data.frame(type = types, severity = c("warning", rep("error", 6L), "warning", "error"),
    row = seq_along(types))
  # Arrows and stations keep the order in which they were found.
  expect_identical(.metro_worst_first(issues)$row, c(6L, 7L, 5L, 8L, 9L, 4L, 3L, 2L, 1L))
  expect_true(all(.metro_drawn_issue_types %in% .metro_issue_types))
  p <- metro_dag(.mislead_chain(), legend = FALSE)
  collected <- function(types, on_error = "stop") {
    draw <- function(plot) {
      layer <- Find(function(l) inherits(l$geom, "GeomMetroDag"), plot$layers)
      for (type in types) .metro_render_report(layer$geom_params$config, type, "error", paste("A", type, "problem."))
    }
    tryCatch(.metro_draw_collected(.metro_with_config(p, list(on_error = on_error)), draw),
      error = conditionMessage, warning = conditionMessage)
  }
  expect_identical(collected(c("text_glyph", "text_bounds", "label_association", "edge_short")),
    "4 drawing problems at this size. First: A edge_short problem.")
  # What the figure lacks, or that it is drawn as it is.
  expect_match(collected(c("text_bounds", "legend_overlap"), "warn"),
    "2 drawing problems at this size; the figure was drawn as it is (on_error = \"warn\"). First: A legend_overlap",
    fixed = TRUE)
  expect_match(collected(c("label_association", "edge_short"), "warn"), paste("the figure was drawn without the",
    "affected arrows and stations, and otherwise as it is (on_error = \"warn\"). First: A edge_short"), fixed = TRUE)
})

test_that("a taller figure is still asked for when labels are at other stations too", {
  issues <- function(...) data.frame(type = c(...), severity = "error", stringsAsFactors = FALSE)
  state <- new.env(parent = emptyenv())
  # Labels alone ask for no size: only a drawing shows what they need.
  expect_false(.metro_height_helps(issues("label_association"), state))
  expect_true(.metro_height_helps(issues("label_association", "edge_short"), state))
  expect_true(.metro_height_helps(issues("edge_touch"), state))
  # No size gives a font a character, or moves a legend off the drawing.
  state$min_size <- c(height = 300)
  expect_false(.metro_height_helps(issues("text_glyph", "edge_short"), state))
  expect_false(.metro_height_helps(issues("legend_overlap", "edge_short"), state))
})

test_that("an export refuses a legend over the drawing", {
  skip_if_not_installed("svglite")
  p <- .mislead_legend()
  error <- .mislead_refused(p, width = 120)
  expect_match(conditionMessage(error), paste0("^The legend covers .*B -> C.*\\. Move the legend to free room in ",
    "the panel, or draw it below the panel with ggplot2::theme\\(legend\\.position = \"bottom\"\\)\\.$"))
  expect_identical(unique(error$issues$type), "legend_overlap")
  expect_true(any(error$issues$from == "B" & error$issues$to == "C", na.rm = TRUE))
  report <- diagnose_metro_dag(p, width = 120)
  expect_false(report$ok)
  # No size is estimated: a larger figure can have a legend over it too.
  expect_null(report$min_size)
  grDevices::pdf(NULL, width = 120 / 25.4, height = 3)
  on.exit(grDevices::dev.off(), add = TRUE)
  printed <- .mislead_warned(print(p))
  expect_identical(unique(printed$type), "legend_overlap")
  expect_identical(unique(printed$severity), "warning")
  # In free room below the chain, and below the panel, the legend is fine.
  expect_identical(diagnose_metro_dag(.mislead_legend(0.15), width = 120, height = 90)$issues$type, character())
  below <- p + ggplot2::theme(legend.position = "bottom")
  expect_identical(diagnose_metro_dag(below, width = 120)$issues$type, character())
})

test_that("a legend covers what its text, keys and filled backgrounds lie on", {
  # Two stations 40 mm apart, 10 and 20 mm from the corner of the page, with
  # an arrow between them, and the label of A above its station.
  nodes <- data.frame(node = c("A", "B"), x = c(0, 40), y = c(0, 0), shape = 21L)
  edges <- data.frame(edge_id = 1L, from = "A", to = "B", x = 2, y = 0, xend = 37, yend = 0)
  drawing <- list(config = list(line_width = 0.4), nodes = nodes, radius = 1.5, outline = 0.2, edges = edges,
    heads = list(), labels = rbind(A = c(-3, 3, 3, 6)), size = c(45, 20), origin = c(10, 20))
  # The issues of a legend whose text has the extents `text` on the page
  # (xmin, xmax, ymin, ymax), and whose cells have the extents in `...`.
  report <- function(text = NULL, ..., kind = "legend") {
    record <- .metro_text_record()
    record$items <- list(list(kind = kind, config = list()))
    row <- function(box) data.frame(item = 1L, xmin = box[1L], xmax = box[2L], ymin = box[3L], ymax = box[4L])
    if (!is.null(text)) record$rows <- list(cbind(row(text), label = "Exposure"))
    record$covers <- lapply(list(...), row)
    record$drawings <- list(drawing)
    issues <- .mislead_warned(.metro_report_legends(record))
    # The record is ready for the next drawing.
    expect_identical(c(length(record$drawings), length(record$covers)), c(0L, 0L))
    issues
  }
  # What it covers, as "node" or "from -> to".
  covered <- function(...) {
    issues <- report(...)
    if (is.null(issues)) return(character())
    ifelse(is.na(issues$node), paste(issues$from, "->", issues$to), issues$node)
  }
  # The arrow lies 20 mm above the bottom of the page, from 12 to 47 mm.
  expect_identical(covered(text = c(20, 30, 18, 21)), "A -> B")
  expect_identical(covered(cell = c(20, 30, 18, 21)), "A -> B")
  # Its line is 0.4 mm wide, and text may reach it by 0.25 mm. Text beside
  # the arrow, and an arrow that passes between a key and the text, leave it
  # in view.
  expect_identical(covered(text = c(20, 30, 19.9, 24)), "A -> B")
  expect_identical(covered(text = c(20, 30, 20, 24)), character())
  expect_identical(covered(text = c(20, 30, 21, 24)), character())
  expect_identical(covered(text = c(20, 30, 21, 24), cell = c(14, 19, 15, 19)), character())
  # Two keys that touch hide an arrow along their common border. One that
  # covers less than half of the line leaves it in view.
  expect_identical(covered(cell = c(20, 24, 16, 20), cell = c(20, 24, 20, 24)), "A -> B")
  expect_identical(covered(cell = c(20, 24, 15.9, 19.9)), character())
  expect_identical(covered(text = c(9, 14, 24, 26)), "A")
  expect_identical(covered(cell = c(49, 52, 19, 21)), "B")
  # A station and its label: the station first, and the arrow last.
  expect_identical(covered(cell = c(5, 15, 15, 30)), c("A", "A", "A -> B"))
  # The titles have a check of their own.
  expect_identical(covered(text = c(20, 30, 18, 21), kind = "title"), character())
  # The advice for a legend in the panel, which reaches from 10 to 55 mm and
  # from 20 to 40 mm up the page; for one that reaches into it from the
  # right, with a key over the arrow; and for one on its left that the label
  # of A runs over.
  expect_match(report(text = c(20, 30, 18, 24))$message,
    "^The legend covers arrow A -> B\\. Move the legend to free room in the panel, or draw it below the panel")
  expect_identical(report(text = c(48, 120, 30, 33), cell = c(42, 46, 18, 22))$message,
    paste("The legend overlaps arrow A -> B. Make the figure larger, shorten the legend's entries, or give the",
      "legend more room."))
  expect_identical(report(text = c(-60, 9, 24, 26))$message,
    paste("The legend overlaps the label of A. Make the figure larger, shorten the label, or move it off the",
      "legend with label_nudge."))
})

test_that("the keys and the filled backgrounds of a legend cover what is under them", {
  rect <- function(...) grid::rectGrob(gp = grid::gpar(...))
  expect_true(.metro_filled(rect(fill = "white")))
  expect_true(.metro_filled(rect(fill = "#FFFFFF80")))
  expect_true(.metro_filled(rect(fill = grid::linearGradient(c("white", "black")))))
  for (grob in list(rect(), rect(fill = NA), rect(fill = "transparent"), grid::nullGrob()))
    expect_false(.metro_filled(grob))
  # A legend 40 mm wide and 20 mm tall in the middle of a page of 100 by
  # 60 mm, whose table of entries has 5 mm of room around it: a key 10 mm
  # wide, and a label beside it.
  covers <- function(fill) {
    mm <- function(x) grid::unit(x, "mm")
    entries <- gtable::gtable(mm(c(10, 20)), mm(10))
    entries <- gtable::gtable_add_grob(entries, list(grid::circleGrob(), grid::textGrob("Exposure")), t = 1,
      l = 1:2, name = c("key-1-1-1", "label-1-1"))
    legend <- gtable::gtable(mm(c(5, 30, 5)), mm(c(5, 10, 5)))
    legend <- gtable::gtable_add_grob(legend, list(rect(fill = fill), entries), t = c(1, 2), b = c(3, 2),
      l = c(1, 2), r = c(3, 2), name = c("background", "layout"))
    record <- .metro_text_record()
    grid::grid.newpage()
    grid::grid.draw(.metro_measure_legend(legend, record, 1L))
    unname(as.matrix(do.call(rbind, record$covers)[-1L]))
  }
  grDevices::pdf(NULL, width = 100 / 25.4, height = 60 / 25.4)
  on.exit(grDevices::dev.off(), add = TRUE)
  key <- c(35, 45, 25, 35)
  expect_equal(covers(NA), rbind(key), tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(covers("white"), rbind(c(30, 70, 20, 40), key), tolerance = 1e-6, ignore_attr = TRUE)
})

test_that("a legend's keys, and the drawing under it, are recorded where they are drawn", {
  skip_if_not_installed("svglite")
  p <- metro_dag(.mislead_chain(), exposure = "A", outcome = "D")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  seen <- NULL
  with_mocked_bindings(save_metro_dag(file, p, width = 120),
    .metro_report_legends = function(record) seen <<- list(covers = record$covers, drawings = record$drawings))
  svg <- readLines(file, warn = FALSE)
  value <- function(lines, name) as.numeric(sub(paste0(".* ", name, "='([^']+)'.*"), "\\1", lines))
  height <- as.numeric(strsplit(sub(".* viewBox='([^']+)'.*", "\\1", grep("<svg ", svg, value = TRUE)[[1L]]),
    " ", fixed = TRUE)[[1L]])[[4L]]
  circles <- grep("<circle ", svg, fixed = TRUE, value = TRUE)
  mm <- 25.4 / 72
  nearest <- function(x, y) min(sqrt((value(circles, "cx") * mm - x)^2 +
    ((height - value(circles, "cy")) * mm - y)^2))
  # The keys of the exposure, the outcome and the observed variables have
  # cells of 4 by 4 mm, with a circle in the middle of each.
  keys <- unique(round(as.matrix(do.call(rbind, seen$covers)[-1L]), 6L))
  expect_identical(nrow(keys), 3L)
  expect_equal(unname(cbind(keys[, 2L] - keys[, 1L], keys[, 4L] - keys[, 3L])), matrix(4, 3L, 2L), tolerance = 1e-5)
  for (i in seq_len(3L)) expect_lt(nearest(mean(keys[i, 1:2]), mean(keys[i, 3:4])), 0.02)
  # Every station is drawn as a circle.
  expect_length(seen$drawings, 1L)
  panel <- seen$drawings[[1L]]
  for (i in seq_len(4L)) expect_lt(nearest(panel$nodes$x[i] + panel$origin[1L],
    panel$nodes$y[i] + panel$origin[2L]), 0.02)
})

test_that("a label moved over a legend outside the panel is reported", {
  # The base device has the same text metrics on every platform.
  testthat::local_mocked_bindings(.metro_cairo_available = function() FALSE, .package = "metrodag")
  # The legend stands beside the panel, level with the chain; the label of D
  # is moved onto it.
  beside <- metro_dag(.mislead_chain(), exposure = "A", outcome = "D", labels = c(D = "Outcome at follow-up"),
    style = metro_style(legend_position = "right"), label_nudge = list(D = c(25, 0)))
  issues <- diagnose_metro_dag(beside, width = 150)$issues
  rows <- issues[issues$type == "legend_overlap", ]
  expect_identical(rows$node, "D")
  expect_identical(rows$message, paste("The legend overlaps the label of D. Increase the export size, shorten the",
    "label, or move it off the legend with label_nudge."))
  # The shared legend of a comparison stands below its last panel.
  shared <- compare_metro_dags(.mislead_chain(), list(First = list(exposure = "A", outcome = "D"),
    Second = list(exposure = "B", outcome = "D")), ncol = 1, label_nudge = list(B = c(5, -40)))
  issues <- diagnose_metro_dag(shared, width = 120)$issues
  rows <- issues[issues$type == "legend_overlap", ]
  expect_identical(rows$panel, "2")
  expect_identical(rows$node, "B")
})

test_that("a legend over a DAG in a patchwork composition stops its export", {
  skip_if_not_installed("patchwork")
  covered <- .mislead_legend()
  plain <- metro_dag(.mislead_chain(), legend = FALSE)
  issues <- diagnose_metro_dag(patchwork::wrap_plots(plain, covered, ncol = 1), width = 120, height = 100)$issues
  expect_identical(unique(issues$type), "legend_overlap")
  expect_identical(unique(issues$panel), "2")
  expect_true(any(issues$from == "B" & issues$to == "C", na.rm = TRUE))
  # So does one placed with as_metro_grob(), which has its own record.
  wrapped <- patchwork::wrap_plots(plain, patchwork::wrap_elements(full = as_metro_grob(covered)), ncol = 1)
  issues <- diagnose_metro_dag(wrapped, width = 120, height = 100)$issues
  expect_identical(unique(issues$type), "legend_overlap")
  expect_true(any(issues$from == "B" & issues$to == "C", na.rm = TRUE))
})
