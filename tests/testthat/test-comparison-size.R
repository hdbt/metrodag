# Comparisons that do not fit say what size would, as single plots do, and
# figures whose automatic height was limited to 220 mm say what height they
# need.

.test_size_error <- function(expr) tryCatch({
  suppressWarnings(expr)
  NA_character_
}, error = conditionMessage)

test_that("a comparison too small for its panels names the width it needs", {
  skip_on_cran()
  labels <- c(C = "Socioeconomic background", X = "Cigarette consumption", M = "Tar deposit in lung",
    Y = "Lung cancer risk", U = "Unmeasured inheritance", S = "Occupational hazards")
  views <- list(
    Total = list(exposure = "X", outcome = "Y", adjusted = "C", unobserved = "U"),
    Crude = list(exposure = "X", outcome = "Y", unadjusted = TRUE, unobserved = "U"))
  cmp <- compare_metro_dags(metrodag_examples("causal"), views, labels = labels)
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  error <- .test_size_error(save_metro_dag(file, cmp, width = 85))
  expect_match(error, "drawing problems in panels 1, 2")
  expect_match(error, "Export at least about [0-9]+ mm wide")
  expect_false(grepl("Increase export width/height", error, fixed = TRUE))
  expect_false(grepl("Automatic height was limited", error, fixed = TRUE))
  expect_false(file.exists(file))
  report <- diagnose_metro_dag(cmp, width = 85)
  expect_false(report$ok)
  # The arrows and stations need a wider export. Labels come within 0.5 mm
  # of the left and right edges of the page, and the legend within 1 mm of
  # its bottom edge, so with other fonts some text may run off the page
  # too: its advice names the export width or height, as the side it
  # crosses needs.
  errors <- report$issues$severity == "error"
  text <- report$issues$type == "text_bounds"
  expect_true(any(errors & !text))
  expect_true(all(grepl("export width", report$issues$suggestion[errors & !text], fixed = TRUE)))
  expect_true(all(grepl("^Increase the export (width|height)", report$issues$suggestion[errors & text])))
  # The estimate is checked at its own size, and the export fits there.
  expect_named(report$min_size, "width")
  expect_gt(report$min_size[["width"]], 85)
  expect_lte(report$min_size[["width"]], 160)
  expect_true(diagnose_metro_dag(cmp, width = report$min_size[["width"]])$ok)
  expect_no_error(suppressWarnings(save_metro_dag(file, cmp, width = report$min_size[["width"]])))
  expect_true(file.exists(file))
  expect_null(diagnose_metro_dag(cmp, width = 180)$min_size)
})

test_that("comparison size estimates allow for columns, gaps and the legend", {
  config <- list(figure_size = c(60, 50), available = c(50, 30),
    export = list(automatic_height = FALSE, scale = 1))
  single <- .metro_needed_size(config, c(50, 30), 1.5)
  expect_equal(single, c(width = 90, height = 70))
  config$comparison <- list(columns = 3L, rows = 2L, gap = 4, legend = 12)
  # Three cells of 10 + 78.75 mm and two gaps; two cells of 20 + 47.25 mm,
  # one gap and the legend.
  expect_equal(.metro_needed_size(config, c(50, 30), 1.5), c(width = 275, height = 155))
  expect_equal(.metro_larger_size(c(width = 100), c(width = 90, height = 80)),
    c(width = 100, height = 80))
  expect_equal(.metro_larger_size(NULL, c(height = 80)), c(height = 80))
})

test_that("a single plot limited to 220 mm of automatic height says what it needs", {
  skip_on_cran()
  i <- seq_len(29L)
  edges <- rbind(cbind(paste0("A", i), paste0("A", i + 1L)), cbind(paste0("B", i), paste0("B", i + 1L)),
    cbind(paste0("A", i), paste0("B", i + 1L)))
  p <- metro_dag(edges, direction = "down", labels = FALSE, legend = FALSE)
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  error <- .test_size_error(save_metro_dag(file, p, width = 85))
  expect_match(error, "Automatic height was limited to 220 mm; this figure needs about ([0-9]+) mm. Pass `height = \\1`.")
  expect_false(grepl("more columns", error, fixed = TRUE))
  needed <- as.numeric(sub(".*this figure needs about ([0-9]+) mm.*", "\\1", error))
  expect_gt(needed, 220)
  report <- diagnose_metro_dag(p, width = 85)
  expect_false(report$ok)
  expect_equal(unname(report$dimensions["height"]), 220, tolerance = 0.5)
  expect_true("height" %in% names(report$min_size))
  expect_gte(report$min_size[["height"]], needed)
  expect_no_error(save_metro_dag(file, p, width = 85, height = report$min_size[["height"]]))
  # In other units the height to pass is converted.
  error <- .test_size_error(save_metro_dag(file, p, width = 8.5, units = "cm"))
  expect_match(error, sprintf("this figure needs about %d mm. Pass `height = %s`.", needed,
    format(needed / 10)), fixed = TRUE)
  # An explicit height is never described as limited.
  error <- .test_size_error(save_metro_dag(file, p, width = 85, height = 200))
  expect_false(is.na(error))
  expect_false(grepl("Automatic height", error, fixed = TRUE))
})

test_that("a comparison limited to 220 mm of automatic height suggests more columns", {
  skip_on_cran()
  # Four panels of the routes from the `uncross` stage would fit.
  dense <- .test_layout_without(metrodag_examples("dense"), ".uncross_routes", direction = "right")
  cmp <- compare_metro_dags(dense, rep(list(list()), 4L), ncol = 1L, labels = FALSE)
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  error <- .test_size_error(save_metro_dag(file, cmp, width = 120))
  expect_match(error, "drawing problems in panels 1, 2, 3, 4")
  expect_match(error, "Automatic height was limited to 220 mm; this figure needs about ([0-9]+) mm. Pass `height = \\1` or use more columns.")
  needed <- as.numeric(sub(".*this figure needs about ([0-9]+) mm.*", "\\1", error))
  report <- diagnose_metro_dag(cmp, width = 120)
  expect_false(report$ok)
  expect_true("height" %in% names(report$min_size))
  expect_gte(report$min_size[["height"]], needed)
  expect_true(diagnose_metro_dag(cmp, width = 120, height = report$min_size[["height"]])$ok)
  # With the views side by side, the automatic height is not limited.
  wide <- compare_metro_dags(dense, rep(list(list()), 4L), ncol = 4L, labels = FALSE)
  error <- .test_size_error(save_metro_dag(file, wide, width = 120))
  if (!is.na(error)) expect_false(grepl("Automatic height", error, fixed = TRUE))
})

test_that("a panel limited by automatic height is first advised to grow taller", {
  # A comparison cell of two rows limited to 220 mm of automatic height: the
  # panel is 125.9 x 75 mm in 169.9 x 75 mm of room, so a taller figure alone
  # lets it grow to fill the width (scale 1.35), at the height automatic
  # sizing would choose: two cells of 25.3 + 101.2 mm, a gap and the legend.
  config <- list(figure_size = c(179.9, 100.3), available = c(169.9, 75), limiting = "height",
    export = list(automatic_height = TRUE, scale = 1),
    comparison = list(columns = 1L, rows = 2L, gap = 4, legend = 20))
  expect_equal(.metro_needed_size(config, c(125.9, 75), 1.15), c(height = 260))
  # An estimate beyond that fill does not grow the width at once:
  # diagnose_metro_dag() checks the taller figure first.
  expect_equal(.metro_needed_size(config, c(125.9, 75), 1.488), c(height = 280))
  # Nor does a drawing that has to grow by 1.3 at any rate, but one that has
  # to grow by 1.4 would not fit the taller figure.
  expect_equal(.metro_needed_size(config, c(125.9, 75), 1.488, least = 1.3), c(height = 280))
  expect_equal(.metro_needed_size(config, c(125.9, 75), 1.488, least = 1.4), c(width = 210, height = 310))
  # With an explicit height, both dimensions grow as before.
  config$export$automatic_height <- FALSE
  expect_equal(.metro_needed_size(config, c(125.9, 75), 1.488), c(width = 210, height = 310))
})

test_that("crowded labels are advised fewer columns only where the panels grow", {
  # Two panels side by side at 120 mm, each in a cell of 58 x 52 mm with
  # 10 x 15 mm of titles and margins around a 48 x 25 mm panel, under an
  # automatic height. Stacked, each panel is 110 mm wide, and the figure is
  # 2 x (57.3 + 15) + 4 + 12 = 160.6 mm tall.
  config <- list(figure_size = c(58, 40), available = c(48, 25),
    export = list(automatic_height = TRUE, scale = 1),
    comparison = list(columns = 2L, rows = 1L, gap = 4, legend = 12, panels = 2L))
  expect_identical(.metro_fewer_columns(config, c(48, 25)), 1L)
  expect_identical(.metro_columns_advice(1L), "use fewer columns (`ncol = 1`)")
  # Under the given height of 52 mm, two rows leave each panel 3 mm of height.
  config$export$automatic_height <- FALSE
  expect_null(.metro_fewer_columns(config, c(48, 25)))
  # Panels twice as tall as wide: stacked, the figure would be 486 mm tall,
  # and the automatic height stops at 220 mm, where each panel is 43.5 mm
  # wide.
  tall <- list(figure_size = c(58, 111), available = c(48, 96),
    export = list(automatic_height = TRUE, scale = 1),
    comparison = list(columns = 2L, rows = 1L, gap = 4, legend = 12, panels = 2L))
  expect_null(.metro_fewer_columns(tall, c(48, 96)))
  # Three panels at 182 mm, whose aspect is 0.8: in one column the figure
  # would be 478 mm tall and the panels 64.6 mm wide; in two columns it is
  # 172.4 mm tall and they are 79 mm wide, instead of 48.
  three <- list(figure_size = c(58, 53.4), available = c(48, 38.4),
    export = list(automatic_height = TRUE, scale = 1),
    comparison = list(columns = 3L, rows = 1L, gap = 4, legend = 12, panels = 3L))
  expect_identical(.metro_fewer_columns(three, c(48, 38.4)), 2L)
  # A single plot, a comparison in one column, and a panel drawn without its
  # figure's size (as in a cell of a composition) are advised nothing.
  expect_null(.metro_fewer_columns(config[c("figure_size", "available", "export")], c(48, 25)))
  config$comparison$columns <- 1L
  expect_null(.metro_fewer_columns(config, c(48, 25)))
  expect_null(.metro_fewer_columns(three[c("comparison", "export")], c(48, 38.4)))
  # The suggestions of the label types name the columns; others do not.
  state <- new.env(parent = emptyenv())
  state$issues <- list()
  report <- function(type) {
    .metro_render_report(list(diagnostic_state = state, limiting = "width", fewer_columns = 1L),
      type, "warning", "message")
    state$issues[[length(state$issues)]]$suggestion
  }
  expect_identical(report("label_association"),
    "Increase the export width, use fewer columns (`ncol = 1`), shorten labels, or move the label with label_nudge.")
  expect_identical(report("label_route"),
    "Increase width/height, use fewer columns (`ncol = 1`), shorten labels, or adjust label_nudge.")
  expect_false(grepl("ncol", report("arrowhead_overlap"), fixed = TRUE))
})

test_that("gallery 01's crowded comparison at 120 mm advises one column", {
  skip_on_cran()
  # Side by side, three labels read as other stations' (see
  # test-label-association.R). Drawn on base pdf(), with the same font
  # metrics everywhere.
  testthat::local_mocked_bindings(.metro_cairo_available = function() FALSE, .package = "metrodag")
  example <- .metro_gallery_examples[[1L]]
  roles <- example[intersect(names(example), c("exposure", "outcome", "adjusted", "unobserved"))]
  views <- list(Adjusted = roles, Crude = list(exposure = example$exposure, outcome = example$outcome))
  p <- compare_metro_dags(example$edges, views, labels = example$labels)
  labels <- function(report) report$issues[startsWith(report$issues$type, "label_"), ]
  advised <- labels(diagnose_metro_dag(p, width = 120, device = "pdf"))
  expect_true(nrow(advised) > 0L)
  expect_true(all(grepl("use fewer columns (`ncol = 1`), ", advised$message, fixed = TRUE)))
  expect_true(all(grepl("use fewer columns (`ncol = 1`), ", advised$suggestion, fixed = TRUE)))
  # The page can also be taller, so wider rows are advised as well (see
  # test-row-spacing.R).
  association <- advised$message[advised$type == "label_association"][1L]
  expect_true(endsWith(association, paste("Increase the export width, use fewer columns (`ncol = 1`),",
    "spread the rows (`row_spacing = 1.5`), draw codes with a key (`codes = TRUE`), shorten labels, or use",
    "label_nudge.")))
  route <- advised$message[advised$type == "label_route"][1L]
  expect_true(endsWith(route, paste("Increase the export width, use fewer columns (`ncol = 1`),",
    "spread the rows (`row_spacing = 1.5`), or shorten labels.")))
  # Under the height that the figure has now, two rows would leave each
  # panel less room, as wider rows would, and the warnings give the advice
  # they gave before.
  fixed <- labels(diagnose_metro_dag(p, width = 120, height = 75, device = "pdf"))
  expect_true(nrow(fixed) > 0L)
  expect_false(any(grepl("ncol|row_spacing", c(fixed$message, fixed$suggestion))))
  # A single plot is never advised columns.
  single <- do.call(metro_dag, c(list(graph = example$edges, labels = example$labels), roles))
  alone <- labels(diagnose_metro_dag(single, width = 60, device = "pdf"))
  expect_true(nrow(alone) > 0L)
  expect_false(any(grepl("ncol", c(alone$message, alone$suggestion), fixed = TRUE)))
})

test_that("the automatic-height note is given only when a taller figure can help", {
  issues <- function(...) data.frame(type = c(...), severity = "error", stringsAsFactors = FALSE)
  state <- new.env(parent = emptyenv())
  expect_true(.metro_height_helps(issues("edge_short", "edge_station", "edge_endpoint", "station_overlap"), state))
  expect_false(.metro_height_helps(issues("edge_short", "edge_zero_length"), state))
  expect_false(.metro_height_helps(issues("station_bounds", "edge_bounds"), state))
  expect_false(.metro_height_helps(issues("render_error"), state))
  # Warnings never count; a figure with no error needs no note.
  expect_false(.metro_height_helps(data.frame(type = "label_overlap", severity = "warning"), state))
  # A panel estimate of the height always helps.
  state$min_size <- c(height = 300)
  expect_true(.metro_height_helps(issues("edge_zero_length", "edge_short"), state))
  # Stations drawn at one point overlap at any size.
  state <- new.env(parent = emptyenv())
  state$coincident <- TRUE
  expect_false(.metro_height_helps(issues("station_overlap"), state))
  # A note whose figure must also be wider names both arguments.
  limited <- list(height = 300, scale = 1, factor = 10, columns = TRUE)
  expect_identical(.metro_height_note(limited, c(width = 210, height = 305)),
    "Automatic height was limited to 220 mm; this figure needs about 210 x 305 mm (width x height). Pass `width = 21, height = 30.5` or use more columns.")
})

test_that("problems a taller figure does not fix get no automatic-height note", {
  skip_on_cran()
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  edges <- cbind(paste0("N", 1:13), paste0("N", 2:14))
  layout <- layout_metro_dag(edges, direction = "down")
  tall <- metro_dag(layout, labels = FALSE, legend = FALSE)
  expect_true(diagnose_metro_dag(tall, width = 85)$ok)
  no_note <- function(plot, types) {
    error <- .test_size_error(save_metro_dag(file, plot, width = 85))
    expect_false(is.na(error))
    expect_false(grepl("Automatic height", error, fixed = TRUE))
    report <- diagnose_metro_dag(plot, width = 85)
    expect_false(report$ok)
    expect_true(all(types %in% report$issues$type))
    expect_false("height" %in% names(report$min_size))
  }
  # Coordinate limits that cut off half of the graph.
  ranges <- ggplot2::ggplot_build(tall)$layout$panel_params[[1L]]$y.range
  no_note(suppressMessages(tall + ggplot2::coord_cartesian(ylim = c(mean(ranges), ranges[2L]),
    expand = FALSE)), c("station_bounds", "edge_bounds"))
  # Move station `node` onto station `onto`, keeping routes continuous; with
  # `whole`, its outgoing routes collapse onto that point.
  collapse <- function(node, onto, whole = FALSE) {
    moved <- layout
    target <- moved$nodes[moved$nodes$node == onto, c("x", "y")]
    moved$nodes[moved$nodes$node == node, c("x", "y")] <- target
    first <- moved$edges$from == node & (whole | moved$edges$segment == 1L)
    last <- moved$edges$to == node
    if (any(last)) last <- last & moved$edges$segment == max(moved$edges$segment[last])
    moved$edges[first, c("x", "y")] <- target
    if (whole) moved$edges[first, c("xend", "yend")] <- target
    moved$edges[last, c("xend", "yend")] <- target
    metro_dag(moved, labels = FALSE, legend = FALSE)
  }
  # A collapsed edge, whose stations also coincide.
  collapsed <- expect_no_warning(collapse("N1", "N2", whole = TRUE))
  no_note(collapsed, c("edge_zero_length", "station_overlap"))
  # Routes through the centres of stations, and two stations at one point:
  # only size problems in name, but no size separates them.
  through <- expect_no_warning(collapse("N7", "N14"))
  no_note(through, c("edge_station", "station_overlap"))
})

test_that("a capped comparison names the height it needs, at the export width where that is enough", {
  skip_on_cran()
  # The epidemiological example of the audit in one column.
  edges <- data.frame(
    from = c("A", "A", "A", "A", "A", "G", "G", "S", "S", "S", "S", "K", "K", "L", "P", "B", "B",
      "H", "H", "D", "D", "X", "U", "U", "U", "X", "Y"),
    to = c("K", "H", "D", "X", "Y", "X", "Y", "K", "L", "X", "Y", "H", "Y", "B", "B", "H", "D",
      "X", "Y", "X", "Y", "Y", "X", "P", "Y", "R", "R"))
  labels <- c(A = "Age at baseline", G = "Sex", S = "Socioeconomic position",
    K = "Current smoking", L = "Alcohol consumption", P = "Systolic pressure",
    B = "Body mass index", H = "Hypertension", D = "Type 2 diabetes",
    X = "Statin prescription", Y = "Major cardiovascular event",
    U = "Health-seeking behaviour", R = "Retained in follow-up")
  fixed <- attr(metro_dag(edges, labels = labels, exposure = "X", outcome = "Y",
    adjusted = c("A", "G", "S", "H", "D"), unobserved = "U", selected = "R"), "metrodag_layout")
  views <- list(Crude = list(exposure = "X", outcome = "Y", unadjusted = TRUE),
    Adjusted = list(exposure = "X", outcome = "Y", adjusted = c("A", "G", "S", "H", "D")))
  cmp <- compare_metro_dags(fixed, labels = labels, ncol = 1, views, node_size = 2.2)
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  error <- .test_size_error(save_metro_dag(file, cmp, width = 180))
  expect_false(is.na(error))
  expect_false(grepl("width x height", error, fixed = TRUE))
  expect_false(grepl("mm wide", error, fixed = TRUE))
  # The problem that the error gives in full need not be the one that needs
  # the most height. That depends on the size of the panels, and devices
  # measure the text around them differently.
  note <- "this figure needs about ([0-9]+) mm[.] Pass `height = \\1` or use more columns[.]"
  expect_match(error, note)
  advised <- as.numeric(regmatches(error, regexec(note, error))[[1L]][2L])
  first <- as.numeric(sub(".*Export at least about ([0-9]+) mm tall.*", "\\1", error))
  expect_lte(first, advised)
  # diagnose_metro_dag() checks the advice at the export width; a size it
  # reports is one at which the figure was found to fit.
  report <- diagnose_metro_dag(cmp, width = 180)
  expect_identical(names(report$min_size), "height")
  expect_gt(report$min_size[["height"]], 220)
  expect_lte(report$min_size[["height"]], advised)
  # With larger stations D -> Y would touch X in a taller figure too, so the
  # error names both dimensions at once.
  cmp <- compare_metro_dags(fixed, labels = labels, ncol = 1, views)
  error <- .test_size_error(save_metro_dag(file, cmp, width = 180))
  note <- "this figure needs about ([0-9]+) x ([0-9]+) mm [(]width x height[)]. Pass `width = \\1, height = \\2`"
  expect_match(error, note)
  advised <- as.numeric(regmatches(error, regexec(note, error))[[1L]][-1L])
  report <- diagnose_metro_dag(cmp, width = 180)
  expect_equal(report$min_size, c(width = advised[1L], height = advised[2L]))
})

test_that("sizes are written in the caller's units, with millimetres alongside", {
  expect_identical(.metro_size_text(c(width = 60)), "60 mm width")
  expect_identical(.metro_size_text(c(width = 60), "in", c(width = "wide", height = "tall")),
    "2.4 in (60 mm) wide")
  expect_identical(.metro_size_text(c(height = 65), "cm"), "6.5 cm (65 mm) height")
  expect_identical(.metro_size_text(c(width = 60, height = 90)), "60 x 90 mm (width x height)")
  expect_identical(.metro_size_text(c(width = 60, height = 90), "in"),
    "2.4 x 3.6 in (width x height; 60 x 90 mm)")
  # The millimetres are the estimate rounded up, not the rounded inches
  # converted back: 4.7 in is 119.38 mm, which rounds to 119 mm, less than a
  # need of 119.3 mm.
  expect_identical(.metro_size_text(c(width = 119.3), "in"), "4.7 in (120 mm) width")
  expect_identical(.metro_size_text(c(width = 119.3, height = 80.2), "cm"),
    "12 x 8.1 cm (width x height; 120 x 81 mm)")
  expect_identical(.metro_size_text(c(width = 119.3)), "120 mm width")
  # Lengths are rounded up to a tenth of a centimetre or inch, so that a size
  # stated in those units is never smaller than the estimate; lengths that
  # are whole tenths stay as they are.
  expect_equal(.metro_in_units(c(width = 60, height = 635), "in"), c(width = 2.4, height = 25))
  expect_equal(.metro_in_units(c(width = 2.4 * 25.4), "in"), c(width = 2.4))
  expect_equal(.metro_in_units(c(width = 65), "cm"), c(width = 6.5))
  expect_equal(.metro_in_units(c(width = 65), "mm"), c(width = 65))
  # Only a millimetre width below 25 is read as a slip from ggsave()'s inches.
  expect_identical(.metro_units_hint(25, "mm"), "")
  expect_identical(.metro_units_hint(7, "in"), "")
  expect_match(.metro_units_hint(7, "mm"), "`width = 7` asks for a figure 7 mm wide", fixed = TRUE)
})

test_that("size advice uses the export's units, and min_size stays in millimetres", {
  skip_on_cran()
  p <- metro_dag(layout_metro_dag(metrodag_examples("causal")), exposure = "X", outcome = "Y")
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  error <- .test_size_error(save_metro_dag(file, p, width = 1.2, units = "in"))
  expect_match(error, "Export at least about [0-9.]+ in \\([0-9]+ mm\\) wide")
  expect_match(error, "Altogether the figure needs about [0-9.]+ in \\([0-9]+ mm\\) width")
  expect_false(grepl("millimetres", error, fixed = TRUE))
  report <- diagnose_metro_dag(p, width = 1.2, units = "in")
  # min_size is in millimetres whatever the units, as it was in 0.3.0, and
  # carries nothing but its names.
  expect_named(report$min_size, "width")
  expect_identical(names(attributes(report$min_size)), "names")
  expect_identical(report$min_size, diagnose_metro_dag(p, width = 1.2 * 25.4)$min_size)
  expect_identical(report$min_size, diagnose_metro_dag(p, width = 3.048, units = "cm")$min_size)
  width <- report$min_size[["width"]]
  expect_gt(width, 1.2 * 25.4)
  expect_lt(width, 130)
  # It fits when passed back with the default units, millimetres.
  expect_true(diagnose_metro_dag(p, width = width)$ok)
  expect_no_error(suppressWarnings(save_metro_dag(file, p, width = report$min_size[["width"]])))
  unlink(file)
  # print() states it in the units of the call, rounded up to a tenth, with
  # the millimetres alongside.
  expect_output(print(report), sprintf("Needs about %s in (%d mm) width at these node and line sizes.",
    format(ceiling(width / 25.4 * 10 - 1e-6) / 10), as.integer(width)), fixed = TRUE)
  # Millimetres read as before.
  report <- diagnose_metro_dag(p, width = 30)
  expect_identical(names(attributes(report$min_size)), "names")
  expect_output(print(report), sprintf("Needs about %d mm width at", report$min_size[["width"]]), fixed = TRUE)
  error <- .test_size_error(save_metro_dag(file, p, width = 30))
  expect_match(error, "Export at least about [0-9]+ mm wide or reduce")
  expect_match(error, "Altogether the figure needs about [0-9]+ mm width at these sizes.")
  expect_false(file.exists(file))
})

test_that("a figure under 25 mm wide says that its width is in millimetres", {
  chain <- layout_metro_dag(metrodag_examples("chain"))
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  hint <- paste("`width` is in millimetres: `width = 7` asks for a figure 7 mm wide.",
    "Pass `units = \"in\"` or `units = \"cm\"` for inches or centimetres.")
  p <- metro_dag(chain, labels = FALSE, legend = FALSE)
  expect_match(.test_size_error(save_metro_dag(file, p, width = 7, height = 5)), hint, fixed = TRUE)
  # So does a comparison too narrow to draw at all.
  cmp <- compare_metro_dags(chain, list(list(), list()), labels = FALSE)
  error <- .test_size_error(save_metro_dag(file, cmp, width = 7))
  expect_match(error, "too narrow", fixed = TRUE)
  expect_match(error, hint, fixed = TRUE)
  # Centimetres and inches are taken as given.
  expect_false(grepl("millimetres", .test_size_error(save_metro_dag(file, p, width = 0.7, units = "cm")),
    fixed = TRUE))
  expect_false(file.exists(file))
})

test_that("the millimetre hint is given only for problems a larger figure clears", {
  p <- metro_dag(metrodag_examples("chain"), labels = FALSE, legend = FALSE)
  hint <- .metro_units_hint(7, "mm")
  # Draw `p` reporting one problem of `type`, as an export 7 mm wide would.
  collected <- function(type, on_error = "stop") {
    plot <- .metro_with_config(p, list(on_error = on_error))
    draw <- function(plot) {
      layer <- Find(function(l) inherits(l$geom, "GeomMetroDag"), plot$layers)
      .metro_render_report(layer$geom_params$config, type, "error", "A drawing problem.")
    }
    tryCatch(.metro_draw_collected(plot, draw, hint = hint), error = conditionMessage,
      warning = conditionMessage)
  }
  for (type in .metro_size_issue_types) {
    expect_identical(collected(type), paste0("A drawing problem.", hint), info = type)
  }
  expect_identical(collected("edge_zero_length"), "A drawing problem.")
  expect_identical(collected("render_error"), "A drawing problem.")
  expect_match(collected("edge_short", "warn"), hint, fixed = TRUE)
  expect_false(grepl("millimetres", collected("edge_zero_length", "warn"), fixed = TRUE))
  expect_true(all(.metro_size_issue_types %in% .metro_issue_types))
})
