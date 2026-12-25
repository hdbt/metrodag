# Text that runs off the page is reported as text_bounds: an error when the
# figure is exported, so that save_metro_dag() refuses to write it, and a
# warning when it is printed. Titles, legends and rank headers are measured
# where grid draws them, and labels where metrodag places them, on the
# device: the page is the whole device.

.text_headers <- c("Baseline assessment", "Wave 1", "Wave 2", "Wave 3", "End of study")
.text_causal <- .test_once(function() layout_metro_dag(metrodag_examples("causal")))
.text_down <- .test_once(function() layout_metro_dag(metrodag_examples("causal"), direction = "down"))
.text_edge <- list(edge_style = list("C->Y" = list(linetype = "dotted")),
  edge_legend = c(dotted = "Assumed, uncertain, from earlier work in another cohort"))
.text_views <- list(
  A = list(exposure = "X", outcome = "Y", unadjusted = TRUE),
  B = list(exposure = "X", outcome = "Y", adjusted = "C"),
  C = list(exposure = "X", outcome = "Y", selected = "S"),
  D = list(exposure = "X", outcome = "Y", unobserved = "U"))

# The text_bounds rows of a diagnostics report.
.text_issues <- function(report) report$issues[report$issues$type == "text_bounds", , drop = FALSE]

# The strings that an SVG file has off the page by more than 0.25 mm.
.text_off_page <- function(file) .svg_text_off_page(file, slack = 0.25 * 72 / 25.4)

# The device on which save_metro_dag() and diagnose_metro_dag() draw a PDF,
# opened on `file`.
.text_export_device <- function(file)
  if (.metro_cairo_available()) grDevices::cairo_pdf(file) else grDevices::pdf(file)

# Whether the device that `open(file)` opens draws the labels of the
# MetroDAG plot `p` as wide as the base pdf() device, which takes the
# widths of Helvetica from its font metrics on every platform. Arial and
# Liberation Sans have the same widths. Labels are placed by the widths of
# their text, so a test that needs a label in one place holds in these
# fonts, but not, say, in DejaVu Sans or Verdana, whose text is about a
# tenth wider.
.text_helvetica_widths <- function(open, p) {
  family <- Find(function(l) inherits(l$geom, "GeomMetroDag"), p$layers)$geom_params$config$family
  width <- function() grid::convertWidth(grid::grobWidth(grid::textGrob("Variable A gypsy NOX,",
    gp = grid::gpar(fontfamily = family))), "mm", valueOnly = TRUE)
  grDevices::pdf(NULL)
  reference <- width()
  grDevices::dev.off()
  file <- tempfile()
  open(file)
  on.exit({
    grDevices::dev.off()
    unlink(file)
  })
  abs(width() / reference - 1) < 0.02
}

# The issues of the drawing warnings given while `code` runs.
.text_warned <- function(code) {
  issues <- NULL
  withCallingHandlers(code, warning = function(w) {
    if (!is.null(w$issues)) issues <<- rbind(issues, w$issues)
    invokeRestart("muffleWarning")
  })
  issues
}

test_that("an export refuses a legend that runs off the page, and writes it as drawn on request", {
  skip_if_not_installed("svglite")
  # At 85 mm the dotted arrow's legend entry is wider than the page, at any
  # height.
  p <- do.call(metro_dag, c(list(.text_down(), exposure = "X", outcome = "Y",
    rank_labels = .text_headers), .text_edge))
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  for (height in list(NULL, 150, 400)) {
    error <- tryCatch(save_metro_dag(file, p, width = 85, height = height), error = function(e) e)
    expect_s3_class(error, "metrodag_render_error")
    expect_match(conditionMessage(error),
      "^The legend runs [0-9.]+ mm past the right edge of the page\\. Increase the export width")
    expect_identical(error$issues$type, "text_bounds")
    expect_false(file.exists(file))
  }
  report <- diagnose_metro_dag(p, width = 85, device = "svg")
  expect_false(report$ok)
  issue <- .text_issues(report)
  expect_identical(nrow(issue), 1L)
  expect_identical(issue$severity, "error")
  expect_identical(issue$panel, "1")
  expect_true(is.na(issue$node))
  expect_match(issue$suggestion, "Increase the export width, or shorten the legend's entries", fixed = TRUE)
  # Nothing is left out, so on_error = "warn" writes the figure as drawn,
  # without the stamp of an incomplete drawing. The text that the export
  # reported is the text that the file has off the page.
  expect_warning(save_metro_dag(file, p, width = 85, on_error = "warn"),
    "the figure was drawn with that text off the page (on_error = \"warn\")", fixed = TRUE)
  expect_identical(.text_off_page(file), "Assumed, uncertain, from earlier work in another cohort")
  expect_false(any(grepl("Incomplete", readLines(file, warn = FALSE), fixed = TRUE)))
  # A wider figure has the legend on the page, and so has a legend whose
  # text the theme leaves out. The entry fits from 120 mm in Arial, and from
  # 140 mm in Verdana, whose text is about a tenth wider.
  expect_identical(nrow(.text_issues(diagnose_metro_dag(p, width = 150, device = "svg"))), 0L)
  blank <- p + ggplot2::theme(legend.text = ggplot2::element_blank())
  expect_identical(nrow(.text_issues(diagnose_metro_dag(blank, width = 85, device = "svg"))), 0L)
})

test_that("a rank header off the page stops an export but only warns when the plot is printed", {
  skip_if_not_installed("svglite")
  # The first header is centred on the first rank, near the edge of a
  # drawing that the legend beside it narrows.
  p <- metro_dag(.text_causal(), exposure = "X", outcome = "Y", rank_labels = .text_headers,
    style = metro_style(legend_position = "right"))
  report <- diagnose_metro_dag(p, width = 85, device = "svg")
  issue <- .text_issues(report)
  expect_identical(nrow(issue), 1L)
  expect_match(issue$message,
    "^The rank header \"Baseline assessment\" runs [0-9.]+ mm past the left edge of the page\\.")
  expect_match(issue$suggestion, "Increase the export width", fixed = TRUE)
  expect_match(issue$suggestion, "metro_style(legend_position = \"bottom\")", fixed = TRUE)
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  expect_error(suppressWarnings(save_metro_dag(file, p, width = 85)), "The rank header \"Baseline assessment\"",
    fixed = TRUE)
  issues <- .text_warned(save_metro_dag(file, p, width = 85, on_error = "warn"))
  expect_identical(issues$message[issues$type == "text_bounds"], issue$message)
  expect_identical(.text_off_page(file), "Baseline assessment")
  # A page of a given height has no room for the legend below the drawing:
  # at 85 x 45 mm the drawing would be too small for its arrows.
  shorten <- ", or shorten rank_labels or break them over lines with \"\\n\"."
  error <- tryCatch(suppressWarnings(save_metro_dag(file, p, width = 85, height = 45)),
    error = function(e) e)
  expect_identical(error$issues$suggestion[error$issues$type == "text_bounds"],
    paste0("Increase the export width", shorten))
  # Printed on a device of the same size, the header is a warning, whatever
  # on_error, and the plot is drawn. The device's page has a given height,
  # and no export to widen.
  grDevices::pdf(NULL, width = report$dimensions[["width"]] / 25.4,
    height = report$dimensions[["height"]] / 25.4)
  on.exit(grDevices::dev.off(), add = TRUE)
  printed <- .text_warned(print(p))
  expect_identical(printed$severity[printed$type == "text_bounds"], "warning")
  expect_match(printed$message[printed$type == "text_bounds"], "The rank header \"Baseline assessment\"",
    fixed = TRUE)
  expect_identical(printed$suggestion[printed$type == "text_bounds"], paste0("Make the figure wider", shorten))
  # Headers that the theme leaves out are not checked.
  blank <- p + ggplot2::theme(axis.text.x.top = ggplot2::element_blank())
  expect_identical(nrow(.text_issues(diagnose_metro_dag(blank, width = 85, device = "svg"))), 0L)
})

test_that("comparison panels and their shared legend report text off the page", {
  # In a 2 x 2 comparison 120 mm wide, the first header of each panel in the
  # left column starts off the page.
  cmp <- compare_metro_dags(.text_causal(), .text_views, rank_labels = .text_headers)
  issue <- .text_issues(diagnose_metro_dag(cmp, width = 120))
  expect_setequal(issue$panel, c("1", "3"))
  expect_true(all(grepl("^The rank header \"Baseline assessment\" runs [0-9.]+ mm past the left edge",
    issue$message)))
  # The shared legend belongs to no panel, and still stops the export. Its
  # entry runs past the right edge of the page, and in text about a tenth
  # wider than in Arial, as in Verdana, past both edges.
  long <- "Assumed,uncertain,from-earlier-work-in-another-cohort-with-another-design"
  cmp <- compare_metro_dags(.text_causal(), .text_views[1:2], ncol = 1,
    edge_style = .text_edge$edge_style, edge_legend = c(dotted = long))
  issue <- .text_issues(diagnose_metro_dag(cmp, width = 85))
  expect_identical(nrow(issue), 1L)
  expect_true(is.na(issue$panel))
  expect_match(issue$message,
    "^The legend runs ([0-9.]+ mm past the right edge|past the left and right edges) of the page")
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  expect_error(save_metro_dag(file, cmp, width = 85), "The legend runs", class = "metrodag_render_error")
  expect_false(file.exists(file))
})

test_that("a legend beside the drawing that is taller than the page is reported", {
  groups <- stats::setNames(as.list(c("C", "M", "S", "U")),
    c("Confounders measured at baseline", "Mediators", "Selection variables", "Unmeasured"))
  tall <- function(position) metro_dag(.text_causal(), exposure = "X", outcome = "Y", adjusted = "C",
    unobserved = "U", selected = "S", node_groups = groups, style = metro_style(legend_position = position),
    edge_style = list("C->Y" = list(linetype = "dotted")), edge_legend = c(dotted = "Assumed"))
  p <- tall("right")
  # The automatic height follows the drawing, not the legend beside it. The
  # legend fits below the drawing, as that height makes room for it.
  issue <- .text_issues(diagnose_metro_dag(p, width = 120))
  expect_identical(nrow(issue), 1L)
  expect_match(issue$message, "^The legend runs .*bottom edges? of the page")
  expect_identical(issue$suggestion, paste("Increase the export height, or put the legend below the drawing",
    "with metro_style(legend_position = \"bottom\")."))
  expect_true(diagnose_metro_dag(tall("bottom"), width = 120)$ok)
  # A legend below the drawing would leave too little height for the
  # drawing on a page given as 40 mm tall.
  issue <- .text_issues(diagnose_metro_dag(p, width = 120, height = 40))
  expect_identical(issue$suggestion, "Increase the export height.")
  expect_identical(nrow(.text_issues(diagnose_metro_dag(p, width = 120, height = 80))), 0L)
  # So would it on the page of a device 50 mm tall, where the plot is
  # printed, and has no export to make taller.
  grDevices::pdf(NULL, width = 120 / 25.4, height = 50 / 25.4)
  on.exit(grDevices::dev.off(), add = TRUE)
  printed <- .text_warned(print(p))
  expect_identical(printed$suggestion[printed$type == "text_bounds"], "Make the figure taller.")
})

test_that("a label off the page is text_bounds, and one past the margin but on the page label_bounds", {
  off <- metro_dag(.text_causal(), exposure = "X", outcome = "Y", legend = FALSE,
    label_nudge = list(Y = c(30, 0)))
  report <- diagnose_metro_dag(off, width = 85)
  expect_false(report$ok)
  issue <- .text_issues(report)
  expect_identical(issue$node, "Y")
  expect_match(issue$message, "^The label of Y runs [0-9.]+ mm past the right edge of the page\\.")
  expect_match(issue$suggestion, "label_nudge", fixed = TRUE)
  expect_false("Y" %in% report$issues$node[report$issues$type == "label_bounds"])
  # Above a legend beside the drawing, the label reaches past the figure
  # margin but stays on the page.
  above <- metro_dag(.text_causal(), exposure = "X", outcome = "Y",
    style = metro_style(legend_position = "right"), label_nudge = list(Y = c(30, 20)))
  report <- diagnose_metro_dag(above, width = 150)
  expect_true(report$ok)
  expect_identical(nrow(.text_issues(report)), 0L)
  expect_identical(report$issues$node[report$issues$type == "label_bounds"], "Y")
})

test_that("the advice for a label off the page follows the edge that it crosses", {
  p <- function(nudge) metro_dag(metrodag_examples("chain"), legend = FALSE, label_nudge = nudge)
  advice <- ", shorten the label, or move it inwards with label_nudge."
  # With five units above and below the chain, which a short page would
  # otherwise trim, the height limits the drawing on a page of 120 x 40 mm.
  # That leaves more than 20 mm beside it on either side. The label of D,
  # moved 60 mm to the right, runs off the right edge. A wider page gives it
  # room, while a taller one enlarges the drawing and carries the label
  # further off.
  right <- suppressMessages(p(list(D = c(60, 0))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(add = 5)))
  report <- diagnose_metro_dag(right, width = 120, height = 40)
  expect_lt(report$panels$width, 80)
  issue <- .text_issues(report)
  expect_identical(issue$node, "D")
  expect_match(issue$message, "^The label of D runs [0-9.]+ mm past the right edge of the page\\.")
  expect_identical(issue$suggestion, paste0("Increase the export width", advice))
  crossing <- function(report) as.numeric(sub(".* runs ([0-9.]+) mm .*", "\\1", .text_issues(report)$message))
  expect_gt(crossing(diagnose_metro_dag(right, width = 120, height = 60)), crossing(report))
  expect_identical(nrow(.text_issues(diagnose_metro_dag(right, width = 160, height = 40))), 0L)
  # At 85 mm with an automatic height, the width limits the drawing, and
  # the label of A, moved 30 mm up, runs off the top edge.
  issue <- .text_issues(diagnose_metro_dag(p(list(A = c(0, 30))), width = 85))
  expect_match(issue$message, "^The label of A runs [0-9.]+ mm past the top edge of the page\\.")
  expect_identical(issue$suggestion, paste0("Increase the export height", advice))
  # Labels that cross edges both ways are told to make the page wider and
  # taller.
  issue <- .text_issues(diagnose_metro_dag(p(list(A = c(0, 30), D = c(60, 0))), width = 85))
  expect_setequal(issue$node, c("A", "D"))
  expect_identical(unique(issue$suggestion), paste0("Increase the export width and height", advice))
  # A plot printed on a device of 120 x 40 mm has no export to widen.
  grDevices::pdf(NULL, width = 120 / 25.4, height = 40 / 25.4)
  on.exit(grDevices::dev.off(), add = TRUE)
  printed <- .text_warned(print(right))
  expect_identical(printed$suggestion[printed$type == "text_bounds"], paste0("Make the figure wider", advice))
})

test_that("a tag, an axis title or an axis label off the page is text_bounds too", {
  # The help of save_metro_dag() and diagnose_metro_dag() names them.
  p <- metro_dag(.text_causal(), exposure = "X", outcome = "Y", legend = FALSE)
  tagged <- p + ggplot2::labs(tag = "Figure 2: assumed causal structure") +
    ggplot2::theme(plot.tag.position = c(0.9, 0.95))
  issue <- .text_issues(diagnose_metro_dag(tagged, width = 85))
  expect_identical(issue$severity, "error")
  expect_match(issue$message, "^The tag runs [0-9.]+ mm past the right edge of the page\\.")
  titled <- p + ggplot2::labs(x = "Calendar time since the start of the cohort study in years") +
    ggplot2::theme(axis.title.x = ggplot2::element_text(hjust = 0.9))
  issue <- .text_issues(diagnose_metro_dag(titled, width = 60))
  expect_identical(issue$severity, "error")
  expect_match(issue$message, "^The axis title runs [0-9.]+ mm past the left edge of the page\\.")
  skip_if_not_installed("patchwork")
  skip_if(utils::packageVersion("ggplot2") < "3.5.2", "patchwork needs ggplot2 3.5.2 or later")
  ordinary <- ggplot2::ggplot(data.frame(x = c("A", "A category whose name is long"), y = 1:2),
    ggplot2::aes(x, y)) + ggplot2::geom_point() + ggplot2::theme(axis.text.x = ggplot2::element_text(hjust = 0))
  issue <- .text_issues(diagnose_metro_dag(p + ordinary, width = 120, height = 50))
  expect_identical(issue$severity, "error")
  expect_true(is.na(issue$panel))
  expect_match(issue$message,
    "^The axis label \"A category whose name is long\" runs [0-9.]+ mm past the right edge of the page\\.")
})

test_that("a label reaches below its last baseline by the descent of its own glyphs", {
  # Labels 0.4 mm above the bottom edge of the page, as placement leaves
  # them; the descent is that of the last line. The base pdf() device adds
  # nothing around glyphs, and nothing is taken off.
  grDevices::pdf(NULL, width = 3, height = 1)
  on.exit(grDevices::dev.off(), add = TRUE)
  grid::grid.newpage()
  expect_identical(.metro_text_padding(), 0)
  texts <- lapply(c("NOX", "gypsy", "gypsy\nNOX", "NOX\ngypsy"), grid::textGrob,
    gp = grid::gpar(fontsize = 3.2 * 72.27 / 25.4))
  sizes <- t(vapply(texts, function(g) c(grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE),
    grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE)), numeric(2)))
  crossing <- .metro_label_crossing(texts, cbind(c(10, 25, 40, 55), 0.4 + sizes[, 2L] / 2), sizes)
  expect_equal(unname(crossing[c(1L, 3L), ]), matrix(0, 2L, 4L))
  expect_true(all(crossing[c(2L, 4L), "bottom"] > .metro_text_tolerance))
  expect_true(all(crossing[c(2L, 4L), "bottom"] < 0.4))
  # Placement keeps a label 0.4 mm inside its bounds, which reach the bottom
  # edge of the page where no legend or caption takes the room. There, the
  # label of A has no descenders in "NOX", and stays on the page, while those
  # of "gypsy" run past it. The label is placed there by the widths of its
  # text, as an export measures them.
  g <- metrodag_examples("collider")
  node <- igraph::V(g)$name
  drawn <- function(suffix) metro_dag(layout_metro_dag(g), legend = FALSE,
    labels = stats::setNames(paste("Variable", node, suffix), node))
  skip_if_not(.text_helvetica_widths(.text_export_device, drawn("NOX")),
    "the label of A is placed elsewhere in this font")
  report <- diagnose_metro_dag(drawn("NOX"), width = 85, height = 35)
  expect_true(report$ok)
  expect_identical(nrow(report$issues), 0L)
  issue <- .text_issues(diagnose_metro_dag(drawn("gypsy"), width = 85, height = 35))
  expect_identical(issue$node, "A")
  expect_match(issue$message, "^The label of A runs 0\\.[0-9] mm past the bottom edge of the page\\.")
})

test_that("text is measured without the pixel that R's Cairo devices add around its glyphs", {
  skip_if_not(.metro_cairo_available(), "R has no Cairo")
  skip_if(.metro_cairo_pango(), "Cairo with Pango reports the extents of text in whole pixels")
  # In R 4.5 for Windows, the Cairo devices report each glyph one device
  # pixel taller above and below than it is: 1 pt (0.35 mm) on a PDF page,
  # and 1/1200 inch (0.02 mm) on a bitmap of 1200 dpi. The correction takes
  # off what the device adds below "M", which has no descent, so text
  # measured without it reaches as far on both, however many pixels an R
  # adds, or if it adds none. Were the correction to miss what a device adds
  # above or below, the two would differ by up to a point. R 4.6 for Windows
  # measures some glyphs on a PDF page up to 0.05 mm apart from the bitmap:
  # a tolerance of 0.1 mm allows that and still tells such a point apart.
  # The labels have their last baseline 0.4 mm above the bottom edge of the
  # page, as placement leaves them, and the other text its last baseline on
  # that edge.
  measure <- function(open) {
    file <- tempfile()
    open(file)
    on.exit({
      grDevices::dev.off()
      unlink(file)
    })
    grid::grid.newpage()
    gp <- grid::gpar(fontsize = 3.2 * 72.27 / 25.4)
    small <- grid::gpar(fontsize = 2.8 * 72.27 / 25.4)
    texts <- c(lapply(c("NOX", "Variable A\nNOX,", "gypsy"), grid::textGrob, gp = gp),
      list(grid::textGrob("Income (log)", gp = small)))
    sizes <- t(vapply(texts, function(g) c(grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE),
      grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE)), numeric(2)))
    labels <- .metro_label_crossing(texts, cbind(15 * seq_along(texts), 0.4 + sizes[, 2L] / 2), sizes)
    grid::pushViewport(grid::viewport(gp = gp))
    text <- .metro_text_extents(grid::textGrob(c("Caption, gjp", "Title\nNOX"), x = c(0.3, 0.7), y = 0,
      vjust = 0))
    grid::popViewport()
    list(labels = labels, text = text)
  }
  pdf <- measure(function(file) grDevices::cairo_pdf(file, width = 3, height = 2))
  fine <- measure(function(file) grDevices::png(file, width = 3, height = 2, units = "in", res = 1200,
    type = "cairo"))
  expect_lt(max(abs(pdf$labels - fine$labels)), 0.1)
  sides <- c("xmin", "xmax", "ymin", "ymax")
  expect_lt(max(abs(as.matrix(pdf$text[, sides]) - as.matrix(fine$text[, sides]))), 0.1)
  # "NOX" stays on the page, as do the comma of the second label, 0.05 mm
  # past the edge, and the parenthesis of "(log)" in smaller text, 0.2 mm
  # past it; the descenders of "gypsy" run 0.3 mm past it.
  bottom <- pdf$labels[, "bottom"]
  expect_identical(bottom[[1L]], 0)
  expect_true(all(bottom[c(2L, 4L)] > 0 & bottom[c(2L, 4L)] < .metro_text_tolerance))
  expect_true(bottom[[3L]] > .metro_text_tolerance && bottom[[3L]] < 0.35)
  # Other text reaches below its baseline by the descent of the font, about
  # 0.68 mm at this size, and above its first baseline by the ascent of "M",
  # about 2.3 mm.
  expect_true(all(pdf$text$ymin > -0.8 & pdf$text$ymin < -0.55))
  expect_true(pdf$text$ymax[[1L]] > 2.1 && pdf$text$ymax[[1L]] < 2.5)
})

test_that("a PDF or EPS export accepts labels that stay on the page, as an SVG export does", {
  skip_if_not(.metro_cairo_available(), "R has no Cairo")
  skip_if(.metro_cairo_pango(), "Cairo with Pango reports the extents of text in whole pixels")
  # The label of A lies 0.4 mm above the bottom edge of the page. The
  # parenthesis of "(log)" in 2.8 mm text, and a comma that ends a label,
  # reach less than 0.25 mm past it; the descenders of "gypsy" reach 0.3 mm
  # past it, which stops the export on every device. The label is placed
  # there by the widths of its text.
  g <- metrodag_examples("collider")
  node <- igraph::V(g)$name
  drawn <- function(suffix, size = 3.2) metro_dag(layout_metro_dag(g), legend = FALSE, label_size = size,
    labels = stats::setNames(paste("Variable", node, suffix), node))
  skip_if_not(.text_helvetica_widths(.text_export_device, drawn("NOX")),
    "the label of A is placed elsewhere in this font")
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  expect_no_error(save_metro_dag(file, drawn("(log)", 2.8), width = 85, height = 35))
  expect_true(file.exists(file))
  for (device in c("pdf", "eps")) {
    expect_true(diagnose_metro_dag(drawn("NOX,"), width = 85, height = 35, device = device)$ok)
    issue <- .text_issues(diagnose_metro_dag(drawn("gypsy"), width = 85, height = 35, device = device))
    expect_identical(issue$message, paste("The label of A runs 0.3 mm past the bottom edge of the page.",
      "Increase the export height, shorten the label, or move it inwards with label_nudge."))
  }
})

test_that("text is measured by its box as grid justifies and turns it", {
  skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  cases <- expand.grid(angle = c(0, 30, 90, 135, -45), hjust = c(0, 0.5, 1))
  svglite::svglite(file, width = 6, height = 6)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(gp = grid::gpar(fontsize = 12)))
  measured <- do.call(rbind, lapply(seq_len(nrow(cases)), function(i) {
    g <- grid::textGrob(sprintf("Turned text %d", i), x = 0.2 + 0.15 * ((i - 1L) %% 5L),
      y = 0.2 + 0.3 * ((i - 1L) %/% 5L), rot = cases$angle[i], hjust = cases$hjust[i], vjust = 0.3)
    grid::grid.draw(g)
    .metro_text_extents(g)
  }))
  grid::popViewport()
  grDevices::dev.off()
  # svglite writes each text at its anchor, at x and y or turned with
  # transform(), its baseline through the anchor; a line reaches 0.75 of its
  # size above the baseline and a quarter below, as .svg_text_off_page()
  # takes it. Points are 1/72 inch, with y down from the top of the page.
  svg <- grep("<text", readLines(file, warn = FALSE), value = TRUE)
  number <- function(pattern) vapply(svg, function(line) {
    found <- regmatches(line, regexec(pattern, line))[[1L]]
    if (length(found) < 2L) NA_real_ else as.numeric(found[2L])
  }, numeric(1), USE.NAMES = FALSE)
  x <- number("translate\\(([-0-9.]+),")
  x[is.na(x)] <- number(" x='([-0-9.]+)'")[is.na(x)]
  y <- number("translate\\([-0-9.]+,([-0-9.]+)\\)")
  y[is.na(y)] <- number(" y='([-0-9.]+)'")[is.na(y)]
  turn <- number("rotate\\(([-0-9.]+)\\)")
  turn[is.na(turn)] <- 0
  turn <- turn * pi / 180
  width <- number("textLength='([0-9.]+)px'")
  size <- number("font-size: ([0-9.]+)px")
  anchor <- ifelse(grepl("text-anchor='middle'", svg, fixed = TRUE), 0.5,
    ifelse(grepl("text-anchor='end'", svg, fixed = TRUE), 1, 0))
  expect_identical(length(svg), nrow(cases))
  for (i in seq_along(svg)) {
    along <- c(-anchor[i], 1 - anchor[i], -anchor[i], 1 - anchor[i]) * width[i]
    across <- c(-0.75, -0.75, 0.25, 0.25) * size[i]
    px <- (x[i] + along * cos(turn[i]) - across * sin(turn[i])) * 25.4 / 72
    py <- (6 * 72 - (y[i] + along * sin(turn[i]) + across * cos(turn[i]))) * 25.4 / 72
    row <- measured[measured$label == sub(".*>([^<]*)</text>.*", "\\1", svg[i]), ]
    expect_identical(nrow(row), 1L)
    # Both are as wide as the text. Across it, grid's box reaches from the
    # descent of the font below the baseline to the ascent of "M" above it,
    # the line above from a quarter of the font size below to three
    # quarters above. In the fonts that draw "sans", these differ by up to
    # about 0.06 of the font size: capitals are 0.72 of it tall in Arial and
    # 0.73 in DejaVu Sans, but 0.69 in Liberation Sans, 0.26 mm short of the
    # line at 12 points; descenders reach 0.21 of it below. The box may
    # differ from the line by 0.08 of the font size.
    expect_lt(max(abs(unlist(row[, c("xmin", "xmax", "ymin", "ymax")]) -
      c(min(px), max(px), min(py), max(py)))), 0.08 * size[i] * 25.4 / 72, label = row$label)
  }
})

test_that("text off the page is reported once, with the panels it belongs to", {
  cmp <- compare_metro_dags(metrodag_examples("chain"), list(list(), list()), labels = FALSE)
  # Report the title of panel 2 and the shared legend, which belongs to no
  # panel, as an export collects them.
  collected <- function(on_error) {
    plot <- .metro_with_config(cmp, list(on_error = on_error))
    draw <- function(plot) {
      configs <- list()
      .metro_map_panels(plot, function(params, panel) {
        configs[[panel]] <<- params$config
        params
      })
      legend <- configs[[1L]]
      legend$diagnostic_panel <- NA_character_
      .metro_render_report(configs[[2L]], "text_bounds", "error", "The title runs off the page.")
      .metro_render_report(legend, "text_bounds", "error", "The legend runs off the page.")
    }
    tryCatch(.metro_draw_collected(plot, draw), error = function(e) e, warning = function(w) w)
  }
  stopped <- collected("stop")
  expect_s3_class(stopped, "metrodag_render_error")
  expect_identical(conditionMessage(stopped), "2 drawing problems in panel 2. First: The title runs off the page.")
  expect_identical(stopped$issues$panel, c("2", NA))
  warned <- collected("warn")
  expect_s3_class(warned, "metrodag_render_warning")
  expect_match(conditionMessage(warned),
    "in panel 2; the figure was drawn with that text off the page (on_error = \"warn\")", fixed = TRUE)
  # The legend alone stops a strict export too.
  plot <- .metro_with_config(cmp, list(on_error = "stop"))
  only <- tryCatch(.metro_draw_collected(plot, function(plot) {
    config <- NULL
    .metro_map_panels(plot, function(params, panel) {
      if (is.null(config)) config <<- params$config
      params
    })
    config$diagnostic_panel <- NA_character_
    .metro_render_report(config, "text_bounds", "error", "The legend runs off the page.")
  }), error = function(e) e, warning = function(w) w)
  expect_s3_class(only, "metrodag_render_error")
})

test_that("text off the page is a size problem for the millimetre hint but not for a taller figure", {
  p <- metro_dag(metrodag_examples("chain"), labels = FALSE, legend = FALSE)
  hint <- .metro_units_hint(7, "mm")
  draw <- function(plot) {
    layer <- Find(function(l) inherits(l$geom, "GeomMetroDag"), plot$layers)
    .metro_render_report(layer$geom_params$config, "text_bounds", "error", "The title runs off the page.")
  }
  expect_identical(tryCatch(.metro_draw_collected(p, draw, hint = hint), error = conditionMessage),
    paste0("The title runs off the page.", hint))
  # A taller figure does not bring back text that runs off the left or right
  # edge, so an automatic height limited to 220 mm is not blamed for it.
  issues <- data.frame(type = c("edge_short", "text_bounds"), severity = "error")
  expect_false(.metro_height_helps(issues, new.env()))
  expect_true(.metro_height_helps(issues[1L, , drop = FALSE], new.env()))
  # Nor does the height that the panels estimate for their arrows and
  # stations bring it back.
  state <- new.env(parent = emptyenv())
  state$min_size <- c(height = 300)
  expect_false(.metro_height_helps(issues, state))
  expect_true(.metro_height_helps(issues[1L, , drop = FALSE], state))
})

test_that("the size that arrows and stations need is not given as the figure's when text is off the page", {
  p <- metro_dag(metrodag_examples("chain"), labels = FALSE, legend = FALSE)
  # Report problems of `types` from a panel that estimates `size`, as an
  # export does, with an automatic height limited to 220 mm when `limited`.
  collected <- function(types, size, limited = NULL) {
    draw <- function(plot) {
      layer <- Find(function(l) inherits(l$geom, "GeomMetroDag"), plot$layers)
      config <- layer$geom_params$config
      config$diagnostic_state$min_size <- size
      for (type in types) .metro_render_report(config, type, "error", "A drawing problem.")
    }
    tryCatch(.metro_draw_collected(p, draw, limited), error = conditionMessage)
  }
  expect_identical(collected(c("edge_short", "edge_station"), c(width = 50)), paste("2 drawing problems",
    "at this size. First: A drawing problem. Altogether the figure needs about 50 mm width at these sizes."))
  expect_identical(collected(c("edge_short", "text_bounds"), c(width = 50)), paste("2 drawing problems",
    "at this size. First: A drawing problem. Altogether its arrows and stations need about 50 mm width",
    "at these sizes."))
  # The note on an automatic height limited to 220 mm names the height that
  # the figure needs only when no text is off the page.
  limited <- list(height = 300, scale = 1, factor = 1, columns = FALSE)
  expect_match(collected(c("edge_short", "edge_station"), c(height = 300), limited),
    "Automatic height was limited to 220 mm; this figure needs about 300 mm. Pass `height = 300`.", fixed = TRUE)
  stated <- collected(c("edge_short", "text_bounds"), c(height = 300), limited)
  expect_false(grepl("Automatic height", stated, fixed = TRUE))
  expect_match(stated, "Altogether its arrows and stations need about 300 mm height at these sizes.", fixed = TRUE)
  # An export whose arrows need 50 mm and whose legend is wider than that.
  long <- "Assumed, uncertain, from earlier work in another cohort, with a longer text still"
  wide <- metro_dag(.text_down(), exposure = "X", outcome = "Y", node_size = 9,
    edge_style = list("C->Y" = list(linetype = "dotted")), edge_legend = c(dotted = long))
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  error <- tryCatch(save_metro_dag(file, wide, width = 40), error = function(e) e)
  expect_true(all(c("edge_short", "text_bounds") %in% error$issues$type))
  expect_match(conditionMessage(error), "Altogether its arrows and stations need about [0-9]+ mm width")
  expect_false(file.exists(file))
})

test_that("a plot placed in a composition is measured against the page, not its cell", {
  skip_if_not_installed("patchwork")
  skip_if(utils::packageVersion("ggplot2") < "3.5.2", "patchwork needs ggplot2 3.5.2 or later")
  piece <- metro_dag(.text_causal(), exposure = "X", outcome = "Y", rank_labels = .text_headers,
    style = metro_style(legend_position = "right"))
  other <- metro_dag(.text_causal(), exposure = "M", outcome = "Y", legend = FALSE)
  # On the left of the page, the first header of the piece runs off the
  # page; on the right, it runs into the left cell but stays on the page.
  left <- patchwork::wrap_elements(full = as_metro_grob(piece)) + other
  issue <- .text_issues(diagnose_metro_dag(left, width = 120, height = 50))
  expect_identical(nrow(issue), 1L)
  expect_identical(issue$panel, "1")
  expect_match(issue$message, "^The rank header \"Baseline assessment\" runs [0-9.]+ mm past the left edge")
  right <- other + patchwork::wrap_elements(full = as_metro_grob(piece))
  expect_identical(nrow(.text_issues(diagnose_metro_dag(right, width = 120, height = 50))), 0L)
  # The labels of a MetroDAG plot added directly are checked too.
  nudged <- metro_dag(.text_causal(), exposure = "X", outcome = "Y", legend = FALSE,
    label_nudge = list(C = c(-25, 0)))
  issue <- .text_issues(diagnose_metro_dag(nudged + other, width = 120, height = 50))
  expect_identical(issue$node, "C")
  expect_match(issue$message, "past the left edge of the page", fixed = TRUE)
})

test_that("an export refuses the text of a composition that runs off the page, as patchwork draws it", {
  skip_if_not_installed("patchwork")
  skip_if_not_installed("svglite")
  skip_if(utils::packageVersion("ggplot2") < "3.5.2", "patchwork needs ggplot2 3.5.2 or later")
  piece <- metro_dag(.text_causal(), exposure = "X", outcome = "Y", rank_labels = .text_headers,
    style = metro_style(legend_position = "right"))
  other <- metro_dag(.text_causal(), exposure = "M", outcome = "Y", legend = FALSE)
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  # Added directly and stacked at 85 mm, the piece has its first header off
  # the page, as on its own. Its headers also overlap there, which is a
  # warning.
  stacked <- piece / other
  error <- tryCatch(suppressWarnings(save_metro_dag(file, stacked, width = 85, height = 120)),
    error = function(e) e)
  expect_s3_class(error, "metrodag_render_error")
  expect_match(conditionMessage(error),
    "^The rank header \"Baseline assessment\" runs [0-9.]+ mm past the left edge of the page\\.")
  expect_identical(error$issues$panel[error$issues$type == "text_bounds"], "1")
  expect_false(file.exists(file))
  warned <- character()
  withCallingHandlers(save_metro_dag(file, stacked, width = 85, height = 120, on_error = "warn"),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  expect_true(any(grepl("the figure was drawn with that text off the page", warned, fixed = TRUE)))
  expect_identical(.text_off_page(file), "Baseline assessment")
  # The header is on the page from 95 mm in Arial, and from 110 mm in
  # Verdana, whose text is about a tenth wider.
  expect_identical(nrow(.text_issues(diagnose_metro_dag(stacked, width = 120, height = 120, device = "svg"))),
    0L)
  # A plot's own title belongs to its panel, the caption of the composition
  # to none, and the export writes them as drawn on request.
  long <- "Effect of the exposure on the outcome among people followed up over five waves of the study"
  titled <- metro_dag(.text_causal(), exposure = "X", outcome = "Y") + ggplot2::labs(title = long) + other +
    patchwork::plot_annotation(caption = long)
  report <- diagnose_metro_dag(titled, width = 120, height = 50, device = "svg")
  expect_false(report$ok)
  issue <- .text_issues(report)
  expect_identical(nrow(issue), 2L)
  expect_match(issue$message[issue$panel %in% "1"], "^The title runs [0-9.]+ mm past the right edge")
  expect_match(issue$message[is.na(issue$panel)], "^The caption runs [0-9.]+ mm past the left edge")
  expect_warning(save_metro_dag(file, titled, width = 120, height = 50, on_error = "warn"), "off the page",
    fixed = TRUE)
  expect_identical(.text_off_page(file), c(long, long))
  # A legend that patchwork collects from the plots belongs to no panel.
  legend <- do.call(metro_dag, c(list(.text_causal(), exposure = "X", outcome = "Y"), .text_edge))
  collected <- legend / other + patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(theme = ggplot2::theme(legend.position = "bottom"))
  issue <- .text_issues(diagnose_metro_dag(collected, width = 85, height = 120, device = "svg"))
  expect_identical(nrow(issue), 1L)
  expect_true(is.na(issue$panel))
  expect_match(issue$message, "^The legend runs past the left and right edges of the page")
})

test_that("printing a composition checks only labels, except in a plot placed with as_metro_grob()", {
  skip_if_not_installed("patchwork")
  skip_if_not_installed("svglite")
  skip_if(utils::packageVersion("ggplot2") < "3.5.2", "patchwork needs ggplot2 3.5.2 or later")
  # patchwork's print() method draws a composition, also when knitr prints
  # it, and metrodag cannot take its place without masking it. The help of
  # diagnose_metro_dag() and the publication vignette say so.
  long <- "Effect of the exposure on the outcome among people followed up over five waves of the study"
  plain <- metro_dag(.text_causal(), exposure = "X", outcome = "Y", legend = FALSE)
  titled <- metro_dag(.text_causal(), exposure = "M", outcome = "Y", legend = FALSE) +
    ggplot2::labs(title = long)
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  drawn <- function(code, height = 60) {
    svglite::svglite(file, width = 120 / 25.4, height = height / 25.4)
    on.exit(grDevices::dev.off())
    .text_warned(code)
  }
  # At 120 x 60 mm, the title of the second plot runs off the page.
  printed <- drawn(print(plain + titled))
  expect_false("text_bounds" %in% printed$type)
  expect_identical(.text_off_page(file), long)
  shown <- drawn(grid::grid.draw(plain + titled))
  expect_match(shown$message[shown$type == "text_bounds"], "^The title runs [0-9.]+ mm past the right edge")
  # A label is checked by its panel, where patchwork draws it.
  nudged <- metro_dag(.text_causal(), exposure = "X", outcome = "Y", legend = FALSE,
    label_nudge = list(C = c(-25, 0)))
  printed <- drawn(print(nudged + plain))
  expect_identical(printed$node[printed$type == "text_bounds"], "C")
  expect_identical(unique(printed$severity[printed$type == "text_bounds"]), "warning")
  # A plot wrapped with wrap_elements() but not placed with as_metro_grob()
  # has only its labels checked too: its tag runs off the page unreported.
  tag <- "Figure 2: assumed causal structure"
  tagged <- plain + ggplot2::labs(tag = tag) + ggplot2::theme(plot.tag.position = c(0.9, 0.95))
  printed <- drawn(print(plain + patchwork::wrap_elements(full = tagged)))
  expect_false("text_bounds" %in% printed$type)
  expect_true(tag %in% .text_off_page(file))
  # A plot placed with as_metro_grob() checks all its own text, as it does
  # when printed alone. The dotted arrow's legend entry runs off the page
  # either way, but only such a plot reports it.
  legend <- do.call(metro_dag, c(list(.text_causal(), exposure = "X", outcome = "Y"), .text_edge))
  entry <- "Assumed, uncertain, from earlier work in another cohort"
  printed <- drawn(print(plain + legend))
  expect_false("text_bounds" %in% printed$type)
  expect_true(entry %in% .text_off_page(file))
  # Beside `plain`, whose drawing keeps its aspect ratio, the row would be
  # only as tall as `plain` (its drawing and margins), about 32 mm however
  # tall the page, too little for this plot's legend and drawing: it would
  # be drawn incomplete, and warn of that too. Beside an empty cell, on a
  # page 80 mm tall, only its legend runs off the page.
  placed <- patchwork::plot_spacer() + patchwork::wrap_elements(full = as_metro_grob(legend))
  report <- diagnose_metro_dag(placed, width = 120, height = 80, device = "svg")
  expect_identical(unique(report$issues$type[report$issues$severity == "error"]), "text_bounds")
  printed <- drawn(print(placed), height = 80)
  issue <- printed[printed$type == "text_bounds", , drop = FALSE]
  expect_identical(nrow(issue), 1L)
  expect_match(issue$message, "^The legend runs [0-9.]+ mm past the right edge of the page")
  expect_identical(issue$severity, "warning")
  expect_true(entry %in% .text_off_page(file))
})

test_that("the legends that a composition collects into a guide area are checked as one legend", {
  skip_if_not_installed("patchwork")
  skip_if_not_installed("svglite")
  skip_if(utils::packageVersion("ggplot2") < "3.5.2", "patchwork needs ggplot2 3.5.2 or later")
  # patchwork puts each legend in a table of its own in the guide area. At
  # 120 mm, both entries of the dotted arrow's legend run past the right
  # edge of the page, and are reported once, as the legend. In a wider font
  # than Arial, the legend also reaches out of its area on the left, over the
  # arrowhead at Y (legend_overlap).
  legend <- do.call(metro_dag, c(list(.text_causal(), exposure = "X", outcome = "Y"), .text_edge))
  area <- legend + patchwork::guide_area() + patchwork::plot_layout(guides = "collect")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  error <- tryCatch(save_metro_dag(file, area, width = 120, height = 60), error = function(e) e)
  expect_s3_class(error, "metrodag_render_error")
  expect_identical(setdiff(error$issues$type, "legend_overlap"), "text_bounds")
  issue <- error$issues[error$issues$type == "text_bounds", ]
  expect_match(issue$message, "^The legend runs [0-9.]+ mm past the right edge of the page\\.")
  expect_true(is.na(issue$panel))
  expect_false(file.exists(file))
  expect_warning(save_metro_dag(file, area, width = 120, height = 60, on_error = "warn"),
    "the figure was drawn (with that text off the page|as it is)")
  expect_identical(.text_off_page(file),
    c("Observed", "Assumed, uncertain, from earlier work in another cohort"))
  # The title of an ordinary plot's legend is part of the legend, not a title
  # of the plot.
  cylinders <- ggplot2::ggplot(datasets::mtcars, ggplot2::aes(mpg, wt, colour = factor(cyl))) +
    ggplot2::geom_point() + ggplot2::labs(colour = "Number of cylinders in the engine block of each car")
  both <- cylinders + legend + patchwork::guide_area() +
    patchwork::plot_layout(guides = "collect", widths = c(2, 2, 1))
  issue <- .text_issues(diagnose_metro_dag(both, width = 160, height = 90, device = "svg"))
  expect_identical(nrow(issue), 1L)
  expect_true(is.na(issue$panel))
  expect_match(issue$message, "^The legend runs [0-9.]+ mm past the right edge of the page\\.")
  # Without legends to collect, the guide area is empty.
  plain <- metro_dag(.text_causal(), exposure = "X", outcome = "Y", legend = FALSE) +
    patchwork::guide_area() + patchwork::plot_layout(guides = "collect")
  expect_identical(nrow(.text_issues(diagnose_metro_dag(plain, width = 120, height = 60, device = "svg"))),
    0L)
})

test_that("the text of cells that patchwork joins is checked cell by cell", {
  skip_if_not_installed("patchwork")
  skip_if(utils::packageVersion("ggplot2") < "3.5.2", "patchwork needs ggplot2 3.5.2 or later")
  skip_if(utils::packageVersion("patchwork") < "1.3.0", "free(type = ) needs patchwork 1.3.0 or later")
  # free(type = "space") joins the cells on each side of a plot's drawing
  # into one, named after them, such as "guide-box-bottom; caption".
  long <- "Effect of the exposure on the outcome among people followed up over five waves of the study"
  plain <- metro_dag(.text_causal(), exposure = "X", outcome = "Y", legend = FALSE)
  captioned <- plain + ggplot2::labs(caption = long)
  report <- diagnose_metro_dag(patchwork::free(captioned, type = "space") + plain, width = 120, height = 60,
    device = "svg")
  issue <- .text_issues(report)
  expect_identical(nrow(issue), 1L)
  expect_identical(issue$panel, "1")
  expect_identical(issue$suggestion, "Increase the export width, or shorten the text.")
  expect_match(issue$message, "^The caption runs [0-9.]+ mm past the left edge of the page\\.")
  # A legend below the drawing, which shares that cell, is a legend.
  edge <- .text_edge
  edge$edge_legend[["dotted"]] <- paste(edge$edge_legend[["dotted"]], "and more words to make it wider still")
  legended <- do.call(metro_dag, c(list(.text_causal(), exposure = "X", outcome = "Y",
    style = metro_style(legend_position = "bottom")), edge)) + ggplot2::labs(caption = long)
  report <- diagnose_metro_dag(patchwork::free(legended, type = "space") + plain, width = 120, height = 80,
    device = "svg")
  issue <- .text_issues(report)
  expect_identical(issue$panel, c("1", "1"))
  expect_identical(sort(sub(" runs.*", "", issue$message)), c("The caption", "The legend"))
})

test_that("the text of an inset or a wrapped plot belongs to its own panel, or to none", {
  skip_if_not_installed("patchwork")
  skip_if(utils::packageVersion("ggplot2") < "3.5.2", "patchwork needs ggplot2 3.5.2 or later")
  long <- "Effect of the exposure on the outcome among people followed up over five waves of the study"
  host <- metro_dag(.text_causal(), exposure = "X", outcome = "Y", legend = FALSE)
  inset <- metro_dag(.text_causal(), exposure = "M", outcome = "Y", legend = FALSE)
  ordinary <- ggplot2::ggplot(datasets::mtcars, ggplot2::aes(mpg, wt)) + ggplot2::geom_point() +
    ggplot2::labs(title = long)
  # The panel of the one title that runs off the page at 160 x 90 mm.
  panel <- function(composition) {
    issue <- .text_issues(diagnose_metro_dag(composition, width = 160, height = 90, device = "svg"))
    expect_identical(nrow(issue), 1L)
    expect_match(issue$message, "^The title runs [0-9.]+ mm past the right edge of the page\\.")
    issue$panel
  }
  # A MetroDAG inset is panel 2, after the plot that it is placed on, and
  # each has its own title.
  titled <- inset + ggplot2::labs(title = long)
  expect_identical(panel(host + patchwork::inset_element(titled, 0.4, 0.05, 0.95, 0.6, clip = FALSE)), "2")
  expect_identical(panel(host + ggplot2::labs(title = long) +
    patchwork::inset_element(inset, 0.4, 0.05, 0.95, 0.6, clip = FALSE)), "1")
  # So are the rank headers of a MetroDAG inset, here past the left edge.
  headed <- metro_dag(.text_causal(), exposure = "M", outcome = "Y", legend = FALSE,
    rank_labels = .text_headers)
  issue <- .text_issues(diagnose_metro_dag(host + patchwork::inset_element(headed, -0.05, 0, 0.4, 0.6,
    align_to = "full", clip = FALSE), width = 120, height = 60, device = "svg"))
  expect_identical(issue$panel, "2")
  expect_match(issue$message, "^The rank header \"Baseline assessment\" runs [0-9.]+ mm past the left edge")
  # An ordinary plot has no MetroDAG panel, as an inset or with one.
  expect_identical(panel(host + patchwork::inset_element(ordinary, 0.45, 0.5, 0.95, 0.95, clip = FALSE)),
    NA_character_)
  expect_identical(panel(ordinary + patchwork::inset_element(host, 0.05, 0.05, 0.5, 0.6)), NA_character_)
  # A composition placed with wrap_elements() has its own title, as the
  # whole composition has; a plot placed so keeps its panel.
  wrapped <- (host | host) + patchwork::plot_annotation(title = long)
  expect_identical(panel(patchwork::wrap_elements(full = wrapped) + host), NA_character_)
  expect_identical(panel(patchwork::wrap_elements(full = titled) + host), "1")
})
