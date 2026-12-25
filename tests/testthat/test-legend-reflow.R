# The role legend reflows on the drawing device. A legend too wide for its
# figure first breaks its longest labels onto two lines and closes up its
# columns, and only then moves keys to further rows. The figure height may
# change; the layout does not. The causal example is laid out once for the
# file.
.reflow_causal <- .test_once(function() layout_metro_dag(metrodag_examples("causal")))

# A plot of the causal example with all six roles in its legend.
.reflow_six <- function(...) metro_dag(.reflow_causal(), exposure = "X", outcome = "Y",
  adjusted = "C", unobserved = "U", selected = "S", ...)

# The role legend of `p` drawn `width` mm wide on a PDF device: the number of
# rows and columns of its keys, its labels in drawing order, its width and the
# width available to it, the widths left and right of the panel, the figure
# height, the plot's title and subtitle as drawn, and the stations and routes
# drawn.
.reflow_arrangement <- function(p, width) {
  grDevices::pdf(NULL, width = width / 25.4, height = 4)
  on.exit(grDevices::dev.off(), add = TRUE)
  fixed <- grid::convertWidth(sum(ggplot2::ggplotGrob(p)$widths), "mm", valueOnly = TRUE)
  prepared <- metrodag:::.metro_prepare_plot(p, width)
  box <- metrodag:::.metro_legend_grob(prepared$table)
  guide <- Filter(function(g) inherits(g, "gtable"), box$grobs)[[1L]]
  label <- startsWith(guide$layout$name, "label")
  cells <- guide$layout[label, ]
  texts <- function(g) c(if (!is.null(g$label)) as.character(g$label),
    unlist(lapply(g$children, texts)), unlist(lapply(g$grobs, texts)))
  labels <- vapply(guide$grobs[label], function(g) paste(texts(g), collapse = " "), character(1))
  layer <- Find(function(l) inherits(l$geom, "GeomMetroDag"), prepared$plot$layers)
  panel <- prepared$table$layout[prepared$table$layout$name == "panel", ]
  widths <- grid::convertWidth(prepared$table$widths, "mm", valueOnly = TRUE)
  list(rows = length(unique(cells$t)), columns = length(unique(cells$l)),
    labels = unname(labels[order(cells$t, cells$l)]),
    width = grid::convertWidth(grid::grobWidth(box), "mm", valueOnly = TRUE),
    legend_height = grid::convertHeight(grid::grobHeight(box), "mm", valueOnly = TRUE),
    available = width - fixed - 1,
    panel = width - grid::convertWidth(sum(prepared$table$widths), "mm", valueOnly = TRUE),
    sides = c(sum(widths[seq_len(panel$l - 1L)]), sum(widths[-seq_len(panel$r)])),
    height = metrodag:::.metro_plot_height(prepared$plot, width, prepared$table),
    titles = c(prepared$plot$labels$title, prepared$plot$labels$subtitle),
    geometry = layer$geom_params[c("nodes", "edges")])
}

.reflow_keys <- c("Exposure", "Outcome", "Adjusted", "Selected (conditioned on)",
  "Observed, not adjusted", "Unobserved")

test_that("a six-key legend at 85 mm wraps labels instead of dropping to one column", {
  p <- .reflow_six()
  drawn <- .reflow_arrangement(p, 85)
  # Before, the keys took six rows of one column: over a third of the figure.
  expect_gt(drawn$columns, 1L)
  expect_lt(drawn$rows, 6L)
  expect_lte(drawn$width, drawn$available)
  # Only line breaks are added, and only to the longest labels, widest first.
  expect_identical(gsub("\n", " ", drawn$labels, fixed = TRUE), .reflow_keys)
  wrapped <- .reflow_keys[grepl("\n", drawn$labels, fixed = TRUE)]
  expect_gte(length(wrapped), 1L)
  expect_identical(wrapped, intersect(c("Selected (conditioned on)", "Observed, not adjusted"), wrapped))
  if (length(wrapped) == 1L) expect_identical(wrapped, "Selected (conditioned on)")
  expect_true("Selected\n(conditioned on)" %in% drawn$labels)
  # The figure is shorter than with a one-column legend, and nothing moves.
  single <- .reflow_arrangement(.reflow_six(style = metro_style(legend_columns = 1L)), 85)
  expect_identical(single$columns, 1L)
  expect_lt(drawn$height, single$height - 10)
  expect_identical(drawn$geometry, single$geometry)
  params <- Find(function(l) inherits(l$geom, "GeomMetroDag"), p$layers)$geom_params
  expect_identical(drawn$geometry, params[c("nodes", "edges")])
  # The plot itself keeps its labels.
  expect_identical(p$scales$get_scales("shape")$labels, .reflow_keys)
})

test_that("legend_columns keeps its columns at 85 mm by wrapping the widest label", {
  two <- .reflow_arrangement(.reflow_six(style = metro_style(legend_columns = 2L)), 85)
  expect_identical(two$columns, 2L)
  expect_identical(two$rows, 3L)
  expect_lte(two$width, two$available)
  expect_false(any(grepl("\n", two$labels[two$labels != "Selected\n(conditioned on)"], fixed = TRUE)))
})

test_that("wide figures keep the legend on single lines", {
  for (width in c(120, 180)) {
    drawn <- .reflow_arrangement(.reflow_six(), width)
    expect_identical(drawn$labels, .reflow_keys)
    expect_identical(c(drawn$rows, drawn$columns), c(2L, 3L))
  }
  # Short labels have nothing to wrap: three keys at 60 mm still move to a
  # second row.
  three <- .reflow_arrangement(metro_dag(.reflow_causal(), exposure = "X", outcome = "Y"), 60)
  expect_identical(three$labels, c("Exposure", "Outcome", "Observed"))
  expect_identical(c(three$rows, three$columns), c(2L, 2L))
})

test_that("legends fit at journal widths with three to six keys", {
  views <- list(
    list(exposure = "X", outcome = "Y"),
    list(exposure = "X", outcome = "Y", adjusted = "C"),
    list(exposure = "X", outcome = "Y", adjusted = "C", unobserved = "U"),
    list(exposure = "X", outcome = "Y", adjusted = "C", unobserved = "U", selected = "S"))
  for (view in views) for (width in c(60, 85, 120, 180)) {
    drawn <- .reflow_arrangement(do.call(metro_dag, c(list(.reflow_causal()), view)), width)
    expect_lte(drawn$width, drawn$available)
    expect_lte(drawn$columns, 3L)
    # Keys fill the rows in turn, so only the last row can be shorter.
    expect_identical(drawn$rows, as.integer(ceiling(length(drawn$labels) / drawn$columns)))
  }
})

test_that("a legend beside the figure wraps a label wider than the drawing", {
  right <- metro_dag(.reflow_causal(), exposure = "X", outcome = "Y", adjusted = "C",
    unobserved = "U", style = metro_style(legend_position = "right"))
  drawn <- .reflow_arrangement(right, 85)
  expect_identical(drawn$columns, 1L)
  # Two balanced lines rather than "Observed, not" over "adjusted".
  expect_true("Observed,\nnot adjusted" %in% drawn$labels)
  expect_identical(.reflow_arrangement(right, 180)$labels,
    c("Exposure", "Outcome", "Adjusted", "Observed, not adjusted", "Unobserved"))
})

test_that("a legend beside a narrow figure breaks labels only between words", {
  keys <- c("Exposure", "Outcome", "Adjusted", "Observed, not adjusted", "Unobserved")
  right <- metro_dag(.reflow_causal(), exposure = "X", outcome = "Y", adjusted = "C",
    unobserved = "U", style = metro_style(legend_position = "right"))
  for (width in c(55, 60, 70)) {
    drawn <- .reflow_arrangement(right, width)
    # Line breaks only replace spaces, as many as the room beside the drawing
    # needs. The labels were once split letter by letter there, and the
    # legend was drawn taller than the figure, which is at least 45 mm tall.
    expect_identical(gsub("\n", " ", drawn$labels, fixed = TRUE), keys)
    expect_gt(lengths(strsplit(drawn$labels[[4L]], "\n", fixed = TRUE)), 1L)
    expect_lte(drawn$legend_height, max(45, drawn$height))
  }
  # At 70 mm the legend is no wider than the drawing beside it.
  narrow <- .reflow_arrangement(right, 70)
  expect_lte(narrow$width, narrow$panel - 1)
  # At 55 and 60 mm the drawing still has too little room, so the figure
  # fails its size checks rather than being written with a clipped legend.
  expect_false(diagnose_metro_dag(right, width = 55)$ok)
  expect_false(diagnose_metro_dag(right, width = 60)$ok)
  # At 85 mm two balanced lines are enough.
  expect_identical(.reflow_arrangement(right, 85)$labels[[4L]], "Observed,\nnot adjusted")
})

test_that("a long group name beside the drawing takes as many lines as its room needs", {
  # A long name is wrapped at spaces to the width of the drawing beside the
  # legend. Before, it took at most two lines, and stayed on one when two
  # were not enough, so the figure failed its size checks until 150 mm.
  label <- "Unmeasured determinants of selection into the study and continued participation"
  grouped <- metro_dag(.reflow_causal(), exposure = "X", outcome = "Y",
    node_groups = stats::setNames(list("S"), label), style = metro_style(legend_position = "right"))
  for (width in c(85, 120, 180)) {
    drawn <- .reflow_arrangement(grouped, width)
    expect_identical(gsub("\n", " ", drawn$labels, fixed = TRUE), c("Exposure", "Outcome", "Observed", label))
    expect_gt(lengths(strsplit(drawn$labels[[4L]], "\n", fixed = TRUE)), 2L)
    expect_lte(drawn$width, drawn$panel - 1)
  }
  # The legend stays on the page (see the next test). At 85 mm, text about a
  # tenth wider than in Arial, as in DejaVu Sans or Verdana, leaves the
  # drawing beside it too little room for its arrows, but not the legend
  # off the page.
  expect_false("text_bounds" %in% diagnose_metro_dag(grouped, width = 85)$issues$type)
  expect_true(diagnose_metro_dag(grouped, width = 120)$ok)
  # Beside the dense example, with three groups, the first name took two
  # lines at 100 and 110 mm, which left the drawing too little room, and the
  # figure failed its size checks until 115 mm; 0.3.0 exported it at 100
  # mm. The name now takes more lines at these widths, as pdf() measures
  # the text alike on every platform, and the legend fits beside the
  # drawing and on the page. The narrowest width at which the figure
  # exports depends on the fonts of the device: 97 mm with those of
  # Windows, while with those of Linux and macOS 100 or 110 mm have failed.
  # At 120 mm the drawing has about 5 mm more width than it needs.
  groups <- c("Baseline covariates measured at enrolment", "Follow-up measures", "Outcomes")
  dense <- metro_dag(metrodag_examples("dense"), style = metro_style(legend_position = "right"),
    node_groups = stats::setNames(list(c("A", "B"), c("E", "F"), c("G", "H")), groups))
  for (width in c(100, 110)) {
    drawn <- .reflow_arrangement(dense, width)
    expect_identical(gsub("\n", " ", drawn$labels, fixed = TRUE), c("Observed", groups))
    expect_gt(lengths(strsplit(drawn$labels[[2L]], "\n", fixed = TRUE)), 2L)
    expect_lte(drawn$width, drawn$panel - 1)
    expect_lte(drawn$legend_height, drawn$height)
  }
  expect_true(diagnose_metro_dag(dense, width = 120)$ok)
})

test_that("labels beside the drawing take more lines only while the legend stays on the page", {
  skip_if_not_installed("svglite")
  label <- "Unmeasured determinants of selection into the study and continued participation"
  right <- metro_style(legend_position = "right")
  # The subtitle of an adjusted view, or a title, sits above the drawing.
  # The legend is centred on the drawing, so it has less room below it.
  adjusted <- metro_dag(.reflow_causal(), exposure = "X", outcome = "Y", adjusted = "C",
    node_groups = stats::setNames(list("S"), label), style = right)
  chain <- metro_dag(metrodag_examples("chain"), style = right,
    node_groups = list("Socioeconomic position measured at baseline" = "A",
      "Health behaviours reported at follow-up" = "B",
      "Clinical outcomes ascertained from registry records" = "C"))
  titled <- chain + ggplot2::labs(title = "Chain example")
  untitled <- metro_dag(.reflow_causal(), exposure = "X", outcome = "Y",
    node_groups = stats::setNames(list("S"), label), style = right)
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  # Whether `p` is written `width` mm wide: if it is, no text may reach off
  # the page; if not, it must fail its size checks, or have a label at another
  # station than its own.
  written <- function(width, p, height = NULL) {
    saved <- tryCatch({
      # Crowded labels at the smaller widths are warned about, and not checked here.
      suppressWarnings(save_metro_dag(file, p, width = width, height = height))
      TRUE
    }, error = function(e) {
      expect_match(conditionMessage(e), "at least about|drawing problems|is nearer station")
      FALSE
    })
    if (saved) expect_identical(.svg_text_off_page(file), character())
    saved
  }
  # Before, lines of the legend were written below the page at 85 to 110 mm,
  # with nothing reported. A figure is now written with its legend on the
  # page, or fails its size checks. Where it is first written depends on the
  # font and the SVG device's text metrics (DejaVu Sans with svglite 2.3.0 is
  # wider), so wider pages are tried too.
  saved <- c(vapply(c(85, 100, 110, 120, 130, 150), written, logical(1), p = adjusted),
    vapply(c(85, 100, 110, 115), written, logical(1), p = titled),
    vapply(c(85, 100), written, logical(1), p = chain))
  expect_true(any(saved))
  # Without a title, the legend has as much room above the drawing as below
  # it, on a page at least 45 mm tall: at about 85 mm (90 mm in DejaVu Sans
  # with svglite 2.3.0) the long name takes several lines, and the figure is
  # written. A lower page, given as the height,
  # leaves it less room. Before, the legend was fitted to the automatic
  # height there too, and ran off a page 30 mm tall. Such a page is written
  # from 140 mm in Arial, and from 160 mm in Verdana, whose text is about a
  # tenth wider.
  expect_true(any(vapply(c(85, 90, 100), written, logical(1), p = untitled)))
  expect_true(written(180, untitled, height = 30))
  expect_false(written(120, untitled, height = 30))
})

test_that("a legend moved beside the drawing by a theme takes one column unless it fits as drawn", {
  plain <- .reflow_six()
  for (side in c("left", "right")) {
    themed <- plain + ggplot2::theme(legend.position = side)
    styled <- .reflow_six(style = metro_style(legend_position = side))
    for (width in c(120, 150, 180)) {
      drawn <- .reflow_arrangement(themed, width)
      expected <- .reflow_arrangement(styled, width)
      # Before, it kept three keys per row, and the drawing beside it was
      # about 30% narrower. It is now arranged as metro_style() arranges it.
      expect_identical(c(drawn$rows, drawn$columns), c(6L, 1L))
      expect_identical(drawn$labels, expected$labels)
      expect_lt(abs(drawn$panel - expected$panel), 1)
      expect_identical(drawn$geometry, expected$geometry)
    }
    # Where the plot's own arrangement fits as drawn, it is kept.
    wide <- .reflow_arrangement(themed, 240)
    expect_identical(c(wide$rows, wide$columns), c(2L, 3L))
    expect_identical(wide$labels, .reflow_keys)
  }
})

test_that("a legend moved beside the drawing by a theme takes no column taller than the page", {
  skip_if_not_installed("svglite")
  waves <- stats::setNames(as.list(c("C", "U", "S", "M", "X", "Y")), paste("Wave", 1:6))
  twelve <- .reflow_six(node_groups = waves) + ggplot2::theme(legend.position = "right")
  edged <- .reflow_six(node_groups = waves[1:4], edge_style = list("U -> C" = list(linetype = "dashed"),
    "S -> Y" = list(linetype = "dotted")), edge_legend = c(dashed = "Assumed", dotted = "Weak")) +
    ggplot2::theme(legend.position = "left")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  # Whether `p` is written `width` mm wide: if it is, no text may reach off
  # the page; if not, it must fail its size checks.
  written <- function(p, width) {
    saved <- tryCatch({
      suppressWarnings(save_metro_dag(file, p, width = width))
      TRUE
    }, error = function(e) {
      expect_match(conditionMessage(e), "at least about|drawing problems")
      FALSE
    })
    if (saved) expect_identical(.svg_text_off_page(file), character())
    saved
  }
  # Before, the legend took one column taller than the page whenever the
  # plot's own arrangement was too wide, and was written cut off at these
  # widths, with nothing reported: its last keys, or the edge legend below
  # them. Wider pages are tried too, as the width at which it is first
  # written depends on the font and the SVG device's text metrics.
  saved <- c(vapply(c(110, 130, 140, 160), written, logical(1), p = twelve),
    vapply(c(130, 150), written, logical(1), p = edged))
  expect_true(any(saved))
  # Where it is written, it keeps more keys in a row, with labels on at most
  # two lines.
  drawn <- .reflow_arrangement(twelve, 140)
  expect_gt(drawn$columns, 1L)
  expect_identical(gsub("\n", " ", drawn$labels, fixed = TRUE), c(.reflow_keys, names(waves)))
  expect_lte(max(lengths(strsplit(drawn$labels, "\n", fixed = TRUE))), 2L)
})

test_that("a legend moved beside the drawing by a theme is judged in one column with its labels wrapped", {
  skip_if_not_installed("svglite")
  label <- "Unmeasured determinants of selection into the study and continued participation"
  grouped <- metro_dag(.reflow_causal(), exposure = "X", outcome = "Y", adjusted = "C",
    node_groups = stats::setNames(list("S"), label)) + ggplot2::theme(legend.position = "right")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  # With the long name on one line, the column leaves the drawing beside it
  # a few millimetres, and the titles wrapped to that drawing push the column
  # off the page. With the name wrapped to that width, the column is
  # narrower, the drawing wider and the page taller, and the column lies on
  # the page. Before, the column was judged with the name on one line and was
  # not taken: the legend kept three keys per row and the figure failed its
  # size checks, or, with ggplot2 3.4, the name took only two lines. The
  # legends of ggplot2 3.4 are taller, so the figure is wider there.
  width <- if (utils::packageVersion("ggplot2") >= "3.5.0") 130 else 150
  for (p in list(grouped, grouped + ggplot2::labs(title = "Selection"))) {
    drawn <- .reflow_arrangement(p, width)
    expect_identical(c(drawn$rows, drawn$columns), c(5L, 1L))
    expect_identical(gsub("\n", " ", drawn$labels, fixed = TRUE),
      c("Exposure", "Outcome", "Adjusted", "Observed, not adjusted", label))
    expect_gt(lengths(strsplit(drawn$labels[[5L]], "\n", fixed = TRUE)), 2L)
    expect_lte(drawn$width, drawn$panel - 1)
    # Crowded labels are warned about, and not checked here.
    suppressWarnings(save_metro_dag(file, p, width = width))
    expect_identical(.svg_text_off_page(file), character())
  }
})

test_that("titles beside a legend that a theme moved are wrapped to the panel the legend leaves", {
  estimand <- "Total effect of X on Y"
  for (side in c("left", "right")) {
    themed <- .reflow_six(estimand = estimand) + ggplot2::theme(legend.position = side)
    styled <- .reflow_six(estimand = estimand, style = metro_style(legend_position = side))
    # The legend takes one column only where the column lies on the page.
    # The legends of ggplot2 3.4 are taller: there it does at 120 mm, but not
    # at 100 mm, where the legend keeps its rows and the figure fails its
    # size checks.
    widths <- if (utils::packageVersion("ggplot2") >= "3.5.0") c(100, 120) else c(120, 130)
    for (width in widths) {
      drawn <- .reflow_arrangement(themed, width)
      expected <- .reflow_arrangement(styled, width)
      # Before, the title and subtitle were wrapped to the narrow drawing that
      # the legend left as first drawn, with three keys per row: a few letters
      # per line, in a figure up to three times as tall.
      expect_identical(drawn$titles, c(estimand, "Adjusted for: C"))
      expect_identical(drawn$titles, expected$titles)
      expect_lt(abs(drawn$height - expected$height), 1)
    }
  }
})

test_that("a legend below a narrow figure keeps a word wider than the drawing whole", {
  label <- "Hospitalisation-related selection mechanisms"
  p <- metro_dag(.reflow_causal(), exposure = "X", outcome = "Y",
    node_groups = stats::setNames(list("S"), label))
  for (width in c(40, 45)) {
    drawn <- .reflow_arrangement(p, width)
    # Before, "Hospitalisation-related" was broken inside the word.
    expect_identical(drawn$labels[[4L]], "Hospitalisation-related\nselection mechanisms")
  }
})

test_that("a legend below the figure breaks a word only when the page has no room for it", {
  word <- "Hospitalisation-associated-selection-mechanisms"
  for (position in c("bottom", "top")) {
    p <- metro_dag(.reflow_causal(), exposure = "X", outcome = "Y",
      node_groups = stats::setNames(list("S"), paste("Selected by", word)),
      style = metro_style(legend_position = position))
    for (width in c(50, 60)) {
      drawn <- .reflow_arrangement(p, width)
      # Before, the word stayed whole, and the legend was wider than the page
      # and cut off on both sides, with nothing reported.
      expect_lte(drawn$width, width - 1)
      # Only that word is broken, and nothing is lost.
      lines <- strsplit(drawn$labels[[4L]], "\n", fixed = TRUE)[[1L]]
      expect_identical(lines[[1L]], "Selected by")
      expect_gt(length(lines), 2L)
      expect_identical(paste(lines[-1L], collapse = ""), word)
    }
    # Where the page has room for it, the word stays whole.
    expect_identical(.reflow_arrangement(p, 85)$labels[[4L]], paste0("Selected by\n", word))
  }
  # The legend is centred on the panel. Rank headers left of a vertical
  # drawing leave it less room on the right, so the word is broken there too.
  vertical <- metro_dag(metrodag_examples("causal"), direction = "down", exposure = "X", outcome = "Y",
    node_groups = stats::setNames(list("S"), word),
    rank_labels = c("Baseline", "Wave 1", "Wave 2", "Wave 3", "End of study"))
  drawn <- .reflow_arrangement(vertical, 85)
  expect_gt(drawn$sides[[1L]], drawn$sides[[2L]] + 10)
  centre <- drawn$sides[[1L]] + (85 - sum(drawn$sides)) / 2
  expect_gte(centre - drawn$width / 2, 0)
  expect_lte(centre + drawn$width / 2, 85)
  expect_identical(gsub("\n", "", drawn$labels[[4L]], fixed = TRUE), word)
  # An edge legend widens the keys of the role legend too, which leaves the
  # word less room. Before, the broken word was filled to the room of the
  # narrower keys, and the legend was wider than the page.
  edged <- metro_dag(.reflow_causal(), exposure = "X", outcome = "Y",
    node_groups = stats::setNames(list("S"), word),
    edge_style = list("U -> C" = list(linetype = "dashed")), edge_legend = c(dashed = "Assumed path"))
  drawn <- .reflow_arrangement(edged, 60)
  expect_lte(drawn$width, 60 - 1)
  expect_identical(gsub("\n", "", drawn$labels[[4L]], fixed = TRUE), word)
})

test_that("a legend below a vertical drawing is fitted to the room its rank headers leave", {
  skip_if_not_installed("svglite")
  word <- "Hospitalisation-associated-selection-mechanisms"
  down <- function(...) metro_dag(metrodag_examples("causal"), direction = "down", exposure = "X",
    outcome = "Y", rank_labels = c("Baseline assessment", "Wave 1", "Wave 2", "Wave 3", "End of study"), ...)
  margin <- ggplot2::theme(plot.margin = ggplot2::margin(10, 10, 10, 10, "mm"))
  figures <- list(
    # A plot margin wider than 5 mm widens the headers' margin beside the
    # panel.
    down(style = metro_style(legend_title = word)) + margin,
    down(node_groups = stats::setNames(list("S"), word)) + margin,
    # An added y scale draws numbers where the headers go, until they are put
    # back.
    suppressMessages(down(estimand = "Effect of the exposure on the outcome among people followed up") +
      ggplot2::labs(shape = "Role of each variable in the analysis of selection into the cohort") +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.05))))
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  for (p in figures) {
    # Before, the room was measured before either change, and the legend, and
    # the title above the drawing, were written past the right edge of the
    # page, with nothing reported. In text about a tenth wider than in Arial,
    # as in Verdana, the drawing of one figure is then too small for its
    # arrows at 85 mm, and that figure is refused, but not for its text.
    written <- tryCatch({
      save_metro_dag(file, p, width = 85)
      TRUE
    }, metrodag_render_error = function(e) {
      expect_false("text_bounds" %in% e$issues$type)
      FALSE
    })
    if (written) expect_identical(.svg_text_off_page(file), character())
    drawn <- .reflow_arrangement(p, 85)
    centre <- drawn$sides[[1L]] + (85 - sum(drawn$sides)) / 2
    expect_gte(centre - drawn$width / 2, 0)
    expect_lte(centre + drawn$width / 2, 85)
  }
})

test_that("the plot is built again for its room only when its widths may change", {
  before <- ggplot2::theme(legend.margin = ggplot2::margin(t = 3, unit = "mm"),
    plot.subtitle = ggplot2::element_text(margin = ggplot2::margin(b = 8)))
  changed <- function(...) metrodag:::.metro_widths_changed(before, before + ggplot2::theme(...))
  # Titles take rows of the gtable, and the top and bottom margins of a
  # legend set only the height of its box.
  expect_false(changed(plot.subtitle = ggplot2::element_text(margin = ggplot2::margin(b = 5.5, unit = "mm"))))
  expect_false(changed(legend.margin = ggplot2::margin(3.5, 0, 0, 0, unit = "mm")))
  # The left and right margins of a legend, and the rank headers, set widths.
  expect_true(changed(legend.margin = ggplot2::margin(3, 0, 0, 3.5, unit = "mm")))
  expect_true(changed(axis.text.y.left = ggplot2::element_text(margin = ggplot2::margin(r = 6, unit = "mm"))))
  expect_true(changed(axis.text.x.bottom = ggplot2::element_blank()))
  # A figure with its legend below and a subtitle, for which the plot is not
  # built again, has the same widths beside its panel as drawn.
  drawn <- .reflow_arrangement(.reflow_six(estimand = "Total effect of X on Y"), 85)
  expect_equal(drawn$available, drawn$panel - 1)
})

test_that("a comparison's shared legend reflows as a single plot's does", {
  views <- list(
    Crude = list(exposure = "X", outcome = "Y", unobserved = "U", unadjusted = TRUE),
    Selected = list(exposure = "X", outcome = "Y", adjusted = "C", unobserved = "U", selected = "S"))
  comparison <- compare_metro_dags(.reflow_causal(), views)
  drawn <- .reflow_arrangement(comparison$legend_plot, 85)
  expect_gt(drawn$columns, 1L)
  expect_lte(drawn$width, drawn$available)
  expect_identical(gsub("\n", " ", drawn$labels, fixed = TRUE), .reflow_keys)
})

test_that("a comparison fits its shared legend below its panels, whatever side the style names", {
  views <- list(
    Crude = list(exposure = "X", outcome = "Y", unobserved = "U", unadjusted = TRUE),
    Selected = list(exposure = "X", outcome = "Y", adjusted = "C", unobserved = "U", selected = "S"))
  # The shared legend as the comparison draws it below its panels at
  # `width` mm: its width, its labels and the number of label columns.
  shared <- function(comparison, width) {
    grDevices::pdf(NULL, width = width / 25.4, height = 4)
    on.exit(grDevices::dev.off(), add = TRUE)
    box <- metrodag:::.metro_measure_comparison(comparison, width)$legend
    guide <- Filter(function(g) inherits(g, "gtable"), box$grobs)[[1L]]
    label <- startsWith(guide$layout$name, "label")
    texts <- function(g) c(if (!is.null(g$label)) as.character(g$label),
      unlist(lapply(g$children, texts)), unlist(lapply(g$grobs, texts)))
    cells <- guide$layout[label, ]
    list(width = grid::convertWidth(grid::grobWidth(box), "mm", valueOnly = TRUE),
      labels = unname(vapply(guide$grobs[label], function(g) paste(texts(g), collapse = " "),
        character(1))[order(cells$t, cells$l)]),
      columns = length(unique(cells$l)))
  }
  label <- "Unmeasured determinants of selection into the study and continued participation"
  for (position in c("left", "right")) {
    style <- metro_style(legend_position = position)
    comparison <- compare_metro_dags(.reflow_causal(), views, style = style)
    for (width in c(85, 100)) {
      drawn <- shared(comparison, width)
      # Before, it was fitted beside the narrow drawing of its own plot, which
      # is never drawn, and its labels were wrapped although they fit on one
      # line below the panels. It keeps the single column of the style.
      expect_identical(drawn$labels, .reflow_keys)
      expect_identical(drawn$columns, 1L)
    }
    # A long group name is wrapped to the width below the panels. Before, it
    # stayed on one line and ran off the page.
    grouped <- compare_metro_dags(.reflow_causal(), views, style = style,
      node_groups = stats::setNames(list("M"), label))
    drawn <- shared(grouped, 100)
    expect_lte(drawn$width, 100 - 10)
    expect_identical(gsub("\n", " ", drawn$labels[[7L]], fixed = TRUE), label)
    expect_gt(lengths(strsplit(drawn$labels[[7L]], "\n", fixed = TRUE)), 1L)
  }
})

test_that("two balanced lines break at the space that evens them out", {
  # The width of a text is that of its longest line, here in characters.
  measure <- function(s) max(nchar(strsplit(s, "\n", fixed = TRUE)[[1L]]))
  expect_identical(metrodag:::.metro_two_lines("Selected (conditioned on)", measure),
    "Selected\n(conditioned on)")
  expect_identical(metrodag:::.metro_two_lines("Observed, not adjusted", measure),
    "Observed,\nnot adjusted")
  expect_identical(metrodag:::.metro_two_lines("Selected into the study", measure),
    "Selected into\nthe study")
  expect_identical(metrodag:::.metro_two_lines("Exposure", measure), "Exposure")
  expect_identical(metrodag:::.metro_two_lines("Two\nlines already", measure), "Two\nlines already")
  # A tie keeps the earlier break.
  expect_identical(metrodag:::.metro_two_lines("ab cd ef", measure), "ab\ncd ef")
})
