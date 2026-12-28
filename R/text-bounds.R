# Text off the page. The titles, legends and rank headers that ggplot2 draws
# around a MetroDAG panel, those of the other plots of a composition and of
# the composition itself, and the labels that metrodag draws in a panel, are
# measured where grid draws them, in device coordinates, and reported as
# `text_bounds` when they reach past an edge of the device. The page is the
# device: a plot drawn in part of the page, as a cell of a composition, is
# measured against the whole page, not its cell.

# How far (mm) text may reach past the edge of the page before it is
# reported; text that reaches less far loses at most a sliver of its first
# or last letter, or the tips of its descenders. Text is as wide as the
# advance that the device gives it, the width svglite writes. It reaches
# from the ascent of "M" above its first baseline (accents above capitals
# reach higher) to the descent of the font below its last, or for a label
# to the descent of its own glyphs (.metro_label_crossing()), without the
# pixel that R's Cairo devices add (.metro_text_padding()). The line that
# .svg_text_off_page() takes in the tests, three quarters of the font size
# above the baseline and a quarter below, reaches further: by up to about
# 0.06 of the font size on each side, as capitals are 0.69 to 0.73 of it
# tall in the fonts that draw "sans" and descenders reach 0.21 of it below
# (0.1 to 0.2 mm at the sizes of figure text), and below a label without
# descenders by up to a quarter of the font size. Text that such a line
# puts past the top or bottom edge by less than the tolerance plus that
# difference is not reported.
.metro_text_tolerance <- 0.25

# The horizontal and vertical justification of the text grob `g`, as grid
# resolves them: `hjust` and `vjust` where they are given, and otherwise
# `just`, in words or numbers, centred on a side that it leaves out.
.metro_text_justification <- function(g) {
  just <- g$just
  both <- if (is.character(just)) {
    if (length(just) == 1L) switch(just, left = c(0, 0.5), right = c(1, 0.5), bottom = c(0.5, 0),
      top = c(0.5, 1), c(0.5, 0.5)) else
      unname(c(left = 0, right = 1, bottom = 0, top = 1, centre = 0.5, center = 0.5)[just[1:2]])
  } else {
    just <- as.numeric(just)
    if (!length(just)) c(0.5, 0.5) else if (length(just) < 2L) c(just, 0.5) else just[1:2]
  }
  list(h = if (length(g$hjust)) g$hjust else both[1L], v = if (length(g$vjust)) g$vjust else both[2L])
}

# How far (mm) the current device reports the ink of each glyph of text
# drawn with the graphical parameters `gp` to reach beyond the ink itself,
# above and below: the descent that it reports for "M", which has none. R's
# Cairo devices in R for Windows add one device pixel on each side, 1 pt
# (0.35 mm) in the files of cairo_pdf(), cairo_ps() and svg(), and 1/dpi
# inch in a bitmap such as png(type = "cairo"); they report the ascent of
# "M", and so grid's text height, and every descent that much too large,
# but not the advances that give the width of text. The base pdf() device,
# svglite and ragg add nothing.
.metro_text_padding <- function(gp = grid::gpar())
  max(0, grid::convertHeight(grid::grobDescent(grid::textGrob("M", gp = gp)), "mm", valueOnly = TRUE))

# The extents of each label of the text grob `g`, as grid draws it in the
# current viewport with the current graphical parameters: grid's text box,
# as wide as the text and from the baseline of its last line to the ascent
# of its first, extended by the font's descent below that baseline, justified
# and turned about the label's position as grid does. grid places the
# baselines with the height and ascent that the device reports, padded or
# not, so they are found with those; the padding is then taken off the top
# and the descent (.metro_text_padding()). A data frame of the labels and
# their xmin, xmax, ymin and ymax in millimetres from the bottom left corner
# of the device. Empty labels draw nothing and are left out.
.metro_text_extents <- function(g) {
  none <- data.frame(label = character(), xmin = numeric(), xmax = numeric(),
    ymin = numeric(), ymax = numeric())
  labels <- g$label
  n <- length(labels)
  if (!n) return(none)
  text <- vapply(seq_len(n), function(i)
    if (is.character(labels)) labels[[i]] else paste(as.character(labels[i]), collapse = " "), character(1))
  keep <- which(!is.na(text) & nzchar(trimws(text)))
  if (!length(keep)) return(none)
  at <- function(value) rep_len(value, n)[keep]
  justification <- .metro_text_justification(g)
  hjust <- at(justification$h)
  vjust <- at(justification$v)
  angle <- at(g$rot) * pi / 180
  x <- at(grid::convertX(g$x, "inches", valueOnly = TRUE))
  y <- at(grid::convertY(g$y, "inches", valueOnly = TRUE))
  width <- grid::convertWidth(grid::stringWidth(labels[keep]), "inches", valueOnly = TRUE)
  height <- grid::convertHeight(grid::stringHeight(labels[keep]), "inches", valueOnly = TRUE)
  pad <- .metro_text_padding() / 25.4
  descent <- max(0, grid::convertHeight(grid::grobDescent(grid::textGrob("gjpqyQ")), "inches",
    valueOnly = TRUE) - pad)
  # The corners of each box in the label's own frame, one row per label.
  cx <- cbind(-hjust * width, (1 - hjust) * width, -hjust * width, (1 - hjust) * width)
  cy <- cbind(-vjust * height - descent, -vjust * height - descent, (1 - vjust) * height - pad,
    (1 - vjust) * height - pad)
  corners <- grid::deviceLoc(grid::unit(c(x + cx * cos(angle) - cy * sin(angle)), "inches"),
    grid::unit(c(y + cx * sin(angle) + cy * cos(angle)), "inches"), valueOnly = TRUE)
  cx <- matrix(corners$x * 25.4, length(keep))
  cy <- matrix(corners$y * 25.4, length(keep))
  data.frame(label = text[keep], xmin = apply(cx, 1L, min), xmax = apply(cx, 1L, max),
    ymin = apply(cy, 1L, min), ymax = apply(cy, 1L, max))
}

# How far (mm) boxes with the device extents `xmin`, `xmax`, `ymin` and
# `ymax` (mm from the bottom left corner of the device) reach past each edge
# of the device, as a matrix with the columns left, right, top and bottom; 0
# where they do not.
.metro_page_crossing <- function(xmin, xmax, ymin, ymax) {
  page <- grDevices::dev.size("in") * 25.4
  cbind(left = pmax(0, -xmin), right = pmax(0, xmax - page[1L]),
    top = pmax(0, ymax - page[2L]), bottom = pmax(0, -ymin))
}

# How far (mm) the labels drawn by metrodag reach past each edge of the page
# (.metro_page_crossing()): the text grobs `texts`, centred at `centres` in
# the current viewport, with the widths and heights `sizes` that grid gives
# them (mm), from the baseline of their last line to the ascent of their
# first. Below that baseline each reaches by the descent of its own last
# line. The device's padding is taken off that descent and off the top
# (.metro_text_padding()); the baselines are where grid draws them. Placement
# keeps a label 0.4 mm inside its bounds, which can reach the edge of the
# page; a label without descenders, such as "NOX", then stays on the page,
# while the descenders of "gypsy" run past it.
.metro_label_crossing <- function(texts, centres, sizes) {
  pad <- vapply(texts, function(g) .metro_text_padding(g$gp), numeric(1))
  descent <- pmax(0, vapply(texts, function(g) grid::convertHeight(grid::grobDescent(g), "mm",
    valueOnly = TRUE), numeric(1)) - pad)
  x0 <- centres[, 1L] - sizes[, 1L] / 2; x1 <- centres[, 1L] + sizes[, 1L] / 2
  y0 <- centres[, 2L] - sizes[, 2L] / 2 - descent; y1 <- centres[, 2L] + sizes[, 2L] / 2 - pad
  corners <- grid::deviceLoc(grid::unit(c(x0, x1, x0, x1), "mm"), grid::unit(c(y0, y0, y1, y1), "mm"),
    valueOnly = TRUE)
  cx <- matrix(corners$x * 25.4, length(texts)); cy <- matrix(corners$y * 25.4, length(texts))
  .metro_page_crossing(apply(cx, 1L, min), apply(cx, 1L, max), apply(cy, 1L, min), apply(cy, 1L, max))
}

# Where the text `what` ("The legend", "The label of X") reaches past the
# page by `crossing` (mm, named by edge), as a sentence.
.metro_text_crossing <- function(what, crossing) {
  edges <- names(crossing)[crossing > .metro_text_tolerance]
  amounts <- sprintf("%.1f mm", crossing[edges])
  if (length(edges) == 1L)
    return(sprintf("%s runs %s past the %s edge of the page", what, amounts, edges))
  sprintf("%s runs past the %s edges of the page, by %s", what, .metro_quote_list(edges, quote = ""),
    .metro_quote_list(amounts, quote = "", distinct = FALSE))
}

# The severity of a problem that leaves nothing out of the drawing but makes
# the figure wrong or unreadable: text off the page, a label at another
# station than its own, an arrow that touches a station it does not belong
# to, text on an arrow that has no clear place, a character that the device
# cannot draw, or a legend over the drawing
# (.metro_drawn_issue_types). It is an error when the figure is exported
# (save_metro_dag() and diagnose_metro_dag() give every panel `export`) and
# its problems are collected, so that the export stops; a warning when it is
# printed or drawn in any other way, so that a small preview window does not
# stop print().
.metro_export_severity <- function(config)
  if (!is.null(config$export) && !is.null(config$diagnostic_state)) "error" else "warning"

# A record of the text of one figure (a plot or comparison) and its
# measurements, filled while the figure is drawn and reported once it has
# been drawn (.metro_text_reporter()). It also holds what the legends cover
# besides their text, and what the MetroDAG panels drew
# (R/legend-overlap.R).
.metro_text_record <- function() {
  record <- new.env(parent = emptyenv())
  record$items <- list()
  record$rows <- list()
  record$covers <- list()
  record$drawings <- list()
  record
}

# Add to `record` a piece of text that is checked as one, such as a title or
# a legend, of the kind `kind` (title, subtitle, caption, legend, key, header,
# axis, axis_title or tag), drawn by the MetroDAG panel with the
# configuration `config`, and return its number.
.metro_text_item <- function(record, kind, config, beside = FALSE) {
  record$items[[length(record$items) + 1L]] <- list(kind = kind, config = config, beside = beside)
  length(record$items)
}

# `grob` with each text grob in it measured where it is drawn, as part of the
# item `item` of `record` (drawDetails.metrodag_text_probe()). MetroDAG grobs
# measure their own labels and are left as they are.
.metro_measure_text <- function(grob, record, item) {
  if (inherits(grob, c("metrodag_grob", "metrodag_plot_grob", "metrodag_comparison_grob"))) return(grob)
  if (inherits(grob, "text")) {
    grob$metrodag_probe <- list(record = record, item = item)
    class(grob) <- unique(c("metrodag_text_probe", class(grob)))
    return(grob)
  }
  probe <- function(child) .metro_measure_text(child, record, item)
  if (inherits(grob, "gtable")) grob$grobs <- lapply(grob$grobs, probe) else
    if (inherits(grob, "gTree") && length(grob$children))
      grob$children <- do.call(grid::gList, lapply(grob$children, probe))
  grob
}

# The kind of text that the cell `name` of a plot's gtable holds, or NA: its
# titles, legends, axes (`header` names the axis of the rank headers),
# axis titles and tag. The panel draws its own labels. A guide area of a
# patchwork composition, patchwork::guide_area(), holds the legends that it
# collects, each in a table of its own, as one legend. patchwork names a
# table that joins several cells after them, as "guide-box-bottom;
# caption" for patchwork::free(type = "space"); such a table holds no one
# kind, and its cells are taken one by one.
.metro_text_kind <- function(name, header = "") {
  if (grepl(";", name, fixed = TRUE)) return(NA_character_)
  if (name %in% c("title", "subtitle", "caption", "tag", "key")) return(name)
  if (startsWith(name, "guide-box") || identical(name, "panel-guide_area")) return("legend")
  if (identical(name, header)) return("header")
  if (startsWith(name, "axis-")) return("axis")
  if (grepl("^(xlab|ylab)-", name)) return("axis_title")
  NA_character_
}

# The cell of a plot's gtable that holds the rank headers of its MetroDAG
# panel, which has the configuration `config` and is drawn with flipped
# coordinates when `flipped`; "" when it has none.
.metro_header_cell <- function(config, flipped) {
  if (is.null(config$rank_header)) return("")
  element <- .metro_header_element(config$rank_header$side, flipped)[1L]
  paste0("axis-", c(axis.text.x.top = "t", axis.text.y.right = "r", axis.text.y.left = "l",
    axis.text.x.bottom = "b")[[element]])
}

# The gtable `table` of `plot`, whose MetroDAG panel has the configuration
# `config`, with its text measured as it is drawn, as items of `record`.
.metro_probe_table <- function(table, plot, config, record) {
  header <- .metro_header_cell(config, inherits(plot$coordinates, "CoordFlip"))
  # Whether a legend is drawn beside the drawing. ggplot2 before 3.5 names
  # every legend box "guide-box"; its side is then the theme's position.
  boxes <- grepl("^guide-box", table$layout$name) & !vapply(table$grobs, inherits, logical(1), "zeroGrob")
  sides <- sub("^guide-box-?", "", table$layout$name[boxes])
  position <- ggplot2::calc_element("legend.position", ggplot2::theme_get() + plot$theme)
  sides[!nzchar(sides)] <- if (is.character(position)) position[1L] else "inside"
  beside <- any(sides %in% c("left", "right"))
  for (i in seq_along(table$grobs)) {
    kind <- .metro_text_kind(table$layout$name[i], header)
    if (is.na(kind)) next
    table$grobs[[i]] <- .metro_measure_item(table$grobs[[i]], record, kind, config, beside)
  }
  table
}

# The configuration of the first MetroDAG panel in `grob`, or NULL. A plot
# placed with as_metro_grob() and a comparison measure their own text.
.metro_panel_config <- function(grob) {
  if (inherits(grob, "metrodag_grob")) return(grob$config)
  if (inherits(grob, c("metrodag_plot_grob", "metrodag_comparison_grob"))) return(NULL)
  children <- if (inherits(grob, "gtable")) grob$grobs else if (inherits(grob, "gTree")) grob$children
  for (child in children) {
    config <- .metro_panel_config(child)
    if (!is.null(config)) return(config)
  }
  NULL
}

# Whether a plot's legend is beside its drawing: whether a legend box among
# the cells `layout` of a gtable, which hold `grobs`, shares rows with the
# plot's panel but not its columns.
.metro_legend_beside <- function(layout, grobs) {
  base <- sub("-[0-9]+$", "", layout$name)
  boxes <- which(startsWith(base, "guide-box") & !vapply(grobs, inherits, logical(1), "zeroGrob"))
  panels <- which(startsWith(base, "panel"))
  for (b in boxes) for (p in panels) if (layout$t[b] <= layout$b[p] && layout$b[b] >= layout$t[p] &&
    (layout$r[b] < layout$l[p] || layout$l[b] > layout$r[p])) return(TRUE)
  FALSE
}

# Whether `grob` is the table of a patchwork composition, whose cells
# patchwork names after the plots that they belong to (see
# .metro_probe_composition()): each plot k has a background, "background-k".
.metro_composition_table <- function(grob)
  inherits(grob, "gtable") && any(grepl("^background-[0-9]+$", grob$layout$name))

# The owner of the text of a plot whose first MetroDAG panel has the
# configuration `config`, in a gtable whose cells `layout` hold `grobs`:
# that configuration, the cell of the panel's rank headers (`header`) and
# whether its legend is beside its drawing (`beside`); `otherwise` when
# `config` is NULL.
.metro_text_owner <- function(config, layout, grobs, otherwise) {
  if (is.null(config)) return(otherwise)
  list(config = config, header = .metro_header_cell(config, isTRUE(config$flipped)),
    beside = .metro_legend_beside(layout, grobs))
}

# The gtable `table` of a patchwork composition, as patchwork::patchworkGrob()
# builds it, with its text measured as it is drawn, as items of `record`.
# patchwork names the cells of the k-th plot of a composition as ggplot2 does,
# followed by "-k". It puts the axes of a panel that keeps its aspect ratio in
# a table in the panel's cell, a nested composition in a table of its own,
# the plot or composition of patchwork::wrap_elements() in a table in its
# "full", "plot" or "panel" cell, and an inset of patchwork::inset_element()
# in a table "inset_i" among the cells of the plot that it is placed on; all
# are searched. The titles, legends and axes of every plot are checked, as
# are the composition's own titles and the legends that it collects, beside
# the plots or in a guide area. The text of a MetroDAG plot belongs to its
# panel, the first among its cells, insets and nested compositions left out.
# Other text belongs to the plot `owner` that holds the table
# (.metro_text_owner()). For the composition itself, that is `top`, which
# has no panel, as the shared legend of a comparison has none; it is the
# owner of a nested composition's own text too, and of the text of an inset
# or a wrapped plot without a MetroDAG panel.
.metro_probe_composition <- function(table, record, owner, top = owner) {
  name <- table$layout$name
  base <- sub("-[0-9]+$", "", name)
  plot <- ifelse(base == name, "", sub("^.*-", "", name))
  nested <- vapply(table$grobs, .metro_composition_table, logical(1))
  inset <- grepl("^inset_[0-9]+$", base)
  owners <- list()
  for (k in setdiff(unique(plot), "")) {
    cells <- which(plot == k & !nested & !inset)
    config <- NULL
    for (i in cells) if (is.null(config)) config <- .metro_panel_config(table$grobs[[i]])
    owners[[k]] <- .metro_text_owner(config, table$layout[cells, , drop = FALSE], table$grobs[cells], owner)
  }
  for (i in seq_along(table$grobs)) {
    grob <- table$grobs[[i]]
    own <- if (nzchar(plot[i])) owners[[plot[i]]] else owner
    kind <- .metro_text_kind(base[i], own$header)
    if (!is.na(kind)) {
      table$grobs[[i]] <- .metro_measure_item(grob, record, kind, own$config, own$beside)
      next
    }
    if (!inherits(grob, "gtable")) {
      table$grobs[[i]] <- .metro_record_panels(grob, record)
      next
    }
    # An inset or a wrapped plot has the owner of its own MetroDAG panel.
    if (nested[i]) own <- top else if (inset[i] || base[i] %in% c("full", "plot", "panel"))
      own <- .metro_text_owner(.metro_panel_config(grob), grob$layout, grob$grobs, top)
    table$grobs[[i]] <- .metro_probe_composition(grob, record, own, top)
  }
  table
}

# Measure a text grob of .metro_measure_text() where it is drawn: grid has
# pushed its viewport and set its graphical parameters. Nothing is drawn
# differently, and a text that cannot be measured is drawn all the same.
#' @export
#' @importFrom grid drawDetails
drawDetails.metrodag_text_probe <- function(x, recording) {
  probe <- x$metrodag_probe
  extents <- tryCatch(.metro_text_extents(x), error = function(e) NULL)
  if (!is.null(probe$record) && !is.null(extents) && nrow(extents))
    probe$record$rows[[length(probe$record$rows) + 1L]] <- cbind(item = probe$item, extents)
  NextMethod()
}

# A grob that draws nothing and, drawn after a figure, reports the legends of
# `record` that cover the drawing (.metro_report_legends()) and the text that
# runs off the page (.metro_report_text()).
.metro_text_reporter <- function(record)
  grid::grob(record = record, name = "metrodag-text-check", cl = "metrodag_text_report")

#' @export
drawDetails.metrodag_text_report <- function(x, recording) {
  .metro_report_legends(x$record)
  .metro_report_text(x$record)
}

# What helps text of the kind `kind`, drawn by the MetroDAG panel with the
# configuration `config`, that crosses the edges `edges` of the page, as
# drawing the causal example at other sizes and with other text showed: a
# taller figure never helps text that runs off the left or right edge, nor
# a wider one a legend beside the drawing that runs off the top or bottom.
# Labels, which are drawn in the panel, are told the same. For a label that
# runs off the left or right edge, a wider page gives it room where the
# height limits the drawing, while a taller one enlarges the drawing, which
# can carry the label further off; where the width limits the drawing, a
# taller page changes nothing beside it. The same holds for the top and
# bottom edges the other way round. Labels that cross edges both ways are
# told to make the page wider and taller.
# `beside` says whether the plot's legend is beside the drawing. Below the
# drawing, a legend makes the drawing shorter: that helps only where the
# height follows the figure, in an export with an automatic height. On any
# other page, an export with an explicit height or a plot that is printed
# or drawn in any other way, which has the height of its device or
# viewport, a legend moved below the drawing can leave the drawing too
# little height. An export names the export width or height, as its other
# size problems do. A plot drawn in any other way is told to make the
# figure wider, taller or larger.
.metro_text_advice <- function(kind, config = list(), edges = character(), beside = FALSE) {
  across <- any(edges %in% c("left", "right"))
  down <- any(edges %in% c("top", "bottom"))
  export <- !is.null(config$export)
  fixed <- !isTRUE(config$export$automatic_height)
  wider <- if (export) "Increase the export width" else "Make the figure wider"
  taller <- if (export) "Increase the export height" else "Make the figure taller"
  larger <- if (export) "Increase the export width and height" else "Make the figure larger"
  below <- "put the legend below the drawing with metro_style(legend_position = \"bottom\")"
  switch(kind,
    legend = if (across) paste0(wider, ", or shorten the legend's entries or break them over lines with \"\\n\".")
      else if (beside && !fixed) paste0(taller, ", or ", below, ".") else paste0(taller, "."),
    header = if (!across) paste0(taller, ".") else paste0(wider, ", or shorten rank_labels or break them over",
      " lines with \"\\n\"", if (beside && !fixed) paste0(", or ", below), "."),
    label = paste0(if (across && down) larger else if (across) wider else taller,
      ", shorten the label, or move it inwards with label_nudge."),
    key = paste0(if (across) wider else taller, ", or shorten the codes or labels."),
    paste0(if (across) wider else taller, ", or shorten the text."))
}

# Report the text of `record` that reaches past the page by more than
# .metro_text_tolerance, measured while its figure was drawn: each title,
# legend and other item once, and each rank header and axis label on its
# own, with the panel of the MetroDAG plot that it belongs to. The
# measurements are then cleared.
.metro_report_text <- function(record) {
  if (!length(record$rows)) return(invisible(NULL))
  rows <- do.call(rbind, record$rows)
  record$rows <- list()
  named <- c(title = "The title", subtitle = "The subtitle", caption = "The caption", legend = "The legend",
    key = "The key", tag = "The tag", axis_title = "The axis title")
  for (item in unique(rows$item)) {
    info <- record$items[[item]]
    measured <- rows[rows$item == item, , drop = FALSE]
    # Rank headers and axis labels are drawn in one text grob per axis and
    # named one by one.
    groups <- if (info$kind %in% c("header", "axis")) split(measured, factor(measured$label,
      levels = unique(measured$label))) else list(measured)
    for (group in groups) {
      crossing <- .metro_page_crossing(min(group$xmin), max(group$xmax), min(group$ymin), max(group$ymax))[1L, ]
      if (all(crossing <= .metro_text_tolerance)) next
      what <- switch(info$kind,
        header = sprintf("The rank header \"%s\"", group$label[1L]),
        axis = sprintf("The axis label \"%s\"", group$label[1L]),
        named[[info$kind]])
      config <- info$config
      config$diagnostic_state <- .metro_live_state(config$diagnostic_state)
      advice <- .metro_text_advice(info$kind, config, names(crossing)[crossing > .metro_text_tolerance],
        info$beside)
      .metro_render_report(config, "text_bounds", .metro_export_severity(config),
        paste0(.metro_text_crossing(what, crossing), ". ", advice), suggestion = advice)
    }
  }
  invisible(NULL)
}
