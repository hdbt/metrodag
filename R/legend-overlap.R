# Legends that cover the drawing. A legend can stand in the panel, as with
# ggplot2::theme(legend.position = "inside"), where neither the stations nor
# their arrows and labels make room for it; one in a composition can be wider
# than its cell and reach into the panel beside it; and a label can be moved
# onto a legend beside the panel. What a legend draws is measured where grid
# draws it, as its text is (.metro_measure_text()), and compared with what
# each MetroDAG panel of the figure drew once the figure is complete.
# Overlaps are reported as `legend_overlap`.

# `grob`, text of the kind `kind` (.metro_text_kind()) that belongs to the
# panel with the configuration `config`, measured as it is drawn, as an item
# of `record`: its text, and what else a legend draws.
.metro_measure_item <- function(grob, record, kind, config, beside = FALSE) {
  item <- .metro_text_item(record, kind, config, beside)
  grob <- .metro_measure_text(grob, record, item)
  if (kind == "legend") .metro_measure_legend(grob, record, item) else grob
}

# The legend box `grob`, the item `item` of `record`, with its keys and its
# filled backgrounds measured where they are drawn. ggplot2 names the cells
# of the keys "key-", followed by their place in the table. From ggplot2
# 3.5.0 a key's cell has the colour of the panel's background and hides an
# arrow under it. Before, it has no fill, but an arrow through it would seem
# to run to the key's symbol, so the whole cell counts there too.
.metro_measure_legend <- function(grob, record, item) {
  if (!inherits(grob, "gtable")) return(grob)
  for (i in seq_along(grob$grobs)) {
    cell <- grob$grobs[[i]]
    if (inherits(cell, "zeroGrob")) next
    grob$grobs[[i]] <- if (startsWith(grob$layout$name[i], "key-") || .metro_filled(cell))
      grid::grobTree(cell, grid::grob(record = record, item = item, cl = "metrodag_cover_probe")) else
      .metro_measure_legend(cell, record, item)
  }
  grob
}

# Whether `grob` is a rectangle that hides what lies under it, at least in
# part: a fill that is not transparent.
.metro_filled <- function(grob) {
  if (!inherits(grob, "rect")) return(FALSE)
  fill <- grob$gp[["fill"]]
  if (is.null(fill)) return(FALSE)
  # Gradients and patterns are lists.
  !is.atomic(fill) || any(grDevices::col2rgb(fill, alpha = TRUE)[4L, ] > 0)
}

# Record the extents of the viewport in which this grob is drawn, the cell of
# a legend key or background, in millimetres from the bottom left corner of
# the device. It draws nothing.
#' @export
drawDetails.metrodag_cover_probe <- function(x, recording) {
  corners <- grid::deviceLoc(grid::unit(0:1, "npc"), grid::unit(0:1, "npc"), valueOnly = TRUE)
  x$record$covers[[length(x$record$covers) + 1L]] <- data.frame(item = x$item,
    xmin = min(corners$x) * 25.4, xmax = max(corners$x) * 25.4,
    ymin = min(corners$y) * 25.4, ymax = max(corners$y) * 25.4)
}

# `grob`, a cell of a gtable, whose MetroDAG panels record what they draw in
# `record` (.metro_record_drawing()). Plots placed with as_metro_grob() and
# comparisons have records of their own.
.metro_record_panels <- function(grob, record) {
  if (inherits(grob, "metrodag_grob")) {
    grob$config$figure_record <- record
    return(grob)
  }
  if (inherits(grob, "gTree") && length(grob$children) &&
      !inherits(grob, c("metrodag_plot_grob", "metrodag_comparison_grob")))
    grob$children <- do.call(grid::gList, lapply(grob$children, .metro_record_panels, record = record))
  grob
}

# Record what the MetroDAG panel with the configuration `config` drew in the
# current viewport, for .metro_report_legends(): its stations `nodes` with
# their radii and half their outline's width, its routes `edges` and
# arrowheads `heads`, the boxes of the text of its labels, named by node, and
# the text on its arrows, `edge_text` from .metro_lay_edge_labels() (all in mm
# from the corner of the viewport), with the panel's `size`. In a viewport
# turned on the page nothing is recorded.
.metro_record_drawing <- function(config, nodes, radius, outline, edges, heads, labels, size, edge_text) {
  record <- config$figure_record
  if (is.null(record)) return(invisible(NULL))
  place <- grid::current.transform()
  if (any(abs(place[1:2, 1:2] - diag(2)) > 1e-6)) return(invisible(NULL))
  record$drawings[[length(record$drawings) + 1L]] <- list(config = config, nodes = nodes, radius = radius,
    outline = outline, edges = edges, heads = heads, labels = labels, edge_text = edge_text, size = size,
    origin = place[3L, 1:2] * 25.4)
  invisible(NULL)
}

# What helps when a legend covers the drawing: a legend `inside` the panel
# can be moved or drawn below it. One outside is overlapped by a label that
# reaches out of the panel or, when more than labels is covered, has less
# room than it needs and reaches into the panel. Sizes are named as in
# .metro_text_advice().
.metro_legend_advice <- function(inside = TRUE, labels = FALSE, export = TRUE) if (inside)
  paste("Move the legend to free room in the panel, or draw it below the panel with",
    "ggplot2::theme(legend.position = \"bottom\").") else
  paste0(if (export) "Increase the export size" else "Make the figure larger",
    if (labels) ", shorten the label, or move it off the legend with label_nudge." else
      ", shorten the legend's entries, or give the legend more room.")

# Report the stations, labels and arrows of each MetroDAG panel in `record`
# that lie under the text, a key or a filled background of a legend by more
# than .metro_text_tolerance. An arrow that passes between the entries of a
# legend without touching one can be seen and is not reported. The record of
# what was drawn is then cleared.
.metro_report_legends <- function(record) {
  drawings <- record$drawings
  # Each layer that draws in a key's cell is measured on its own.
  cells <- unique(do.call(rbind, record$covers))
  record$drawings <- record$covers <- list()
  legend <- vapply(record$items, function(item) item$kind == "legend", logical(1))
  text <- do.call(rbind, record$rows)
  covers <- rbind(cells, text[legend[text$item], c("item", "xmin", "xmax", "ymin", "ymax"), drop = FALSE])
  if (!length(drawings) || is.null(covers) || !nrow(covers)) return(invisible(NULL))
  cell <- seq_len(nrow(covers)) <= NROW(cells)
  item <- covers$item
  covers <- as.matrix(covers[-1L])
  # The middle of the whole legend that each cover is a part of.
  middle <- cbind(stats::ave(covers[, 1L], item, FUN = min) + stats::ave(covers[, 2L], item, FUN = max),
    stats::ave(covers[, 3L], item, FUN = min) + stats::ave(covers[, 4L], item, FUN = max)) / 2
  within <- c(1, -1, 1, -1) * .metro_text_tolerance
  large <- covers[, 1L] + within[1L] < covers[, 2L] + within[2L] &
    covers[, 3L] + within[3L] < covers[, 4L] + within[4L]
  covers <- covers[large, , drop = FALSE]
  cell <- cell[large]
  middle <- middle[large, , drop = FALSE]
  for (d in drawings) {
    boxes <- sweep(covers, 2L, d$origin[c(1L, 1L, 2L, 2L)])
    under <- lapply(seq_len(nrow(boxes)), function(i) {
      box <- boxes[i, ] + within
      list(stations = .metro_label_station_hits(d$nodes, box, d$radius, d$outline),
        labels = which(.box_overlap(box, d$labels) > 0),
        # The keys of two rows can touch. An arrow along their common border
        # is hidden by both, and reaches less than the tolerance into each:
        # the middle of its line must be outside a cell. Its text belongs to it.
        arrows = c(d$edge_text$id[.box_overlap(box, .metro_edge_label_boxes(d$edge_text)) > 0],
          .metro_label_edge_hits(d$edges, box, d$config$line_width, d$heads),
          if (cell[i]) .metro_label_edge_hits(d$edges, boxes[i, ], 1e-6)))
    })
    hits <- function(what) sort(unique(unlist(lapply(under, `[[`, what))))
    stations <- d$nodes$node[hits("stations")]
    labels <- rownames(d$labels)[hits("labels")]
    arrows <- d$edges[match(hits("arrows"), d$edges$edge_id), c("from", "to"), drop = FALSE]
    if (!length(stations) && !length(labels) && !nrow(arrows)) next
    named <- function(one, many, what) if (length(what)) paste(if (length(what) == 1L) one else many,
      .metro_quote_list(what, max = 3L, quote = "", distinct = FALSE))
    what <- c(named("station", "stations", stations), named("the label of", "the labels of", labels),
      if (nrow(arrows)) named("arrow", "arrows", .metro_arrow_text(arrows$from, arrows$to)))
    if (length(what) > 1L) what <- paste0(paste(what[-length(what)], collapse = ", "), ", and ", what[length(what)])
    # Whether a legend that covers something is in the panel: its middle is.
    at <- sweep(middle[lengths(lapply(under, unlist)) > 0L, , drop = FALSE], 2L, d$origin)
    inside <- any(at[, 1L] > 0 & at[, 1L] < d$size[1L] & at[, 2L] > 0 & at[, 2L] < d$size[2L])
    advice <- .metro_legend_advice(inside, !length(stations) && !nrow(arrows), !is.null(d$config$export))
    missing <- function(k) rep(NA_character_, k)
    .metro_render_report(d$config, "legend_overlap", .metro_export_severity(d$config),
      sprintf("The legend %s %s. %s", if (inside) "covers" else "overlaps", what, advice),
      node = c(stations, labels, missing(nrow(arrows))),
      from = c(missing(length(stations) + length(labels)), arrows$from),
      to = c(missing(length(stations) + length(labels)), arrows$to), suggestion = advice)
  }
  invisible(NULL)
}
