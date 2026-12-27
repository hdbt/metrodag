# Every `type` a drawing issue can have, as reported by diagnose_metro_dag()
# and attached to drawing conditions. Each is documented in the "Issue types"
# section of ?diagnose_metro_dag, which a test checks.
.metro_issue_types <- c(
  "station_overlap", "station_bounds", "edge_zero_length", "edge_short", "edge_station", "edge_touch",
  "edge_endpoint", "edge_bounds", "comparison_narrow", "render_error", "arrowhead_overlap",
  "label_overlap", "label_route", "label_station", "label_bounds", "label_association", "edge_label_room",
  "legend_overlap", "rank_header_overlap", "codes_dropped", "text_bounds", "text_glyph", "render_warning")

# The error types that a larger figure can clear, as their suggestions say.
# Text off the page clears in a wider figure where it runs off the left or
# right edge, and in a taller one where it runs off the top or bottom.
.metro_size_issue_types <- c("station_overlap", "station_bounds", "edge_short", "edge_station", "edge_touch",
  "edge_endpoint", "edge_bounds", "comparison_narrow", "text_bounds", "label_association", "edge_label_room",
  "legend_overlap")

# The error types of a drawing that leaves nothing out: with
# on_error = "warn" the figure is drawn as it is, and is not marked. They
# are in the order in which a condition names them (.metro_worst_first()).
.metro_drawn_issue_types <- c("label_association", "edge_touch", "edge_label_room", "legend_overlap",
  "text_glyph", "text_bounds")

# `issues` with the worst problems first, as the message of a condition gives
# the first one in full: arrows and stations that are left out or merged and
# anything else that stops the drawing, then what makes a complete drawing
# wrong or unreadable, and last what makes it harder to read. Problems of one
# kind keep the order in which they were reported.
.metro_worst_first <- function(issues) {
  rank <- match(issues$type, .metro_drawn_issue_types)
  other <- is.na(rank)
  rank[other] <- ifelse(issues$severity[other] == "error", 0L, length(.metro_drawn_issue_types) + 1L)
  issues[order(rank), , drop = FALSE]
}

.empty_metro_issues <- function() data.frame(
  panel = character(), type = character(), severity = character(),
  node = character(), other_node = character(), from = character(), to = character(),
  message = character(), suggestion = character(), stringsAsFactors = FALSE)

# The dimension of the figure that limits its panel, as suggestions name it.
.metro_export_dimension <- function(config)
  switch(if (is.null(config$limiting)) "" else config$limiting,
    width = "the export width", height = "the export height", "width/height")

# `suggestion`, when given, replaces the suggestion for `type`.
.metro_render_report <- function(config, type, severity, message,
  node = NA_character_, other_node = NA_character_, from = NA_character_, to = NA_character_,
  suggestion = NULL) {
  panel <- if (is.null(config$diagnostic_panel)) "1" else config$diagnostic_panel
  dimension <- .metro_export_dimension(config)
  room <- if (startsWith(type, "label_")) .metro_label_advice(config, codes = type == "label_association") else ""
  if (is.null(suggestion)) suggestion <- if (type == "rank_header_overlap")
    "Shorten rank_labels, break them over lines with \"\\n\", or increase width." else
    if (type == "arrowhead_overlap")
    paste("Enlarge the station with node_size or metro_style(station_scaling = \"degree\");",
      "arrivals from one side may need a much larger station.") else
    if (type == "label_association")
    sprintf("Increase %s, %sshorten labels, or move the label with label_nudge.", dimension, room) else
    if (type == "text_bounds") paste("Widen the figure for text off the left or right edge,",
      "make it taller for text off the top or bottom, or shorten the text.") else
    if (type == "legend_overlap") .metro_legend_advice() else
    if (startsWith(type, "label_"))
    sprintf("Increase width/height, %sshorten labels, or adjust label_nudge.", room) else
    if (type %in% c("station_bounds", "edge_bounds"))
    sprintf("Expand coordinate/scale limits, increase %s, or reduce node_size.", dimension) else
    if (type == "edge_zero_length")
    "Recompute the layout or provide a nonzero route between distinct endpoint positions." else
    sprintf("Increase %s or reduce node_size.", dimension)
  issues <- data.frame(panel = panel, type = type, severity = severity,
    node = node, other_node = other_node, from = from, to = to,
    message = message, suggestion = suggestion, stringsAsFactors = FALSE)
  state <- config$diagnostic_state
  if (!is.null(state)) {
    state$issues[[length(state$issues) + 1L]] <- issues
    return(invisible(NULL))
  }
  # Without a state, as in a patchwork composition, each problem raises its
  # own condition, but the arrows that touch a station share a warning.
  if (type == "edge_touch" && !is.null(config$touching)) {
    config$touching$issues[[length(config$touching$issues) + 1L]] <- issues
    return(invisible(NULL))
  }
  condition <- structure(list(message = message, call = NULL, issues = issues),
    class = c(paste0("metrodag_render_", severity), severity, "condition"))
  # A drawing that goes ahead (see .metro_grob_content()) collects its
  # errors and reports them once per render.
  if (severity == "error" && !is.null(config$warn_collector)) {
    collector <- config$warn_collector
    collector$issues[[length(collector$issues) + 1L]] <- issues
    return(invisible(NULL))
  }
  if (severity == "error" && !identical(config$on_error, "warn")) stop(condition)
  warning(condition)
}

# Detect intersections of the actual circular/square station outlines.
.station_overlap_pairs <- function(nodes, radius, outline = 0) {
  pairs <- matrix(integer(), ncol = 2L)
  if (nrow(nodes) < 2L) return(pairs)
  radius <- rep_len(radius, nrow(nodes))
  outline <- rep_len(outline, nrow(nodes))
  for (i in seq_len(nrow(nodes) - 1L)) {
    j <- seq.int(i + 1L, nrow(nodes))
    dx <- abs(nodes$x[j] - nodes$x[i]); dy <- abs(nodes$y[j] - nodes$y[i])
    a <- nodes$shape[i] == 22L; b <- nodes$shape[j] == 22L
    distance <- sqrt(dx^2 + dy^2) - radius[i] - radius[j]
    both <- a & b
    distance[both] <- .metro_rectangle_distance(
      dx[both] - radius[i] - radius[j[both]],
      dy[both] - radius[i] - radius[j[both]])
    mixed <- xor(a, b)
    square_radius <- if (a) rep(radius[i], length(j)) else radius[j]
    circle_radius <- if (a) radius[j] else rep(radius[i], length(j))
    distance[mixed] <- sqrt(pmax(0, dx[mixed] - square_radius[mixed])^2 +
      pmax(0, dy[mixed] - square_radius[mixed])^2) - circle_radius[mixed]
    distance <- distance - outline[i] - outline[j]
    if (any(distance < -1e-8)) pairs <- rbind(pairs, cbind(i, j[distance < -1e-8]))
  }
  pairs
}

# Compare padded label rectangles with the visible station footprints.
# Rounded square joins are the filled square plus the outline's half-width,
# rather than a larger sharp square. Circles expand by the same half-width.
.metro_label_station_hits <- function(nodes, box, radius, outline = 0) {
  radius <- rep_len(radius, nrow(nodes))
  outline <- rep_len(outline, nrow(nodes))
  dx <- pmax(0, box[1L] - nodes$x, nodes$x - box[2L])
  dy <- pmax(0, box[3L] - nodes$y, nodes$y - box[4L])
  distance <- sqrt(dx^2 + dy^2) - radius
  square <- nodes$shape == 22L
  distance[square] <- .metro_rectangle_distance(
    dx[square] - radius[square], dy[square] - radius[square])
  which(distance - outline < -1e-8)
}

# Copy each MetroDAG panel of a plot, comparison or patchwork composition
# (including nested compositions and grobs from as_metro_grob()) with
# `update(params, panel)` applied to its layer parameters. Panels are numbered
# in drawing order. Layers are ggproto environments: the caller's plot and
# later ordinary exports are never modified.
.metro_map_panels <- function(plot, update) {
  counter <- 0L
  visit <- function(x) {
    if (inherits(x, "metrodag_comparison")) {
      x$plots <- lapply(x$plots, visit)
      return(x)
    }
    # A composition draws its patches first and its own (last) plot after.
    if (inherits(x, "patchwork")) x$patches$plots <- lapply(x$patches$plots, visit)
    if (inherits(x, "wrapped_patch")) {
      # wrap_elements() keeps plots and compositions as they are, and grobs
      # from as_metro_grob() hold their plot.
      attr(x, "grobs") <- lapply(attr(x, "grobs"), function(g) {
        if (inherits(g, "metrodag_plot_grob")) g$plot <- visit(g$plot)
        if (inherits(g, "metrodag_comparison_grob")) g$comparison <- visit(g$comparison)
        if (inherits(g, c("ggplot", "patchwork"))) g <- visit(g)
        g
      })
      return(x)
    }
    if (inherits(x, "ggplot") && .metro_has_layer(x)) {
      counter <<- counter + 1L
      panel <- as.character(counter)
      x$layers <- lapply(x$layers, function(layer) {
        if (!inherits(layer$geom, "GeomMetroDag")) return(layer)
        result <- ggplot2::ggproto(NULL, layer)
        result$geom_params <- update(layer$geom_params, panel)
        result
      })
    }
    x
  }
  visit(plot)
}

.metro_has_layer <- function(plot)
  any(vapply(plot$layers, function(l) inherits(l$geom, "GeomMetroDag"), logical(1)))

.metro_panel_count <- function(plot) {
  count <- 0L
  .metro_map_panels(plot, function(params, panel) { count <<- count + 1L; params })
  count
}

# The state collecting drawing problems for a plot, comparison or composition,
# if any of its MetroDAG panels has one (see .metro_live_state()).
.metro_collecting_state <- function(plot) {
  state <- NULL
  .metro_map_panels(plot, function(params, panel) {
    if (is.null(state)) state <<- params$config$diagnostic_state
    params
  })
  .metro_live_state(state)
}

# The state that drawing problems go to. .metro_draw_collected() closes its
# state when drawing returns, but the plot copy that holds it stays on the
# device's display list, and replaying that list (a resized window,
# dev.copy(), dev.print(), replayPlot(), knitr saving a chunk's figure) draws
# the copy again. At the size it was drawn, its problems have been reported
# already, so they go to a scratch state. At another size there is no state,
# and problems are raised or warned as for an ordinary draw.
.metro_live_state <- function(state) {
  if (is.null(state) || !isTRUE(state$closed)) return(state)
  drawn <- state$drawn_size
  if (!is.null(drawn) && grDevices::dev.cur() > 1L &&
      all(abs(grDevices::dev.size("in") * 25.4 - drawn) < 0.5))
    return(new.env(parent = emptyenv()))
  NULL
}

# Evaluate `code`, which draws `grob`. While problems are being collected,
# patchwork would swallow an error raised here and leave a partial figure,
# and with R 4.6 an error raised here leaves the device locked; record it
# instead and draw nothing for this grob. Such errors are never downgraded
# by on_error = "warn".
.metro_capture_draw_error <- function(state, grob, code) {
  state <- .metro_live_state(state)
  if (is.null(state)) return(code)
  if (is.null(state$drawn_size)) state$drawn_size <- grDevices::dev.size("in") * 25.4
  tryCatch(code, error = function(e) {
    .metro_record_fatal(state, "render_error", conditionMessage(e),
      "Check the plot, its layers and the figure size.", e)
    grid::setChildren(grob, grid::gList())
  })
}

# The size (mm) of the current viewport.
.metro_viewport_mm <- function() c(
  grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE),
  grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE))

# Whether a plot or comparison drawn now is drawn as grid draws any grob,
# without collecting its problems afresh: while a drawing that has not
# returned collects them (the composition it is part of), or when it is
# drawn again where it was drawn, on a device of that size, as grid.grab(),
# grid.edit() and grid.refresh() redraw the page. Its problems were reported
# then. Drawn anywhere else, it reports them again.
.metro_drawn_by_grid <- function(plot) {
  state <- NULL
  open <- FALSE
  .metro_map_panels(plot, function(params, panel) {
    current <- params$config$diagnostic_state
    if (!is.null(current) && !isTRUE(current$closed)) open <<- TRUE
    if (is.null(state)) state <<- current
    params
  })
  if (open) return(TRUE)
  if (is.null(state) || is.null(state$drawn_viewport) || is.null(state$drawn_size) ||
      grDevices::dev.cur() < 2L) return(FALSE)
  all(abs(grDevices::dev.size("in") * 25.4 - state$drawn_size) < 0.5) &&
    all(abs(.metro_viewport_mm() - state$drawn_viewport) < 0.5)
}

# Draw `grob`, the whole of a plot or comparison whose problems are being
# collected in `state`. Its content is built first, outside the display list:
# if that fails (an error from an added layer, panels too narrow to draw),
# nothing is drawn or recorded, so knitr saves no blank image, and the
# problem is raised once drawing returns. Raising it here instead, while the
# device records, would leave the device no longer recording, and with R 4.6
# locked.
.metro_draw_whole <- function(grob, state, recording) {
  if (!is.null(state)) state$drawn_viewport <- .metro_viewport_mm()
  # A grob with its own viewport or graphical parameters is built as it is
  # drawn, inside them.
  if (is.null(grob$vp) && is.null(grob$gp)) {
    grob <- grid::makeContent(grob)
    if (length(state$fatal)) return(invisible(NULL))
    # Draw the content as built instead of building it again; replays of the
    # display list build it afresh for their device.
    grob$prebuilt <- new.env(parent = emptyenv())
    grob$prebuilt$fresh <- TRUE
  }
  # Grid's own method for a gTree: dispatching again would come back here.
  utils::getS3method("grid.draw", "gTree")(grob, recording)
}

# Whether `grob` holds content just built by .metro_draw_whole() for this
# drawing; it is used once.
.metro_take_prebuilt <- function(grob) {
  token <- grob$prebuilt
  if (is.null(token) || !isTRUE(token$fresh)) return(FALSE)
  token$fresh <- FALSE
  TRUE
}

# Record a problem that stops a whole plot or comparison from being drawn,
# with the error `condition` behind it, if any.
.metro_record_fatal <- function(state, type, message, suggestion, condition = NULL) {
  issue <- .empty_metro_issues()
  issue[1L, ] <- list(NA_character_, type, "error", NA_character_, NA_character_,
    NA_character_, NA_character_, message, suggestion)
  state$issues[[length(state$issues) + 1L]] <- issue
  if (!length(state$fatal)) state$fatal_condition <- condition
  state$fatal <- c(state$fatal, message)
  invisible(NULL)
}

# Set render-config entries on a copy of a plot, comparison or composition.
.metro_with_config <- function(plot, values)
  .metro_map_panels(plot, function(params, panel) {
    params$config[names(values)] <- values
    params
  })

.metro_diagnostic_plot <- function(plot, state)
  .metro_map_panels(plot, function(params, panel) {
    params$config$diagnostic_state <- state
    params$config$diagnostic_panel <- panel
    params
  })

# Draw `plot` with `draw` while collecting each MetroDAG panel's drawing
# problems, then report them: an error if a panel with on_error = "stop"
# could not be drawn in full, otherwise one warning. patchwork intercepts
# errors raised while it draws, which would leave a partial composition
# without a message, and with R 4.6 an error raised mid-drawing leaves the
# device locked.
# Panels already collecting for diagnose_metro_dag() are left to it.
# `limited` describes an automatic export height limited to 220 mm (see
# save_metro_dag()), or is a function giving it once `draw` has returned;
# errors then say what height the figure needs.
# With `rethrow`, an error that stopped drawing (from an added layer, say) is
# raised as it was, as an ordinary print() or ggsave() would raise it.
# save_metro_dag() gives the `units` of its arguments, in which a figure's
# whole size need is stated, and a `hint` (from .metro_units_hint()) for the
# end of an error that a larger figure can clear (.metro_size_issue_types).
# A figure that is `nested`, drawn by grid as part of another grob (see
# grid.draw.metrodag_plot_grob()), never stops: an error raised here would
# leave the other grob half drawn, and patchwork would drop the error
# without a word. Its panels mark what they leave out, as on_error = "warn"
# does, and the error is raised as a warning that says so.
.metro_draw_collected <- function(plot, draw, limited = NULL, rethrow = FALSE, units = "mm", hint = "",
  nested = FALSE) {
  state <- new.env(parent = emptyenv())
  state$issues <- list(); state$strict <- character(); state$count <- 0L
  # Replays of the display list must not report to this state any more.
  on.exit(state$closed <- TRUE, add = TRUE)
  plot <- .metro_map_panels(plot, function(params, panel) {
    state$count <- state$count + 1L
    current <- params$config$diagnostic_state
    if (!is.null(current) && !isTRUE(current$closed)) return(params)
    if (!identical(params$config$on_error, "warn")) state$strict <- c(state$strict, panel)
    params$config$diagnostic_state <- state
    params$config$diagnostic_panel <- panel
    if (nested) params$config$nested <- TRUE
    params
  })
  result <- draw(plot)
  if (is.function(limited)) limited <- limited()
  if (length(state$fatal) && nested) {
    warning(structure(list(message = paste(.metro_nested_figure, "was not drawn:", state$fatal[1L]),
      call = NULL, issues = do.call(rbind, state$issues)),
      class = c("metrodag_render_warning", "warning", "condition")))
    return(invisible(result))
  }
  if (length(state$fatal)) {
    if (rethrow && !is.null(state$fatal_condition)) stop(state$fatal_condition)
    # Panels too narrow to draw are a size problem too.
    message <- state$fatal[1L]
    if (identical(message, .metro_narrow_comparison)) message <- paste0(message, hint)
    stop(structure(list(message = message, call = NULL,
      issues = do.call(rbind, state$issues)), class = c("metrodag_render_error", "error", "condition")))
  }
  .metro_report_issues(state, limited, units, hint, nested)
  invisible(result)
}

# The number of problems among the `issues` of a figure. A label near several
# stations, an arrow that touches several, arrows without room for their text,
# and a legend over several arrows have a row for each of them, but are one
# problem: the message says how many labels it affects, which stations the
# arrow touches, which arrows have no room, or what the legend covers.
.metro_count_problems <- function(issues) {
  once <- issues$type %in% c("label_association", "edge_touch", "edge_label_room", "legend_overlap")
  sum(!once) + nrow(unique(issues[once, c("panel", "message")]))
}

# The message of one condition for all `issues`: that of the first, after how
# many there are, of `what`, and in which of the figure's `count` panels. The
# shared legend of a comparison belongs to no panel (NA).
.metro_issue_summary <- function(issues, what, note = "", count = 1L) {
  problems <- .metro_count_problems(issues)
  if (problems == 1L && !nzchar(note)) return(issues$message[1L])
  panels <- unique(issues$panel[!is.na(issues$panel)])
  where <- if (count > 1L && length(panels)) sprintf(" in panel%s %s",
    if (length(panels) == 1L) "" else "s", paste(panels, collapse = ", ")) else " at this size"
  sprintf("%d %s%s%s%s. First: %s", problems, what, if (problems == 1L) "" else "s",
    where, note, issues$message[1L])
}

# Warn once about all `issues`.
.metro_warn_issues <- function(issues, count = 1L)
  warning(structure(list(message = .metro_issue_summary(issues, "drawing warning", count = count),
    call = NULL, issues = issues), class = c("metrodag_render_warning", "warning", "condition")))

# Report the problems that `state` collected while a figure was drawn: those
# that only make it harder to read as one warning, then the others as an
# error or, if no panel with on_error = "stop" (`state$strict`) has any, as
# another warning. `state$count` is the number of panels; for the other
# arguments see .metro_draw_collected().
.metro_report_issues <- function(state, limited = NULL, units = "mm", hint = "", nested = FALSE) {
  if (!length(state$issues)) return(invisible(NULL))
  issues <- .metro_worst_first(unique(do.call(rbind, state$issues)))
  warned <- issues[issues$severity != "error", , drop = FALSE]
  if (nrow(warned)) .metro_warn_issues(warned, state$count)
  errors <- issues[issues$severity == "error", , drop = FALSE]
  if (!nrow(errors)) return(invisible(NULL))
  strict <- any(errors$panel %in% state$strict) || (anyNA(errors$panel) && length(state$strict) > 0L)
  stops <- strict && !nested
  # Labels, legends and other text are drawn as they are, and so are an arrow
  # that touches a station and the text of an arrow; only other arrows, and
  # stations, are left out.
  drawn <- errors$type %in% .metro_drawn_issue_types
  text <- all(errors$type[drawn] == "text_bounds")
  message <- .metro_issue_summary(errors, "drawing problem", if (stops) "" else paste0("; the figure was drawn ",
    if (all(drawn)) { if (text) "with that text off the page" else "as it is" } else
    if (!any(drawn)) "without the affected elements" else
    if (text) "without the affected elements, and with the text off the page" else
    "without the affected arrows and stations, and otherwise as it is",
    if (!strict) " (on_error = \"warn\")"), state$count)
  if (strict && nested) message <- paste0(.metro_nested_figure, " is incomplete: ", message)
  # The note on a limited automatic height gives the whole figure's need.
  # The panels estimate the size that their arrows and stations need, which
  # need not clear problems of labels, legends and other text.
  note <- !is.null(limited) && .metro_height_helps(errors, state)
  if (!note && !is.null(state$min_size) && .metro_count_problems(errors) > 1L) message <- paste0(message,
    if (any(drawn & !errors$type %in% c("edge_touch", "edge_label_room")))
      " Altogether its arrows and stations need about " else " Altogether the figure needs about ",
    .metro_size_text(state$min_size, units), " at these sizes.")
  if (note) message <- paste(message, .metro_height_note(limited, state$min_size))
  if (any(errors$type %in% .metro_size_issue_types)) message <- paste0(message, hint)
  condition <- structure(list(message = message, call = NULL, issues = errors),
    class = c(if (stops) c("metrodag_render_error", "error") else
      c("metrodag_render_warning", "warning"), "condition"))
  if (stops) stop(condition) else warning(condition)
  invisible(NULL)
}

# How a warning names a figure that grid draws as part of another grob, and
# a plot that something other than metrodag draws (see .metro_grob_content()).
.metro_nested_figure <- "A figure placed with as_metro_grob()"
.metro_foreign_figure <- "A MetroDAG plot drawn in a composition or from ggplotGrob()"

# Whether a figure whose automatic height was limited to 220 mm would fit if
# it were taller: its panels estimated a taller figure, or every error is one
# that more room fixes. Collapsed routes, stations drawn at one point, render
# errors and coordinate limits that cut the graph are not fixed by any size.
# Nor is text off the page: a taller figure does not bring back text that
# runs off the left or right edge, and the height that the panels estimate
# is the one their arrows and stations need, not the one their text needs.
# No size gives a font a character, and a legend inside the panel may cover a
# larger drawing too. Labels at the wrong station and the text of arrows have
# more room in the taller figure that the arrows and stations need, so they do
# not count.
.metro_height_helps <- function(issues, state) {
  errors <- setdiff(issues$type[issues$severity == "error"], c("label_association", "edge_label_room"))
  if (any(c("text_bounds", "text_glyph", "legend_overlap") %in% errors)) return(FALSE)
  "height" %in% names(state$min_size) || (length(errors) > 0L && !isTRUE(state$coincident) &&
    all(errors %in% c("edge_short", "edge_station", "edge_touch", "edge_endpoint", "station_overlap")))
}

# The physical height (mm) a figure needs when its automatic height was
# limited to 220 mm: the height its panels ask for, if they do, otherwise the
# height it would have had. A tall, narrow figure would have had a height
# that fills the whole width, far more than its stations need.
# `min_size` is in the millimetres of save_metro_dag()'s arguments.
.metro_limited_height <- function(limited, min_size = NULL) {
  needed <- if ("height" %in% names(min_size)) min_size[["height"]] * limited$scale else limited$height
  ceiling(needed / 5) * 5
}

# What to do about it, with the `height` argument (and `width`, when the
# figure must also be wider) in the caller's units.
.metro_height_note <- function(limited, min_size = NULL) {
  needed <- .metro_limited_height(limited, min_size)
  argument <- function(mm) {
    value <- mm / limited$scale / limited$factor
    format(if (limited$factor == 1) ceiling(value) else ceiling(value * 10) / 10)
  }
  more <- if (isTRUE(limited$columns)) " or use more columns" else ""
  if (!"width" %in% names(min_size))
    return(sprintf("Automatic height was limited to 220 mm; this figure needs about %d mm. Pass `height = %s`%s.",
      as.integer(needed), argument(needed), more))
  width <- min_size[["width"]] * limited$scale
  sprintf("Automatic height was limited to 220 mm; this figure needs about %s. Pass `width = %s, height = %s`%s.",
    .metro_size_text(c(width = width, height = needed)), argument(width), argument(needed), more)
}

# Millimetres per unit of save_metro_dag()'s `units`.
.metro_unit_mm <- function(units) switch(units, mm = 1, cm = 10, `in` = 25.4)

# Lengths in millimetres in `units`, rounded up to a whole millimetre or a
# tenth of a centimetre or inch, so that a size stated in those units is
# never smaller than the one estimated.
.metro_in_units <- function(mm, units = "mm") {
  step <- if (units == "mm") 1 else 10
  ceiling(mm / .metro_unit_mm(units) * step - 1e-6) / step
}

# An export size (named `width` and/or `height`, in the millimetres of
# save_metro_dag()'s arguments) in the caller's `units`, with the millimetres
# alongside: "120 mm width", "4.8 in (120 mm) width", "120 x 90 mm (width x
# height)" or "4.8 x 3.6 in (width x height; 120 x 90 mm)". `words` names a
# single dimension, as "width" or "wide". Both are rounded up from the size
# itself: millimetres converted back from the rounded value could understate
# it, as 119 mm, from 4.7 in, would for 119.3 mm.
.metro_size_text <- function(size, units = "mm", words = c(width = "width", height = "height")) {
  value <- .metro_in_units(size, units)
  text <- function(x) vapply(x, format, character(1), scientific = FALSE)
  mm <- text(.metro_in_units(size, "mm"))
  if (length(size) == 2L) {
    both <- sprintf("%s x %s %s", text(value[["width"]]), text(value[["height"]]), units)
    return(if (units == "mm") paste(both, "(width x height)") else
      sprintf("%s (width x height; %s x %s mm)", both, mm[["width"]], mm[["height"]]))
  }
  paste0(text(value), " ", units, if (units != "mm") sprintf(" (%s mm)", mm), " ", words[[names(size)]])
}

# ggsave() measures in inches unless told otherwise, so `width = 7` given out
# of that habit asks save_metro_dag() for a figure 7 mm wide. Size errors for
# a figure that narrow say how its width was read.
.metro_units_hint <- function(width, units) {
  if (!identical(units, "mm") || width >= 25) return("")
  sprintf(paste0(" `width` is in millimetres: `width = %s` asks for a figure %s mm wide. ",
    "Pass `units = \"in\"` or `units = \"cm\"` for inches or centimetres."), format(width), format(width))
}

# What save_metro_dag() and diagnose_metro_dag() accept: a MetroDAG plot, a
# comparison, or a patchwork composition with at least one MetroDAG panel.
# Compositions have no automatic height.
.metro_export_kind <- function(plot, height) {
  if (inherits(plot, "metrodag_comparison")) return("comparison")
  if (inherits(plot, c("patchwork", "wrapped_patch"))) {
    if (!.metro_panel_count(plot))
      stop("This patchwork composition contains no MetroDAG plot; use ggplot2::ggsave().", call. = FALSE)
    if (is.null(height))
      stop("Supply `height` for a patchwork composition; automatic height applies to single MetroDAG plots and comparisons.", call. = FALSE)
    return("composition")
  }
  if (!inherits(plot, "ggplot") || is.null(attr(plot, "metrodag_extent")))
    stop("`plot` must be a MetroDAG plot, layout, comparison or a patchwork composition containing one.", call. = FALSE)
  "plot"
}

# Draw `plot` once, as save_metro_dag() would write it to `file` at this size
# and with the further arguments `...`, and collect what is wrong with it
# instead of raising it. The result is an environment with the `issues` found
# (a list of data frames), the `dimensions` of the figure, its `panels` and
# `routes`, the size it needs by the estimate of its panels (`min_size`),
# and whether it would be written (`ok`).
.metro_trial <- function(plot, file, width, height, units, dpi, ...) {
  state <- new.env(parent = emptyenv())
  state$issues <- list(); state$panels <- list(); state$routes <- list()
  state$dimensions <- c(width = NA_real_, height = NA_real_)
  diagnostic_plot <- .metro_diagnostic_plot(plot, state)
  add_condition <- function(e, severity) {
    issue <- .empty_metro_issues()
    issue[1L, ] <- list(NA_character_, paste0("render_", severity), severity,
      NA_character_, NA_character_, NA_character_, NA_character_,
      conditionMessage(e), "Check the plot scales, device options and dimensions.")
    state$issues[[length(state$issues) + 1L]] <- issue
  }
  tryCatch(withCallingHandlers(save_metro_dag(file, diagnostic_plot,
    width = width, height = height, units = units, dpi = dpi, ...),
    warning = function(w) { add_condition(w, "warning"); invokeRestart("muffleWarning") }),
    error = function(e) add_condition(e, "error"))
  state$ok <- !any(vapply(state$issues, function(i) any(i$severity == "error"), logical(1)))
  state
}

# The `issues` of a trial (.metro_trial()) as one table without repeats.
.metro_trial_issues <- function(state) {
  issues <- if (length(state$issues)) unique(do.call(rbind, state$issues)) else .empty_metro_issues()
  rownames(issues) <- NULL
  issues
}

# The size (mm) to try next for a figure that did not fit, from the `state` of
# its trial: the estimate of its panels, or, when only labels at the wrong
# station are left, about a tenth more, as nothing but a drawing shows how
# much room they need. NULL if neither is known.
.metro_next_size <- function(state) {
  if (!is.null(state$min_size)) return(state$min_size)
  issues <- do.call(rbind, state$issues)
  if (all(issues$type[issues$severity == "error"] == "label_association")) state$larger
}

# `size`, from .metro_next_size(), with the height of a figure whose automatic
# height was limited to 220 mm, when a taller figure would fit.
.metro_add_limited_height <- function(size, state) {
  if (is.null(state$limited) || !.metro_height_helps(do.call(rbind, state$issues), state)) return(size)
  .metro_larger_size(size, c(height =
    ceiling(.metro_limited_height(state$limited, size) / state$limited$scale / 5) * 5))
}

#' Diagnose a DAG at its intended publication size
#'
#' Renders a figure privately on the device that [save_metro_dag()] would use,
#' at its intended size, and collects station, edge and label conflicts,
#' text on arrows that has no clear place, geometry outside the visible figure
#' or clipped panel, legends that cover the drawing, and text that runs off
#' the page or that the device cannot draw. No file is saved or replaced. This
#' is a rendering check, not a causal identification check.
#'
#' @details
#' Label checks use the final trimmed attachments,
#' stroke widths and filled arrowheads, including after label nudges.
#' Collision checks distinguish circular and square station footprints,
#' including their visible outline widths and rounded square outline corners.
#' Labels nearer another station than their own, nearer another station
#' than that station's own label, or more than 7 mm from their station and
#' cut off from it by another arrow are reported as `label_association`,
#' since readers may attach them to the wrong variable; overlapping rank
#' headers as `rank_header_overlap`; and arrowheads that still overlap at a
#' crowded station as `arrowhead_overlap`.
#' Redundant zero-length steps do not alter attachments. An entirely collapsed
#' route produces an `edge_zero_length` error with its source and destination.
#' Reports identify the affected nodes and edges, with panel numbers for
#' comparisons. Font metrics depend on the device; use the intended output
#' format.
#' Internal layout conversion preserves ggplot2's last plot, including when
#' rendering reports errors. A plot explicitly created in the `plot` argument
#' registers normally and remains the last plot for a later `ggsave()`.
#'
#' @section Issue types:
#' Each row of `issues` has one of these `type` values, given here with its
#' severity, or with the more serious one where a type can have both. Errors
#' stop [save_metro_dag()] and set `ok` to FALSE; warnings
#' do neither. Sizes refer to the export width and height. The `suggestion`
#' column names the dimension that limits the figure when it is known, except
#' for `text_bounds`, where it names the width for text off the left or right
#' edge and the height for text off the top or bottom. In a comparison whose
#' panels would be at least 10% wider in fewer columns, at the same export
#' width, the message and `suggestion` of the `label_` types and of
#' `edge_label_room` also give that number of columns as `ncol`. Where the
#' width limits a left-to-right or right-to-left drawing and the figure can be
#' taller, they also suggest a `row_spacing` for [plot_metro_dag()], as those
#' of `edge_station` and `edge_touch` do if it clears the stations named.
#' [fit_metro_dag()] tries these and other settings in turn until a figure
#' fits its width.
#'
#' * `station_overlap` (error): two stations, `node` and `other_node`,
#'   overlap. Increase the export size or reduce `node_size`.
#' * `station_bounds` (error): the station `node` extends beyond the visible
#'   figure. Expand coordinate or scale limits, increase the export size, or
#'   reduce `node_size`.
#' * `edge_zero_length` (error): every step of the route `from` -> `to` has
#'   zero length. Recompute the layout or give the route a nonzero length; a
#'   larger figure does not help.
#' * `edge_short` (error): the arrow `from` -> `to` is too short to draw with
#'   station and arrowhead clearance. Increase the export size or reduce
#'   `node_size`.
#' * `edge_station` (error): the arrow `from` -> `to` passes through an
#'   unrelated station, `node`. Increase the export size, spread the rows
#'   with `row_spacing`, or reduce `node_size`.
#' * `edge_touch` (error): the arrow `from` -> `to` passes within 0.4 mm of an
#'   unrelated station, `node`, so that it seems to start or end there: arrows
#'   are drawn almost as close to their own stations. Nothing is left out of
#'   the drawing, and `on_error = "warn"`, printing and drawing in any other
#'   way treat it as they do `text_bounds`. Increase the export size, spread
#'   the rows with `row_spacing`, or reduce `node_size`.
#' * `edge_endpoint` (error): after fanning, the arrow `from` -> `to` enters
#'   its own source or destination station, `node`. Increase the export size
#'   or reduce `node_size`.
#' * `edge_label_room` (error): the arrow `from` -> `to` has no place where
#'   its text (`edge_labels`) is clear of other arrows, stations, labels and
#'   the text of other arrows, and leaves enough of its own line in view. The
#'   text is drawn where it has the most room, so `on_error = "warn"`,
#'   printing and drawing in any other way treat it as they do `text_bounds`.
#'   Increase the export size, spread the rows with `row_spacing`, or shorten
#'   the text.
#' * `edge_bounds` (error): the arrow `from` -> `to` extends beyond the
#'   visible figure. Expand coordinate or scale limits, or increase the export
#'   size.
#' * `comparison_narrow` (error): comparison panels would be 10 mm wide or
#'   less, so none is drawn. Increase the width or reduce `ncol` in
#'   [compare_metro_dags()].
#' * `render_error` (error): drawing stopped with an error, for example from
#'   an added layer or scale; `message` gives it. Check the plot, its layers
#'   and scales, the device options and the figure size.
#' * `text_bounds` (error): a title, subtitle, caption, legend, key of
#'   `codes`, rank header, axis title, axis label or tag, or the label of
#'   `node`, runs off the page, as the device draws it, by
#'   more than 0.25 mm; `message` names the text, the edge it crosses and by
#'   how much. The page is the whole device: a plot in a patchwork
#'   composition, added directly or placed with [as_metro_grob()], is
#'   measured against the page, not its cell. Nothing is left out of the
#'   drawing, so with
#'   `on_error = "warn"` [save_metro_dag()] writes the figure as drawn,
#'   without marking it. A plot that is printed, or drawn in any other way
#'   than by an export, reports this as a warning. What helps depends on
#'   the text, as `suggestion` says: a wider figure for text that runs off
#'   the left or right edge, a taller one for text that runs off the top or
#'   bottom, shorter text, the legend below the drawing with
#'   `metro_style(legend_position = "bottom")`, or a label moved inwards
#'   with `label_nudge`. In a patchwork composition,
#'   [save_metro_dag()] and `diagnose_metro_dag()` check the titles, legends
#'   and axes of every plot, and the composition's own titles and collected
#'   legend, as do `grid::grid.draw()` and `ggplot2::ggsave()` of a
#'   composition whose last plot is a MetroDAG plot; `panel` is missing for
#'   text of no MetroDAG panel, such as the title of
#'   `patchwork::plot_annotation()` or the shared legend or key of a
#'   comparison.
#'   Printing or knitting a composition, which patchwork's `print()` method
#'   draws, checks only the labels of its MetroDAG plots, each panel warning
#'   on its own, as do `grid.draw()` and `ggsave()` of a composition whose
#'   last plot is another plot. A plot placed with [as_metro_grob()] is the
#'   exception: it checks all its own text, as it does when printed alone.
#' * `label_association` (error): the label of `node` is nearer the station
#'   `other_node` than its own, so readers may take it for that station's.
#'   Nothing is left out of the drawing, and `on_error = "warn"`, printing
#'   and drawing in any other way treat it as they do `text_bounds`. It is
#'   always a warning for a label that can still be read right: one nearer
#'   `other_node` than that station's own label, or one more than 7 mm from
#'   its station and cut off from it by the arrow `from` -> `to`, which
#'   neither starts nor ends at `node` (`other_node` is then missing). A
#'   label just beyond a route one lane from its station, such as a
#'   mediator's bypass, still reads as its own and is not reported. Increase
#'   the export size, spread the rows with `row_spacing`, shorten labels,
#'   draw `codes` in their place, or move it with `label_nudge`.
#' * `legend_overlap` (error): a legend covers a station or label, `node`, or
#'   the arrow `from` -> `to`; `message` names what it covers. One drawn
#'   inside the panel with `ggplot2::theme(legend.position = "inside")` can,
#'   and so can one that is wider than its cell of a composition. A label
#'   moved with `label_nudge` can run over a legend beside the panel. The
#'   legend's text, its keys and its backgrounds that have a fill count, not
#'   the gaps between them, which an arrow can cross in full view. It is
#'   treated as `text_bounds` is: nothing is left out of the drawing, and a
#'   plot that is not exported reports it as a warning. Move a legend inside
#'   the panel to free room, or draw it below the panel with
#'   `ggplot2::theme(legend.position = "bottom")`; give one beside the panel
#'   more room, or move the label. In a patchwork composition that patchwork's
#'   `print()` method draws, and in a figure drawn from
#'   `ggplot2::ggplotGrob()`, it is checked only for a plot placed with
#'   [as_metro_grob()].
#' * `text_glyph` (error): a label, title, legend entry or rank header has
#'   characters outside Latin-1, such as subscript digits or Chinese, Hebrew
#'   or Arabic script, that the device loses or may draw wrongly; `message`
#'   names them and says what the device does with them. It is an error only
#'   where a character is certain to be lost: one that the font lacks, where
#'   the font can be checked, or one that a base device says it cannot
#'   convert. For a character that the device may draw wrongly, for text drawn
#'   reversed or with its letters not joined, and in a plot that is not
#'   exported, it is a warning. The base `pdf()` and `postscript()` devices
#'   convert text to a single-byte encoding and draw other characters as dots
#'   or similar characters: on Windows, "X"
#'   followed by a subscript one becomes "X1", and R does not warn. Save with
#'   [save_metro_dag()], which uses Cairo, with the limits below in R for
#'   Windows and macOS, or as SVG with svglite or as PNG with ragg; in R
#'   Markdown, use a device such as `"ragg_png"`, or `"svglite"` for HTML
#'   output. The Cairo devices `cairo_pdf()`, `cairo_ps()` and `svg()`
#'   draw text without Pango in R for Windows and macOS, and so draw a
#'   character that the font lacks as an empty box: choose a `family` whose
#'   font has it. Whatever the font, they draw right-to-left text, such as
#'   Hebrew or Arabic, reversed, and do not join or reorder letters as
#'   scripts such as Devanagari need: save such figures as SVG with svglite
#'   or as PNG with ragg. On Windows, with the optional systemfonts package,
#'   the font of each text is checked, and of the characters that need no
#'   shaping (Latin, Greek and Cyrillic letters, symbols such as subscripts
#'   and arrows, and Chinese, Japanese and Korean characters) only those that
#'   it lacks are named. A font is checked only if it is a static font
#'   installed in Windows and the widths of letters on the device are its
#'   own, as Windows draws some families that systemfonts finds in another
#'   font: variable fonts such as `"Segoe UI Variable"`, fonts that
#'   systemfonts adds itself, such as those in a project's fonts folder, and
#'   families such as `"Cooper Black"`, which Windows knows as a weight of
#'   `"Cooper"`. Elsewhere, without systemfonts, and for such families,
#'   `"mono"` or a family that systemfonts cannot find, the fonts are not
#'   checked: every such character is named, and the warning remains after a
#'   suitable family is chosen. A knitr chunk is checked for the devices that
#'   its `dev` option names. Dashes, curly quotes and the euro sign, which
#'   common text fonts have, are not reported. In a composition made with
#'   patchwork, `gridExtra::grid.arrange()` or `cowplot::plot_grid()`, and in
#'   a plot drawn from `ggplot2::ggplotGrob()`, only labels and rank headers
#'   are checked, and the font of rank headers is not, as metrodag does not
#'   know the theme that draws them: their characters are named whatever the
#'   font. A plot placed with [as_metro_grob()], as in
#'   `patchwork::wrap_elements(full = as_metro_grob(p))`, has its titles and
#'   legend entries checked too, and its rank headers in their own font.
#' * `arrowhead_overlap` (warning): the arrowheads of `from` -> `node` and
#'   `other_node` -> `node` overlap, outlines included. Arrivals are spread
#'   up to one arrowhead width apart around a station as far as their routes
#'   reach without an S-shaped bend; this reports a station with more
#'   arrivals from one side than its rim can part, or with wide routes.
#'   Enlarge the station with `node_size` or
#'   `metro_style(station_scaling = "degree")`. Several arrivals sharing one
#'   direction may need a much larger station: a six-parent star clears only
#'   from `node_size = 8`. Another export size can clear the warning or
#'   cause it, and thinner routes or shorter arrowheads help only
#'   occasionally.
#' * `label_overlap` (warning): the labels of `node` and `other_node`
#'   overlap. Increase the export size, shorten labels, or move one with
#'   `label_nudge`.
#' * `label_route` (warning): the label of `node` crosses the arrow `from` ->
#'   `to`. Increase the export size, spread the rows with `row_spacing`,
#'   shorten labels, draw `codes` in their place, or move it with
#'   `label_nudge`.
#' * `label_station` (warning): the label of `node` overlaps the station
#'   `other_node`, which may be its own. Increase the export size, shorten
#'   labels, or move it with `label_nudge`.
#' * `label_bounds` (warning): the label of `node` extends beyond the figure
#'   margin but stays on the page; a label that runs off the page is
#'   `text_bounds`. Increase the export size, shorten labels, or move it
#'   with `label_nudge`.
#' * `rank_header_overlap` (warning): neighbouring rank headers overlap.
#'   Shorten `rank_labels`, break them over lines with `"\n"`, or increase
#'   the width.
#' * `codes_dropped` (warning): the plot has `codes`, but patchwork or
#'   `ggplot2::ggplotGrob()` draws it, without the key that explains them, so
#'   its stations have their labels instead. Place the plot with
#'   `patchwork::wrap_elements(full = as_metro_grob(p))`.
#' * `render_warning` (warning): the device or ggplot2 warned while drawing;
#'   `message` gives the warning. Check the plot scales, device options and
#'   dimensions.
#'
#' @inheritParams save_metro_dag
#' @param height Optional height. Automatic height is constrained to 45--220
#'   mm, as in [save_metro_dag()]. When automatic height was limited to 220 mm
#'   and a taller figure would fit, `min_size` includes the height it needs.
#' @param device Output format: "pdf", "svg", "eps", "png", or "tiff".
#' @param ... Extra device arguments, as for [save_metro_dag()].
#' @return A metrodag_diagnostics list. The ok field is FALSE if any error was
#'   found; warnings do not set it to FALSE. The issues data frame contains
#'   panel, type, severity, node, other_node, from, to, message and suggestion;
#'   the section "Issue types" lists every type. dimensions records the actual
#'   device width and height in millimetres.
#'   panels records physical panel dimensions. routes holds the drawn arrow
#'   shafts as points in millimetres (panel, from, to, point, x, y), after
#'   attachment fanning and up to each arrow's tip. device is the output
#'   format the figure was rendered in, as given by `device`. For a single
#'   plot or comparison that does not fit, min_size gives an export width
#'   and/or height in millimetres (named `width`, `height`) at which it does,
#'   whatever the `units` of the call, keeping node_size and line widths and
#'   allowing for automatic height up to 220 mm: pass it to [save_metro_dag()]
#'   with its default `units = "mm"`. print() states it in the call's units,
#'   rounded up to a tenth of a centimetre or inch, with the millimetres
#'   alongside. When automatic height was limited to 220 mm and a taller
#'   figure would fit, min_size includes the height it needs. The estimate is
#'   checked by rendering at that size and grown until the figure fits, by
#'   about a tenth at a time where only labels at the wrong station are left;
#'   it is
#'   NULL when no size up to that search fits or no estimate is available, as
#'   for patchwork compositions. An empty issues table means
#'   no conflicts were detected; it does not prove an optimal layout.
#' @family functions to inspect and export figures
#' @examples
#' p <- metro_dag(metrodag_examples("chain"))
#' report <- diagnose_metro_dag(p, width = 85)
#' report$issues
#' @export
diagnose_metro_dag <- function(plot, width = 180, height = NULL, units = "mm",
  device = "pdf", dpi = 600, ...) {
  units <- .assert_scalar_choice(units, c("mm", "cm", "in"), "units")
  device <- .assert_scalar_choice(device, c("pdf", "svg", "eps", "png", "tiff"), "device")
  width <- .metro_width(width, units)
  .assert_number(dpi, "dpi", strict = TRUE)
  if (!is.null(height)) .assert_number(height, "height", strict = TRUE)
  if (any(names(list(...)) %in% c("path", "filename")))
    stop("Diagnostics do not accept an output path or filename.", call. = FALSE)
  .metro_check_device_dots(list(...), "diagnose_metro_dag()")
  # Evaluate the caller's expression before the snapshot, as for exports.
  # Only our internal conversion and rendering should restore the last plot.
  is_layout <- inherits(plot, "metrodag_layout")
  last <- ggplot2::last_plot()
  on.exit(ggplot2::set_last_plot(last), add = TRUE)
  if (is_layout) plot <- plot_metro_dag(plot)
  .metro_export_kind(plot, height)
  file <- tempfile(fileext = paste0(".", device))
  on.exit(unlink(file), add = TRUE)
  run <- function(width, height, units) .metro_trial(plot, file, width, height, units, dpi, ...)
  state <- run(width, height, units)
  # A figure much too small hides problems that appear only as it grows, so
  # check the estimate at its own size and grow it until the figure fits.
  min_size <- if (!state$ok) .metro_add_limited_height(.metro_next_size(state), state)
  # Estimates are in millimetres, whatever the caller's units, and are
  # checked and grown in millimetres.
  factor <- .metro_unit_mm(units)
  for (attempt in seq_len(4L)) {
    if (is.null(min_size)) break
    trial <- run(if ("width" %in% names(min_size)) min_size[["width"]] else width * factor,
      if ("height" %in% names(min_size)) min_size[["height"]] else if (is.null(height)) NULL else height * factor,
      "mm")
    if (trial$ok) break
    larger <- .metro_next_size(trial)
    if (is.null(larger)) { min_size <- NULL; break }
    grown <- min_size
    for (key in names(larger)) grown[[key]] <- max(c(grown[key], larger[[key]]), na.rm = TRUE)
    if (identical(grown, min_size)) { min_size <- NULL; break }
    min_size <- grown[intersect(c("width", "height"), names(grown))]
    if (attempt == 4L) min_size <- NULL
  }
  issues <- .metro_trial_issues(state)
  panels <- if (length(state$panels)) unique(do.call(rbind, state$panels)) else
    data.frame(panel = character(), width = numeric(), height = numeric())
  routes <- if (length(state$routes)) do.call(rbind, unname(state$routes)) else
    data.frame(panel = character(), from = character(), to = character(),
      point = integer(), x = numeric(), y = numeric())
  rownames(routes) <- NULL
  ok <- !any(issues$severity == "error")
  # min_size stays in millimetres. The diagnostics keep the units of the
  # call, in which print() states it, as the issue messages do.
  structure(list(ok = ok, issues = issues,
    dimensions = state$dimensions, panels = panels, routes = routes, device = device,
    min_size = if (ok) NULL else min_size),
    class = "metrodag_diagnostics", units = units)
}

#' @export
print.metrodag_diagnostics <- function(x, ...) {
  cat(sprintf("<metrodag_diagnostics> %s; %.1f x %.1f mm (%s)\n",
    if (!x$ok) "errors" else if (nrow(x$issues)) "warnings" else "clear",
    x$dimensions["width"], x$dimensions["height"], x$device))
  # min_size is in millimetres, stated in the units of the call that made it.
  units <- attr(x, "units")
  if (is.null(units)) units <- "mm"
  if (length(x$min_size)) cat("Needs about ", .metro_size_text(x$min_size, units),
    " at these node and line sizes.\n", sep = "")
  if (nrow(x$issues)) print(x$issues[, c("panel", "type", "severity", "node", "other_node", "from", "to")],
    row.names = FALSE)
  invisible(x)
}
