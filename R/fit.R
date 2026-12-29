# Fitting a figure to a width (fit_metro_dag()): the drawing settings of a
# finished plot are changed one after another, and each version is drawn once
# as save_metro_dag() would write it (.metro_trial()). The functions below
# change a setting in the plot itself, with everything that was added to it
# since plot_metro_dag() made it; the result draws what plot_metro_dag() with
# that setting and the same additions would draw.

# The parameters of the layer that draws `plot`.
.metro_layer_params <- function(plot)
  Find(function(layer) inherits(layer$geom, "GeomMetroDag"), plot$layers)$geom_params

# Whether the rows of `plot` can be drawn `row_spacing` times as far apart:
# not where coordinates added to it have replaced those of plot_metro_dag(),
# as they would also replace the spacing given in a new call.
.metro_own_coordinates <- function(plot) {
  own <- ggplot2::coord_equal(ratio = .metro_layer_params(plot)$config$row_spacing, clip = "off")
  identical(class(plot$coordinates), class(own)) && all(vapply(c("ratio", "limits", "expand", "clip", "reverse"),
    function(field) identical(plot$coordinates[[field]], own[[field]]), logical(1)))
}

.metro_set_row_spacing <- function(plot, row_spacing) {
  params <- .metro_layer_params(plot)
  limits <- .metro_drawing_limits(params$nodes, params$edges)
  room <- function(spacing) .metro_drawing_room(limits, attr(plot, "metrodag_layout")$direction, spacing)
  before <- room(params$config$row_spacing)
  after <- room(row_spacing)
  plot <- .metro_with_config(plot, list(row_spacing = row_spacing))
  plot$coordinates <- ggplot2::coord_equal(ratio = row_spacing, clip = "off")
  # A scale added to the plot keeps the padding that it sets.
  index <- which(vapply(plot$scales$scales, function(s) "y" %in% s$aesthetics, logical(1)))
  if (length(index) && identical(plot$scales$scales[[index[1L]]]$expand, before$expand[[2L]])) {
    plot$scales <- plot$scales$clone()
    plot$scales$scales[[index[1L]]]$expand <- after$expand[[2L]]
  }
  attr(plot, "metrodag_extent") <- after$extent
  plot
}

.metro_set_label_size <- function(plot, label_size) {
  config <- .metro_layer_params(plot)$config
  plot <- .metro_with_config(plot, list(label_size = label_size))
  side <- config$rank_header$side
  # Rank headers have the size of the labels, in points, unless the theme has
  # since given them another.
  points <- function(size) size * 72.27 / 25.4
  if (!is.null(side)) for (flipped in c(FALSE, TRUE)) {
    name <- .metro_header_element(side, flipped)[1L]
    if (!isTRUE(all.equal(plot$theme[[name]]$size, points(config$label_size)))) next
    plot <- plot + do.call(ggplot2::theme, stats::setNames(list(
      ggplot2::element_text(size = points(label_size))), name))
  }
  plot
}

# The codes that `codes` gives the stations of `plot`, with the labels that
# its key would list (.metro_codes()). The panels of a comparison of several
# DAGs have the same codes, for the stations of all of them.
.metro_plot_codes <- function(plot, codes) {
  layout <- attr(plot, "metrodag_shared")
  if (is.null(layout)) layout <- attr(plot, "metrodag_layout")
  .metro_codes(codes, layout, TRUE, .display_labels(layout$graph, TRUE, NULL))
}

.metro_set_codes <- function(plot, codes) {
  coded <- .metro_plot_codes(plot, codes)
  # The adjustment subtitle gives the codes as well, unless it was replaced.
  subtitle <- function(coded) .metro_analysis_subtitle(attr(plot, "metrodag_layout"), coded)
  before <- subtitle(attr(plot, "metrodag_codes"))
  after <- subtitle(coded)
  if (!identical(before, after) && identical(plot$labels$subtitle, before))
    plot <- plot + ggplot2::labs(subtitle = after)
  # The key has the text of the legend's entries, of 8 pt. A plot without a
  # legend still has the size of ggplot2::theme_void(), unless a theme added
  # to it sets one.
  if (identical(plot$theme$legend.text$size, ggplot2::theme_void()$legend.text$size))
    plot <- plot + ggplot2::theme(legend.text = ggplot2::element_text(size = 8))
  plot <- .metro_map_panels(plot, function(params, panel) {
    params$nodes$code <- coded$code[match(params$nodes$node, coded$node)]
    params
  })
  attr(plot, "metrodag_codes") <- .metro_own_codes(plot, coded)
  plot
}

# `plot`, a plot or a comparison, with the settings in the list `settings`
# (some of `ncol`, `row_spacing`, `label_size` and `codes`) in place of its
# own. All panels of a comparison have the same settings, and its shared
# legend is drawn with them.
.metro_change_settings <- function(plot, settings) {
  change <- function(p) {
    if (!is.null(settings$row_spacing)) p <- .metro_set_row_spacing(p, settings$row_spacing)
    if (!is.null(settings$label_size)) p <- .metro_set_label_size(p, settings$label_size)
    if (!is.null(settings$codes)) p <- .metro_set_codes(p, settings$codes)
    p
  }
  if (!inherits(plot, "metrodag_comparison")) return(change(plot))
  plot$plots[] <- lapply(plot$plots, change)
  if (!is.null(plot$legend_plot)) plot$legend_plot <- change(plot$legend_plot)
  if (!is.null(settings$ncol)) plot$ncol <- settings$ncol
  plot
}

# The settings `settings` as arguments to copy into a call.
.metro_settings_text <- function(settings) {
  value <- function(x) {
    if (is.numeric(x)) return(format(x, decimal.mark = "."))
    text <- paste(deparse(x), collapse = " ")
    if (nchar(text) > 60L) "..." else text
  }
  paste(names(settings), "=", vapply(settings, value, character(1)), collapse = ", ")
}

# Of the `issues` of a trial (.metro_trial_issues()), those that a fit is to
# clear: what stops an export, labels and rank headers that meet something,
# and arrowheads that overlap. Warnings about fonts and devices are left out,
# as no setting here changes them.
.metro_fit_problems <- function(issues) issues[issues$severity == "error" |
  grepl("^label_|^rank_header_overlap$|^arrowhead_overlap$", issues$type), , drop = FALSE]

# The errors of arrows and stations that need more room.
.metro_arrow_issue_types <- c("station_overlap", "station_bounds", "edge_short", "edge_station", "edge_touch",
  "edge_endpoint", "edge_bounds")

# Draw a figure with one version of its settings after another until a
# drawing has no problem. `values` holds the values of `ncol`, `row_spacing`
# and `label_size`: first the figure's own, then those to try, each with more
# room for the labels than the last. Its `codes` says whether to try codes.
# `draw` draws the figure once with a list of settings and returns how many
# problems it found: `errors`, among them those of arrows and stations
# (`arrows`), labels that meet something (`labels`), and arrowheads that
# overlap (`heads`). It also says whether the figure is as tall as an automatic
# height may be (`full`). The result has the drawings in order (`tried`), each
# with its `settings`, and the number of the one to use (`chosen`).
#
# The order is that of what a setting costs the reader. Fewer columns and
# wider rows only make the figure taller. Smaller labels are harder to read,
# and codes have to be looked up in the key. Neither of these two moves an
# arrow, so they are tried only while an error or a label problem is left.
.metro_search_settings <- function(values, draw) {
  tried <- list()
  attempt <- function(settings) {
    tried[[length(tried) + 1L]] <<- c(list(settings = settings), draw(settings))
    length(tried)
  }
  count <- function(i, what) vapply(tried[i], function(drawing) as.numeric(drawing[[what]]), numeric(1))
  readable <- function(i) count(i, "errors") + count(i, "labels") == 0
  clean <- function(i) readable(i) && count(i, "heads") == 0
  # The drawing of `i` with the fewest errors, then label problems, then
  # overlapping arrowheads, and the first or the last of equals.
  best <- function(i, last = FALSE) {
    if (last) i <- rev(i)
    i[order(count(i, "errors"), count(i, "labels"), count(i, "heads"))[1L]]
  }
  # The settings of drawing `i` with others in place of some of them.
  with <- function(i, ...) utils::modifyList(tried[[i]]$settings, list(...))
  search <- function() {
    at <- attempt(list(ncol = values$ncol[1L], row_spacing = values$row_spacing[1L],
      label_size = values$label_size[1L], codes = FALSE))
    if (clean(at)) return(at)
    columns <- at
    for (ncol in values$ncol[-1L]) {
      columns <- c(columns, attempt(with(at, ncol = ncol)))
      if (clean(max(columns))) return(max(columns))
    }
    # On a page that is full, wider rows only make the drawing smaller. They
    # are then tried in more columns, which take less height.
    rows <- integer()
    while (length(columns)) {
      at <- latest <- best(columns, last = TRUE)
      rows <- c(rows, at)
      for (spacing in values$row_spacing[-1L]) {
        if (tried[[latest]]$full) break
        latest <- attempt(with(at, row_spacing = spacing))
        if (clean(latest)) return(latest)
        rows <- c(rows, latest)
      }
      columns <- if (tried[[latest]]$full) columns[columns < at]
    }
    # Of equally good spacings the widest leaves the smaller labels the most
    # room. If they fit there, the rows go back to as close as they allow.
    at <- best(rows, last = TRUE)
    if (readable(at)) return(best(seq_along(tried)))
    for (size in values$label_size[-1L]) {
      small <- attempt(with(at, label_size = size))
      if (!readable(small)) next
      for (spacing in values$row_spacing[values$row_spacing < tried[[at]]$settings$row_spacing]) {
        closer <- attempt(with(small, row_spacing = spacing))
        if (readable(closer) && count(closer, "heads") <= count(small, "heads")) return(closer)
      }
      return(small)
    }
    # Codes leave the arrows and stations as they are, so they start from the
    # closest rows at which these have the fewest problems. If they do not fit
    # in any rows, one drawing with codes shows what is left.
    if (values$codes) {
      arrows <- count(rows, "arrows")
      first <- order(arrows, count(rows, "heads"))[1L]
      for (i in if (arrows[first] > 0) rows[first] else rows[seq_along(rows) >= first & arrows == 0]) {
        coded <- attempt(with(i, codes = TRUE))
        if (readable(coded)) return(coded)
      }
    }
    best(seq_along(tried))
  }
  chosen <- search()
  list(tried = tried, chosen = chosen)
}

# Find the smallest size at which a figure fits that does not fit at `size`.
# A size gives, in the units of the call, a `width` and, unless the height
# follows from the width, a `height`. `drawing` is the figure at `size`, and
# `draw` draws it at another size. Both say whether the figure `fits`, which
# `height` it has, and which size it `needs` (a `width`, a `height` or both),
# or NULL if a larger one would not help. What it needs is an estimate and
# often too much, so the search goes up from one estimate to the next until a
# size fits, and then halves the way back to the last that did not, in whole
# multiples of `step`. It ends after `most` drawings. The result is the
# smallest that fits or, if none does, the last one, with its `size`; it is
# NULL if there was nothing to try.
.metro_search_size <- function(size, drawing, draw, step, most = 6L) {
  tried <- 0L
  attempt <- function(size) {
    tried <<- tried + 1L
    c(list(size = size), draw(size))
  }
  multiple <- function(x, whole) round(whole(round(x / step, 6)) * step, 6)
  # The width and height of a drawing, whether given or automatic.
  extent <- function(drawing) {
    result <- c(width = NA, height = drawing$height)
    replace(result, names(drawing$size), drawing$size)
  }
  low <- c(list(size = size), drawing)
  repeat {
    needs <- low$needs
    if (is.null(needs) || tried == most) return(if (tried) low)
    size <- low$size
    size[names(needs)] <- multiple(pmax(needs, extent(low)[names(needs)] + step), ceiling)
    high <- attempt(size)
    if (high$fits) break
    low <- high
  }
  repeat {
    size <- high$size
    from <- extent(low)[names(size)]
    grown <- names(size)[size > from]
    way <- size[grown] - multiple(from[grown], floor)
    steps <- round(max(way) / step)
    if (steps < 2 || tried == most) return(high)
    size[grown] <- multiple(size[grown] - way * (steps %/% 2) / steps, ceiling)
    middle <- attempt(size)
    if (middle$fits) high <- middle else low <- middle
  }
}

# A size at which one version of a figure fits, where none does at `size`.
# `states` are the trials of the versions there (.metro_trial()), `closest` is
# the number of the one with the fewest problems, and `trial` draws the
# version of a number at another size. Sizes are in `units`, as arguments of
# save_metro_dag(), which draws them `scale` times as large. The result is
# that of .metro_search_size() with the number of the `version`, the physical
# `dimensions` in mm and the `message` of the first error.
.metro_fitting_size <- function(size, states, closest, trial, units, scale = 1, most = 6L) {
  mm <- .metro_unit_mm(units)
  judge <- function(state, size) {
    issues <- .metro_worst_first(.metro_trial_issues(state))
    errors <- issues[issues$severity == "error", , drop = FALSE]
    needs <- NULL
    # Stations drawn at one point overlap at any size.
    if (nrow(errors) && !isTRUE(state$coincident) && all(errors$type %in% .metro_size_issue_types)) {
      needs <- .metro_add_limited_height(.metro_next_size(state), state)
      # An automatic height grows with the width unless it was limited.
      if (is.null(state$limited) && !"height" %in% names(size) && "width" %in% names(needs)) needs <- needs["width"]
      # Not every problem tells how much room it lacks.
      needs <- if (is.null(needs)) 1.25 * size else needs / mm
    }
    list(fits = !nrow(errors), needs = needs, height = state$dimensions[["height"]] / mm / scale,
      dimensions = state$dimensions, message = errors$message[1L],
      # The height that it would take without the limit of 220 mm, and whether
      # it needs one of its own in place of the automatic one.
      natural = if (is.null(state$limited)) state$dimensions[["height"]] else state$limited$height,
      tall = "height" %in% setdiff(names(needs), names(size)))
  }
  drawings <- lapply(states, judge, size)
  drawn <- 0L
  enlarge <- function(version, tall) {
    # Without `tall`, the search ends where the version needs its own height.
    end <- function(drawing) if (drawing$tall && !tall) utils::modifyList(drawing, list(needs = NULL)) else drawing
    found <- .metro_search_size(size, end(drawings[[version]]), function(size) {
      drawn <<- drawn + 1L
      end(judge(trial(version, size), size))
    }, step = switch(units, mm = 5, cm = 0.5, `in` = 0.2), most = most - drawn)
    if (!is.null(found)) c(list(version = version), found)
  }
  # A wider page does not help a version whose automatic height is limited to
  # 220 mm, there or here. The closest version then gives way to the tallest of
  # those that would not reach the limit at that width, as a version less tall
  # needs more width. Only if none is left is the closest drawn in a height of
  # its own.
  result <- NULL
  natural <- vapply(drawings, `[[`, numeric(1), "natural")
  usable <- vapply(drawings, function(drawing) !drawing$tall && !is.null(drawing$needs), logical(1))
  versions <- intersect(c(closest, order(natural, decreasing = TRUE)), which(usable))
  while (length(versions) && drawn < most) {
    result <- enlarge(versions[1L], tall = FALSE)
    if (!result$tall) return(result)
    versions <- versions[natural[versions] * result$natural / natural[versions[1L]] <= 220]
  }
  own <- enlarge(closest, tall = TRUE)
  if (is.null(own)) result else own
}

#' Fit a DAG to the width of a journal column
#'
#' Finds drawing settings with which a finished figure fits a given width, and
#' returns the figure with them. It changes one setting after another and
#' draws each version privately, as [save_metro_dag()] would export it, until
#' every arrow and station fits, no label meets anything else, the text on
#' every arrow (`edge_labels`) has a clear place, and no arrowheads overlap.
#' The layout stays as it is.
#'
#' @details
#' The versions come in the order of what they cost the reader:
#'
#' 1. The figure as it is.
#' 2. A comparison in fewer columns, down to one.
#' 3. Rows further apart (`row_spacing`), so that the figure is taller at the
#'    same width. A drawing that runs down or up keeps its rows, as wider rows
#'    leave its labels no more room across the page. So does a plot to which
#'    other coordinates were added. Where the automatic height has reached its
#'    limit of 220 mm, wider rows would only make the drawing smaller. A
#'    comparison then has them tried in more columns.
#' 4. Smaller labels (`label_size`), with the rows no further apart than these
#'    labels need.
#' 5. Codes at the stations, with a key below the drawing (`codes`). The codes
#'    have the size that the labels had.
#'
#' Rows are never drawn closer together, nor labels larger, than in `plot`,
#' and codes that `plot` has are kept. Titles, themes and highlighted paths
#' stay as they are. The size of stations and arrows, the text of the labels,
#' `label_nudge` and the direction of the drawing are yours to change.
#'
#' If no version is free of problems, the one with the fewest is returned with
#' a warning. If in none of them every arrow and station fits, as in a dense
#' DAG in a narrow column, the function stops with an error. Both name the
#' closest version and what is wrong with it. A plot made with
#' `on_error = "warn"` is returned with a warning in either case.
#'
#' The error also names a width at which the closest version does fit. The
#' function has drawn it there, while the size in an error of
#' [save_metro_dag()] is an estimate. It tries whole multiples of 5 mm, 0.5 cm
#' or 0.2 in, and names the narrowest that it finds. Call it again with that
#' width: a version with less changed may fit there too. If the closest version
#' has reached the limit of the height, a wider page does not help it, and
#' another is named, such as a comparison in more columns. A height is named as
#' well if one was given, or if every version has reached the limit. No size is
#' named where a larger figure does not help.
#'
#' Whether a label fits depends on the fonts of the drawing device, so give the
#' `device` in which the figure will be saved. For a figure that must look the
#' same when it is drawn again on another computer, copy the settings from the
#' message into the call that draws the plot.
#'
#' Each version is drawn once: at most seven for a single plot with the default
#' settings. That takes a few seconds for most graphs, and up to about half a
#' minute for a dense graph of 20 variables. To find a width for a figure that
#' does not fit, the function draws it up to six more times.
#'
#' @param plot A MetroDAG plot, `metrodag_layout` or result of
#'   [compare_metro_dags()]. Fit the plots of a patchwork composition one by
#'   one, before composing them.
#' @param width Figure width, in `units`, or one of the presets `"single"` (85
#'   mm), `"1.5"` (120 mm) and `"double"` (180 mm). Give [save_metro_dag()] the
#'   same width.
#' @param height Optional height. By default the height follows the drawing,
#'   up to 220 mm, as in [save_metro_dag()]; wider rows then make the figure
#'   taller. In a given height they may leave the drawing less width.
#' @param units `"mm"`, `"cm"`, or `"in"`.
#' @param device Format in which the figure will be saved: `"pdf"`, `"svg"`,
#'   `"eps"`, `"png"`, or `"tiff"`.
#' @param dpi Raster resolution, default 600.
#' @param row_spacing Row spacings to try, as multiples of the default spacing;
#'   see [plot_metro_dag()]. NULL keeps the rows as they are.
#' @param label_size Label sizes to try, in millimetres. The default of 2.5 mm
#'   is about 7 points, a common minimum in journals. NULL keeps the size.
#' @param codes The codes to try, as for [plot_metro_dag()]. FALSE or NULL
#'   keeps the labels at the stations.
#' @param ... Extra device arguments, as for [save_metro_dag()].
#' @return `plot` with the settings found, as [plot_metro_dag()] or
#'   [compare_metro_dags()] draws it when called with them. A message gives
#'   these settings and the size of the figure. The attribute `metrodag_fit`
#'   is a data frame with a row for each version drawn at this `width`, in
#'   order: its settings (with `ncol` for a comparison), the numbers of
#'   problems by kind, the `height` of the figure in millimetres, and whether
#'   it was `chosen`. `errors` stop an export, `labels` are labels or rank
#'   headers that meet something, and `arrowheads` are pairs that overlap.
#'   [diagnose_metro_dag()] lists the problems of a figure in full.
#' @family functions to inspect and export figures
#' @examples
#' p <- metro_dag(metrodag_examples("causal"), exposure = "X", outcome = "Y",
#'   labels = c(U = "Childhood circumstances", C = "Educational attainment",
#'     S = "Smoking history", X = "Physical activity",
#'     M = "Systolic blood pressure", Y = "Cardiovascular disease"))
#' fitted <- fit_metro_dag(p, width = 85)
#' attr(fitted, "metrodag_fit")
#' save_metro_dag("dag.pdf", fitted, width = 85, path = tempdir())
#' unlink(file.path(tempdir(), "dag.pdf"))
#' @export
fit_metro_dag <- function(plot, width, height = NULL, units = "mm", device = "pdf", dpi = 600,
  row_spacing = c(1.5, 2), label_size = 2.5, codes = TRUE, ...) {
  units <- .assert_scalar_choice(units, c("mm", "cm", "in"), "units")
  device <- .assert_scalar_choice(device, c("pdf", "svg", "eps", "png", "tiff"), "device")
  width <- .metro_width(width, units)
  .assert_number(dpi, "dpi", strict = TRUE)
  if (!is.null(height)) .assert_number(height, "height", strict = TRUE)
  for (value in row_spacing) .assert_number(value, "row_spacing", strict = TRUE)
  for (value in label_size) .assert_number(value, "label_size", strict = TRUE)
  .metro_check_device_dots(list(...), "fit_metro_dag()")
  # Evaluate the caller's expression before the snapshot, as for exports.
  is_layout <- inherits(plot, "metrodag_layout")
  last <- ggplot2::last_plot()
  completed <- FALSE
  on.exit(if (!completed) ggplot2::set_last_plot(last), add = TRUE)
  if (is_layout) plot <- plot_metro_dag(plot)
  if (inherits(plot, c("patchwork", "wrapped_patch"))) stop(paste("`plot` is a patchwork composition.",
    "Fit each of its MetroDAG plots to the width that it has there, then compose them."), call. = FALSE)
  comparison <- .metro_export_kind(plot, height) == "comparison"
  panels <- if (comparison) plot$plots else list(plot)
  params <- .metro_layer_params(panels[[1L]])
  config <- params$config
  labelled <- any(nzchar(params$nodes$label))
  # Codes are of use where they are shorter than the labels. Those that the
  # plot has are kept.
  has_codes <- !is.null(.metro_comparison_codes(panels))
  coded <- if (labelled && !has_codes) .metro_plot_codes(panels[[1L]], codes)
  wider <- if (isTRUE(config$rows) && all(vapply(panels, .metro_own_coordinates, logical(1))))
    sort(unique(row_spacing[row_spacing > config$row_spacing]))
  # The panels of a comparison have the same labels, but their own text on
  # arrows.
  lettered <- any(vapply(panels, function(p) any(nzchar(.metro_layer_params(p)$edges$label)), logical(1)))
  smaller <- if (labelled || lettered || !is.null(config$rank_header))
    sort(unique(label_size[label_size < config$label_size]), decreasing = TRUE)
  values <- list(ncol = if (comparison) rev(seq_len(plot$ncol)) else NA,
    row_spacing = c(config$row_spacing, wider), label_size = c(config$label_size, smaller),
    codes = any(nchar(coded$label, allowNA = TRUE) > nchar(coded$code), na.rm = TRUE))
  # The settings that differ from those of the plot, as arguments.
  changed <- function(settings) c(
    if (comparison && settings$ncol != plot$ncol) settings["ncol"],
    if (settings$row_spacing != config$row_spacing) settings["row_spacing"],
    if (settings$label_size != config$label_size) settings["label_size"],
    if (settings$codes) list(codes = codes))
  hint <- .metro_units_hint(width, units)
  file <- tempfile(fileext = paste0(".", device))
  on.exit(unlink(file), add = TRUE)
  # A figure that does not fit names a size that was drawn, not an estimate.
  trial <- function(settings, size) .metro_trial(.metro_with_config(.metro_change_settings(plot, changed(settings)),
    list(size_estimates = FALSE)), file, size[["width"]], if ("height" %in% names(size)) size[["height"]],
    units, dpi, ...)
  size <- c(width = width, height = height)
  draw <- function(settings) {
    state <- trial(settings, size)
    issues <- .metro_fit_problems(.metro_worst_first(.metro_trial_issues(state)))
    failed <- issues$severity == "error"
    # Another setting does not help a plot that cannot be drawn, a route
    # without length or a character that the font lacks.
    other <- which(failed & !issues$type %in% .metro_size_issue_types)
    if (length(other)) stop("No drawing setting makes this figure fit. ", issues$message[other[1L]], hint,
      call. = FALSE)
    heads <- issues$type == "arrowhead_overlap"
    list(errors = sum(failed), labels = sum(!failed & !heads), heads = sum(heads),
      arrows = sum(issues$type %in% .metro_arrow_issue_types), full = !is.null(state$limited),
      issues = issues, state = state)
  }
  found <- .metro_search_settings(values, draw)
  best <- found$tried[[found$chosen]]
  settings <- changed(best$settings)
  result <- .metro_change_settings(plot, settings)
  setting <- function(name) vapply(found$tried, function(drawing) drawing$settings[[name]], best$settings[[name]])
  problems <- function(name) vapply(found$tried, `[[`, integer(1), name)
  table <- data.frame(row_spacing = setting("row_spacing"), label_size = setting("label_size"),
    codes = has_codes | setting("codes"), errors = problems("errors"), labels = problems("labels"),
    arrowheads = problems("heads"),
    height = vapply(found$tried, function(drawing) drawing$state$dimensions[["height"]], numeric(1)),
    chosen = seq_along(found$tried) == found$chosen)
  if (comparison) table <- cbind(ncol = setting("ncol"), table)
  attr(result, "metrodag_fit") <- table
  # A version of the figure as messages name it.
  version <- function(settings) {
    settings <- changed(settings)
    if (length(settings)) sprintf("`%s`", .metro_settings_text(settings)) else "the figure as it is"
  }
  drawn <- .metro_size_text(best$state$dimensions, units)
  if (!nrow(best$issues)) message(if (length(settings)) paste("Fitted with", version(best$settings)) else
    "The figure fits as it is", ": ", drawn, ".") else {
    # What is left is said as an export of this version says it.
    failed <- best$issues$severity == "error"
    state <- new.env(parent = emptyenv())
    state$issues <- list(if (any(failed)) best$issues[failed, , drop = FALSE] else best$issues)
    state$count <- length(panels)
    state$strict <- if (!identical(config$on_error, "warn")) as.character(seq_along(panels))
    # Where no setting helps, a larger size may, unless the width was given in
    # the wrong unit. The figure can be drawn there in the columns and rows of
    # each version tried, but always with the labels of the closest.
    larger <- ""
    if (any(failed) && !nzchar(hint)) {
      arranged <- paste(setting("ncol"), setting("row_spacing"))
      first <- which(!duplicated(arranged))
      closest <- match(arranged[found$chosen], arranged[first])
      versions <- lapply(found$tried[first], function(drawing)
        utils::modifyList(drawing$settings, best$settings[c("label_size", "codes")]))
      states <- lapply(found$tried[replace(first, closest, found$chosen)], `[[`, "state")
      at <- .metro_fitting_size(size, states, closest, function(i, size) trial(versions[[i]], size), units,
        if (is.null(list(...)$scale)) 1 else list(...)$scale)
      if (!is.null(at)) larger <- sprintf(" At `%s`, %s %s", .metro_settings_text(as.list(at$size)),
        if (at$version == closest) "this version" else version(versions[[at$version]]),
        if (at$fits) sprintf("fits: %s.", .metro_size_text(at$dimensions, units)) else
          paste("does not fit either:", at$message))
    }
    introduce <- function(condition) {
      condition$message <- sprintf("No setting tried %s. The closest is %s, %s: %s%s",
        if (any(failed)) "makes the figure fit" else "clears every problem", version(best$settings), drawn,
        conditionMessage(condition), larger)
      condition
    }
    tryCatch(.metro_report_issues(state, hint = hint),
      metrodag_render_error = function(e) stop(introduce(e)),
      metrodag_render_warning = function(w) warning(introduce(w)))
  }
  ggplot2::set_last_plot(result)
  completed <- TRUE
  result
}
