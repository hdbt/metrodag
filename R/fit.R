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
# its key would list (.metro_codes()).
.metro_plot_codes <- function(plot, codes) {
  layout <- attr(plot, "metrodag_layout")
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
  attr(plot, "metrodag_codes") <- coded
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
.metro_arrow_issue_types <- c("station_overlap", "station_bounds", "edge_short", "edge_station",
  "edge_endpoint", "edge_bounds")

# Draw a figure with one version of its settings after another until a
# drawing has no problem. `values` holds the values of `ncol`, `row_spacing`
# and `label_size`: first the figure's own, then those to try, each with more
# room for the labels than the last. Its `codes` says whether to try codes.
# `draw` draws the figure once with a list of settings and returns how many
# problems it found: `errors`, among them those of arrows and stations
# (`arrows`), labels that meet something (`labels`), and arrowheads that
# overlap (`heads`). The result has the drawings in order (`tried`), each with
# its `settings`, and the number of the one to use (`chosen`).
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
    at <- best(columns, last = TRUE)
    rows <- at
    for (spacing in values$row_spacing[-1L]) {
      rows <- c(rows, attempt(with(at, row_spacing = spacing)))
      if (clean(max(rows))) return(max(rows))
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
    # closest rows at which these have the fewest problems.
    if (values$codes) for (i in seq.int(order(count(rows, "arrows"), count(rows, "heads"))[1L], length(rows))) {
      coded <- attempt(with(rows[i], codes = TRUE))
      if (readable(coded)) return(coded)
    }
    best(seq_along(tried))
  }
  chosen <- search()
  list(tried = tried, chosen = chosen)
}

#' Fit a DAG to the width of a journal column
#'
#' Finds drawing settings with which a finished figure fits a given width, and
#' returns the figure with them. It changes one setting after another and
#' draws each version privately, as [save_metro_dag()] would export it, until
#' every arrow and station fits, no label meets anything else and no
#' arrowheads overlap. The layout stays as it is.
#'
#' @details
#' The versions come in the order of what they cost the reader:
#'
#' 1. The figure as it is.
#' 2. A comparison in fewer columns, down to one.
#' 3. Rows further apart (`row_spacing`), so that the figure is taller at the
#'    same width. A drawing that runs down or up keeps its rows, as wider rows
#'    leave its labels no more room across the page. So does a plot to which
#'    other coordinates were added.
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
#' closest version and what is wrong with it. The size that an error gives is
#' an estimate, as in [save_metro_dag()]; the `min_size` of
#' [diagnose_metro_dag()] is checked by drawing. A plot made with
#' `on_error = "warn"` is returned with a warning in either case.
#'
#' Whether a label fits depends on the fonts of the drawing device, so give the
#' `device` in which the figure will be saved. For a figure that must look the
#' same when it is drawn again on another computer, copy the settings from the
#' message into the call that draws the plot.
#'
#' Each version is drawn once: at most seven for a single plot with the default
#' settings. That takes a few seconds for most graphs, and up to about half a
#' minute for a dense graph of 20 variables.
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
#'   is a data frame with a row for each version drawn, in order: its settings
#'   (with `ncol` for a comparison), the numbers of problems by kind, the
#'   `height` of the figure in millimetres, and whether it was `chosen`.
#'   `errors` stop an export, `labels` are labels or rank headers that meet
#'   something, and `arrowheads` are pairs that overlap.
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
  has_codes <- !is.null(attr(panels[[1L]], "metrodag_codes"))
  coded <- if (labelled && !has_codes) .metro_plot_codes(panels[[1L]], codes)
  wider <- if (isTRUE(config$rows) && all(vapply(panels, .metro_own_coordinates, logical(1))))
    sort(unique(row_spacing[row_spacing > config$row_spacing]))
  smaller <- if (labelled || !is.null(config$rank_header))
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
  draw <- function(settings) {
    state <- .metro_trial(.metro_change_settings(plot, changed(settings)), file, width, height, units, dpi, ...)
    issues <- .metro_fit_problems(.metro_worst_first(.metro_trial_issues(state)))
    failed <- issues$severity == "error"
    # Another setting does not help a plot that cannot be drawn, a route
    # without length or a character that the font lacks.
    other <- which(failed & !issues$type %in% .metro_size_issue_types)
    if (length(other)) stop("No drawing setting makes this figure fit. ", issues$message[other[1L]], hint,
      call. = FALSE)
    heads <- issues$type == "arrowhead_overlap"
    list(errors = sum(failed), labels = sum(!failed & !heads), heads = sum(heads),
      arrows = sum(issues$type %in% .metro_arrow_issue_types), issues = issues, state = state)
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
  text <- if (length(settings)) sprintf("`%s`", .metro_settings_text(settings))
  size <- .metro_size_text(best$state$dimensions, units)
  failed <- best$issues$severity == "error"
  if (!nrow(best$issues)) message(if (is.null(text)) "The figure fits as it is" else paste("Fitted with", text),
    ": ", size, ".") else {
    # What is left is said as an export of this version says it.
    state <- best$state
    state$issues <- list(if (any(failed)) best$issues[failed, , drop = FALSE] else best$issues)
    state$count <- length(panels)
    state$strict <- if (!identical(config$on_error, "warn")) as.character(seq_along(panels))
    introduce <- function(condition) {
      condition$message <- sprintf("No setting tried %s. The closest is %s, %s: %s",
        if (any(failed)) "makes the figure fit" else "clears every problem",
        if (is.null(text)) "the figure as it is" else text, size, conditionMessage(condition))
      condition
    }
    tryCatch(.metro_report_issues(state, state$limited, units, hint),
      metrodag_render_error = function(e) stop(introduce(e)),
      metrodag_render_warning = function(w) warning(introduce(w)))
  }
  ggplot2::set_last_plot(result)
  completed <- TRUE
  result
}
