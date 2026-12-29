#' Compare analyses of one causal graph, or several graphs
#'
#' Computes one layout and displays analysis views in aligned panels with equal
#' physical panel sizes and a single role legend. Every panel retains the same
#' nodes, edges, coordinate limits and scale. Given a list of graphs instead,
#' such as DAGs that make different assumptions, it draws each in a panel of its
#' own on a layout that they share (see 'Several DAGs' below). Panel titles and
#' subtitles are wrapped on the drawing device, and their heights are
#' synchronised. A graph already laid out in this R session with the same layout
#' arguments keeps that layout, as in [metro_dag()].
#'
#' @section Several DAGs:
#' `compare_metro_dags(list("No confounding" = dag1, "Confounding" = dag2))`
#' lays out the variables and arrows of all the DAGs together, and each panel
#' shows those of its own DAG. Whatever the DAGs share is therefore drawn alike
#' in every panel: the places, sizes and labels of the stations, and the routes
#' of the arrows. What differs between the panels differs between the DAGs, or
#' in the roles that they are given.
#'
#' * Analysis arguments other than `estimand` can be given for all DAGs, as in
#'   `exposure = "X"`. `views` is then optional and holds the arguments of single
#'   DAGs, which replace those given for all. It has one element for each DAG, in
#'   the same order, or is named as the DAGs are, and then can leave some out.
#'   A DAG keeps the roles that it comes with, such as those in DAGitty code,
#'   where no argument replaces them.
#' * Where a DAG lacks a variable of the others, its place in the panel stays
#'   empty. To show the variable there without arrows, give that DAG as DAGitty
#'   code or with [metro_graph()]. `unobserved` may name variables that only some
#'   of the DAGs have; the other analysis arguments have to fit every DAG that
#'   they are given for.
#' * A variable has one label, in the same place in all panels, clear of the
#'   arrows of all the DAGs. In a single panel it can therefore stand farther
#'   from its station than that DAG alone needs. Only in a crowded drawing whose
#'   panels adjust for different variables can a label move, because a square
#'   station leaves less room beside it than a round one.
#' * In a layout, every arrow points the same way. DAGs that disagree on the
#'   direction of an effect cannot share one, and the error names the arrows.
#'   Draw such DAGs one by one with [metro_dag()]; with the first plot as `like`,
#'   the others stay the same way up.
#'
#' Each panel is a plot of its own DAG, so [check_metro_adjustment()],
#' [highlight_paths()] and [layout_metrics()] of its layout take only that DAG
#' into account.
#'
#' @param graph Any input accepted by [metro_dag()], or a `metrodag_layout`
#'   computed in advance. To compare several DAGs, a list of such inputs other
#'   than layouts, whose names become the panel titles.
#' @param views A non-empty list of named argument lists. Each view can set
#'   `exposure`, `outcome`, `adjusted`, `unobserved`, `selected`, `unadjusted`,
#'   and `estimand`, and `edge_labels` for the text on the arrows of its panel,
#'   such as the estimates of that analysis, in place of any given for all.
#'   List names become panel titles when a view has no supplied or inherited
#'   estimand label. An explicit NULL estimand clears the title. Optional when
#'   `graph` is a list of DAGs.
#' @param ncol Number of panel columns; default two.
#' @param direction Layout direction for graph input. Omit when reusing a layout.
#' @param labels Display labels shared by every panel.
#' @param node_groups,node_group_colours Shared display categories and optional
#'   station-outline colours; see [plot_metro_dag()]. Groups stay constant across
#'   analysis views, with one shared numbering and legend. NULL inherits a
#'   reused layout's groups; `list()` clears them. Put these arguments here,
#'   rather than inside individual `views`.
#' @param ... Layout arguments for graph input (`rank`, `layering`,
#'   `ordering`, `sweeps`, `align`, `bidirected`, `like`; see
#'   [layout_metro_dag()]) and
#'   shared appearance arguments for [plot_metro_dag()], including `style`,
#'   `family`, `label_size`, `label_nudge`, `rank_labels`, `row_spacing`,
#'   `edge_labels` and `codes`, whose key is drawn once, below the shared
#'   legend.
#'   Analysis arguments belong to the views, unless `graph` is a list of DAGs.
#'   The panels never draw their own legends; use `legend` for the shared one.
#' @param legend Draw one shared legend below the panels, for the roles,
#'   node groups and any `edge_legend` entries, as [plot_metro_dag()] does for
#'   a single plot. FALSE leaves out the legend row, and automatic export
#'   heights no longer allow for it. The key of `codes` is drawn either way.
#' @return A printable `metrodag_comparison`, supported by [save_metro_dag()]
#'   and `ggplot2::ggsave()`. Its `plots` component contains the individual
#'   ggplots, and `layout` contains the shared geometry: with several DAGs, the
#'   layout of all of them together, while `attr(cmp$plots[[1]],
#'   "metrodag_layout")` holds that of the first DAG. A comparison is not
#'   a ggplot: adding to it (`cmp + ...`) stops with an error, so change the
#'   panels through `plots`,
#'   as in `cmp$plots[] <- lapply(cmp$plots, function(p) p + ...)`.
#'   `plot()` draws it, as `print()` does.
#'   Creating or printing a comparison registers it as ggplot2's last plot,
#'   so a subsequent `ggsave()` without `plot` saves every panel.
#'   Failed construction preserves the previous last plot. Printing accepts
#'   `newpage` and `vp`, as for single MetroDAG plots, to compose comparisons
#'   in [grid::viewport()] regions.
#'   Each plot in `plots` has the alt text of [plot_metro_dag()] for its own
#'   view. The comparison itself is not a ggplot and has no alt text that
#'   `ggplot2::get_alt_text()` can read: give it one where it is shown, for
#'   example with the knitr chunk option `fig.alt`.
#' @family functions to compare analyses and check adjustment
#' @examples
#' edges <- data.frame(from = c("C", "C", "X"), to = c("X", "Y", "Y"))
#' views <- list(
#'   Unadjusted = list(exposure = "X", outcome = "Y", unadjusted = TRUE),
#'   Adjusted = list(exposure = "X", outcome = "Y", adjusted = "C")
#' )
#' # In small panels, wider rows keep the arrows clear of the stations.
#' compare_metro_dags(edges, views, row_spacing = 1.5)
#'
#' # Two DAGs that make different assumptions, on one layout. Adjusting for C is
#' # enough only in the first.
#' confounded <- rbind(edges, data.frame(from = "U", to = c("X", "Y")))
#' compare_metro_dags(
#'   list("No unmeasured cause" = edges, "Unmeasured cause U" = confounded),
#'   exposure = "X", outcome = "Y", adjusted = "C", unobserved = "U")
#' @export
compare_metro_dags <- function(graph, views = NULL, ncol = 2L, direction = "right",
  labels = TRUE, node_groups = NULL, node_group_colours = NULL, ..., legend = TRUE) {
  last <- ggplot2::last_plot()
  completed <- FALSE
  on.exit(if (!completed) ggplot2::set_last_plot(last), add = TRUE)
  .assert_number(ncol, "ncol", minimum = 1, integer = TRUE)
  .assert_flag(legend, "legend")
  allowed <- c("exposure", "outcome", "adjusted", "unobserved", "selected", "unadjusted", "estimand")
  # Text on arrows, such as estimates, can differ between the views too.
  own <- c(allowed, "edge_labels")
  # Several DAGs have a panel each (R/comparison-dags.R), and one DAG has a
  # panel for each of its views.
  several <- !missing(graph) && .metro_is_dag_list(graph)
  if (several) views <- .metro_dag_views(views, graph, own) else if (!is.list(views) || !length(views) ||
      inherits(views, c("igraph", "data.frame", "tidy_dagitty", "metrodag_layout", "ggplot")))
    stop(paste("`views` must be a non-empty list of analysis argument lists. To compare several DAGs,",
      "give them in one list, as in compare_metro_dags(list(A = dag1, B = dag2))."), call. = FALSE)
  valid_names <- function(x) !length(x) || (!is.null(names(x)) && !anyNA(names(x)) &&
    all(nzchar(names(x))) && !anyDuplicated(names(x)))
  accepted <- c(setdiff(.metro_layout_arguments, "direction"), names(formals(plot_metro_dag)),
    "fontface", "lineheight", "colour", "color")
  # The arguments that compare_metro_dags() itself takes, for every panel.
  shared <- setdiff(unique(c(names(formals(sys.function())), accepted)),
    c("graph", "views", "...", "layout", allowed))
  for (i in seq_along(views)) .metro_check_view(views, i, own, shared)
  # What the analyses of several DAGs share is given once, for all of them. An
  # estimand is the title of a panel.
  joint <- if (several) setdiff(allowed, "estimand")
  .metro_check_arguments(sys.call(), names(formals(sys.function())), "compare_metro_dags()", parent.frame())
  appearance <- list(...)
  if (!valid_names(appearance))
    stop("Use `views` for analysis arguments; `...` is for layout and shared appearance arguments, given by name.", call. = FALSE)
  unknown <- setdiff(names(appearance), c(accepted, allowed, "layout"))
  if (length(unknown)) .metro_unknown_arguments(unknown, "compare_metro_dags()", c(shared, joint),
    views = allowed)
  if (several && "estimand" %in% names(appearance))
    stop("`estimand` is the title of one panel: give it in `views`, for the DAG that it belongs to.", call. = FALSE)
  if (any(names(appearance) %in% c(setdiff(allowed, joint), "layout")))
    stop("Use `views` for analysis arguments; `...` is for layout and shared appearance arguments.", call. = FALSE)
  analysis <- appearance[intersect(names(appearance), joint)]
  appearance <- appearance[setdiff(names(appearance), joint)]
  layout_args <- appearance[intersect(names(appearance), setdiff(.metro_layout_arguments, "direction"))]
  appearance <- appearance[setdiff(names(appearance), names(layout_args))]
  if (several) {
    dags <- .metro_read_dags(graph, layout_args)
    graph <- .metro_unite_dags(dags, .metro_names_of(graph), labels)
    # Report a mistake in what is given for all DAGs once, as for one DAG.
    .metro_annotate_dag(list(graph = graph), analysis)
  }
  if (inherits(graph, "metrodag_layout")) {
    .assert_metro_layout_format(graph)
    if (!missing(direction) || length(layout_args))
      stop("When reusing a layout, omit `direction` and layout arguments such as `rank`.", call. = FALSE)
    fixed <- graph
  } else fixed <- attr(do.call(metro_dag, c(list(graph = graph, direction = direction,
    labels = FALSE, legend = FALSE), layout_args)), "metrodag_layout")
  fixed <- .annotate_node_groups(fixed, node_groups, node_group_colours)
  # The shared layout keeps the display labels, as each panel's layout does.
  fixed <- .metro_store_labels(fixed, labels)
  draw <- function(view) do.call(plot_metro_dag, c(list(layout = fixed, labels = labels, legend = FALSE),
    view, appearance[setdiff(names(appearance), names(view))]))
  panel <- if (several) function(i) .metro_draw_dag(fixed, dags[[i]], labels, views[[i]], analysis, appearance) else
    function(i) draw(views[[i]])
  # Every panel checks the shared font family; warn about it once.
  warned <- FALSE
  plots <- withCallingHandlers(lapply(seq_along(views), function(i) {
    p <- tryCatch(panel(i), error = function(e) {
      # Name the view or DAG when its own arguments are at fault: when the shared
      # arguments alone do not fail in the same way (their message in a list,
      # NULL where they do not fail at all, so that an error with an empty
      # message, or with none, is named too). The condition keeps its class
      # and fields, so that handlers for it still apply. Only the first element
      # of its own message is prefixed: the conditionMessage() of an rlang or
      # cli condition adds its bullets, which would show twice if written back.
      common <- tryCatch({ suppressWarnings(draw(list())); NULL },
        error = function(shared) list(conditionMessage(shared)))
      if (!identical(common, list(conditionMessage(e))))
        e$message[1L] <- paste0(.metro_view_label(views, i, if (several) "DAG" else "View"), ": ", e$message[1L])
      stop(e)
    })
    if (!"estimand" %in% names(views[[i]]) && is.null(p$labels$title) && !is.null(names(views)) &&
        !is.na(names(views)[i]) && nzchar(names(views)[i])) p <- p + ggplot2::labs(title = names(views)[i])
    p
  }), metrodag_font_warning = function(w) {
    if (warned) invokeRestart("muffleWarning")
    warned <<- TRUE
  })
  names(plots) <- names(views)
  if (several) plots <- .metro_match_shapes(plots)
  # The shared legend explains the roles drawn in any view, and keeps the
  # "Observed, not adjusted" wording if any view specified an adjustment set.
  roles <- unique(unlist(lapply(plots, function(p)
    igraph::vertex_attr(attr(p, "metrodag_layout")$graph, "role")), use.names = FALSE))
  specified <- any(vapply(plots, function(p)
    isTRUE(attr(p, "metrodag_layout")$analysis$adjustment_specified), logical(1)))
  background <- if (is.null(appearance$background)) "white" else appearance$background
  style <- .as_metro_style(if (is.null(appearance$style)) "publication" else appearance$style)
  legend_plot <- NULL
  if (legend) {
    legend_plot <- .metro_role_legend(plots[[1L]], fixed, background, style, roles = roles,
      specified = specified)
    legend_plot <- .metro_edge_legend(legend_plot, appearance$edge_legend, style,
      if (is.null(appearance$line_width)) 0.45 else appearance$line_width)
  }
  result <- structure(list(plots = plots, layout = fixed, ncol = min(ncol, length(plots)),
    legend_plot = legend_plot, background = background), class = "metrodag_comparison")
  ggplot2::set_last_plot(result)
  completed <- TRUE
  result
}

# A view as messages name it: by its name in `views`, or by its position if
# it has no name or shares it with another view. `what` says what else is
# named in this way, such as a DAG.
.metro_view_label <- function(views, i, what = "View") {
  name <- names(views)[i]
  if (is.null(name) || is.na(name) || !nzchar(name) || sum(names(views) == name, na.rm = TRUE) > 1L)
    return(sprintf("%s %d", what, i))
  sprintf("%s \"%s\"", what, name)
}

# Check view `i` of `views` before any panel is drawn, naming it in errors.
# `allowed` are the arguments that a view takes; `shared` are the arguments
# that compare_metro_dags() takes for every panel.
.metro_check_view <- function(views, i, allowed, shared) {
  view <- views[[i]]
  label <- .metro_view_label(views, i)
  takes <- sprintf("Each view takes named analysis arguments: %s.", paste(allowed, collapse = ", "))
  if (!is.list(view)) stop(sprintf("%s: not a list of analysis arguments. %s", label, takes), call. = FALSE)
  given <- names(view)
  if ("legend" %in% given) stop(sprintf(paste("%s: views cannot set `legend`, as the comparison draws",
    "one shared legend. Use compare_metro_dags(legend = FALSE) to leave it out."), label), call. = FALSE)
  if (length(view) && (is.null(given) || anyNA(given) || any(!nzchar(given)) || anyDuplicated(given)))
    stop(sprintf("%s: give each analysis argument once, by name. %s", label, takes), call. = FALSE)
  unknown <- setdiff(given, allowed)
  if (!length(unknown)) return(invisible(TRUE))
  style <- setdiff(names(formals(metro_style)), c("...", shared))
  hints <- vapply(unknown, function(name) {
    if (name %in% shared)
      return(sprintf("`%s` applies to every panel: give it to compare_metro_dags() itself.", name))
    if (name %in% style) return(sprintf(
      "`%s` is a metro_style() setting: give style = metro_style(%s = ...) to compare_metro_dags().", name, name))
    .metro_argument_hint(name, allowed, alone = length(unknown) == 1L)
  }, character(1), USE.NAMES = FALSE)
  stop(sprintf("%s: unknown argument%s %s.%s %s", label, if (length(unknown) == 1L) "" else "s",
    paste0("`", unknown, "`", collapse = ", "), paste(c("", hints[nzchar(hints)]), collapse = " "), takes),
    call. = FALSE)
}

# Build the comparison at `width` mm. The result's height is the automatic
# figure height, at which the panel with the tallest aspect fills its cell.
# Given the figure `height` when the comparison is the whole figure, each
# panel also learns its cell and the room the figure gives it, so that size
# problems can name a figure size. Panels narrower than 10 mm cannot be
# drawn: `narrow` is then TRUE and nothing else is built.
.build_metro_comparison <- function(x, width, height = NULL) {
  measured <- .metro_measure_comparison(x, width, height)
  if (measured$narrow) return(measured)
  .metro_assemble_comparison(measured, height)
}

# The first step of .build_metro_comparison(): wrap and build the panels, the
# shared legend and the shared key of the codes at `width` mm, and measure the
# automatic height. `height` is the height of the page in mm, when it is
# known; otherwise the comparison is measured for the height at which
# save_metro_dag() exports it. An export measures it once, on its preflight
# page.
.metro_measure_comparison <- function(x, width, height = NULL) {
  columns <- x$ncol; rows <- ceiling(length(x$plots) / columns); gap <- 4
  cell_width <- (width - gap * (columns - 1L)) / columns
  if (cell_width <= 10) return(list(narrow = TRUE, height = NA_real_, rows = rows))
  # Each panel is prepared for a cell as tall as it needs (height = Inf);
  # its titles are fitted to the cells of the page below.
  prepared <- lapply(x$plots, .metro_prepare_plot, width = cell_width, height = Inf, key = FALSE)
  plots <- lapply(prepared, `[[`, "plot")
  tables <- lapply(prepared, `[[`, "table")
  # The shared legend is drawn below the panels, and is fitted there, also
  # when the style puts it beside a single plot: it keeps the single column
  # and the look it has there. Only its legend is drawn.
  legend_prepared <- if (is.null(x$legend_plot)) NULL else
    .metro_prepare_plot(x$legend_plot, width, below = TRUE, height = Inf, key = FALSE)
  legend <- if (is.null(legend_prepared)) NULL else .metro_legend_grob(legend_prepared$table)
  legend_height <- if (is.null(legend)) 0 else grid::convertHeight(grid::grobHeight(legend), "mm", valueOnly = TRUE) + 2
  # The panels have the same codes, so the figure has one key, with the text
  # of the shared legend and below it. Both take `shared_height`.
  styled <- if (is.null(x$legend_plot)) x$plots[[1L]] else x$legend_plot
  keyed <- x$plots[[1L]]
  attr(keyed, "metrodag_codes") <- .metro_comparison_codes(x$plots)
  key <- attr(.metro_prepare_key(keyed, width, ggplot2::theme_get() + styled$theme), "metrodag_key")
  key_height <- if (is.null(key)) 0 else key$height + 4
  shared_height <- legend_height + key_height
  # The panels share their widths and heights, and the panel with the
  # tallest aspect fills its cell at the automatic height.
  share <- function(plots, tables) {
    aspects <- vapply(seq_along(plots), function(i)
      .metro_panel_aspect(plots[[i]], tables[[i]]), numeric(1))
    widths <- do.call(grid::unit.pmax, lapply(tables, function(g) g$widths))
    heights <- do.call(grid::unit.pmax, lapply(tables, function(g) g$heights))
    fixed <- c(grid::convertWidth(sum(widths), "mm", valueOnly = TRUE),
      grid::convertHeight(sum(heights), "mm", valueOnly = TRUE))
    cell_height <- max(1, cell_width - fixed[1L]) * max(aspects) + fixed[2L]
    list(widths = widths, heights = heights, fixed = fixed,
      height = rows * cell_height + gap * (rows - 1L) + shared_height)
  }
  # On a page shorter than the comparison's natural height, the cells are
  # shorter than the panels need, and the panels, which keep their aspect
  # ratio, narrower than their cells. Each panel's titles are fitted to the
  # room its cell gives them, with the widths and heights the panels share,
  # as for a single plot (.metro_fit_titles()), until no panel's titles
  # change. A title still wider than its panel is then wrapped to the panel
  # where it takes no more lines there.
  titles <- lapply(x$plots, .metro_plot_titles)
  most <- wrapped <- lapply(prepared, `[[`, "wrapped")
  shared <- share(plots, tables)
  # The width that each title of panel `i` spans in its cell, or with
  # `page`, the room that the cell gives it. The shared units are max()
  # units, so each panel's aspect comes from its own gtable.
  rooms <- function(i, page = FALSE) {
    page_height <- if (is.null(height)) .metro_automatic_height(shared$height) else height
    g <- tables[[i]]; g$widths <- shared$widths; g$heights <- shared$heights
    .metro_title_room(g, cell_width, (page_height - shared_height - gap * (rows - 1L)) / rows,
      .metro_panel_aspect(plots[[i]], tables[[i]]), if (page) ggplot2::theme_get() + plots[[i]]$theme)
  }
  for (pass in seq_len(6L)) {
    changed <- FALSE
    for (i in seq_along(plots)) {
      step <- .metro_narrow_titles(plots[[i]], titles[[i]], wrapped[[i]], most[[i]], rooms(i, page = TRUE))
      if (is.null(step)) next
      wrapped[[i]] <- step$wrapped
      if (identical(step$plot$labels, plots[[i]]$labels)) next
      plots[[i]] <- step$plot
      tables[[i]] <- ggplot2::ggplotGrob(step$plot)
      changed <- TRUE
    }
    if (!changed) break
    shared <- share(plots, tables)
  }
  for (i in seq_along(plots)) {
    spanned <- .metro_span_titles(plots[[i]], titles[[i]], rooms(i), rooms(i, page = TRUE))
    if (is.null(spanned)) next
    plots[[i]] <- spanned
    tables[[i]] <- ggplot2::ggplotGrob(spanned)
  }
  # Thin horizontal panels take the height that the page leaves, as a single
  # plot does. They have the same labels and arrows, counting those that the
  # panel of one of several DAGs leaves out, so they stay alike.
  page_height <- if (is.null(height)) .metro_automatic_height(shared$height) else height
  for (i in seq_along(plots)) {
    filled <- .metro_fill_padding(plots[[i]], tables[[i]], max(1, cell_width - shared$fixed[1L]),
      (page_height - shared$height) / rows)
    if (identical(filled, plots[[i]])) next
    plots[[i]] <- filled
    tables[[i]] <- ggplot2::ggplotGrob(filled)
  }
  list(narrow = FALSE, plots = plots, tables = tables, widths = shared$widths,
    heights = shared$heights, legend = legend, legend_height = legend_height, key = key,
    key_height = key_height, shared_height = shared_height, fixed = shared$fixed,
    columns = columns, rows = rows, gap = gap, cell_width = cell_width, height = shared$height,
    relative = any(vapply(c(prepared, list(legend_prepared)), function(p) isTRUE(p$relative), logical(1))))
}

# The second step: arrange the measured panels, given the figure `height`
# when the comparison is the whole figure. Given a `record`
# (.metro_text_record()), the text of the panels, the shared legend and the
# shared key is measured where it is drawn; the last two belong to no panel.
.metro_assemble_comparison <- function(measured, height = NULL, record = NULL) {
  columns <- measured$columns; rows <- measured$rows; gap <- measured$gap
  legend <- measured$legend; key <- measured$key; shared_height <- measured$shared_height
  widths <- measured$widths; heights <- measured$heights; plots <- measured$plots
  size <- if (!is.null(height)) c(measured$cell_width, (height - shared_height - gap * (rows - 1L)) / rows)
  arrangement <- list(columns = columns, rows = rows, gap = gap, legend = shared_height,
    panels = length(measured$tables), keyed = !is.null(key))
  # Every panel checks the text of the whole figure: the panels' titles, the
  # shared legend and the shared key.
  text <- unique(do.call(rbind, c(lapply(measured$tables, .metro_grob_text),
    list(.metro_grob_text(legend), .metro_grob_text(key)))))
  tables <- lapply(seq_along(measured$tables), function(i) {
    g <- measured$tables[[i]]; g$widths <- widths; g$heights <- heights
    .metro_configure_gtable(g, plots[[i]], size, measured$fixed, arrangement, text, record)
  })
  if (!is.null(record$config)) {
    config <- record$config
    config$diagnostic_panel <- NA_character_
    if (!is.null(legend)) legend <- .metro_measure_item(legend, record, "legend", config)
    if (!is.null(key)) key <- .metro_measure_item(key, record, "key", config)
  }
  interleave <- function(n) {
    value <- grid::unit(rep(gap, 2L * n - 1L), "mm")
    value[seq.int(1L, length(value), by = 2L)] <- grid::unit(1, "null")
    value
  }
  row_heights <- interleave(rows)
  if (!is.null(legend)) row_heights <- grid::unit.c(row_heights, grid::unit(measured$legend_height, "mm"))
  below <- length(row_heights)
  if (!is.null(key)) row_heights <- grid::unit.c(row_heights, grid::unit(measured$key_height, "mm"))
  table <- gtable::gtable(widths = interleave(columns), heights = row_heights)
  for (i in seq_along(tables)) table <- gtable::gtable_add_grob(table, tables[[i]],
    t = 2L * ((i - 1L) %/% columns) + 1L, l = 2L * ((i - 1L) %% columns) + 1L,
    name = paste0("view-", i), clip = "off")
  if (!is.null(legend)) table <- gtable::gtable_add_grob(table, legend,
    t = below, l = 1L, r = length(table$widths), name = "shared-legend", clip = "off")
  if (!is.null(key)) table <- gtable::gtable_add_grob(table, key,
    t = below + 1L, l = 1L, r = length(table$widths), name = "shared-key", clip = "off")
  list(grob = table, plots = plots, tables = tables, narrow = FALSE, rows = rows,
    height = measured$height)
}

.metro_narrow_comparison <- "Comparison panels are too narrow; increase width or reduce `ncol`."

#' @export
#' @importFrom grid makeContent
makeContent.metrodag_comparison_grob <- function(x) {
  if (.metro_take_prebuilt(x)) return(x)
  state <- .metro_collecting_state(x$comparison)
  .metro_capture_draw_error(state, x, {
    .metro_reset_text_metrics()
    width <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
    height <- grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
    # Size advice applies only when the comparison is the whole figure, not a
    # cell of a composition or a user viewport.
    device <- grDevices::dev.size("in") * 25.4
    whole <- all(abs(c(width, height) - device) < 0.5)
    measured <- .metro_prepared(x$comparison, width,
      function() .metro_measure_comparison(x$comparison, width, height))
    # Nothing can be drawn in panels this narrow. While problems are being
    # collected, record it (it is never downgraded by on_error = "warn").
    if (isTRUE(measured$narrow) && is.null(state)) stop(.metro_narrow_comparison, call. = FALSE)
    if (is.null(measured)) grid::setChildren(x, grid::gList()) else if (measured$narrow) {
      .metro_record_fatal(state, "comparison_narrow", .metro_narrow_comparison,
        "Increase the export width or reduce `ncol`.")
      grid::setChildren(x, grid::gList())
    } else {
      # Text that runs off the page is reported once the comparison is drawn.
      record <- .metro_text_record()
      grid::setChildren(x, grid::gList(grid::rectGrob(gp = grid::gpar(col = NA,
        fill = x$comparison$background)), .metro_assemble_comparison(measured, if (whole) height, record)$grob,
        .metro_text_reporter(record)))
    }
  })
}

# Drawn like a single plot: problems are raised after drawing returns.
#' @export
#' @importFrom grid grid.draw
grid.draw.metrodag_comparison <- function(x, recording = TRUE)
  grid::grid.draw(as_metro_grob(x), recording = recording)

# As part of another grob it only warns, as a single plot does (see
# grid.draw.metrodag_plot_grob()).
#' @export
grid.draw.metrodag_comparison_grob <- function(x, recording = TRUE) {
  if (.metro_drawn_by_grid(x$comparison)) return(NextMethod())
  .metro_draw_collected(x$comparison, function(p) {
    x$comparison <- p
    .metro_draw_whole(x, .metro_collecting_state(p), recording)
  }, rethrow = TRUE, nested = !isTRUE(recording))
}

# A comparison is a list, not a ggplot: ggplot2's `+` would return NULL for
# `cmp + component` without a word. Stop instead and say how to change the
# panels. From R 4.3, chooseOpsMethod() lets this method win when the
# comparison is on the left; it is registered in .onLoad because the generic
# does not exist in older R. There, ggplot2 3.x components have no `+` method
# of their own, so this one runs; where both sides have one, R refuses the
# call itself. With a ggplot2 component on the left, ggplot2 decides.
# patchwork's & and | end here too, so the message names no single operator.
#' @export
`+.metrodag_comparison` <- function(e1, e2) {
  stop(paste0("A comparison from compare_metro_dags() is not a ggplot, so ggplot2 components ",
    "cannot be added to it, nor can it be combined with patchwork operators. ",
    "To change every panel, use `cmp$plots[] <- lapply(cmp$plots, function(p) p + ...)`, ",
    "or pass appearance arguments to compare_metro_dags()."), call. = FALSE)
}

.metro_choose_ops_method <- function(x, y, mx, my, cl, reverse) inherits(x, "metrodag_comparison")

.onLoad <- function(libname, pkgname) {
  if (getRversion() >= "4.3.0")
    registerS3method("chooseOpsMethod", "metrodag_comparison", .metro_choose_ops_method,
      envir = baseenv())
}
