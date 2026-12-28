#' Plot a MetroDAG layout
#'
#' Draws a layout from [layout_metro_dag()] as a ggplot, with the analysis
#' roles, labels, legend and style it is given. Roles, labels and styles
#' annotate the layout and never move its stations or routes, so one layout
#' can show several analyses. Labels, arrowheads and clearances are fitted
#' when the plot is drawn, on the device that draws it.
#'
#' @details
#' The default publication style uses fine charcoal routes on white. Use
#' `style = "metro"` for colourful path-cover lines. Colours describe visual
#' paths, not causal effects or adjustment sets. They colour routes and the
#' outlines of observed and unobserved stations; exposure, outcome, adjusted
#' and selected stations keep the colours of their legend keys.
#' Path choices break ties by node name, and path colour indices follow the
#' source-node name order, keeping a fixed path cover stable across input order.
#'
#' Labels are wrapped and placed in physical device coordinates, avoiding
#' stations, routes and other labels where possible. Labels also try a farther
#' position when nearby slots around a junction are blocked. Label placement
#' and collision reports include the final route strokes and filled heads.
#' Long labels and crowded graphs can still require a larger device.
#'
#' Arrows are trimmed to station rims. Arrowheads are drawn above route
#' casings to retain their visibility at crossings, with a straight final
#' shaft aligned to the head. One complete straight arrow in each incident
#' fan retains its original bearing where possible. Displaced incoming
#' attachments blend tangentially into a short radial shaft; the original
#' attachment is retained if blending would lose station or figure clearance.
#' Tied attachment bearings follow each route's first geometric divergence.
#' Displaced source ports can join a nearby diverging branch with a monotone
#' transition, subject to the same station and figure-clearance checks.
#' Attachments that enter a source or destination station are reported at
#' draw time rather than hidden behind it. Geometrically tied attachments and
#' route painting order use endpoint names, keeping fanned ports and crossing
#' casings stable across reordered equivalent inputs. Stored grid routes
#' remain unchanged.
#'
#' The default padding is five grid units at the ends of the causal direction
#' and two beside it. Drawings that span fewer than four grid units across
#' that direction, such as chains, get more beside it. A down or up drawing
#' of this kind has five units on all sides. A right or left one has from two
#' to five beside it: what its labels, and a legend on its left or right, need
#' at the width of the figure, and up to five where the page is taller than
#' the figure needs or the legend is inside the panel. A position scale added
#' to the plot sets its own padding: with
#' `ggplot2::scale_y_continuous(expand = ggplot2::expansion(add = 5))`, a right
#' or left drawing has five units beside it.
#'
#' `plot()` and `ggplot2::autoplot()` of a layout call this function with
#' their other arguments; `plot()` also prints the plot.
#'
#' @param layout A `metrodag_layout`.
#'   Each graph vertex must have exactly one node row with a unique, non-missing,
#'   non-empty name.
#'   Routes follow `segment` order within each `edge_id`, so reordering the edge
#'   table's rows preserves the drawing and leaves the stored table unchanged.
#'   Each `edge_id` must identify exactly one graph edge, with consistent `from`
#'   and `to` values across its rows. Missing routes, multiple IDs for an edge,
#'   or retargeted IDs are rejected; recompute the layout after changing edges.
#'   Node and route coordinates must be finite real numeric vectors. `segment`
#'   values must be finite real numbers, unique within each edge. Consecutive
#'   segments must share endpoints exactly, and each complete route must join
#'   the coordinates of its named source and destination. Incomplete routes are
#'   rejected rather than silently connected. Reordering rows and relabelling
#'   route IDs remain supported, including empty string IDs and distinct numeric
#'   IDs that have the same printed representation. Stored tables are unchanged.
#'   Redundant zero-length steps are ignored for attachment bearings and drawing.
#'   A route with no nonzero segment reports an `edge_zero_length` error at
#'   draw time; recompute the layout or give its endpoints distinct positions.
#' @param labels TRUE for vertex `label` attributes (falling back to names),
#'   FALSE to hide labels, or a character vector of display labels named by
#'   node, for example `c(X = "Exposure")`. A named vector overrides only the
#'   nodes it names; the others keep their vertex `label` attribute or name.
#'   The resulting labels are stored as the vertex `label` attribute of the
#'   returned `metrodag_layout`, so a reused layout keeps them, as it keeps
#'   roles and the estimand. FALSE draws no labels and leaves the stored
#'   labels unchanged; adjustment subtitles still use them.
#'   Adjustment subtitles use node identifiers for covariates with blank labels.
#'   Labels and roles are matched by node name when a reused layout's node rows
#'   or graph vertices have been reordered.
#' @param arrows Draw arrows at each edge's destination.
#' @param node_size Minimum station diameter in millimetres; high-degree stations
#'   grow to accommodate their arrow tips.
#' @param line_width Route width in millimetres.
#' @param label_size Text size in millimetres (3.2 is approximately 9 pt).
#' @param palette Colours for path-cover lines in metro style; `NULL` uses the
#'   style's palette, which by default leaves out the blue and vermilion of
#'   the exposure and outcome.
#' @param background Figure background colour.
#' @param style `"publication"`, `"metro"`, `"monochrome"`, or a
#'   [metro_style()] object for custom colours, arrowheads, station scaling and
#'   legend text.
#' @param label_wrap Approximate line width in characters, including long
#'   identifiers without spaces, which break after `_`, `.`, `-` and `/` and
#'   before a capital that starts a camelCase word. A number stays with the
#'   letters before it and lowercase letters after it: `Covid19Severity`
#'   breaks after `Covid19`, `Wave2ndDose` after `Wave2nd`. In labels with
#'   spaces, a capital inside a word is not a boundary. Labels also wrap to
#'   the available physical width on the drawing device. Automatic breaks are
#'   recalculated from the original text for each device; explicit newlines
#'   are retained.
#'   Labels that still collide try narrower physical reflows, first all
#'   together and then, a bounded number of times, one label at a time. A
#'   reflow is kept only when it lowers the weighted count of labels over
#'   stations, across routes, over other labels, off the figure or nearer
#'   another station than their own. A bounded joint placement of label
#'   pairs also helps keep each label close to its own station.
#'   Automatic breaks keep a solitary number with its preceding word when
#'   the pair fits; intentional newlines still take priority.
#'   NULL disables wrapping.
#' @param family Font family, default `"sans"`. Each device maps the generic
#'   families `"sans"`, `"serif"` and `"mono"` to a font of its own, so they
#'   can look different in PDF, SVG and PNG files. Any other family must be
#'   installed: when the optional systemfonts package is installed and cannot
#'   find it, a warning says so and names the font it finds instead, since
#'   devices would draw another font. Name a family rather than one of its
#'   styles: on Windows, devices draw `"Arial Black"` in Arial.
#' @param label_nudge Optional named list of `c(dx, dy)` offsets in millimetres,
#'   for example `list(C = c(0, 2))`. Applied after automatic label placement;
#'   positive offsets move right/up. Nodes and routes are unchanged. Resulting
#'   label collisions are still reported at draw time.
#' @param exposure,outcome,adjusted,unobserved,selected Character vectors of node
#'   names. Numbers name nodes as numeric edge tables do, and factors by their
#'   labels, so `exposure = 1` selects the node named `"1"` and
#'   `exposure = 1e5` the node named `"100000"`.
#'   `selected` marks variables the study conditions on through selection
#'   (for example hospital admission); they are drawn as squares with a
#'   double outline and are not adjustment covariates.
#'   NULL inherits each role from the graph; a supplied vector replaces that
#'   role, and `character(0)` clears it. Roles must be disjoint, including
#'   inherited roles. Adjusted variables use filled squares; observed variables
#'   not adjusted for use hollow circles. Unobserved variables are dashed.
#'   The "Adjusted for:" subtitle restates `adjusted` as given; it does not
#'   check that the set is valid, which [check_metro_adjustment()] does.
#'   Inherited factor role attributes use their labels; missing roles are observed.
#'   When a role is inherited, every value of the graph's `role` vertex
#'   attribute should be `"observed"`, one of these role names in lower case,
#'   or NA; any other value, such as `"Exposure"` or `"latent"` (use
#'   `"unobserved"`), gives a warning, and its node is drawn as observed.
#' @param node_groups Optional named list of non-empty character vectors of node
#'   names, for example `list("Socioeconomic factors" = "U1", "Other factors" = "U2")`.
#'   Categories are display annotations, independent of analysis roles and
#'   observability. Each node may belong to one category. Small numbered marks
#'   inside stations identify categories in every style, including monochrome.
#'   Numbers follow group names in UTF-8 byte order, independent of input order.
#'   NULL inherits a reused layout's groups; `list()` clears them. No causal
#'   role, selection assumption or adjustment recommendation is inferred from
#'   a category name. Stored node positions/routes and variable label text stay
#'   unchanged; labels and the combined legend reflow on the drawing device.
#' @param node_group_colours Optional named character vector of station-outline
#'   colours, named by group. Fills, shapes and unobserved dashes are retained;
#'   route colours are unchanged. Monochrome style ignores these colours while
#'   retaining numbered marks. NULL inherits matching overrides from a reused
#'   layout; `character(0)` clears them. Categories need no colour overrides.
#' @param unadjusted TRUE explicitly selects an empty adjustment set, clearing
#'   inherited adjusted roles. Cannot be combined with a non-empty `adjusted`.
#' @param estimand Optional descriptive title, such as `"Total effect of X on Y"`.
#'   This labels the analyst's target; it does not check identification. Changing
#'   adjustment sets alone need not change the estimand, and adjusting for a
#'   mediator does not automatically identify a direct effect.
#'   When omitted, inherits the layout's label if exposure and outcome are
#'   unchanged. Supply a string to replace it or NULL to clear it. Changing
#'   exposure or outcome clears an omitted label to avoid naming a stale target.
#'   This also applies when inherited roles in the layout's graph change.
#' @param legend Show analysis-role and numbered-category legend entries. Adjustment
#'   views also show the selected set, or an explicit unadjusted subtitle.
#'   Title the role legend with `metro_style(legend_title = )` or
#'   `ggplot2::labs(shape = )`. The role legend and `edge_legend` use the
#'   shape and linetype scales, which layers added to the plot should not
#'   map. A shape scale added to the plot keeps the legend's labels unless it
#'   is given labels of its own, but only where metrodag draws the plot: in a
#'   patchwork composition, which patchwork draws, such a scale shows the
#'   keys' internal names, such as `"exposure"` and `".metro_group_1"`. Place
#'   the plot there with `patchwork::wrap_elements(full = as_metro_grob(p))`,
#'   or give the scale labels of its own. A shape guide replaces the legend's
#'   arrangement while the legend fits the figure; a legend too wide for the
#'   figure is arranged again as it would be without the guide. Shape scales
#'   that reorder or drop the roles, and a shape scale added together with a
#'   shape guide, are not supported.
#' @param edge_style Optional per-arrow appearance: a named list keyed
#'   `"from->to"` whose elements are lists with one value for any of
#'   `linetype`, `colour` (or `color`) and `width` (millimetres), for example
#'   `list("U->X" = list(linetype = "dotted"), "X->Y" = list(width = 0.8))`;
#'   or a data frame with `from` and `to` columns plus any of those columns,
#'   and no others. `NA`, or `NULL` in a list, keeps an arrow's own setting,
#'   and a data frame without rows styles no arrows.
#'   Spaces around the arrow in a key are ignored, so `"U -> X"` names the
#'   same arrow, unless the key names an arrow exactly as written, as for node
#'   names that begin or end with a space. A data frame names nodes exactly.
#'   Unknown edges are rejected. Styles describe assumptions about individual
#'   arrows and do not change layout, roles or causal checks. A layout reused
#'   from a plot does not keep them: give `edge_style` again when drawing from
#'   it. In [compare_metro_dags()], `edge_style` styles every panel.
#' @param edge_legend Optional legend entries for arrow conventions set with
#'   `edge_style`: a character vector of labels named by linetype, for example
#'   `c(dotted = "Assumed, uncertain")`.
#' @param rank_labels Optional character vector with one header per rank, such
#'   as survey waves, drawn above a horizontal drawing or left of a vertical
#'   one, between the drawing and any title or legend. An unnamed vector gives
#'   the headers in rank order. A named vector is matched to the ranks by name:
#'   names are the values supplied as `rank` to [metro_dag()],
#'   [layout_metro_dag()] or [compare_metro_dags()], as [as.character()] writes
#'   them, for example `c("0" = "Baseline", "1" = "Wave 1")`. For a layout
#'   computed without `rank`, names are the layer numbers in its `nodes$layer`
#'   column. Every drawn rank needs exactly one
#'   header. Ranks that hold only
#'   the hidden nodes of bidirected arcs get no header. Each rank must sit at
#'   one position, so disconnected components packed side by side need
#'   explicit `rank` values in [layout_metro_dag()]. Break long headers over
#'   lines with `"\n"`; [diagnose_metro_dag()] reports headers that overlap.
#' @param on_error What happens when the drawing device is too small to draw an
#'   arrow or keep stations apart: `"stop"` (the default) raises an error;
#'   `"warn"` draws what fits and warns, which suits small previews. Such a
#'   drawing is marked in one corner, for example "Incomplete: 2 arrows not
#'   drawn", so that it cannot pass for the complete figure.
#'   [save_metro_dag()] stops unless it is given `on_error = "warn"` too.
#'   In a patchwork composition that is printed, drawn from
#'   `ggplot2::ggplotGrob()`, or placed with [as_metro_grob()] inside another
#'   grob, a plot is drawn and marked that way whatever `on_error`, and
#'   warns (see [as_metro_grob()]).
#'   Text that runs off the page, such as a legend wider than a small
#'   preview, is drawn as it is: printing only warns about it, whatever
#'   `on_error`, and [save_metro_dag()] stops for it unless given
#'   `on_error = "warn"`, which writes it unmarked. The same holds for a
#'   label nearer another station than its own, for an arrow that touches a
#'   station it does not belong to, for text on an arrow that has no clear
#'   place, for characters that the device loses, and for a legend over the
#'   drawing. Printing a patchwork composition checks
#'   only the arrows and labels of its MetroDAG plots, except a plot placed
#'   with [as_metro_grob()], which checks all its own text and its legend.
#'   Check the composition's other text and its legends with
#'   [diagnose_metro_dag()] (see `text_bounds` and `legend_overlap` there).
#' @param row_spacing Vertical distance between the rows of the drawing,
#'   relative to the default of 1, which draws routes at 45 degrees. Labels
#'   in a narrow figure often lack room between its rows: `row_spacing = 1.5`
#'   draws the rows 1.5 times as far apart, so a left-to-right figure is
#'   taller at the same width and its diagonals are steeper. In a drawing
#'   that runs down or up, the rows are the ranks, and a value below 1 makes
#'   a tall figure shorter. Stations, arrowheads, labels and margins keep
#'   their size. The stored layout does not change, so a layout reused from
#'   a plot does not keep the spacing: give `row_spacing` again when drawing
#'   from it. [fit_metro_dag()] finds a spacing for a given figure width.
#' @param codes Draw a short code at each station and give the labels in a key
#'   below the drawing. This is for dense DAGs in narrow figures, where full
#'   labels meet arrows. TRUE uses the node names if all have at most four
#'   characters, and otherwise numbers in the order of the drawing. With
#'   `node_groups`, whose marks are numbers, it uses small letters in place
#'   of numbers. `"names"`, `"numbers"` or `"letters"` asks for one of the
#'   three. For codes of your own, give a vector named by node, such as
#'   `c(X = "PA", Y = "CVD")`; a node left out keeps its label. No two
#'   stations may have the same code, and a code may not be the label that
#'   another station keeps.
#'
#'   The key lists the codes in bold, in alphabetical or numerical order, with
#'   their labels. A node whose label is its code has no entry. The text of
#'   the key is that of the legend, so `ggplot2::theme(legend.text = )`
#'   changes both. The key wraps to the width of the figure, counts towards
#'   its automatic height and is drawn also with `legend = FALSE`. The
#'   "Adjusted for:" subtitle gives each label with its code, and the alt text
#'   gives the labels alone.
#'
#'   A plot that patchwork or `ggplot2::ggplotGrob()` draws has no key, so its
#'   stations keep their labels, with a warning. Place such a plot with
#'   `patchwork::wrap_elements(full = as_metro_grob(p))`. A layout reused from
#'   a plot does not keep the codes: give `codes` again when drawing from it.
#'   FALSE, the default, or NULL draws the labels. [fit_metro_dag()] draws
#'   codes only where wider rows and smaller labels do not make a figure fit.
#' @param edge_labels Optional text on arrows, such as path coefficients: a
#'   character vector named `"from->to"`, for example
#'   `c("X->M" = "0.42", "M->Y" = "0.31")`, or a data frame with the columns
#'   `from`, `to` and `label`; its other columns are ignored. Arrows are named
#'   as for `edge_style`, and unknown ones are rejected. An arrow that is left
#'   out, or whose text is `NA` or blank, has no text. Numbers have to be
#'   given as text, since only you know how many digits to show:
#'   `formatC(x, format = "f", digits = 2)` writes them and keeps the names of
#'   a vector. `"\n"` starts a new line.
#'
#'   A text stands on the line of its arrow, which stops on both sides of it,
#'   or beside the line where the line has no room for it. A sign, such as
#'   `"+"` or `"-"`, always stands beside it, as a minus on the line would look
#'   like a piece of it. Texts are drawn at 0.8 times `label_size`, but no
#'   smaller than 2.5 mm (7 points) unless the labels are. They are placed after
#'   the arrows, stations and labels, and move none of them. metrodag neither
#'   computes nor checks them, so say in the caption what they give.
#'
#'   In a narrow figure an arrow may have no place where its text is clear of
#'   everything else. [save_metro_dag()] then stops and names the arrow, and
#'   [diagnose_metro_dag()] reports it as `edge_label_room`. A wider figure,
#'   `row_spacing` or shorter text helps, and [fit_metro_dag()] looks for
#'   settings with which every text has room. A layout reused from a plot does
#'   not keep the texts: give `edge_labels` again when drawing from it. In
#'   [compare_metro_dags()], every panel has them, except a view that is given
#'   its own.
#' @param ... Text options: `fontface` (`"plain"`, `"bold"`, `"italic"` or
#'   `"bold.italic"`, or a number from 1 to 4), `lineheight` (a positive
#'   number, default 1.05) and `colour` (or `color`; default the style's
#'   `text_colour`). They are checked when the plot is made; `NULL` keeps the
#'   default.
#' @return A ggplot object, with geometry in `metrodag_layout` and selected
#'   analysis annotations in `metrodag_analysis`. With `codes`,
#'   `metrodag_codes` holds the key as a data frame with the columns `node`,
#'   `code` and `label`. Standard ggplot titles and
#'   themes can be added. Annotations wrap to the drawing device width, and
#'   label placement respects the plot margins. A device too small to keep
#'   routes clear of unrelated stations produces an informative error.
#'   Identity and reverse position scales are supported. Nonlinear position
#'   scales are rejected; use direction to choose the layout orientation.
#'   Creating or printing a plot registers the completed MetroDAG plot as
#'   ggplot2's last plot, so `ggsave()` without `plot` retains its rendering.
#'   Coordinate and scale limits must retain all stations, routes and arrowheads;
#'   clipping away part of the graph produces an error at draw time.
#'   The plot has an alt text (`ggplot2::labs(alt = )`), which
#'   `ggplot2::get_alt_text()` returns. It gives the numbers of variables and
#'   arrows, the roles of the analysis, by display label, and the text on
#'   arrows, and infers nothing; at most five variables are named for each
#'   role, and at most five arrows. Add
#'   `ggplot2::labs(alt = ...)` to replace it. From version 1.53 on, knitr
#'   uses it for a plot that a chunk shows without `print()`. With `print()`
#'   or an earlier knitr, and in `shiny::renderPlot()`, pass it on: in R
#'   Markdown as the chunk option `fig.alt`, and in Shiny as
#'   `renderPlot(..., alt = ggplot2::get_alt_text(p))`. For a patchwork
#'   composition, `ggplot2::get_alt_text()` returns the text of its last plot
#'   only, and `""` when that plot is placed with
#'   `patchwork::wrap_elements()`, as in
#'   `wrap_elements(full = as_metro_grob(p))`. Give such a composition a text
#'   with `+ ggplot2::labs(alt = ggplot2::get_alt_text(p))`, or pass one on
#'   as above.
#' @family functions to create and draw a DAG
#' @examples
#' layout <- layout_metro_dag(metrodag_examples("causal"))
#' plot_metro_dag(layout, exposure = "X", outcome = "Y", unobserved = "U")
#'
#' # Short codes at the stations, with their labels in a key
#' plot_metro_dag(layout, style = "monochrome", codes = TRUE, labels = c(
#'   U = "Childhood circumstances", C = "Educational attainment",
#'   S = "Smoking history", X = "Physical activity",
#'   M = "Systolic blood pressure", Y = "Cardiovascular disease"))
#'
#' # Text on arrows
#' chain <- layout_metro_dag(metrodag_examples("chain"))
#' plot_metro_dag(chain, edge_labels = c("A->B" = "0.42", "B->C" = "0.31"))
#' @export
plot_metro_dag <- function(layout, labels = TRUE, arrows = TRUE, node_size = 3,
  line_width = 0.45, label_size = 3.2, palette = NULL,
  background = "white", style = "publication", label_wrap = 24, family = "sans",
  exposure = NULL, outcome = NULL, adjusted = NULL, unobserved = NULL,
  unadjusted = FALSE, estimand = NULL, legend = TRUE, label_nudge = NULL,
  node_groups = NULL, node_group_colours = NULL, edge_style = NULL,
  selected = NULL, edge_legend = NULL, rank_labels = NULL, on_error = "stop",
  row_spacing = 1, codes = FALSE, edge_labels = NULL, ...) {
  .assert_metro_layout(layout)
  .metro_check_arguments(sys.call(), names(formals(sys.function())), "plot_metro_dag()", parent.frame(),
    titles = FALSE)
  .assert_flag(legend, "legend")
  on_error <- .assert_scalar_choice(on_error, c("stop", "warn"), "on_error")
  previous <- layout$analysis
  inherit_estimand <- missing(estimand)
  if (inherit_estimand) estimand <- NULL
  layout <- .metro_store_labels(layout, labels)
  shown <- .display_labels(layout$graph, labels, NULL)
  layout <- .annotate_metro_layout(layout, exposure, outcome, adjusted,
    unobserved, unadjusted, estimand, selected)
  layout <- .annotate_node_groups(layout, node_groups, node_group_colours)
  if (inherit_estimand && setequal(layout$analysis$exposure, previous$exposure) &&
      setequal(layout$analysis$outcome, previous$outcome)) {
    estimand <- previous$estimand
    .assert_estimand(estimand)
    layout$analysis["estimand"] <- list(estimand)
  }
  for (key in c("node_size", "line_width", "label_size", "row_spacing"))
    .assert_number(get(key), key, strict = TRUE)
  .assert_flag(arrows, "arrows")
  style <- .as_metro_style(style)
  if (is.null(palette)) palette <- style$palette
  if (!is.character(palette) || !length(palette) || anyNA(palette))
    stop("`palette` must be a non-empty character vector.", call. = FALSE)
  if (!is.character(background) || length(background) != 1L || is.na(background))
    stop("`background` must be a single colour.", call. = FALSE)
  tryCatch(grDevices::col2rgb(c(palette, background)), error = function(e)
    stop("`palette` and `background` must contain valid colours.", call. = FALSE))
  if (!is.character(family) || length(family) != 1L || is.na(family))
    stop("`family` must be a single font family.", call. = FALSE)
  .metro_check_family(family)
  if (!is.null(label_wrap)) .assert_number(label_wrap, "label_wrap", minimum = 1, integer = TRUE)
  text_options <- list(...)
  unknown <- setdiff(names(text_options), c("fontface", "lineheight", "colour", "color"))
  if (length(text_options) && (is.null(names(text_options)) || any(!nzchar(names(text_options)))))
    stop("Text options in `...` must be named: fontface, lineheight and colour. Use `labels` for display text.", call. = FALSE)
  if (length(unknown)) .metro_unknown_arguments(unknown, "plot_metro_dag()",
    c(names(formals(sys.function())), "fontface", "lineheight", "colour"))
  colour_name <- if (!is.null(text_options$color)) "color" else "colour"
  if (!is.null(text_options$color)) text_options$colour <- text_options$color
  text_options$color <- NULL
  # A NULL text option keeps its default.
  text_options <- Filter(Negate(is.null), text_options)
  text_options <- utils::modifyList(list(fontface = "plain", lineheight = 1.05, colour = style$text_colour), text_options)
  .metro_check_text_options(text_options, colour_name)
  nodes <- layout$nodes
  node_ids <- .assert_layout_nodes(layout)
  .assert_layout_edges(layout)
  .assert_layout_geometry(layout)
  # Keep the original text until the drawing device is known. An automatic
  # break made here would become a hard break during the device-size reflow.
  nodes$label <- shown[node_ids]
  # Nodes created for bidirected arcs carry no variable name of their own.
  nodes$label[nodes$node %in% .metro_hidden_nodes(layout$graph)] <- ""
  coded <- .metro_codes(codes, layout, labels, shown)
  if (!is.null(coded)) nodes$code <- coded$code[match(nodes$node, coded$node)]
  nudges <- .metro_label_nudges(label_nudge, nodes$node, layout$graph)
  role <- igraph::vertex_attr(layout$graph, "role")
  if (is.null(role)) role <- rep("observed", nrow(nodes))
  role[is.na(role) | !role %in% c("observed", "exposure", "outcome", "adjusted", "unobserved", "selected")] <- "observed"
  nodes$role <- role[node_ids]
  role <- nodes$role
  node_style <- .metro_node_style(role, background, style)
  nodes[, c("colour", "fill", "shape", "marker")] <- node_style[, c("colour", "fill", "shape", "marker")]
  if (style$preset == "metro") {
    # Observed and unobserved stations take the colour of their path. Exposure,
    # outcome, adjusted and selected stations keep the colours of their legend
    # keys, so that no path colour is read as a role.
    on_path <- role %in% c("observed", "unobserved")
    nodes$colour[on_path] <- rep_len(palette, max(nodes$path))[nodes$path[on_path]]
  }
  if (length(layout$node_groups)) {
    membership <- .metro_group_membership(layout, nodes$node)
    nodes$group_mark <- ifelse(is.na(membership), "", as.character(membership))
    if (style$preset != "monochrome" && length(layout$node_group_colours)) {
      colours <- layout$node_group_colours[names(layout$node_groups)[membership]]
      use <- !is.na(colours)
      nodes$colour[use] <- colours[use]
    }
  }
  e <- layout$edges
  e$colour <- if (style$preset == "metro") rep_len(palette, max(nodes$path))[
    nodes$path[match(e$from, nodes$node)]] else rep(style$edge_colour, nrow(e))
  e$linetype <- ifelse(nodes$role[match(e$from, nodes$node)] == "unobserved", "dashed", "solid")
  e$width <- rep(line_width, nrow(e))
  # Resolve `edge_style` keys against the drawn arrows once; the plot records
  # the resolved table.
  edge_table <- .metro_edge_style_table(edge_style, e)
  e <- .metro_apply_edge_style(e, edge_table)
  edge_text <- .metro_edge_label_table(edge_labels, e)
  if (!is.null(edge_text)) e$label <- .metro_edge_texts(e, edge_text)
  config <- list(node_size = node_size, line_width = line_width, label_size = label_size,
    family = family, background = background, arrows = arrows, text_options = text_options,
    label_wrap = label_wrap, label_nudge = nudges, style = style)
  headers <- .metro_rank_headers(layout, rank_labels)
  if (!is.null(headers)) config$rank_header <- list(side = headers$side, axis = headers$axis)
  config$on_error <- on_error
  # Label room when the panel is drawn outside the MetroDAG print path, for
  # example by ggplotGrob() or patchwork: the plot's own default margins.
  config$label_margin_default <- grid::unit(rep(5, 4L), "mm")
  limits <- .metro_drawing_limits(nodes, e)
  room <- .metro_drawing_room(limits, layout$direction, row_spacing)
  config$row_spacing <- row_spacing
  # Horizontal drawings may be advised to spread their rows, if they have
  # several (.metro_wider_rows()).
  config$rows <- layout$direction %in% c("left", "right") && diff(range(limits$y)) > 0
  p <- ggplot2::ggplot(limits, ggplot2::aes(x = x, y = y)) +
    ggplot2::geom_blank() +
    ggplot2::layer(geom = .GeomMetroDag, stat = "identity", position = "identity",
      data = nodes, mapping = ggplot2::aes(x = x, y = y), inherit.aes = FALSE,
      params = list(nodes = nodes, edges = e, config = config,
        headers = if (is.null(headers)) NULL else headers$data)) +
    do.call(ggplot2::scale_x_continuous, c(list(expand = room$expand[[1L]]), .metro_header_scale(headers, "x"))) +
    do.call(ggplot2::scale_y_continuous, c(list(expand = room$expand[[2L]]), .metro_header_scale(headers, "y"))) +
    ggplot2::coord_equal(ratio = row_spacing, clip = "off") +
    ggplot2::theme_void(base_size = 9, base_family = family) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = background, colour = NA),
      panel.background = ggplot2::element_rect(fill = background, colour = NA),
      plot.margin = ggplot2::margin(5, 5, 5, 5, unit = "mm"),
      plot.title = ggplot2::element_text(face = "bold", size = 11, margin = ggplot2::margin(b = 8)),
      plot.subtitle = ggplot2::element_text(colour = "#58636D", size = 9, margin = ggplot2::margin(b = 8)))
  if (!is.null(headers)) p <- p + .metro_rank_header_theme(headers$side, family,
    label_size * 72.27 / 25.4, text_options$colour, text_options$lineheight)
  subtitle <- .metro_analysis_subtitle(layout, coded)
  title <- estimand
  # The alt text is never drawn; a later ggplot2::labs(alt = ) replaces it.
  p <- p + ggplot2::labs(title = title, subtitle = subtitle, alt = .metro_alt_text(layout, edge_text))
  # The key of the codes has the text of the legend's entries.
  if (!is.null(coded)) p <- p + ggplot2::theme(legend.text = ggplot2::element_text(size = 8))
  if (legend) p <- .metro_role_legend(p, layout, background, style)
  if (legend) p <- .metro_edge_legend(p, edge_legend, style, line_width)
  lines <- function(x) if (is.null(x)) 0L else length(strsplit(x, "\n", fixed = TRUE)[[1L]])
  legend_rows <- sum(c(attr(p, "metrodag_legend_rows"), attr(p, "metrodag_edge_legend_rows")))
  if (!legend_rows) legend_rows <- NULL
  attr(p, "metrodag_annotation_height") <- 6 * lines(title) + 5 * lines(subtitle) +
    if (is.null(legend_rows) || !style$legend_position %in% c("bottom", "top")) 0 else 4 * legend_rows + 6
  attr(p, "metrodag_layout") <- layout
  attr(p, "metrodag_analysis") <- layout$analysis
  attr(p, "metrodag_style") <- style
  if (!is.null(edge_table)) attr(p, "metrodag_edge_style") <- edge_table
  if (length(layout$node_groups)) attr(p, "metrodag_node_groups") <- layout$node_groups
  if (!is.null(coded)) attr(p, "metrodag_codes") <- coded
  attr(p, "metrodag_extent") <- room$extent
  class(p) <- c("metrodag_plot", class(p))
  ggplot2::set_last_plot(p)
  p
}

# The points that the drawing of the stations `nodes` and the routes `edges`
# reaches, in grid units: the panel is trained on them. They include the
# waypoints of routes that leave the extent of the stations, but not the
# labels, which are placed when the plot is drawn.
.metro_drawing_limits <- function(nodes, edges) rbind(nodes[, c("x", "y")], edges[, c("x", "y")],
  data.frame(x = edges$xend, y = edges$yend))

# The room around a drawing that reaches `limits` and runs in `direction`,
# with its rows `row_spacing` times as far apart as by default: the
# expansions of its x and y scales (`expand`), and its width and height in
# grid units with them (`extent`). Labels have room at the ends of the causal
# direction, with less empty space on its sides.
.metro_drawing_room <- function(limits, direction, row_spacing) {
  padding <- c(5, 5)
  side <- if (direction %in% c("left", "right")) 2L else 1L
  # Thin drawings, such as chains and single stations, have the same room on
  # all sides. Beside a horizontal one it is fitted to the labels once the
  # width of the figure is known (.metro_fit_padding()). A vertical one keeps
  # it: with less room beside it, the figure would be taller.
  thin <- diff(range(limits[[c("x", "y")[side]]])) < 4
  if (!thin) padding[side] <- 2
  # Rows are spread by the aspect ratio of the coordinates, so the layout, its
  # metrics and its 45-degree grid stay as they are. Only the distances
  # between rows change: the padding above and below them keeps its size.
  padding[2L] <- padding[2L] / row_spacing
  expand <- lapply(padding, function(units) ggplot2::expansion(mult = 0, add = units))
  if (thin && side == 2L)
    attr(expand[[2L]], "metrodag_side") <- list(most = padding[2L], row_spacing = row_spacing)
  list(expand = expand,
    extent = (c(diff(range(limits$x)), diff(range(limits$y))) + 2 * padding) * c(1, row_spacing))
}

# Generic font families, which each device maps to a font of its own.
.metro_generic_families <- c("", "sans", "serif", "mono", "symbol")

# The font that the optional 'systemfonts' package resolves the name `family`
# to, as a data frame with its `family` and `style`. A name it cannot find
# resolves to a default font. Tests replace this function to check
# .metro_check_family() with the fonts of any system.
.metro_resolve_font <- function(family) systemfonts::font_info(family = family)[c("family", "style")]

# Warn when `family` names a font that the optional 'systemfonts' package
# cannot find: devices would draw the text in another font without saying so.
# A name counts as found when systemfonts resolves it to a font of that
# family, or of that family and style (a system may resolve "Arial Black" to
# the Black style of Arial), or when it is registered with systemfonts. Being
# listed by systemfonts::system_fonts() is not enough. On Windows, Cairo,
# ragg and svglite all draw "Arial Black", "Segoe UI Semibold" and "Courier",
# a bitmap font, in Arial, as systemfonts resolves them there. PostScript
# names such as "Helvetica" and "Times" are checked too: on Windows,
# systemfonts resolves them to Arial, and on Linux to a substitute such as
# Nimbus Sans. The warning names the font that systemfonts finds instead, so
# the reader can judge the substitute. Generic families are not checked, and
# nothing is checked without systemfonts. The warning has its own class, so
# that compare_metro_dags() gives it once.
.metro_check_family <- function(family) {
  if (family %in% .metro_generic_families || !requireNamespace("systemfonts", quietly = TRUE))
    return(invisible(TRUE))
  font <- NULL
  known <- tryCatch({
    font <- .metro_resolve_font(family)
    c(font$family, paste(font$family, font$style), systemfonts::registry_fonts()$family)
  }, error = function(e) NULL)
  if (is.null(known) || tolower(family) %in% tolower(known)) return(invisible(TRUE))
  found <- font$family[!is.na(font$family) & nzchar(font$family)]
  instead <- if (length(found)) sprintf("; it finds \"%s\" instead", found[1L]) else ""
  warning(structure(class = c("metrodag_font_warning", "warning", "condition"), list(message = sprintf(
    paste0("`family` \"%s\" is not a font that the 'systemfonts' package can find%s, so devices may ",
      "draw the text in another font. Check the name, or use \"sans\", \"serif\" or \"mono\"."),
    family, instead), call = NULL)))
  invisible(FALSE)
}

# The text options of plot_metro_dag(), checked when the plot is made rather
# than when it is drawn. `colour` is the name the caller gave the colour.
.metro_check_text_options <- function(options, colour = "colour") {
  faces <- c("plain", "bold", "italic", "bold.italic")
  face <- options$fontface
  if (length(face) != 1L || !(is.character(face) && face %in% faces || is.numeric(face) && face %in% 1:4))
    stop(sprintf("`fontface` must be one of: %s, or a number from 1 to 4.", paste(faces, collapse = ", ")),
      call. = FALSE)
  .assert_number(options$lineheight, "lineheight", strict = TRUE)
  value <- options$colour
  if (length(value) != 1L || !(is.character(value) || is.numeric(value)) || is.na(value) ||
      inherits(tryCatch(grDevices::col2rgb(value), error = function(e) e), "error"))
    stop(sprintf("`%s` must be one valid colour, such as \"black\" or \"#24292E\".", colour), call. = FALSE)
  invisible(TRUE)
}

# Layout settings cannot change when an existing layout is drawn. Name them,
# and any other unrecognised argument, instead of a generic message.
.metro_layout_arguments <- c("direction", "rank", "layering", "ordering", "sweeps", "align", "bidirected",
  "like")

# Names written for an argument, by the arguments they stand for, in order of
# preference. A name is suggested only where its argument is taken.
.metro_argument_synonyms <- list(latent = "unobserved", unmeasured = "unobserved",
  exposures = "exposure", treatment = "exposure", outcomes = "outcome", response = "outcome",
  adjustment = "adjusted", adjustment_set = "adjusted", covariates = "adjusted",
  selection = "selected", linewidth = c("line_width", "width"), lwd = c("line_width", "width"),
  lty = "linetype", fontsize = "label_size", font_size = "label_size", fontfamily = "family",
  font_family = "family", groups = "node_groups", layout = "graph", arrow_labels = "edge_labels",
  coefficients = "edge_labels", estimates = "edge_labels")

# Stop for the argument names `unknown`, which `where` does not take, saying
# what each most likely stands for (.metro_argument_hint()). `known` are the
# names that `where` takes and `views` those that compare_metro_dags() takes
# in its views. Where a name has no such hint, say what `...` takes.
.metro_unknown_arguments <- function(unknown, where, known = character(), views = character()) {
  layout <- if (identical(where, "plot_metro_dag()")) intersect(unknown, .metro_layout_arguments)
  if (length(layout)) stop(sprintf(paste0("%s draws a computed layout, so it cannot take %s. ",
    "Pass %s to metro_dag() with a graph, or compute the layout with layout_metro_dag()."),
    where, paste0("`", layout, "`", collapse = ", "), if (length(layout) == 1L) "it" else "them"),
    call. = FALSE)
  hints <- vapply(unknown, .metro_argument_hint, character(1), known = known, views = views,
    alone = length(unknown) == 1L, USE.NAMES = FALSE)
  plain <- !nzchar(hints) & !unknown %in% c("title", "subtitle", "caption")
  dots <- if (!any(plain)) "" else switch(where,
    "metro_dag()" = , "plot_metro_dag()" = " Text options in `...` are fontface, lineheight and colour.",
    "compare_metro_dags()" = sprintf(" `...` takes layout arguments (%s) and arguments of plot_metro_dag().",
      paste(setdiff(.metro_layout_arguments, "direction"), collapse = ", ")),
    "")
  stop(sprintf("Unknown argument%s to %s: %s.%s%s%s",
    if (length(unknown) == 1L) "" else "s", where, paste0("`", unknown, "`", collapse = ", "),
    paste(c("", hints[nzchar(hints)]), collapse = " "), dots, .metro_labs_hint(unknown, where)),
    call. = FALSE)
}

# What `name`, an argument name not among `known`, most likely stands for: an
# argument it is a synonym of, the name spelt with "colour", a metro_style()
# setting (where `known` includes `style`), the one name it abbreviates, or a
# name within a few typing errors; "" if nothing is close. Names in `views`
# belong in the views of compare_metro_dags(). Unless `alone`, other names
# are reported with this one, and the hint names it.
.metro_argument_hint <- function(name, known, views = character(), alone = TRUE) {
  if (name %in% c("title", "subtitle", "caption")) return("")
  # The text option `color` is accepted, but never suggested.
  known <- setdiff(known, c("...", "color"))
  taken <- unique(c(known, views))
  style <- if ("style" %in% known) setdiff(names(formals(metro_style)), c(taken, "...")) else character()
  ask <- if (alone) "Did you mean" else sprintf("For `%s`, did you mean", name)
  suggest <- function(target, note = "") {
    if (target %in% style) return(sprintf("%s the metro_style() setting `%s`?%s Use style = metro_style(%s = ...).",
      ask, target, note, target))
    sprintf("%s `%s`?%s%s", ask, target, note,
      if (target %in% setdiff(views, known)) " It belongs in `views`." else "")
  }
  synonym <- intersect(.metro_argument_synonyms[[name]], taken)
  if (length(synonym)) return(suggest(synonym[1L]))
  british <- gsub("color", "colour", name, fixed = TRUE)
  if (british != name && british %in% c(taken, style))
    return(suggest(british, " Argument names spell \"colour\" with a u."))
  if (name %in% style)
    return(sprintf("`%s` is a metro_style() setting: use style = metro_style(%s = ...).", name, name))
  candidates <- c(taken, style)
  started <- if (nchar(name) > 1L) candidates[startsWith(candidates, name)] else character()
  if (length(started) == 1L) return(suggest(started))
  if (length(started)) return(sprintf("`%s` abbreviates more than one argument (%s); give the name in full.",
    name, .metro_quote_list(started)))
  if (!length(candidates)) return("")
  distance <- drop(utils::adist(name, candidates))
  best <- which.min(distance)
  if (distance[best] <= max(1, nchar(name) %/% 4L)) suggest(candidates[best]) else ""
}

# For functions that take `...` only to report what it catches: an unknown
# argument is named with a suggestion, instead of R's "unused argument".
.metro_check_dots <- function(dots, where, known) {
  if (!length(dots)) return(invisible(TRUE))
  given <- names(dots)
  if (is.null(given) || anyNA(given) || any(!nzchar(given)))
    stop(sprintf("Too many unnamed arguments to %s; give arguments by name.", where), call. = FALSE)
  .metro_unknown_arguments(given, where, known)
}

# Titles are set with `estimand` or ggplot2::labs(), not as plot arguments.
# Every unknown-argument message from .metro_unknown_arguments() ends with
# this hint; a comparison's panel titles come from its views instead.
.metro_labs_hint <- function(unknown, where = NULL) {
  key <- intersect(c("title", "subtitle", "caption"), unknown)
  if (!length(key)) return("")
  if (identical(where, "compare_metro_dags()")) return(sprintf(paste(
    " Panel titles are the names of `views` or each view's `estimand`.",
    "To change one panel, add ggplot2::labs(%s = ...) to it in the result's `plots`."), key[[1L]]))
  sprintf(" Set the title with `estimand`, or add ggplot2::labs(%s = ...) to the plot.", key[[1L]])
}

# R matches abbreviated argument names; `rank =` would silently become
# `rank_labels =`. Require exact names for every argument.
# `envir` is the caller's frame: names passed on through its `...` (as by
# plot() and autoplot() methods) are checked too.
# No entry point takes `title`, `subtitle` or `caption`, so these are reported
# here, with the hint on how to set them, unless the caller checks every name
# in its `...` itself and so reports them with any other unknown names
# (`titles = FALSE`).
.metro_check_arguments <- function(call, formal_names, where, envir = NULL, titles = TRUE) {
  parts <- as.list(call)[-1L]
  typed <- names(parts)
  if (is.null(typed)) typed <- rep("", length(parts))
  if (!is.null(envir) && any(vapply(parts, identical, logical(1), quote(...)))) {
    dots <- tryCatch(names(eval(quote(substitute(list(...))), envir))[-1L], error = function(e) NULL)
    typed <- c(typed, dots)
  }
  typed <- typed[!is.na(typed) & nzchar(typed)]
  partial <- typed[!typed %in% formal_names]
  partial <- partial[vapply(partial, function(name) any(startsWith(formal_names, name)), logical(1))]
  if (titles) partial <- union(partial, setdiff(intersect(typed, c("title", "subtitle", "caption")), formal_names))
  if (length(partial)) .metro_unknown_arguments(partial, where, formal_names)
  invisible(TRUE)
}

# Scale arguments that draw rank headers as axis labels on one axis and no
# breaks on the other.
.metro_header_scale <- function(headers, axis) {
  if (is.null(headers)) return(list())
  if (headers$axis != axis) return(list(breaks = NULL))
  list(breaks = headers$breaks, labels = headers$labels,
    position = if (axis == "x") "top" else "left")
}

.metro_label_nudges <- function(value, nodes, graph) {
  result <- matrix(0, length(nodes), 2L, dimnames = list(nodes, c("dx", "dy")))
  if (is.null(value) || (is.list(value) && !length(value))) return(result)
  if (!is.list(value) || is.null(names(value)))
    stop("`label_nudge` must be a named list of c(dx, dy) offsets in millimetres, for example list(C = c(0, 2)).", call. = FALSE)
  keys <- names(value)
  if (anyNA(keys) || any(!nzchar(keys)))
    stop("Every `label_nudge` offset needs a node name, for example list(C = c(0, 2)).", call. = FALSE)
  if (anyDuplicated(keys))
    stop(sprintf("`label_nudge` names %s more than once.", .metro_quote_list(keys[duplicated(keys)])), call. = FALSE)
  unknown <- setdiff(keys, nodes)
  if (length(unknown)) .metro_unknown_nodes("`label_nudge`", unknown, graph)
  bad <- keys[!vapply(value, function(z) is.numeric(z) && length(z) == 2L && all(is.finite(z)), logical(1))]
  if (length(bad))
    stop(sprintf("`label_nudge` for %s must be two finite numbers c(dx, dy) in millimetres.",
      .metro_quote_list(bad)), call. = FALSE)
  for (node in keys) result[node, ] <- value[[node]]
  result
}

# Display labels travel with the layout, as roles and the estimand do: a
# supplied vector is stored, resolved and unwrapped, as the graph's "label"
# attribute, so a reused layout keeps it. TRUE and FALSE leave the layout as
# it is.
.metro_store_labels <- function(layout, labels) {
  if (is.logical(labels) && length(labels) == 1L && !is.na(labels)) return(layout)
  layout$graph <- igraph::set_vertex_attr(layout$graph, "label",
    value = .display_labels(layout$graph, labels, NULL))
  layout
}

.display_labels <- function(graph, labels, wrap) {
  # A factor read from a node table keeps its names, as roles accept factors.
  if (is.factor(labels)) labels <- stats::setNames(as.character(labels), names(labels))
  nm <- igraph::V(graph)$name
  if (identical(labels, FALSE)) return(rep("", length(nm)))
  # A named vector overrides only the nodes it names; the others keep their
  # vertex `label` attribute, as with `labels = TRUE`.
  value <- igraph::vertex_attr(graph, "label")
  value <- if (is.null(value)) nm else as.character(value)
  value[is.na(value)] <- nm[is.na(value)]
  if (!identical(labels, TRUE)) {
    .metro_check_labels(labels, graph)
    value[match(names(labels), nm)] <- unname(labels)
  }
  if (!is.null(wrap)) value <- vapply(value, .metro_wrap_label,
    character(1), width = wrap, USE.NAMES = FALSE)
  value
}

# What the value `x` of an argument that takes text is instead, as messages
# name it.
.metro_kind_of <- function(x) {
  if (is.null(x)) return("NULL")
  if (identical(x, NA)) return("NA")
  if (is.list(x)) return("a list")
  if (!is.atomic(x) || !is.null(attr(x, "class"))) return(sprintf("an object of class `%s`", class(x)[[1L]]))
  type <- if (is.numeric(x)) "numeric" else typeof(x)
  sprintf("%s %s vector", if (grepl("^[aeiou]", type)) "an" else "a", type)
}

# Say exactly what is wrong with a `labels` vector, naming the entries at fault.
.metro_check_labels <- function(labels, graph) {
  if (!is.character(labels))
    stop(sprintf("`labels` must be TRUE, FALSE or a character vector named by node, not %s.",
      .metro_kind_of(labels)), call. = FALSE)
  keys <- names(labels)
  if (is.null(keys))
    stop(paste0("`labels` must be named by node, for example c(X = \"Exposure\").",
      .metro_node_hint(.metro_visible_nodes(graph))), call. = FALSE)
  if (anyNA(keys) || any(!nzchar(keys)))
    stop(sprintf("`labels` has %s without a node name.",
      .metro_quote_list(labels[is.na(keys) | !nzchar(keys)])), call. = FALSE)
  if (anyNA(labels))
    stop(sprintf("`labels` has a missing value for %s; give a label or leave the node out.",
      .metro_quote_list(keys[is.na(labels)])), call. = FALSE)
  if (anyDuplicated(keys))
    stop(sprintf("`labels` names %s more than once.", .metro_quote_list(keys[duplicated(keys)])), call. = FALSE)
  unknown <- setdiff(keys, igraph::V(graph)$name)
  if (length(unknown)) .metro_unknown_nodes("`labels`", unknown, graph)
  invisible(TRUE)
}

# strwrap() preserves whole words. A word somewhat longer than the line stays
# whole, since a long word reads better than a broken one and the device-size
# pass (.metro_wrap_text) still splits anything that cannot fit at all.
# Identifiers break after separators such as "_" or "."; only tokens without
# separators that are more than twice the line length are cut by characters.
# A line without spaces, such as a DAGitty name, also breaks at camelCase
# boundaries unless `camel` is FALSE. Lines with spaces are prose, where a
# capital inside a word (iPhone, McDonald) is not a boundary.
.metro_wrap_label <- function(label, width, camel = TRUE) {
  if (!nzchar(label)) return("")
  paste(vapply(strsplit(label, "\n", fixed = TRUE)[[1L]], function(line) {
    wrapped <- strwrap(line, width = width)
    lines <- unlist(lapply(wrapped, .metro_split_identifier, width = width,
      camel = camel && !grepl("[[:space:]]", line)), use.names = FALSE)
    paste(.metro_numeric_orphans(lines, function(s) nchar(s) <= width), collapse = "\n")
  }, character(1)), collapse = "\n")
}

# The characters that a label may have on a line in a panel `panel` mm wide:
# a single-column figure should not have the line lengths of a wide one.
.metro_label_characters <- function(cfg, panel)
  min(cfg$label_wrap, max(12L, floor(panel / (cfg$label_size * 3.5))))

# Word starts inside an identifier: a capital after a lowercase letter that
# follows a letter or digit ("intraGame", "HbA1cBaseline") or after a number
# that follows a letter ("Covid19Severity"). A number stays with the letters
# before it and lowercase letters after it ("Wave2ndDose", "Dose10mg"), so a
# break never leaves an ordinal, a unit or a leading number ("3DPrinted") on
# a line of its own; a single leading lowercase letter ("iPhone", "eGFR")
# starts no part. A match consumes the capital, so a second pass finds a
# boundary right after a two-letter part ("abCdEf").
.metro_camel_parts <- function(token) {
  pattern <- "([[:alnum:]][[:lower:]]|[[:alpha:]][[:digit:]]+)([[:upper:]])"
  marked <- gsub(pattern, "\\1\001\\2", gsub(pattern, "\\1\001\\2", token))
  strsplit(marked, "\001", fixed = TRUE)[[1L]]
}

# The parts of an identifier between which a line may break: after its
# separators, such as "_" or ".", and, with `camel`, at its word starts.
.metro_identifier_parts <- function(piece, camel = FALSE) {
  parts <- regmatches(piece, gregexpr("[_./-]*[^_./-]+[_./-]*", piece))[[1L]]
  if (camel) parts <- unlist(lapply(parts, .metro_camel_parts), use.names = FALSE)
  if (identical(paste(parts, collapse = ""), piece)) parts else piece
}

.metro_split_identifier <- function(piece, width, camel = FALSE) {
  if (!nzchar(piece) || nchar(piece) <= width || grepl(" ", piece, fixed = TRUE)) return(piece)
  cut <- function(token) {
    if (nchar(token) <= 2L * width) return(token)
    starts <- seq.int(1L, nchar(token), by = width)
    substring(token, starts, pmin(starts + width - 1L, nchar(token)))
  }
  parts <- .metro_identifier_parts(piece, camel)
  if (length(parts) > 1L) {
    lines <- character(); current <- ""
    for (part in parts) {
      if (nchar(part) > 2L * width) {
        # A very long part is cut like a token without separators, starting
        # on the current line.
        room <- max(0L, width - nchar(current))
        current <- paste0(current, substr(part, 1L, room))
        rest <- substring(part, room + 1L)
        while (nzchar(rest)) {
          lines <- c(lines, current)
          current <- substr(rest, 1L, width); rest <- substring(rest, width + 1L)
        }
      } else if (nzchar(current) && nchar(current) + nchar(part) > width) {
        lines <- c(lines, current); current <- part
      } else current <- paste0(current, part)
    }
    return(c(lines[nzchar(lines)], current))
  }
  cut(piece)
}

# Rebalance only breaks introduced within one original line. Keep a solitary
# number with the preceding word when that pair fits, without changing tokens
# or crossing an intentional newline. This is text formatting, not node identity.
.metro_numeric_orphans <- function(lines, fits) {
  if (length(lines) < 2L) return(lines)
  for (i in seq.int(2L, length(lines))) {
    if (!grepl("^[+-]?[[:digit:]]+([.][[:digit:]]+)?%?$", lines[i]) ||
        !grepl(" ", lines[i - 1L], fixed = TRUE)) next
    word <- sub(".* ", "", lines[i - 1L])
    candidate <- paste(word, lines[i])
    if (!fits(candidate)) next
    lines[i - 1L] <- sub(" [^ ]+$", "", lines[i - 1L])
    lines[i] <- candidate
  }
  lines
}

.GeomMetroDag <- ggplot2::ggproto("GeomMetroDag", ggplot2::Geom,
  required_aes = c("x", "y"),
  # Geometry lives in parameters. Censored training coordinates must not
  # suppress this layer, even when limits exclude every station: its drawing
  # method still needs to report the lost geometry.
  handle_na = function(data, params) data,
  draw_panel = function(data, panel_params, coord, nodes, edges, config, headers = NULL) {
    if (!coord$is_linear()) stop("MetroDAG requires linear coordinates.", call. = FALSE)
    # Geom parameters bypass ggplot's scale transformation of layer data.
    # Transform both endpoints explicitly before the coordinate system runs.
    for (axis in c("x", "y")) {
      panel_axis <- if (inherits(coord, "CoordFlip")) if (axis == "x") "y" else "x" else axis
      scale <- panel_params[[panel_axis]]$scale
      transformation <- if (is.function(scale$get_transformation)) scale$get_transformation() else scale$trans
      if (is.null(transformation$name) || !transformation$name %in% c("identity", "reverse"))
        stop("MetroDAG supports identity and reverse position scales only; use direction to change orientation.", call. = FALSE)
      nodes[[axis]] <- scale$transform(nodes[[axis]])
      if (!is.null(headers)) headers[[axis]] <- scale$transform(headers[[axis]])
      edges[[axis]] <- scale$transform(edges[[axis]])
      edges[[paste0(axis, "end")]] <- scale$transform(edges[[paste0(axis, "end")]])
    }
    config$clip <- coord$clip
    # Coordinates added to the plot replace the ones that `row_spacing` set.
    if (!identical(as.numeric(coord$ratio), as.numeric(config$row_spacing))) config$rows <- FALSE
    config$flipped <- inherits(coord, "CoordFlip")
    grid::gTree(nodes = coord$transform(nodes, panel_params),
      edges = coord$transform(edges, panel_params), config = config,
      headers = if (is.null(headers)) NULL else coord$transform(headers, panel_params),
      cl = "metrodag_grob")
  },
  draw_key = ggplot2::draw_key_blank
)

#' @export
plot.metrodag_layout <- function(x, ...) print(plot_metro_dag(x, ...))

#' @export
#' @importFrom ggplot2 autoplot
autoplot.metrodag_layout <- function(object, ...) plot_metro_dag(object, ...)
