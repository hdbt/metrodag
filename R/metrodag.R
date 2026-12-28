#' Compute a monotone schematic DAG layout
#'
#' Places the variables of a DAG in ranks along the causal direction and
#' routes every arrow along tracks that run in that direction or at 45
#' degrees to it, without drawing anything. The layout is deterministic: the
#' same graph and arguments give the same geometry on every platform. Draw it
#' with [plot_metro_dag()], `plot()` or `ggplot2::autoplot()`, or pass it to
#' [metro_dag()] or [compare_metro_dags()] to draw several analyses on the
#' same geometry.
#'
#' @details
#' Geometry is computed downward, then rotated to `direction` and, if `like`
#' asks for it, mirrored. Long arrows
#' are expanded into private waypoints, one at each rank they pass, and each
#' rank is ordered to reduce crossings, in crowded graphs from several
#' starting orders. Ranks are compacted, each gap sized on its own, and arrows
#' are routed through their waypoints with vertical and 45-degree steps that
#' avoid unrelated stations and penalise shared track.
#' Bounded refinements then straighten arrows, balance fans, reroute crossing
#' pairs, compact ranks and nodes, and try other placements, starting points
#' and automatic layerings; a final pass refines the routes on a half-unit
#' grid, and another removes crossings that the arrows do not need, such as
#' those between arrows of one station. Each refinement keeps a change only
#' within its own limits on crossings, shared track, bends, line length and
#' extent, and only when every arrow still points in the causal direction,
#' stations stay four grid units apart and routes stay clear of unrelated
#' stations. The search is bounded (see "Search budgets" below) and
#' guarantees neither an optimal drawing nor label clearance at every export
#' size: labels are placed when the plot is drawn. `vignette("algorithm")`
#' describes each step and the rules by which it accepts a change.
#'
#' Disconnected components are laid out separately and packed by their
#' routed extents, top-aligned at each shelf's first rank. Shelves widen to
#' keep extra components beside the deepest one when that packs no larger.
#' With explicit ranks, or an `align` group with nodes in several components,
#' all components are laid out together on common ranks.
#'
#' Ties are broken by node name, not by input order, so equivalent inputs in
#' another order give the same geometry and metro path colours;
#' `ordering = "none"` keeps the supplied vertex order on purpose.
#'
#' @section DAGitty model code:
#' `graph` can be the text that dagitty.net shows as "Model code", such as
#' `"dag { X [exposure]; Y [outcome]; C -> {X Y}; X -> Y }"`, or only its
#' statements, such as `"C -> X -> Y"`. The elements of a longer vector are
#' lines, so `readLines("model.txt")` gives the code in a file. metrodag reads
#' the code itself, without the dagitty package, and draws the same figure as
#' from the object that `dagitty::dagitty()` makes of it.
#'
#' Exposure, outcome, adjusted, latent and selected variables get their roles,
#' which roles given to [metro_dag()] replace. Positions, labels and other
#' attributes in the code are ignored; display names are the `labels` argument
#' of [metro_dag()]. A name with spaces, hyphens, accents or symbols needs
#' double quotes in the code. R then needs single quotes around the code, as in
#' `'dag { "Body mass" -> Y }'`.
#'
#' A mistake in the code is an error that names its line and column. So is code
#' that DAGitty reads differently from what it seems to say, such as text after
#' the closing brace. DAGitty passes over a role that it does not know, such as
#' `[Exposure]`, and over one given after an arrow, as in `X -> Y [outcome]`; a
#' warning says so.
#'
#' @section Search budgets:
#' Every refinement is bounded. The table lists them in the order in which
#' they run, under the names that `parameters$stages` uses, with the most
#' that each tries in one connected component and its work budget, if it has
#' one. Work is the component's route steps times its arrows. A stage with a
#' work budget makes at most floor(budget / work) of its tries, so it skips a
#' component whose work exceeds the budget; `parameters$stages` then reports
#' it as `"skipped (budget)"`, and printing the layout names it.
#'
#' | Stage | At most | Budget |
#' |:--|:--|--:|
#' | `straighten` | four passes over the arrows | |
#' | `balance` | two passes over the fans | |
#' | `crossing_pairs` | 24 pairs, 48 with `align` | |
#' | `fan_straighten` | 24 placements | |
#' | `section_cleanup` | 24 routes over two passes | |
#' | `gap_compaction` | 24 candidates over two passes | |
#' | `approach_lengthening` | 24 candidates | |
#' | `arrangement` | 8 placements | 24,000 |
#' | `singleton_slide` | one move per lone node | |
#' | `rank_refinement` | 3 rebuilds | 12,000 |
#' | `restart_variants` | 2 starts, 3 after a V detour | 4,000 |
#' | `source_relaxation` | 64 candidates over four passes | 120,000 |
#' | `intermediate_relaxation` | 24 placements | 60,000 |
#' | `layering_variants` | 2 layerings | 8,000 |
#' | `half_grid` | one pass over the drawing | 400,000 |
#' | `uncross` | two rounds over the crossing arrows | 400,000 |
#'
#' Within these limits:
#' * `balance` centres each station with three or more arrows in or out
#'   between its outer branches, and `singleton_slide` moves each node that
#'   is alone in its rank towards its neighbours.
#' * `crossing_pairs` reroutes pairs of crossing arrows and compares at most
#'   24 shortlisted routes for each arrow of a pair. `section_cleanup`
#'   compares at most 24 sections and 128 shortlisted routes for each route
#'   it attempts.
#' * `arrangement` routes each placement in two orders.
#' * `restart_variants` makes its third start only when a route leaves its
#'   endpoints' transverse range by more than two units (a V detour) and the
#'   budget allows three starts.
#' * `intermediate_relaxation` compares placements after a half-grid pass
#'   over the component where twice its work is at most 12,000, and by their
#'   unit-grid routes otherwise.
#' * `half_grid` works on a grid of half units, so its work is twice the
#'   route steps times the arrows of the whole drawing. It also offers bent
#'   arrows their straight track again, but only where that work is at most
#'   250,000.
#' * `uncross` works on the same grid after `half_grid`, on drawings with
#'   crossings. In each round it takes out the arrows of a station that cross
#'   each other, puts them back one by one on their cheapest routes past all
#'   other arrows, and then reroutes every arrow that still crosses another in
#'   the same way. Straight arrows keep their routes. The work of a round is
#'   the number of grid points within reach of each arrow, summed over the
#'   arrows; where the budget covers only one round, one is made.
#'
#' Before any arrow is routed, crossing reduction orders each rank, starting
#' from the order of the node names. If at least three crossings are left, it
#' starts again from five other fixed orders, and the result with the fewest
#' crossings is used if it saves at least three.
#'
#' Explicit `rank` values skip `rank_refinement` and `layering_variants`.
#' `ordering = "none"` and `sweeps = 0` skip `restart_variants`,
#' `layering_variants`, `source_relaxation` and `intermediate_relaxation`.
#' `parameters$stages` reports the stages skipped in these ways as
#' `"not applicable"`.
#'
#' `align` groups skip no stage, but no stage takes a node off the line of its
#' group or past another node of the group, or bends an arrow along that line.
#' The best of the six orders above is then used however little it saves, and
#' `restart_variants` makes one start instead of two. Where its budget allows
#' three, the component is also laid out without `align`; that drawing is kept
#' if every group is in line and in order there and the aligned drawing does
#' not improve on it.
#'
#' @section Layouts kept for the session:
#' Computing the layout takes most of the time of a figure, so the 20 layouts
#' used last stay in memory until R closes. When this function, [metro_dag()]
#' or [compare_metro_dags()] lays out the same graph again with the same
#' arguments, it uses the stored layout. Other labels, roles, styles,
#' `row_spacing` or `like` values are therefore quick to try. A stored layout
#' is identical to a newly computed one, and its warnings are given again.
#' Nothing is written to disk.
#'
#' A graph is the same if its nodes, its arrows and all attributes are the
#' same, in the same order. Labels and roles that come with the graph, in a
#' node table or a DAGitty model, are attributes: changing them there computes
#' the layout again. Give those that you try out as arguments of [metro_dag()].
#'
#' `options(metrodag.layout_cache = FALSE)` switches this off: every layout is
#' computed, and the next one also drops those stored before. `TRUE`, the
#' default, switches it on again.
#'
#' @param graph A directed acyclic `igraph` (including `tidygraph::tbl_graph`
#'   and graphs made by [metro_graph()] or [metro_graph_from_adjacency()]),
#'   `dagitty` or `ggdag::tidy_dagitty` object, a two-column edge matrix, a
#'   `from`/`to` data frame, or DAGitty model code as text; see "DAGitty model
#'   code" below. As in a data frame, an
#'   edge matrix with columns named `from` and `to` is read by those names, in
#'   either order, and other columns are ignored; otherwise the matrix needs
#'   exactly two columns and the first holds the source of each arrow (a
#'   matrix naming only its first column `to`, or only its second `from`, is
#'   rejected).
#'   Every row is an arrow from `from` to `to`, so a table or matrix with
#'   another column of arrows (`->`, `<-`, `<->` or `--`) that are not all `->`
#'   is rejected, whatever the column's name: swap `from` and `to` for `<-`,
#'   and replace `A <-> B` by an unobserved common cause with an arrow to each.
#'   Self-loops, repeated arrows and cycles are rejected with a message that
#'   names them. A dagitty object requires
#'   the optional dagitty package; ggdag tidy input also requires ggdag. Both
#'   must contain only directed edges with supported analysis annotations.
#'   Vertex names are normalised to character identifiers in UTF-8, including
#'   numeric igraph names. Whole numbers are written in full, so the node
#'   100000 is named `"100000"`, not `"1e+05"`. Names that differ only by white
#'   space at their ends, such as `"Smoking "` and `"Smoking"`, stay separate
#'   nodes, with a warning. The supplied graph is not modified.
#' @param direction One of `"right"`, `"down"`, `"up"`, or `"left"`. Defaults
#'   to `"right"`, matching [metro_dag()].
#' @param rank Optional numeric vector of user-supplied ranks, named by node or
#'   supplied in vertex order. A named vector must give every node a rank and
#'   name no other nodes. Values must be finite and strictly increase along
#'   every edge. Only their ordering and ties determine layers; numeric gaps do
#'   not determine physical spacing. Every node stays in its supplied rank:
#'   nodes with equal ranks share a layer and higher ranks are drawn further
#'   downstream. The layout still chooses the gaps between layers and the
#'   order and transverse positions of nodes within each layer, so rank
#'   reassignment is skipped while fan straightening, the restart variants and
#'   the source and intermediate placement passes run with moves that keep
#'   every rank.
#' @param layering `"longest"` for initial source-aligned topological ranks or
#'   `"sinks"` for initial sink-aligned ranks. Automatic ranks may then be refined
#'   to straighten balanced fans and reduce routed area while preserving every
#'   edge's causal direction, and other automatic layerings are tried as
#'   starting points; one is kept only when its drawing is better.
#'   `"shortest"` is a deprecated alias for `"sinks"`;
#'   shortest-path ranks do not in general define a valid DAG layering.
#'   The choice is validated even when explicit `rank` values determine layers.
#' @param ordering How each rank is ordered to reduce crossings: by the
#'   barycentre of each node's neighbours (`"barycenter"`), by their median
#'   (`"median"`), or not at all (`"none"`), which keeps the supplied vertex
#'   order.
#' @param sweeps Number of crossing-reduction sweeps; a non-negative integer.
#' @param align Optional nodes to keep on one line: a character vector, such
#'   as `c("X", "Y")`, or a list of such vectors, which may not share a node,
#'   such as `list(c("X1", "X2", "X3"), c("Y1", "Y2", "Y3"))`. Each vector is
#'   a group that shares a row in a right/left drawing or a column in a
#'   down/up drawing, and an arrow from one member of a group to the next is
#'   drawn straight. Name the exposure and the outcome to draw the main effect
#'   as one straight line, or repeated measures to keep them on one row.
#'
#'   The members of a group must occupy different ranks; supply `rank` for
#'   survey waves. The rest of the drawing is arranged around the lines, which
#'   can add area, crossings or bends. Alignment never follows from
#'   `exposure` and `outcome`, does not change the graph and does not imply a
#'   causal relationship.
#' @param bidirected How to import DAGitty bidirected arcs (`A <-> B`):
#'   `"error"` (the default) rejects them; `"latent"` draws each as an
#'   unlabelled unobserved common cause with dashed arrows into both
#'   variables, which encodes the same assumption for adjustment checks.
#' @param like Optional earlier drawing, given to keep the new one the same way
#'   up: a `metrodag_layout`, a MetroDAG plot or a comparison. A layout and its
#'   mirror image are equally good, so adding or removing a single arrow can
#'   turn a drawing upside down. With `like`, the new layout is mirrored across
#'   the causal direction if more pairs of the nodes in both graphs, matched by
#'   name, then lie in the order that they have in `like`: above or below each
#'   other in a right/left drawing, left or right of each other in a down/up
#'   one. Where the nodes are undecided, the arrows in both graphs decide.
#'   Nothing else changes: stations can still move, as the layout is computed
#'   for the new graph, and it has the crossings, bends and lengths that it has
#'   without `like`. `like` does not set `direction`, and scales added to a
#'   plot, such as `ggplot2::scale_y_reverse()`, are not taken into account.
#' @return A `metrodag_layout` list containing the nodes (`nodes`), routed
#'   edge segments (`edges`, unit or half-unit octilinear steps), the graph
#'   topology (`graph`), the `direction` and the layout `parameters`.
#'   `nodes` has the columns `node`, `x`, `y`, `layer`, `order`, `path`,
#'   `label_x` and `label_y`; `edges` has one row per segment, with `from`,
#'   `to`, `edge_id`, `segment`, `x`, `y`, `xend`, `yend`, `bend` and
#'   `path_id`. `parameters$format` numbers the layout's format: a layout of
#'   a format this version does not read, such as one saved by a later
#'   version, stops with an error when it is drawn or checked. Nodes and
#'   topology are those of the input graph, plus the unlabelled common cause
#'   drawn for each bidirected arc when `bidirected = "latent"`. The layout is
#'   deterministic: ties are broken by node name, not by input order.
#'   `parameters$stages` records, for each refinement stage in the section
#'   "Search budgets", whether it
#'   `"ran"`, was `"skipped (budget)"` because its work budget allowed no
#'   attempt (`"partly skipped (budget)"` when that held for only some of the
#'   components with arrows for it to refine), was `"not applicable"` (for
#'   example rank refinement with explicit ranks, or a budgeted stage with
#'   nothing to refine, such as the half-grid pass when every arrow is
#'   straight) or was `"disabled"`.
#'   Printing the layout lists the stages its work budgets skipped. With
#'   `like`, `parameters$mirrored` says whether the layout was mirrored.
#' @family functions to create and draw a DAG
#' @examples
#' layout <- layout_metro_dag(metrodag_examples("long_edge"))
#' layout
#' layout_metrics(layout)
#' plot_metro_dag(layout, exposure = "A", outcome = "E")
#'
#' # Draw from top to bottom; plot() and ggplot2::autoplot() draw a layout
#' down <- layout_metro_dag(metrodag_examples("diamond"), direction = "down")
#' plot(down)
#'
#' # Draw the effect of X on Y as one straight line
#' mediation <- data.frame(from = c("C", "C", "X", "X", "M"),
#'   to = c("X", "Y", "M", "Y", "Y"))
#' effect <- layout_metro_dag(mediation, align = c("X", "Y"))
#' plot_metro_dag(effect, exposure = "X", outcome = "Y")
#'
#' # Two survey waves: `rank` puts each measure in its wave, and `align`
#' # keeps the repeated measures of X and of Y on one row each
#' waves <- data.frame(from = c("X1", "X1", "Y1", "Y1"),
#'   to = c("X2", "Y2", "X2", "Y2"))
#' panel <- layout_metro_dag(waves, rank = c(X1 = 1, Y1 = 1, X2 = 2, Y2 = 2),
#'   align = list(c("X1", "X2"), c("Y1", "Y2")))
#' plot_metro_dag(panel, rank_labels = c("1" = "Wave 1", "2" = "Wave 2"))
#'
#' # Without its arrow from C to Y, this graph would be drawn upside down.
#' # `like` keeps the drawing the way up that it was
#' edges <- data.frame(from = c("C", "C", "X", "M", "U", "U", "S", "S"),
#'   to = c("X", "Y", "M", "Y", "C", "X", "Y", "X"))
#' first <- layout_metro_dag(edges)
#' layout_metro_dag(edges[-2, ], like = first)
#' @export
layout_metro_dag <- function(graph, direction = "right", rank = NULL,
  layering = "longest", ordering = "barycenter", sweeps = 8L, align = NULL,
  bidirected = "error", like = NULL) {
  direction <- .assert_scalar_choice(direction, c("down", "right", "up", "left"), "direction")
  .assert_number(sweeps, "sweeps", minimum = 0, integer = TRUE)
  like <- .metro_like_layout(like)
  # The graph is checked, and its warnings are given, on every call. A stored
  # layout is returned with this call's graph, as a new one would be: igraph
  # gives each graph it builds an identity of its own.
  graph <- .as_metro_input(graph, bidirected, layout = FALSE)
  layout <- .metro_cached_layout(
    .metro_layout_key(graph, direction = direction, rank = rank, layering = layering,
      ordering = ordering, sweeps = sweeps, align = align, bidirected = bidirected),
    .layout_graph(graph, direction, rank, layering, ordering, sweeps, align))
  layout <- structure(list(nodes = layout$nodes, edges = layout$edges, graph = graph,
    direction = direction, parameters = layout$parameters), class = "metrodag_layout")
  if (is.null(like)) layout else .metro_match_layout(layout, like)
}

# Compute the layout of a checked graph: its nodes, routed edges and parameters.
.layout_graph <- function(graph, direction, rank, layering, ordering, sweeps, align) {
  layer <- .assign_layers(graph, layering, rank)
  .metro_record_stages()
  on.exit(.metro_clear_record(), add = TRUE)
  align <- .alignment_groups(align, igraph::V(graph)$name, layer)
  part <- igraph::components(graph, mode = "weak")$membership
  within_part <- vapply(align, function(group)
    length(unique(part[match(group, igraph::V(graph)$name)])) == 1L, logical(1))
  packed <- is.null(rank) && all(within_part) && max(part) > 1L
  geom <- if (packed) .layout_components(graph, layer, ordering, sweeps, align) else
    .layout_component(graph, layer, ordering, sweeps, ranks = if (is.null(rank))
      "automatic" else "supplied", align = align)
  nodes <- data.frame(node = igraph::V(graph)$name, x = geom$x, y = geom$y,
    layer = as.integer(geom$layer), order = geom$ord, path = geom$paths,
    label_x = geom$x, label_y = geom$y, stringsAsFactors = FALSE)
  # Run only after every placement/rebuild: earlier searches use integer steps.
  edges <- if (.metro_stage("half_grid")) .refine_route_resolution(nodes, geom$edges,
    max_work = .metro_budget("half_grid")) else geom$edges
  if (.metro_stage("uncross")) edges <- .uncross_routes(nodes, edges,
    max_work = .metro_budget("uncross"))
  rotated <- .rotate_geometry(nodes, edges, direction)
  parameters <- list(layering = layering, ordering = ordering,
    sweeps = sweeps, layer_gap = geom$gaps, component_packing = packed, align = align,
    stages = .metro_recorded_stages(), format = .metro_layout_format)
  # Named rank_labels refer to ranks by the values supplied here, kept named
  # by node so that they still match if the graph's vertices are reordered.
  if (!is.null(rank)) parameters$rank <- .metro_named_rank(rank,
    igraph::V(graph)$name, .metro_hidden_nodes(graph))
  list(nodes = rotated$nodes, edges = rotated$edges, parameters = parameters)
}

#' @export
print.metrodag_layout <- function(x, ...) {
  cat(sprintf("<metrodag_layout> %d nodes, %d edges, direction: %s\n",
    nrow(x$nodes), igraph::ecount(x$graph), x$direction))
  stages <- x$parameters$stages
  skipped <- names(stages)[grepl("budget", stages)]
  if (length(skipped)) cat(sprintf("Refinements skipped by work budget: %s\n",
    paste0(skipped, ifelse(grepl("^partly", stages[skipped]), " (some components)", ""),
      collapse = ", ")))
  if (isTRUE(x$parameters$mirrored)) cat("Mirrored to match `like`\n")
  invisible(x)
}
