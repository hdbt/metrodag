# Keep an edited drawing the right way up. A layout and its mirror image across
# the causal direction have the same crossings, bends and lengths, and a single
# arrow can decide which of the two the search ends in. `like` gives
# layout_metro_dag() an earlier drawing whose order to keep. The mirroring comes
# after a stored layout is fetched (R/layout-cache.R), so the key of the stored
# layouts does not hold `like`.

# The layout that `like` stands for: a layout, or that of a MetroDAG plot or
# comparison. NULL without `like`.
.metro_like_layout <- function(like) {
  if (is.null(like)) return(NULL)
  layout <- if (inherits(like, "metrodag_comparison")) like$layout else
    if (inherits(like, "ggplot")) attr(like, "metrodag_layout") else like
  if (!inherits(layout, "metrodag_layout"))
    stop(sprintf("`like` is %s. Supply a metrodag_layout, or a MetroDAG plot or comparison.",
      .metro_describe_input(like)), call. = FALSE)
  .assert_metro_layout_format(layout)
  .assert_layout_nodes(layout)
  .assert_layout_edges(layout)
  .assert_layout_geometry(layout)
  layout
}

# The coordinate that runs across the causal direction. .rotate_geometry()
# leaves positions on it as they are, so that layouts drawn in different
# directions can be compared on it.
.metro_across <- function(direction) if (direction %in% c("left", "right")) "y" else "x"

# Mirror `layout` if that puts more of the nodes it shares with `like` in the
# order they have there. Where the nodes are undecided, as when they all lie on
# one line, the arrows between them decide. A draw keeps the layout as it is.
.metro_match_layout <- function(layout, like) {
  layout$parameters$mirrored <- FALSE
  nodes <- intersect(layout$nodes$node, like$nodes$node)
  if (length(nodes) < 2L) {
    if (nrow(layout$nodes) > 1L) warning(sprintf(paste("`like` has %s in common with `graph`,",
      "so the drawing cannot be matched to it."), if (length(nodes)) "only one node" else "no nodes"), call. = FALSE)
    return(layout)
  }
  new <- .metro_positions_across(layout, nodes)
  old <- .metro_positions_across(like, nodes)
  agreement <- .metro_order_agreement(new$nodes, old$nodes)
  if (agreement == 0) {
    arrows <- intersect(names(new$arrows), names(old$arrows))
    agreement <- .metro_order_agreement(c(new$nodes, new$arrows[arrows]), c(old$nodes, old$arrows[arrows]))
  }
  if (agreement < 0) layout <- .mirror_layout(layout)
  layout
}

# Positions across the causal direction of the nodes named `nodes`, and of the
# arrows between them: an arrow lies at the mean position of its route over
# the ranks it passes. Arrows are named by the numbers of their nodes.
.metro_positions_across <- function(layout, nodes) {
  across <- .metro_across(layout$direction)
  along <- setdiff(c("x", "y"), across)
  e <- layout$edges
  from <- match(e$from, nodes); to <- match(e$to, nodes)
  use <- !is.na(from) & !is.na(to)
  e <- e[use, , drop = FALSE]
  arrow <- paste(from[use], to[use])
  step <- abs(e[[paste0(along, "end")]] - e[[along]])
  area <- step * (e[[across]] + e[[paste0(across, "end")]]) / 2
  arrows <- if (nrow(e)) rowsum(cbind(area, step), arrow) else matrix(0, 0L, 2L)
  list(nodes = layout$nodes[[across]][match(nodes, layout$nodes$node)],
    arrows = stats::setNames(arrows[, 1L] / arrows[, 2L], rownames(arrows)))
}

# The number of pairs that two sets of positions put in the same order, less
# the number they put in opposite orders. Pairs level in either set, and
# positions that are not known, do not count.
.metro_order_agreement <- function(a, b) {
  known <- is.finite(a) & is.finite(b)
  signs <- function(v) {
    d <- outer(v, v, "-")
    (d > 1e-8) - (d < -1e-8)
  }
  sum(signs(a[known]) * signs(b[known])) / 2
}

# The mirror image of a layout across its causal direction, in the extent that
# its stations and routes have.
.mirror_layout <- function(layout) {
  across <- .metro_across(layout$direction)
  n <- layout$nodes; e <- layout$edges
  ends <- sum(range(n[[across]], e[[across]], e[[paste0(across, "end")]]))
  for (key in c(across, paste0("label_", across))) n[[key]] <- ends - n[[key]]
  for (key in c(across, paste0(across, "end"))) e[[key]] <- ends - e[[key]]
  # `order` counts the nodes of a rank and the arrows that pass it along this
  # axis, in each component on its own where these were laid out separately.
  part <- if (isTRUE(layout$parameters$component_packing))
    igraph::components(layout$graph, mode = "weak")$membership else rep(1L, nrow(n))
  arrow <- !duplicated(e$edge_id)
  from <- match(e$from[arrow], n$node); to <- match(e$to[arrow], n$node)
  places <- vapply(seq_len(nrow(n)), function(i) sum(n$layer == n$layer[i] & part == part[i]) +
    sum(pmin(n$layer[from], n$layer[to]) < n$layer[i] & pmax(n$layer[from], n$layer[to]) > n$layer[i] &
      part[from] == part[i]), integer(1))
  n$order <- places + 1L - n$order
  layout$nodes <- n; layout$edges <- e
  layout$parameters$mirrored <- TRUE
  layout
}
