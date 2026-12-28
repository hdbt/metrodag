# The three-wave gallery DAG (06_longitudinal in helper-gallery.R).
.test_wave_graph <- function() .test_gallery_graph(6L)

test_that("alignment gives repeated measures straight rows with all causal arrows", {
  graph <- .test_wave_graph()
  ranks <- c(S = 0, C = 0, X1 = 1, Y1 = 1, X2 = 2, Y2 = 2, M2 = 2, X3 = 3, Y3 = 3)
  groups <- list(c("X1", "X2", "X3"), c("Y1", "Y2", "Y3"))
  base <- layout_metro_dag(direction = "down", graph, rank = ranks, align = groups)
  original <- graph
  for (direction in c("down", "right", "up", "left")) {
    a <- layout_metro_dag(graph, direction = direction, rank = ranks, align = groups)
    axis <- if (direction %in% c("right", "left")) "y" else "x"
    for (group in groups) expect_length(unique(a$nodes[[axis]][match(group, a$nodes$node)]), 1L)
    expect_equal(a$nodes$layer, unname(ranks[a$nodes$node]))
    expect_identical(a$graph, original)
    expect_equal(a$parameters$align, groups)
    expect_equal(layout_metrics(a)$node_edge_collisions, 0L)
    expect_equal(layout_metrics(a)$directional_consistency, 1)
    rotated <- .rotate_geometry(base$nodes, base$edges, direction)
    expect_equal(a$nodes, rotated$nodes)
    expect_equal(a$edges, rotated$edges)
    backbone <- subset(a$edges, paste0(from, to) %in% c("X1X2", "X2X3", "Y1Y2", "Y2Y3"))
    expect_false(any(backbone$bend))
    first <- a$edges[!duplicated(a$edges$edge_id), ]
    expect_equal(nrow(first), igraph::ecount(graph))
    expect_equal(as.matrix(first[c("from", "to")]), igraph::as_edgelist(graph), ignore_attr = TRUE)
  }
  edges <- igraph::as_edgelist(graph)
  reversed <- igraph::graph_from_edgelist(edges[nrow(edges):1L, ])
  other <- layout_metro_dag(direction = "down", reversed, rank = ranks, align = rev(groups))
  geometry <- function(a) {
    e <- a$edges[order(a$edges$from, a$edges$to, a$edges$segment),
      c("from", "to", "x", "y", "xend", "yend", "bend")]
    rownames(e) <- NULL
    e
  }
  expect_equal(geometry(base), geometry(other))
})

test_that("alignment does not turn a bypass into an extra causal station", {
  graph <- igraph::graph_from_edgelist(rbind(c("A", "B"), c("B", "C"), c("A", "C")))
  a <- layout_metro_dag(direction = "down", graph, align = list(c("A", "B", "C")))
  expect_length(unique(a$nodes$x), 1L)
  expect_identical(a$graph, graph)
  expect_equal(layout_metrics(a)$node_edge_collisions, 0L)
  bypass <- subset(a$edges, from == "A" & to == "C")
  expect_true(any(bypass$bend))
  expect_true(.route_obstacle_free(.route_runs(bypass), subset(a$nodes, node == "B")))
})

test_that("alignment validates identities and ranks and can be reused across views", {
  graph <- .test_wave_graph()
  ranks <- c(S = 0, C = 0, X1 = 1, Y1 = 1, X2 = 2, Y2 = 2, M2 = 2, X3 = 3, Y3 = 3)
  for (bad in list("X1", character(), c("X1", "missing"), c("X1", "X1"), 1:2,
      list("X1"), list(c("X1", "missing")),
      list(c("X1", NA_character_)), list(c("X1", "X1")),
      list(c("X1", "X2"), c("X2", "X3"))))
    expect_error(layout_metro_dag(direction = "down", graph, rank = ranks, align = bad), "align")
  expect_error(layout_metro_dag(direction = "down", graph, rank = ranks, align = list(c("X1", "Y1"))), "different ranks")
  diamond <- metrodag_examples("diamond")
  expect_equal(layout_metro_dag(diamond, align = list()), layout_metro_dag(diamond))
  p <- metro_dag(graph, rank = ranks, align = list(c("X1", "X2", "X3")))
  layout <- attr(p, "metrodag_layout")
  q <- metro_dag(layout, adjusted = c("S", "C"))
  expect_identical(attr(q, "metrodag_layout")$nodes, layout$nodes)
  expect_identical(attr(q, "metrodag_layout")$edges, layout$edges)
  expect_error(metro_dag(layout, align = NULL), "reusing a layout")
})

test_that("a lone aligned node keeps its group's coordinate", {
  # Y1 is alone in its rank; its only parent and child sit on another column.
  # The singleton slide must not move it off the aligned row.
  graph <- igraph::graph_from_edgelist(rbind(
    c("A1", "Y1"), c("Y1", "A3"), c("A1", "A2"), c("A2", "A3"),
    c("A1", "B2"), c("B2", "A3"), c("A1", "C2"), c("C2", "A3")))
  ranks <- c(A1 = 0, Y1 = 1, A2 = 2, B2 = 2, C2 = 2, A3 = 3)
  for (group in list(list(c("A1", "Y1", "A3")), list(c("A2", "Y1")), list(c("C2", "Y1")))) {
    a <- layout_metro_dag(direction = "down", graph, rank = ranks, align = group)
    expect_length(unique(a$nodes$x[match(group[[1L]], a$nodes$node)]), 1L)
    expect_equal(layout_metrics(a)$node_edge_collisions, 0L)
    first <- a$edges[!duplicated(a$edges$edge_id), ]
    expect_equal(nrow(first), igraph::ecount(graph))
  }
})

# The arrow from `from` to `to` in a layout, one row per step.
.test_arrow <- function(layout, from, to)
  layout$edges[layout$edges$from == from & layout$edges$to == to, ]

test_that("aligning exposure and outcome straightens the main effect at no cost in crossings", {
  graphs <- list(
    alcohol = .test_gallery_graph(1L),
    mediation = rbind(c("X", "M"), c("M", "Y"), c("X", "Y"), c("C", "X"), c("C", "Y"), c("C", "M")),
    m_bias = rbind(c("U1", "X"), c("U1", "M"), c("U2", "M"), c("U2", "Y"), c("X", "Y")))
  size <- numeric()
  for (graph in graphs) {
    plain <- layout_metro_dag(graph)
    a <- layout_metro_dag(graph, align = c("X", "Y"))
    # Without `align`, the effect bends in all of these.
    expect_true(any(.test_arrow(plain, "X", "Y")$bend))
    effect <- .test_arrow(a, "X", "Y")
    expect_false(any(effect$bend))
    expect_length(unique(c(effect$y, effect$yend)), 1L)
    before <- layout_metrics(plain); after <- layout_metrics(a)
    expect_lte(after$crossings, before$crossings)
    expect_equal(after$node_edge_collisions, 0L)
    expect_equal(after$directional_consistency, 1)
    size <- c(size, after$area / before$area)
  }
  # Before aligned layouts were refined like the others, the first two took 1.9
  # and 3.1 times the area of the drawing without `align`, and the third had a
  # crossing.
  expect_lt(max(size), 1.65)
})

test_that("a vector is one alignment group", {
  graph <- rbind(c("X", "M"), c("M", "Y"), c("X", "Y"))
  one <- layout_metro_dag(graph, align = c("X", "Y"))
  expect_identical(one$parameters$align, list(c("X", "Y")))
  listed <- layout_metro_dag(graph, align = list(c("X", "Y")))
  expect_identical(one[c("nodes", "edges", "parameters")], listed[c("nodes", "edges", "parameters")])
})

test_that("a small drawing that has the group in line already is kept", {
  # Two mediators and a confounder: X -> Y is straight without `align`.
  graph <- rbind(c("X", "M1"), c("M1", "Y"), c("X", "M2"), c("M2", "Y"), c("X", "Y"),
    c("C", "X"), c("C", "Y"))
  plain <- layout_metro_dag(graph)
  expect_false(any(.test_arrow(plain, "X", "Y")$bend))
  a <- layout_metro_dag(graph, align = c("X", "Y"))
  expect_identical(a[c("nodes", "edges")], plain[c("nodes", "edges")])
})

test_that("the drawing without alignment is only a candidate if it is cheap and in line", {
  graph <- igraph::graph_from_edgelist(rbind(c("A", "B"), c("B", "C"), c("A", "C")))
  align <- list(c("A", "B", "C"))
  drawing <- function(x, bent = FALSE, area = 1, y = c(0, -4, -8)) list(x = x, y = y,
    edges = data.frame(from = c("A", "B"), to = c("B", "C"), edge_id = 1:2, segment = 1L,
      x = 0, y = c(0, -4), xend = c(0, area), yend = c(-4, -8), bend = c(FALSE, bent)))
  calls <- 0L
  plain <- NULL
  testthat::local_mocked_bindings(.layout_component = function(...) {
    calls <<- calls + 1L
    plain
  }, .package = "metrodag")
  compare <- function() .compare_unaligned(graph, 0:2, aligned, "barycenter", 8L, "automatic", align)
  aligned <- drawing(c(0, 0, 0), area = 4)
  plain <- drawing(c(0, 0, 0), area = 2)
  expect_identical(compare(), plain)
  # Off the line, out of order, or with a bent arrow along it, it does not count.
  for (unusable in list(drawing(c(0, 1, 0), area = 2), drawing(c(0, 0, 0), bent = TRUE, area = 2),
    drawing(c(0, 0, 0), area = 2, y = c(-4, 0, -8)))) {
    plain <- unusable
    expect_identical(compare(), aligned)
  }
  # Nor does it where the aligned drawing is better, unless that bends an arrow.
  plain <- drawing(c(0, 0, 0), area = 8)
  expect_identical(compare(), aligned)
  aligned <- drawing(c(0, 0, 0), bent = TRUE, area = 4)
  expect_identical(compare(), plain)
  expect_identical(calls, 6L)
  old <- options(metrodag.control = list(budgets = c(restart_variants = 1)))
  on.exit(options(old), add = TRUE)
  expect_identical(compare(), aligned)
  expect_identical(calls, 6L)
})

test_that("a group within one component leaves the components packed separately", {
  edges <- rbind(c("X", "M"), c("M", "Y"), c("X", "Y"), c("P", "Q"), c("Q", "R"))
  within <- layout_metro_dag(edges, align = c("X", "Y"))
  expect_true(within$parameters$component_packing)
  expect_false(any(.test_arrow(within, "X", "Y")$bend))
  # A group with members in both is laid out with both together.
  across <- layout_metro_dag(edges, align = c("X", "Q"))
  expect_false(across$parameters$component_packing)
  for (a in list(within, across)) {
    group <- a$parameters$align[[1L]]
    expect_length(unique(a$nodes$y[match(group, a$nodes$node)]), 1L)
    expect_equal(layout_metrics(a)$node_edge_collisions, 0L)
  }
})

test_that("groups stay in line and in order in every graph, whatever the input order", {
  geometry <- function(a) {
    e <- a$edges[order(a$edges$from, a$edges$to, a$edges$segment, method = "radix"),
      c("from", "to", "x", "y", "xend", "yend", "bend")]
    n <- a$nodes[order(a$nodes$node, method = "radix"), c("node", "x", "y", "layer")]
    rownames(e) <- rownames(n) <- NULL
    list(n, e)
  }
  # Balancing, the arrangement, the singleton slide, both relaxations, rank
  # refinement and the other layerings would each break one of the first four
  # if they did not know the group. Not every group is linked by arrows.
  cases <- list(
    list(edges = "A C B C A D A E C E", align = c("B", "D", "E")),
    list(edges = "A C C D A E B E D E B F E F", align = c("C", "D", "E")),
    list(edges = "B C C D A F B F A G D G", align = c("B", "F", "G")),
    list(edges = "A B A C B C A D C D A E B E B F", align = c("F", "D")),
    list(edges = "S A S B A C B D C T D T A D", align = list(c("A", "D"), c("B", "C"))))
  for (case in cases) {
    edges <- .gallery_edge_list(case$edges)
    groups <- if (is.list(case$align)) case$align else list(case$align)
    a <- layout_metro_dag(edges, align = case$align, direction = "down")
    for (group in groups) {
      at <- match(group, a$nodes$node)
      expect_length(unique(a$nodes$x[at]), 1L)
      expect_true(all(diff(a$nodes$y[at]) < 0))
      for (i in seq_along(group)[-1L])
        expect_false(any(.test_arrow(a, group[i - 1L], group[i])$bend))
    }
    expect_gte(min(stats::dist(a$nodes[c("x", "y")])), 4)
    expect_equal(layout_metrics(a)$node_edge_collisions, 0L)
  }
  # The last one, with its edges and groups in another order.
  other <- layout_metro_dag(edges[nrow(edges):1L, ], align = rev(groups), direction = "down")
  expect_equal(geometry(a), geometry(other))
})

test_that("no pass takes a node past another one of its group", {
  # Routes from the unit moves of each arrow, named "from to".
  drawing <- function(nodes, moves) list(nodes = nodes, routes = lapply(seq_along(moves),
    function(i) {
      ends <- strsplit(names(moves)[i], " ")[[1L]]
      at <- match(ends[1L], nodes$node)
      e <- .route_from_moves(nodes$x[at], nodes$y[at], moves[[i]])
      e$from <- ends[1L]; e$to <- ends[2L]; e$edge_id <- i
      e$segment <- seq_len(nrow(e)); e$bend <- c(FALSE, diff(moves[[i]]) != 0)
      e$path_id <- NA_integer_
      e[, names(.empty_routes())]
    }))
  depth <- function(z, node) z$nodes$y[z$nodes$node == node]
  # The source S has its only child far below T, with which it shares a column.
  z <- drawing(data.frame(node = c("S", "T", "C", "D"), x = c(0, 0, 4, -8), y = c(0, -4, -20, -12)),
    list("S C" = rep(1:0, c(4, 16)), "T D" = rep(-1, 8)))
  for (relax in list(.relax_source_positions, .relax_intermediate_positions)) {
    free <- relax(z$nodes, z$routes)
    expect_lt(depth(free, "S"), depth(free, "T"))
    held <- relax(z$nodes, z$routes, align = list(c("S", "T")))
    expect_gt(depth(held, "S"), depth(held, "T"))
  }
  # Straightening the fan into J brings A down to it, past T.
  z <- drawing(data.frame(node = c("A", "B", "T", "J"), x = c(-4, 4, -4, 0), y = c(0, 0, -8, -20)),
    list("A J" = rep(1:0, c(4, 16)), "B J" = rep(c(0, -1), c(16, 4)), "T J" = rep(1:0, c(4, 8))))
  free <- .straighten_fans(z$nodes, z$routes)
  expect_lt(depth(free, "A"), depth(free, "T"))
  held <- .straighten_fans(z$nodes, z$routes, align = list(c("A", "T")))
  expect_gt(depth(held, "A"), depth(held, "T"))
})

test_that("an aligned line reserves the waypoints of its own arrows", {
  graph <- igraph::graph_from_edgelist(rbind(c("X", "M"), c("M", "N"), c("N", "Y"), c("X", "Y"), c("X", "N")))
  proper <- .proper_graph(graph, .assign_layers(graph))
  names <- igraph::V(proper$graph)$name
  # X -> Y passes the ranks of M and N; X -> N is no arrow of the group.
  expect_identical(names[.alignment_lines(proper, list(c("Y", "X")))[[1L]]],
    c("X", "Y", "X -> Y @ 1", "X -> Y @ 2"))
  # Only arrows between successive members run along the line.
  expect_identical(names[.alignment_lines(proper, list(c("X", "M", "Y")))[[1L]]], c("X", "M", "Y"))
})

test_that("line positions satisfy the order in every rank, or there are none", {
  expect_identical(.separated_positions(c(0, 0), cbind(1, 2)), c(-2, 2))
  expect_identical(.separated_positions(c(0, 9), cbind(1, 2)), c(0, 9))
  expect_null(.separated_positions(c(0, 0), rbind(c(1, 2), c(2, 1))))
  # Two groups that change sides between the ranks: only one order is left.
  layer <- c(0, 1, 0, 1)
  lines <- list(1:2, 3:4)
  expect_length(.aligned_positions(c(0, 0, 4, 4), layer, c(1, 1, 2, 2), LETTERS[1:4], lines), 2L)
  crossed <- .aligned_positions(c(0, 4, 4, 0), layer, c(1, 2, 2, 1), LETTERS[1:4], lines)
  expect_length(crossed, 1L)
  expect_equal(abs(crossed[[1L]][1:2] - crossed[[1L]][3:4]), c(4, 4))
})

test_that("ordering = \"none\" keeps the supplied order around the line", {
  # Another order of a rank would have fewer crossings in both.
  cases <- list(
    list(edges = "A C B D C D A E B E C E", nodes = c("B", "E", "C", "D", "A"), align = c("B", "D")),
    list(edges = "A C A D C D A E B E C E", nodes = c("A", "C", "E", "B", "D"), align = c("B", "E")))
  for (case in cases) {
    graph <- igraph::graph_from_data_frame(.gallery_edge_list(case$edges), vertices = case$nodes)
    a <- layout_metro_dag(graph, ordering = "none", align = case$align, direction = "down")
    for (rank in split(a$nodes, a$nodes$layer))
      expect_identical(rank$node[order(rank$x)], case$nodes[case$nodes %in% rank$node])
  }
})

test_that("held coordinates limit the fit of the others", {
  free <- rep(FALSE, 3L)
  expect_equal(.isotonic_fit(c(3, 1, 2), free), c(2, 2, 2))
  expect_equal(.isotonic_fit(c(5, 0, 1), c(FALSE, TRUE, FALSE)), c(0, 0, 1))
  expect_equal(.isotonic_fit(c(0, 5, -5, 3), c(TRUE, FALSE, FALSE, TRUE)), c(0, 0, 0, 3))
  expect_equal(.isotonic_fit(c(1, 2), c(TRUE, TRUE)), c(1, 2))
})

test_that("members may move along the causal direction, but not past each other", {
  nodes <- c("A", "B", "C")
  group <- list(c("C", "A"))
  expect_true(.alignment_order_kept(c(0, 1, 2), 0:2, nodes, group))
  expect_true(.alignment_order_kept(c(1, 0, 5), 0:2, nodes, group))
  expect_false(.alignment_order_kept(c(1, 0, 1), 0:2, nodes, group))
  expect_false(.alignment_order_kept(c(2, 0, 1), 0:2, nodes, group))
  expect_true(.alignment_order_kept(c(2, 0, 1), 0:2, nodes, list()))
})

test_that("shuffled starting orders permute each rank by name alone", {
  graph <- .test_gallery_graph(4L)
  start <- function(graph, shuffle) {
    proper <- .proper_graph(graph, .assign_layers(graph))
    ord <- .order_layers(proper$graph, proper$layer, sweeps = 0L, shuffle = shuffle)
    names(ord) <- igraph::V(proper$graph)$name
    list(ord = ord, layer = proper$layer)
  }
  orders <- lapply(0:4, function(k) start(graph, k))
  for (z in orders) for (rank in split(z$ord, z$layer))
    expect_setequal(rank, seq_along(rank))
  expect_identical(anyDuplicated(lapply(orders, `[[`, "ord")), 0L)
  edges <- igraph::as_edgelist(graph)
  reversed <- igraph::graph_from_edgelist(edges[nrow(edges):1L, ])
  for (k in 0:4) {
    other <- start(reversed, k)$ord
    expect_identical(other[names(orders[[k + 1L]]$ord)], orders[[k + 1L]]$ord)
  }
})
