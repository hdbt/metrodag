# `like` mirrors a new layout to match an earlier drawing (R/orientation.R).

.like_edges <- data.frame(from = c("C", "C", "X", "X", "M"), to = c("X", "Y", "M", "Y", "Y"))
.like_first <- .test_once(function() layout_metro_dag(.like_edges))
.like_geometry <- function(layout) unclass(layout)[c("nodes", "edges", "direction")]

# The pairs of nodes in both layouts that lie in the same order across the
# causal direction, less those in the opposite order.
.like_order <- function(a, b) {
  nodes <- intersect(a$nodes$node, b$nodes$node)
  pairs <- utils::combn(length(nodes), 2L)
  steps <- function(layout) {
    at <- layout$nodes[[if (layout$direction %in% c("left", "right")) "y" else "x"]]
    at <- at[match(nodes, layout$nodes$node)]
    sign(at[pairs[1L, ]] - at[pairs[2L, ]])
  }
  sum(steps(a) * steps(b))
}

test_that("`like` keeps an edited drawing the right way up and changes nothing else", {
  first <- .like_first()
  # Without its arrow from C to Y, the graph is drawn upside down. Choose
  # another edit if a change to the layout search ends that.
  edited <- layout_metro_dag(.like_edges[-2, ])
  expect_lt(.like_order(edited, first), 0)
  matched <- layout_metro_dag(.like_edges[-2, ], like = first)
  expect_identical(.like_order(matched, first), -.like_order(edited, first))
  expect_equal(layout_metrics(matched), layout_metrics(edited))
  expect_true(matched$parameters$mirrored)
  expect_output(print(matched), "Mirrored to match `like`", fixed = TRUE)
  matched$parameters$mirrored <- NULL
  expect_identical(matched$parameters, edited$parameters)
  # A layout that is the right way up stays as it is, and one made without
  # `like` says nothing about it.
  same <- layout_metro_dag(.like_edges, like = first)
  expect_identical(.like_geometry(same), .like_geometry(first))
  expect_false(same$parameters$mirrored)
  expect_false("mirrored" %in% names(first$parameters))
  expect_output(print(same), "^((?!Mirrored).)*$", perl = TRUE)
})

test_that("a layout matches its mirror image in every direction, with any constraints", {
  waves <- data.frame(from = c("X1", "X1", "Y1"), to = c("X2", "Y2", "Y2"))
  arguments <- list(
    plain = list(.like_edges),
    ranks = list(.like_edges, rank = c(C = 1, X = 2, M = 3, Y = 5)),
    align = list(waves, rank = c(X1 = 1, Y1 = 1, X2 = 2, Y2 = 2), align = list(c("X1", "X2"), c("Y1", "Y2"))),
    components = list(rbind(.like_edges, data.frame(from = c("P", "P"), to = c("Q", "R")))))
  if (requireNamespace("dagitty", quietly = TRUE))
    arguments$latent <- list(dagitty::dagitty("dag { X -> Y ; X <-> Y ; C -> X }"), bidirected = "latent")
  for (name in names(arguments)) {
    down <- do.call(layout_metro_dag, c(arguments[[name]], direction = "down"))
    upside <- .mirror_layout(down)
    expect_false(identical(upside$edges, down$edges), info = name)
    for (direction in .test_directions) {
      info <- paste(name, direction)
      layout <- .test_rotate_layout(down, direction)
      mirror <- .mirror_layout(layout)
      # Mirrored and then turned is turned and then mirrored, and the mirror
      # image of a mirror image is the layout.
      expect_identical(.like_geometry(mirror), .like_geometry(.test_rotate_layout(upside, direction)), info = info)
      expect_identical(.like_geometry(.mirror_layout(mirror)), .like_geometry(layout), info = info)
      expect_identical(.like_geometry(.metro_match_layout(layout, mirror)), .like_geometry(mirror), info = info)
      expect_identical(.like_geometry(.metro_match_layout(layout, layout)), .like_geometry(layout), info = info)
      expect_equal(layout_metrics(mirror), layout_metrics(layout), info = info)
      expect_no_error(plot_metro_dag(mirror))
      # `order` still counts the nodes of a rank across the causal direction.
      across <- if (direction %in% c("left", "right")) "y" else "x"
      part <- igraph::components(layout$graph)$membership[mirror$nodes$node]
      for (nodes in split(mirror$nodes, list(part, mirror$nodes$layer), drop = TRUE))
        expect_identical(order(nodes$order), order(nodes[[across]]), info = info)
    }
  }
  # An arrow that passes a rank has a place in its order too: B and C, which
  # come second beside the arrow from A to D, come first in the mirror image.
  layout <- layout_metro_dag(data.frame(from = c("A", "B", "C", "A"), to = c("B", "C", "D", "D")))
  expect_identical(layout$nodes$order[match(LETTERS[1:4], layout$nodes$node)], c(1L, 2L, 2L, 1L))
  expect_identical(.mirror_layout(layout)$nodes$order, rep(1L, 4L))
})

test_that("arrows decide which way up nodes on one line are drawn", {
  # Two stations on one line, joined by an arrow that leaves it to one side.
  arc <- function(side) structure(list(
    nodes = data.frame(node = c("A", "B"), x = c(0, 4), y = 0, layer = 1:2, order = 1L,
      label_x = c(0, 4), label_y = 0),
    edges = data.frame(from = "A", to = "B", edge_id = 1L, segment = 1:3, x = c(0, 1, 3),
      y = c(0, side, side), xend = c(1, 3, 4), yend = c(side, side, 0)),
    graph = igraph::make_graph(c("A", "B")), direction = "right", parameters = list()),
    class = "metrodag_layout")
  matched <- .metro_match_layout(arc(1), arc(-1))
  expect_true(matched$parameters$mirrored)
  expect_identical(matched$nodes$y, c(1, 1))
  expect_identical(range(matched$edges$y), c(0, 1))
  expect_false(.metro_match_layout(arc(1), arc(2))$parameters$mirrored)
  # Where the arrows do not decide either, the layout stays as it is.
  expect_false(.metro_match_layout(arc(1), arc(0))$parameters$mirrored)
})

test_that("plots, comparisons and layouts in other directions can be matched", {
  old <- options(metrodag.layout_cache = TRUE)
  on.exit(options(old), add = TRUE)
  edited <- .like_edges[-2, ]
  views <- list(Crude = list(exposure = "X"), Adjusted = list(exposure = "X", adjusted = "C"))
  first <- .like_first()
  wanted <- .like_geometry(layout_metro_dag(edited, like = first))
  plot <- metro_dag(first, exposure = "X", outcome = "Y")
  drawings <- list(plot, compare_metro_dags(first, views = views),
    layout_metro_dag(.like_edges, direction = "down"), layout_metro_dag(.like_edges, direction = "left"))
  for (like in drawings)
    expect_identical(.like_geometry(layout_metro_dag(edited, like = like)), wanted)
  # metro_dag() and compare_metro_dags() pass `like` on.
  expect_identical(.like_geometry(attr(metro_dag(edited, like = plot), "metrodag_layout")), wanted)
  expect_identical(.like_geometry(compare_metro_dags(edited, views = views, like = plot)$layout), wanted)
})

test_that("`like` must be a drawing of some of the same variables", {
  first <- .like_first()
  expect_error(layout_metro_dag(.like_edges, like = "first"), "`like` is a character string. Supply a metrodag_layout")
  expect_error(metro_dag(.like_edges, like = .like_edges), "`like` is an object of class")
  expect_error(layout_metro_dag(.like_edges, like = ggplot2::ggplot()), "`like` is a ggplot that MetroDAG did not draw")
  expect_warning(other <- layout_metro_dag(data.frame(from = "P", to = "Q"), like = first),
    "`like` has no nodes in common with `graph`")
  expect_false(other$parameters$mirrored)
  expect_warning(layout_metro_dag(data.frame(from = "X", to = "Q"), like = first),
    "`like` has only one node in common")
  # A single station has no order to keep.
  single <- igraph::set_vertex_attr(igraph::make_empty_graph(1), "name", value = "Z")
  expect_no_warning(layout_metro_dag(single, like = first))
  # A finished layout keeps its geometry.
  expect_error(metro_dag(first, like = first), "omit direction, .* bidirected and like")
  expect_error(plot_metro_dag(first, like = first), "cannot take `like`")
  expect_error(compare_metro_dags(first, views = list(A = list(), B = list()), like = first), "When reusing a layout")
})
