# Crossing reduction starts from the order of the names and, in a crowded graph,
# from five other fixed orders as well. One of these replaces the order by name
# only if it saves at least three crossings (`start_saving`).

# A matching of a, b, c, d with e, f, g, h, and the six starting orders replaced
# by given ones: `...` lists the places of e to h that each of them ends in. The
# crossings of the matching are the pairs of targets in reversed order. Returns
# the places of the chosen start and the orders that were computed for it.
.test_choose_start <- function(..., ordering = "barycenter", sweeps = 8L, reverse = FALSE) {
  graph <- igraph::graph_from_edgelist(cbind(letters[1:4], letters[5:8]))
  proper <- .proper_graph(graph, as.integer(igraph::V(graph)$name > "d"))
  at <- match(igraph::V(proper$graph)$name, letters)
  places <- list(...)
  tried <- integer()
  testthat::local_mocked_bindings(.start_order = function(proper, ordering, sweeps, k = 1L) {
    tried <<- c(tried, k)
    c(1:4, places[[k]])[at]
  }, .package = "metrodag")
  start <- .ordered_start(proper, ordering, sweeps, reverse = reverse)
  targets <- match(5:8, at)
  # The coordinates belong to the order.
  testthat::expect_identical(rank(start$x[targets]), as.numeric(start$ord[targets]))
  list(start$ord[targets], tried)
}

# Places of the four targets with none, one, two, three and all six pairs crossed.
.test_places <- list(none = 1:4, one = c(2L, 1L, 3L, 4L), two = c(3L, 1L, 2L, 4L),
  three = c(4L, 1L, 2L, 3L), six = 4:1)

test_that("another starting order is used only if it saves three crossings", {
  with(.test_places, {
    expect_identical(.test_choose_start(three, one, two, one, three, two), list(three, 1:6))
    expect_identical(.test_choose_start(three, one, two, none, three, two), list(none, 1:6))
    expect_identical(.test_choose_start(six, six, three, six, two, six), list(two, 1:6))
    # With fewer than three crossings left, no other order can save three.
    expect_identical(.test_choose_start(two, none, none, none, none, none), list(two, 1L))
  })
})

test_that("the least saving is an internal control", {
  old <- options(metrodag.control = list(start_saving = 1L)); on.exit(options(old), add = TRUE)
  with(.test_places, {
    expect_identical(.test_choose_start(two, two, one, two, two, two), list(one, 1:6))
    options(metrodag.control = list(start_saving = Inf))
    expect_identical(.test_choose_start(six, none, none, none, none, none), list(six, 1L))
  })
})

test_that("unordered ranks, zero sweeps and the reversed restart keep their one order", {
  with(.test_places, {
    expect_identical(.test_choose_start(six, none, none, none, none, none, ordering = "none"),
      list(six, 1L))
    expect_identical(.test_choose_start(six, none, none, none, none, none, sweeps = 0L),
      list(six, 1L))
    expect_identical(.test_choose_start(none, six, none, none, none, none, reverse = TRUE),
      list(six, 2L))
  })
})

test_that("the best start has the fewest crossings, then the shortest steps", {
  graph <- igraph::graph_from_edgelist(cbind(letters[1:4], letters[5:8]))
  proper <- .proper_graph(graph, as.integer(igraph::V(graph)$name > "d"))
  at <- match(igraph::V(proper$graph)$name, letters)
  start <- function(places, x) list(ord = c(1:4, places)[at], x = c(4 * 1:4, x)[at])
  crossed <- start(c(2L, 1L, 3L, 4L), c(8, 4, 12, 16))
  far <- start(1:4, 4 * 1:4 + 20)
  near <- start(1:4, 4 * 1:4 + 4)
  other <- start(1:4, 4 * 1:4 - 4)
  expect_identical(.best_start(list(crossed, far), proper), far)
  expect_identical(.best_start(list(crossed, far, near, other), proper), near)
  expect_identical(.best_start(list(other, near, crossed), proper), other)
})

test_that("a crowded DAG has fewer crossings than from the order of the names", {
  graph <- metrodag_examples("random", n = 12, probability = 2.5 / 12, seed = 11)
  proper <- .proper_graph(graph, .assign_layers(graph, "longest"))
  ends <- igraph::ends(proper$graph, igraph::E(proper$graph), names = FALSE)
  left <- function(ord) .crossings_for_orders(ends, proper$layer, ord)
  six <- vapply(1:6, function(k) left(.start_order(proper, "barycenter", 8L, k)), integer(1))
  expect_lte(min(six), six[1L] - 3L)
  expect_identical(left(.ordered_start(proper, "barycenter", 8L)$ord), min(six))
  # The refinement stages come later and take most of the time.
  stages <- stats::setNames(rep(FALSE, length(.metro_layout_stages)), .metro_layout_stages)
  old <- options(metrodag.control = list(stages = stages)); on.exit(options(old), add = TRUE)
  after <- layout_metro_dag(graph)
  # The same graph with its arrows and nodes in another order starts alike.
  ends <- igraph::as_edgelist(graph)
  turned <- layout_metro_dag(igraph::graph_from_edgelist(ends[nrow(ends):1L, ]))
  expect_equal(turned$nodes[match(after$nodes$node, turned$nodes$node), c("node", "x", "y")],
    after$nodes[c("node", "x", "y")], ignore_attr = TRUE)
  options(metrodag.control = list(stages = stages, start_saving = Inf))
  expect_lt(layout_metrics(after)$crossings, layout_metrics(layout_metro_dag(graph))$crossings)
})
