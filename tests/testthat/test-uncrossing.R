# The `uncross` stage removes crossings that a finished drawing does not need
# (R/uncrossing.R), by giving arrows the cheapest route past all the others.

.uncross_star <- function(k, out = TRUE) {
  leaves <- paste0("B", seq_len(k))
  if (out) data.frame(from = "A", to = leaves) else data.frame(from = leaves, to = "A")
}

.uncross_confounders <- function(k) {
  common <- paste0("C", seq_len(k))
  data.frame(from = c("X", rep(common, each = 2L)), to = c("Y", rep(c("X", "Y"), k)))
}

.without_uncross <- function(code) {
  old <- options(metrodag.control = list(stages = c(uncross = FALSE)))
  on.exit(options(old), add = TRUE)
  code
}

# Drawings before and after the stage. Facing down, a layout is in the frame
# of the layout passes, so each graph is laid out once and the stage run on it.
.uncross_names <- c("six_causes", "causes", "effects", "confounders_3", "confounders_5", "dense",
  "longitudinal")
.uncross_drawing <- .test_memo(function(name) {
  before <- after <- .without_uncross(if (name == "longitudinal")
    .test_gallery_layout(6L, direction = "down") else layout_metro_dag(switch(name,
    six_causes = .uncross_star(6L, out = FALSE), causes = .uncross_star(7L, out = FALSE),
    effects = .uncross_star(8L),
    confounders_3 = .uncross_confounders(3L), confounders_5 = .uncross_confounders(5L),
    dense = metrodag_examples("dense")), direction = "down"))
  after$edges <- .uncross_routes(before$nodes, before$edges)
  list(before = before, after = after)
})

# The routes of such a drawing as profiles, and what the search needs to know.
.uncross_case <- function(layout) {
  nodes <- layout$nodes; edges <- layout$edges
  top <- 2 * max(nodes$y); depth <- top - 2 * min(nodes$y) + 1
  rows <- unname(split(seq_len(nrow(edges)), edges$edge_id))
  first <- vapply(rows, `[`, integer(1), 1L)
  profiles <- vapply(rows, .route_profile, numeric(depth), edges = edges, top = top, depth = depth)
  list(profiles = profiles, map = .uncross_map(profiles, edges$from[first], edges$to[first],
    data.frame(node = nodes$node, x = 2 * nodes$x, t = top - 2 * nodes$y + 1), 1.6))
}

# Every route of `steps` steps between two positions, one per column.
.uncross_all_routes <- function(from, to, steps) {
  moves <- as.matrix(expand.grid(rep(list(-1:1), steps)))
  moves <- moves[rowSums(moves) == to - from, , drop = FALSE]
  routes <- matrix(from, steps + 1L, nrow(moves))
  for (t in seq_len(steps)) routes[t + 1L, ] <- routes[t, ] + moves[, t]
  routes
}

# The geometry of a layout, whatever the order of its arrows.
.uncross_geometry <- function(layout) {
  e <- layout$edges[order(layout$edges$from, layout$edges$to, layout$edges$segment, method = "radix"),
    c("from", "to", "segment", "x", "y", "xend", "yend", "bend")]
  rownames(e) <- NULL
  e
}

test_that("stars, which are trees, are drawn without crossings", {
  for (name in c("six_causes", "causes", "effects")) {
    drawing <- .uncross_drawing(name)
    expect_gt(count_crossings(drawing$before), 0L)
    expect_identical(count_crossings(drawing$after), 0L, label = paste("crossings among", name))
  }
})

test_that("confounder fans keep few crossings", {
  # Confounders on one side of the arrow X -> Y cross once per pair, so these
  # are the fewest with the confounders split between its two sides.
  expect_lte(count_crossings(.uncross_drawing("confounders_3")$after), 1L)
  expect_lte(count_crossings(.uncross_drawing("confounders_5")$after), 4L)
})

test_that("rerouted arrows stay attached, clear of stations and within the drawing", {
  for (name in .uncross_names) {
    drawing <- .uncross_drawing(name)
    before <- layout_metrics(drawing$before)
    # layout_metrics() checks that each route is continuous and attached.
    after <- layout_metrics(drawing$after)
    expect_lte(after$crossings, before$crossings)
    expect_identical(after$node_edge_collisions, 0L)
    expect_equal(after$directional_consistency, 1)
    expect_lte(after$area, before$area)
    e <- drawing$after$edges
    expect_identical(e$bend, unlist(lapply(split(e, e$edge_id), function(e)
      c(FALSE, diff((e$xend - e$x) / (e$y - e$yend)) != 0)), use.names = FALSE))
    # Straight arrows keep their route.
    routes <- lapply(drawing, function(layout) {
      geometry <- .uncross_geometry(layout)
      split(geometry, paste(geometry$from, geometry$to))
    })
    straight <- !vapply(routes$before, function(e) any(e$bend), logical(1))
    expect_equal(routes$after[straight], routes$before[straight], ignore_attr = TRUE)
  }
})

test_that("finished drawings hide no crossing from count_crossings()", {
  # It counts arrows that change sides, not those that meet and both turn away.
  for (name in .uncross_names) for (layout in .uncross_drawing(name)) {
    case <- .uncross_case(layout)
    expect_equal(.routes_price(case$profiles, seq_len(ncol(case$profiles)), case$map)[["crossings"]],
      count_crossings(layout))
  }
})

test_that("a second pass over a finished drawing never makes it worse", {
  for (name in .uncross_names) {
    layout <- .uncross_drawing(name)$after
    again <- .uncross_routes(layout$nodes, layout$edges)
    expect_lte(count_crossings(again), count_crossings(layout))
  }
})

test_that("components are rerouted as if each were alone", {
  one <- .uncross_drawing("causes")
  shift <- diff(range(one$before$nodes$x)) + 6
  beside <- function(layout) {
    nodes <- layout$nodes; edges <- layout$edges
    nodes$node <- paste0("Z", nodes$node); nodes$x <- nodes$x + shift
    edges$from <- paste0("Z", edges$from); edges$to <- paste0("Z", edges$to)
    edges$x <- edges$x + shift; edges$xend <- edges$xend + shift
    edges$edge_id <- edges$edge_id + max(edges$edge_id)
    layout$nodes <- rbind(layout$nodes, nodes); layout$edges <- rbind(layout$edges, edges)
    layout
  }
  two <- beside(one$before)
  two$edges <- .uncross_routes(two$nodes, two$edges)
  expect_equal(.uncross_geometry(two), .uncross_geometry(beside(one$after)))
})

test_that("a drawing without crossings, or beyond the work budget, is left alone", {
  layout <- .without_uncross(layout_metro_dag(metrodag_examples("causal"), direction = "down"))
  expect_identical(.uncross_routes(layout$nodes, layout$edges), layout$edges)
  layout <- .uncross_drawing("effects")$before
  expect_identical(.uncross_routes(layout$nodes, layout$edges, max_work = 1), layout$edges)
  old <- options(metrodag.control = list(budgets = c(uncross = 1)))
  on.exit(options(old), add = TRUE)
  expect_identical(layout_metro_dag(.uncross_star(8L))$parameters$stages[["uncross"]],
    "skipped (budget)")
})

test_that("layout_metro_dag() runs the stage last, whatever the input order", {
  drawing <- .uncross_drawing("effects")
  expect_identical(drawing$before$parameters$stages[["uncross"]], "disabled")
  layout <- layout_metro_dag(.uncross_star(8L)[8:1, ], direction = "down")
  expect_identical(layout$parameters$stages[["uncross"]], "ran")
  expect_equal(.uncross_geometry(layout), .uncross_geometry(drawing$after))
  expect_equal(layout$nodes[match(drawing$before$nodes$node, layout$nodes$node), c("x", "y")],
    drawing$before$nodes[c("x", "y")], ignore_attr = TRUE)
  # It also reads the whole-unit steps of a drawing without the half-grid pass.
  old <- options(metrodag.control = list(stages = c(half_grid = FALSE)))
  on.exit(options(old), add = TRUE)
  expect_identical(count_crossings(layout_metro_dag(.uncross_star(8L))), 0L)
})

test_that("the route found for an arrow is the cheapest of all its routes", {
  # A -> X among arrows from its source, to its target and between other
  # stations, all on random routes, with a station O somewhere in between.
  set.seed(37)
  from <- c("A", "A", "B", "C"); to <- c("X", "Y", "X", "Z")
  found <- 0L
  for (case in 1:25) {
    steps <- sample(4:6, 1L)
    x <- c(A = 0, B = sample(c(-4, -2, 2, 4), 1L), C = sample(c(-6, 6), 1L), X = sample(-3:3, 1L),
      Y = sample(c(-4, 4), 1L), Z = sample(c(-7, -3, 7), 1L), O = sample(-4:4, 1L))
    routes <- Map(function(a, b) .uncross_all_routes(x[[a]], x[[b]], steps), from, to)
    drawn <- which(vapply(routes, ncol, integer(1)) > 0L)
    profiles <- vapply(routes[drawn], function(r) r[, sample.int(ncol(r), 1L)], numeric(steps + 1L))
    map <- .uncross_map(profiles, from[drawn], to[drawn], data.frame(node = names(x), x = x,
      t = c(1, 1, 1, steps + 1, steps + 1, steps + 1, sample(2:steps, 1L))), 1.6)
    price <- apply(routes[[1L]], 2L, function(r) .arrow_price(1L, r, profiles, map)[["price"]])
    within <- colSums(routes[[1L]] < map$low[1L] | routes[[1L]] > map$high[1L]) == 0
    best <- .best_route(1L, profiles, map)
    # Shared track with an unrelated arrow, and a station in the way, are out.
    if (min(price[within]) >= .uncross_price$unrelated) {
      expect_null(best)
      next
    }
    found <- found + 1L
    expect_identical(best$price, min(price[within]))
    expect_identical(.arrow_price(1L, best$route, profiles, map)[["price"]], best$price)
  }
  expect_gt(found, 10L)
})

test_that("arrows that meet and both turn away count as crossing", {
  stations <- data.frame(node = c("A", "B", "C", "D"), x = c(0, 8, 0, 8), t = c(1, 1, 9, 9))
  crossings <- function(p, q, from, to) {
    profiles <- cbind(p, q, deparse.level = 0L)
    .routes_price(profiles, 1:2, .uncross_map(profiles, from, to, stations, 1.6))[["crossings"]]
  }
  left <- c(0:4, 3:0); right <- c(8:4, 5:8)
  # The same lines, read as ">" on "<" and as an X.
  expect_identical(crossings(left, right, c("A", "B"), c("C", "D")), 1)
  expect_identical(crossings(0:8, 8:0, c("A", "B"), c("D", "C")), 1)
  # An arrow that goes straight on is only touched, or not even met.
  expect_identical(crossings(c(0:4, 3:0), rep(4, 9), c("A", "B"), c("C", "D")), 0)
  expect_identical(crossings(left, right + 1, c("A", "B"), c("C", "D")), 0)
  # Arrows to one station may join, but not part again on the way.
  expect_identical(crossings(c(0:4, 4, 4, 4, 4), c(8:4, 4, 4, 4, 4), c("A", "B"), c("C", "C")), 0)
  expect_identical(crossings(c(0:4, 4, 3, 2, 1), c(8:4, 4, 5, 4, 3), c("A", "B"), c("C", "C")), 1)
})

test_that("a straight crossing costs the same on and between grid points", {
  stations <- data.frame(node = c("A", "B", "C", "D"), x = c(0, 8, 0, 8), t = c(1, 1, 9, 9))
  price <- function(other) {
    profiles <- cbind(0:8, other, deparse.level = 0L)
    map <- .uncross_map(profiles, c("A", "B"), c("D", "C"), stations, 1.6)
    .arrow_price(1L, profiles[, 1L], profiles, map)[["price"]]
  }
  expect_identical(price(8:0), price(9:1))
  expect_identical(price(8:0) - price(rep(20, 9)), .uncross_price$crossing)
  # Where one of them turns, a reader may go on along the wrong one.
  expect_gt(price(c(8:4, 4, 4, 4, 4)), price(8:0))
})
