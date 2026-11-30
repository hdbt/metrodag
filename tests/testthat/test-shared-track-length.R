test_that("shared-track length counts each pair over partial diagonal overlaps", {
  graph <- igraph::graph_from_edgelist(rbind(c("A", "D"), c("A", "C"), c("B", "D")))
  layout <- layout_metro_dag(direction = "down", graph, rank = c(A = 0, B = 1, C = 2, D = 3))
  position <- c(A = 0, B = 2, C = 4, D = 6)[layout$nodes$node]
  layout$nodes$x <- layout$nodes$label_x <- unname(position)
  layout$nodes$y <- layout$nodes$label_y <- -unname(position)
  ends <- igraph::as_edgelist(graph)
  layout$edges <- do.call(rbind, lapply(seq_len(nrow(ends)), function(i) {
    a <- match(ends[i, 1L], layout$nodes$node); b <- match(ends[i, 2L], layout$nodes$node)
    count <- layout$nodes$x[b] - layout$nodes$x[a]
    e <- .route_from_moves(layout$nodes$x[a], layout$nodes$y[a], rep(1, count))
    e$from <- ends[i, 1L]; e$to <- ends[i, 2L]; e$edge_id <- i
    e$segment <- seq_len(nrow(e)); e$bend <- FALSE; e$path_id <- NA_integer_
    e[, names(.empty_routes())]
  }))
  for (direction in c("down", "right", "up", "left")) {
    trial <- .test_rotate_layout(layout, direction)
    metrics <- layout_metrics(trial)
    expect_equal(metrics$shared_track_length, 10 * sqrt(2))
    expect_equal(metrics$overlap_segments, 3L)
    trial$edges <- trial$edges[nrow(trial$edges):1L, ]
    trial$edges$edge_id <- factor(trial$edges$edge_id, levels = 1:4)
    expect_equal(layout_metrics(trial), metrics)
  }
})

# Arrows s1 -> t1, s2 -> t2, ... along `paths`, each a two-column matrix of
# the points that the arrow passes through, as a layout facing down.
.test_track_layout <- function(paths) {
  ids <- seq_along(paths)
  graph <- igraph::graph_from_edgelist(cbind(paste0("s", ids), paste0("t", ids)))
  edges <- do.call(rbind, lapply(ids, function(k) {
    p <- paths[[k]]; m <- nrow(p)
    data.frame(from = paste0("s", k), to = paste0("t", k), edge_id = k,
      segment = seq_len(m - 1L), x = p[-m, 1L], y = p[-m, 2L], xend = p[-1L, 1L],
      yend = p[-1L, 2L], bend = FALSE, path_id = NA_integer_)
  }))
  ends <- do.call(rbind, lapply(paths, function(p) p[c(1L, nrow(p)), , drop = FALSE]))
  nodes <- data.frame(node = as.vector(rbind(paste0("s", ids), paste0("t", ids))),
    x = ends[, 1L], y = ends[, 2L])
  nodes$label_x <- nodes$x; nodes$label_y <- nodes$y
  structure(list(graph = graph, nodes = nodes, edges = edges, direction = "down"),
    class = "metrodag_layout")
}

# Random paths that often share tracks: a trunk from the origin with
# stationary steps, then arrows of up to three straight runs from nearby
# starts. Each layout uses stationary steps and three directions, drawn from
# the eight octilinear ones and two other slopes.
.test_track_paths <- function(count, scale = c(1, 1), offset = c(0, 0), integer = FALSE) {
  moves <- rbind(c(0, 0), c(1, 0), c(-1, 0), c(0, 1), c(0, -1), c(1, 1), c(-1, -1),
    c(1, -1), c(-1, 1), c(1, 2), c(-2, -1))
  directions <- moves[c(1L, sample(2:nrow(moves), 3L)), , drop = FALSE]
  lapply(seq_len(count), function(k) {
    runs <- sample(nrow(directions), sample(1:3, 1L), replace = TRUE)
    steps <- if (k == 1L) c(2L, 1L, 2L, 2L, 1L, rep(2L, sample(3:7, 1L))) else
      rep(runs, sample(1:5, length(runs), replace = TRUE))
    start <- if (k == 1L) c(0, 0) else sample(0:1, 2L, replace = TRUE)
    p <- rbind(start, cbind(start[1L] + cumsum(directions[steps, 1L]),
      start[2L] + cumsum(directions[steps, 2L])))
    p <- cbind(offset[1L] + scale[1L] * p[, 1L], offset[2L] + scale[2L] * p[, 2L])
    if (integer) storage.mode(p) <- "integer"
    unname(p)
  })
}

test_that("shared tracks equal the pairwise loop on random routes", {
  set.seed(29)
  # Decimal scales and large offsets make collinearity and sums depend on
  # rounding; integer coordinates use integer arithmetic in the loop.
  variants <- list(list(), list(scale = c(0.1, 0.3)),
    list(scale = c(0.7, 0.1), offset = c(1e3, -7.7)), list(integer = TRUE),
    list(scale = c(1 / 3, 1), offset = c(-0.2, 1e6)))
  for (trial in 1:40) {
    paths <- do.call(.test_track_paths, c(list(sample(4:10, 1L)), variants[[trial %% 5L + 1L]]))
    layout <- .test_rotate_layout(.test_track_layout(paths), .test_directions[trial %% 4L + 1L])
    if (trial %% 3L == 0L) {
      layout$edges <- layout$edges[sample(nrow(layout$edges)), , drop = FALSE]
      layout$edges$edge_id <- factor(layout$edges$edge_id,
        levels = rev(unique(layout$edges$edge_id)))
    }
    .expect_shared_tracks_as_loop(layout, info = paste("trial", trial))
  }
})

test_that("each run's overlaps are added up as in the pairwise loop", {
  # Arrows along one track, with decimal ends. Where sum() accumulates in
  # extended precision, as on x86_64, the second arrow's five overlaps add
  # up to 1.3999999999999999 with sum(), as the loop added them, but to
  # 1.4000000000000001 one at a time in double precision.
  bottom <- c(0, -0.2, 0.5, 0.9, -0.1, -0.3, 0.6, 0.3, 0.7)
  top <- c(1.3, 0.7, 0.7, 1.2, 0.4, 0.1, 1.1, 0.6, 1.0)
  layout <- .test_track_layout(lapply(seq_along(bottom),
    function(k) cbind(0, c(bottom[k], top[k]))))
  for (direction in .test_directions)
    .expect_shared_tracks_as_loop(.test_rotate_layout(layout, direction), info = direction)
})

test_that("runs that meet end to start within rounding count as in the pairwise loop", {
  # The second arrow starts just before the end of the first along x and just
  # after it along y, so their y ranges are disjoint, but rounded differences
  # make the runs collinear and their x ranges overlap. The loop counted them
  # as a shared track; candidates that required both ranges to meet would not.
  eps <- .Machine$double.eps
  layout <- .test_track_layout(list(rbind(c(-2, -2), c(1, 1)),
    rbind(c(1 - eps, 1 + eps), c(4, 4))))
  for (direction in .test_directions) {
    rotated <- .test_rotate_layout(layout, direction)
    .expect_shared_tracks_as_loop(rotated, info = direction)
    expect_identical(layout_metrics(rotated)$overlap_segments, 1L, info = direction)
  }
})

test_that("shared tracks ignore stationary steps and need two routes", {
  none <- data.frame(overlap_segments = 0L, shared_track_length = 0)
  graphs <- list(chain = metrodag_examples("chain"),
    single = igraph::graph_from_edgelist(cbind("A", "B")),
    empty = metrodag_examples("random", n = 3L, probability = 0))
  for (name in names(graphs)) for (layout in .test_layouts_by_direction(graphs[[name]])) {
    .expect_shared_tracks_as_loop(layout, info = name)
    expect_identical(layout_metrics(layout)[names(none)], none, info = name)
  }
  # A route that doubles back shares no track with another edge.
  back <- .test_track_layout(list(cbind(0, c(0, 3, 1))))
  .expect_shared_tracks_as_loop(back)
  expect_identical(layout_metrics(back)[names(none)], none)
  # A stationary step before each route and after each of its steps changes
  # nothing.
  pad <- function(e) {
    first <- e[1L, ]; first$xend <- first$x; first$yend <- first$y
    after <- e; after$x <- after$xend; after$y <- after$yend
    z <- rbind(first, e, after)[order(c(0, 2 * seq_len(nrow(e)) - 1, 2 * seq_len(nrow(e)))), ]
    z$segment <- seq_len(nrow(z))
    z
  }
  set.seed(31)
  for (trial in 1:10) {
    layout <- .test_track_layout(.test_track_paths(sample(4:8, 1L), scale = c(0.1, 0.3)))
    padded <- layout
    padded$edges <- do.call(rbind, lapply(split(layout$edges, layout$edges$edge_id), pad))
    .expect_shared_tracks_as_loop(padded, info = paste("trial", trial))
    expect_identical(layout_metrics(padded)[names(none)], layout_metrics(layout)[names(none)],
      info = paste("trial", trial))
  }
})

test_that("layout_metrics() measures integer coordinates as it measures doubles", {
  # Integer coordinates tens of thousands of units apart overflowed in
  # integer products: the measure stopped with "missing value where
  # TRUE/FALSE needed", and with that avoided, the area came out NA and each
  # station counted one collision, with a warning for each overflow.
  for (example in c("causal", "dense")) {
    layout <- layout_metro_dag(metrodag_examples(example))
    scaled <- function(type) {
      for (column in c("x", "y", "xend", "yend"))
        layout$edges[[column]] <- type(round(layout$edges[[column]] * 50000))
      for (column in c("x", "y", "label_x", "label_y"))
        layout$nodes[[column]] <- type(round(layout$nodes[[column]] * 50000))
      layout
    }
    doubles <- layout_metrics(scaled(as.double))
    expect_no_warning(integers <- layout_metrics(scaled(as.integer)))
    expect_identical(integers, doubles, info = example)
    expect_true(is.finite(integers$area), info = example)
    # Counts that do not depend on the scale match the unscaled layout's.
    counts <- c("crossings", "total_bends", "overlap_segments")
    expect_identical(integers[counts], layout_metrics(layout)[counts], info = example)
  }
})
