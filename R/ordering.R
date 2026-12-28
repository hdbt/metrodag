# Ordering runs on the proper graph: every edge joins adjacent ranks.
.crossings_for_orders <- function(edges, layer, order) {
  total <- 0L
  for (l in sort(unique(layer))) {
    active <- which(layer[edges[, 1L]] == l)
    if (length(active) < 2L) next
    e <- edges[active, , drop = FALSE]
    a <- order[e[, 1L]]; b <- order[e[, 2L]]
    for (i in seq_len(nrow(e) - 1L)) {
      j <- seq.int(i + 1L, nrow(e))
      total <- total + sum((a[i] - a[j]) * (b[i] - b[j]) < 0)
    }
  }
  as.integer(total)
}

# Crossing reduction ends in a local minimum that depends on the order it
# starts from. `k` counts the six initial orders that a start can choose from:
# by name, reversed, and four fixed permutations of the names.
.start_order <- function(proper, ordering, sweeps, k = 1L) .order_layers(proper$graph,
  proper$layer, ordering, sweeps, reverse = k == 2L, shuffle = max(0L, k - 2L))

# Order and coordinates from which a component without alignment groups is
# routed. The order by name is kept unless another one leaves at least
# `start_saving` fewer crossings, because routing and refinement often undo a
# smaller lead: of 183 test DAGs, following any lead changed 89 drawings, 13 of
# which got more crossings, and a lead of three changed 37, one of which did.
# The restart from the reversed order, ordering = "none" and zero sweeps have
# one order to start from.
.ordered_start <- function(proper, ordering, sweeps, neighbour_mode = "all", reverse = FALSE) {
  ends <- igraph::ends(proper$graph, igraph::E(proper$graph), names = FALSE)
  crossings <- function(ord) .crossings_for_orders(ends, proper$layer, ord)
  place <- function(ord) list(ord = ord, x = .compact_positions(proper$graph, proper$layer, ord,
    neighbour_mode = neighbour_mode))
  own <- .start_order(proper, ordering, sweeps, if (reverse) 2L else 1L)
  limit <- crossings(own) - .metro_control()$start_saving
  if (reverse || ordering == "none" || !sweeps || limit < 0) return(place(own))
  others <- lapply(2:6, function(k) .start_order(proper, ordering, sweeps, k))
  left <- vapply(others, crossings, integer(1))
  if (min(left) > limit) return(place(own))
  .best_start(lapply(unique(others[left == min(left)]), place), proper)
}

# The start with the fewest crossings, then with the shortest transverse steps.
.best_start <- function(starts, proper) {
  ends <- igraph::ends(proper$graph, igraph::E(proper$graph), names = FALSE)
  crossings <- vapply(starts, function(z) .crossings_for_orders(ends, proper$layer, z$ord),
    integer(1))
  steps <- vapply(starts, function(z) sum(abs(z$x[ends[, 1L]] - z$x[ends[, 2L]])), numeric(1))
  starts[[order(crossings, steps, method = "radix")[1L]]]
}

# The crossings between the arrows of two vertices of one rank, if the first
# (row) stands before the second (column). `incoming` and `outgoing` list the
# neighbours of each vertex in the ranks on either side. The numbers depend on
# the order of those ranks alone, so moving a vertex within its own rank needs
# no recount. They are whole, so the products are exact on every platform.
.rank_crossings <- function(ord, incoming, outgoing) {
  total <- matrix(0, length(incoming), length(incoming))
  for (nb in list(incoming, outgoing)) {
    at <- ord[unlist(nb)]
    if (!length(at)) next
    places <- seq_len(max(at))
    arrows <- matrix(0, length(nb), length(places))
    arrows[cbind(rep(seq_along(nb), lengths(nb)), at)] <- 1
    total <- total + tcrossprod(arrows, arrows %*% outer(places, places, "<"))
  }
  total
}

.order_layers <- function(graph, layer, method = "barycenter", sweeps = 8L, reverse = FALSE,
  shuffle = 0L) {
  method <- .assert_scalar_choice(method, c("barycenter", "median", "none"), "ordering")
  n <- igraph::vcount(graph)
  ord <- integer(n)
  names <- igraph::V(graph)$name
  sources <- igraph::vertex_attr(graph, ".metrodag_order_source")
  targets <- igraph::vertex_attr(graph, ".metrodag_order_target")
  if (is.null(sources)) sources <- rep("", n)
  if (is.null(targets)) targets <- rep("", n)
  levels <- sort(unique(layer))
  for (l in levels) {
    ids <- which(layer == l)
    if (method != "none") ids <- ids[order(names[ids], sources[ids], targets[ids], method = "radix")]
    # A shuffled start is a fixed permutation of the name order, another one in
    # each rank. Whole numbers modulo a prime are exact on every platform.
    ord[ids] <- if (shuffle > 0L && method != "none")
      rank((shuffle * (388 * seq_along(ids) + 636 * match(l, levels))) %% 1009,
        ties.method = "first") else seq_along(ids)
    if (reverse && method != "none") ord[ids] <- rev(ord[ids])
  }
  if (method == "none" || !sweeps) return(ord)
  ends <- igraph::ends(graph, igraph::E(graph), names = FALSE)
  # The neighbours of every vertex at the other end of its arrows, by number.
  neighbours <- function(own, other) {
    sorted <- order(ends[, own], ends[, other], method = "radix")
    unname(split(as.integer(ends[sorted, other]), factor(ends[sorted, own], seq_len(n))))
  }
  incoming <- neighbours(2L, 1L)
  outgoing <- neighbours(1L, 2L)
  aggregate_position <- if (method == "median") stats::median else mean
  best <- ord
  best_score <- .crossings_for_orders(ends, layer, ord)
  for (s in seq_len(sweeps)) {
    nb <- if (s %% 2L) incoming else outgoing
    for (l in if (s %% 2L) levels else rev(levels)) {
      ids <- which(layer == l)
      score <- vapply(ids, function(v) {
        if (length(nb[[v]])) aggregate_position(ord[nb[[v]]]) else ord[v]
      }, numeric(1))
      ids <- ids[order(score, ord[ids], names[ids], method = "radix")]
      ord[ids] <- seq_along(ids)
    }
    score <- .crossings_for_orders(ends, layer, ord)
    if (score < best_score) { best <- ord; best_score <- score }
  }
  # Improve ties left by barycentres, without accepting a worse sweep.
  ord <- best
  for (pass in seq_len(2L)) {
    changed <- FALSE
    for (l in levels) {
      ids <- which(layer == l); ids <- ids[order(ord[ids], method = "radix")]
      if (length(ids) < 2L) next
      before <- .rank_crossings(ord, incoming[ids], outgoing[ids])
      at <- seq_along(ids)
      for (j in seq_len(length(ids) - 1L)) {
        u <- at[j]; v <- at[j + 1L]
        if (before[v, u] < before[u, v]) {
          at[c(j, j + 1L)] <- c(v, u)
          changed <- TRUE
        }
      }
      ord[ids[at]] <- seq_along(ids)
    }
    if (!changed) break
  }

  # sifting step: for ranks with >= 3 nodes, try inserting each node
  # at every position in its rank and keep the best crossing count.
  # Bounded to 8 sifting operations per rank to limit worst-case cost.
  MAX_SIFT_PER_RANK <- .metro_control()$sift_per_rank
  for (pass in seq_len(2L)) {
    changed <- FALSE
    for (l in levels) {
      ids <- which(layer == l)
      if (length(ids) < 3L) next
      # sift in the current rank order, not vertex (input) order, and insert
      # v at a position so reordered equivalent inputs give the same layout.
      ids <- ids[order(ord[ids], method = "radix")]
      before <- .rank_crossings(ord, incoming[ids], outgoing[ids])
      at <- seq_along(ids)
      sift_ops <- 0L
      for (k in seq_along(ids)) {
        if (sift_ops >= MAX_SIFT_PER_RANK) break
        v <- at[k]; others <- at[-k]
        # The crossings of v's arrows with v before all the others, after the
        # first of them, after the second, and so on.
        score <- cumsum(c(sum(before[v, others]), before[others, v] - before[v, others]))
        if (min(score) < score[k]) {
          at <- append(others, v, after = which.min(score) - 1L)
          changed <- TRUE
          sift_ops <- sift_ops + 1L
        }
      }
      ord[ids[at]] <- seq_along(ids)
    }
    if (!changed) break
  }
  ord
}
