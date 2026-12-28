# Explicit semantic groups share a transverse coordinate. Never infer repeated
# measures from names: identifiers need not encode variable identity or time.
# A character vector is one group.
.alignment_groups <- function(align, nodes, layer) {
  if (is.null(align)) return(list())
  if (is.character(align)) align <- list(align)
  if (!is.list(align) || any(!vapply(align, function(z)
      is.character(z) && length(z) >= 2L && !anyNA(z) &&
        all(z %in% nodes), logical(1))) ||
      anyDuplicated(unlist(align, use.names = FALSE)))
    stop("`align` must be a character vector or a list of disjoint character vectors, each naming at least two existing nodes.", call. = FALSE)
  for (group in align) if (anyDuplicated(layer[match(group, nodes)]))
    stop("Nodes in an `align` group must occupy different ranks; supply `rank` to distinguish them.", call. = FALSE)
  align
}

# The number of each node's alignment group, 0 for a node in none.
.alignment_index <- function(nodes, align) {
  index <- integer(length(nodes))
  for (j in seq_along(align)) index[match(align[[j]], nodes)] <- j
  index
}

# The members of each group with the private waypoints of the arrows between
# successive members, as vertices of the proper graph. Such an arrow is drawn
# straight along the group's line, so no other station may stand there.
.alignment_lines <- function(proper, align) {
  names <- igraph::V(proper$graph)$name[seq_len(proper$n)]
  lapply(align, function(group) {
    members <- match(group, names)
    members <- members[order(proper$layer[members])]
    successive <- paste(head(members, -1L), tail(members, -1L))
    between <- Filter(function(chain)
      paste(chain[1L], chain[length(chain)]) %in% successive, proper$chains)
    c(members, unlist(lapply(between, function(chain) chain[-c(1L, length(chain))])))
  })
}

# Order and coordinates from which an aligned component is routed. The
# crossing-reduced order may put a line at the edge of the drawing where
# another order without more crossings has it in the middle, which leaves
# shorter arrows. So reduce the crossings of six initial orders, by name,
# reversed and shuffled, and take the start with the fewest crossings and then
# the shortest transverse steps, before anything is routed. ordering = "none"
# and zero sweeps keep their one order as far as the lines allow it.
.aligned_start <- function(proper, align, ordering, sweeps, neighbour_mode = "all") {
  layer <- proper$layer
  keys <- igraph::V(proper$graph)$name
  lines <- .alignment_lines(proper, align)
  held <- seq_along(layer) %in% unlist(lines)
  fixed <- ordering == "none" || !sweeps
  starts <- list()
  for (k in seq_len(if (fixed) 1L else 6L)) {
    ord <- .order_layers(proper$graph, layer, ordering, sweeps, reverse = k == 2L,
      shuffle = max(0L, k - 2L))
    x <- .compact_positions(proper$graph, layer, ord, neighbour_mode = neighbour_mode)
    starts <- c(starts, .aligned_positions(x, layer, ord, keys, lines))
  }
  if (fixed) starts <- starts[1L]
  ends <- igraph::ends(proper$graph, igraph::E(proper$graph), names = FALSE)
  starts <- unique(lapply(starts, function(x) {
    ord <- integer(length(x))
    for (rank in unique(layer)) {
      ids <- which(layer == rank)
      ord[ids] <- rank(x[ids], ties.method = "first")
    }
    x <- .compact_positions(proper$graph, layer, ord, neighbour_mode = neighbour_mode,
      start = x, held = held)
    list(ord = ord, x = x)
  }))
  crossings <- vapply(starts, function(z) .crossings_for_orders(ends, layer, z$ord), numeric(1))
  steps <- vapply(starts, function(z) sum(abs(z$x[ends[, 1L]] - z$x[ends[, 2L]])), numeric(1))
  starts[[order(crossings, steps, method = "radix")[1L]]]
}

# Treat each line as a single coordinate variable, at the median of its
# vertices' positions `x`. Same-rank inequalities keep stations and waypoints
# four units apart, in one of two orders: the crossing-reduced order `ord`, in
# which two lines may change sides from rank to rank and then cannot both be
# straight, and one global order of the coordinate variables, which cannot
# contain a cycle. Returns the positions for each order that is possible.
.aligned_positions <- function(x, layer, ord, keys, lines, spacing = 4) {
  group <- seq_along(x)
  for (j in seq_along(lines)) group[lines[[j]]] <- length(x) + j
  group <- match(group, unique(group))
  count <- max(group)
  target <- vapply(seq_len(count), function(g) round(stats::median(x[group == g])), numeric(1))
  # The group's first name in the C-locale (radix) order used below; min()
  # would follow the session's collation locale.
  key <- vapply(seq_len(count), function(g) sort(keys[group == g], method = "radix")[1L],
    character(1))
  orders <- list(
    order(layer, ord, method = "radix"),
    order(layer, target[group], key[group], x, method = "radix"))
  placed <- lapply(orders, function(sorted) {
    first <- head(sorted, -1L); second <- tail(sorted, -1L)
    adjacent <- layer[first] == layer[second]
    .separated_positions(target, unique(cbind(group[first], group[second])[adjacent, , drop = FALSE]),
      spacing)[group]
  })
  Filter(length, placed)
}

# Positions near `target` in which the second variable of each pair lies at
# least `spacing` after the first, or NULL if the pairs contain a cycle.
# Pushing variables only to the right satisfies the pairs, and so does pushing
# them only to the left. Halfway between the two they do as well, without
# shifting the drawing to one side.
.separated_positions <- function(target, pairs, spacing = 4) {
  push <- function(position, first, second) {
    for (pass in seq_len(length(position) + 1L)) {
      previous <- position
      for (j in seq_along(first))
        position[second[j]] <- max(position[second[j]], position[first[j]] + spacing)
      if (identical(previous, position)) return(position)
    }
    NULL
  }
  right <- push(target, pairs[, 1L], pairs[, 2L])
  if (is.null(right)) return(NULL)
  floor((right - push(-target, pairs[, 2L], pairs[, 1L])) / 2)
}

# Whether the members of every group keep different ranks in the order that
# they have in `reference` (ranks, or depths). A search may move them along
# the causal direction, but not past each other: members without a path
# between them have nothing else to keep them in order.
.alignment_order_kept <- function(layer, reference, nodes, align) {
  for (group in align) {
    ids <- match(group, nodes)
    ids <- ids[order(reference[ids])]
    if (any(diff(as.numeric(layer[ids])) <= 0)) return(FALSE)
  }
  TRUE
}

# Arrows between two members of a group that do not run straight.
.bent_alignment_arrows <- function(edges, align) {
  if (!length(align) || !nrow(edges)) return(0L)
  members <- unlist(align, use.names = FALSE)
  line <- rep(seq_along(align), lengths(align))
  from <- line[match(edges$from, members)]
  inner <- !is.na(from) & from == line[match(edges$to, members)]
  length(unique(edges$edge_id[which(inner & edges$bend)]))
}
