# Translate a layout's graph into a DAGitty graph with private identifiers,
# marking unobserved variables as latent. Shared by adjustment checks and
# path highlighting so both see the same causal model.
.metro_dagitty_graph <- function(graph, unobserved) {
  nm <- igraph::V(graph)$name
  ids <- stats::setNames(paste0("v", seq_along(nm)), nm)
  nodes <- unname(ids)
  latent <- nm %in% unobserved
  nodes[latent] <- paste(nodes[latent], "[latent]")
  edges <- igraph::as_edgelist(graph, names = TRUE)
  arrows <- if (nrow(edges)) paste(ids[edges[, 1L]], "->", ids[edges[, 2L]]) else character()
  list(dag = dagitty::dagitty(paste("dag {", paste(c(nodes, arrows), collapse = "; "), "}")),
    ids = ids)
}

#' Highlight open paths between exposure and outcome
#'
#' Finds the paths between two sets of variables with DAGitty, given the
#' plot's adjustment set and any selected (conditioned-on) variables, and
#' emphasises the arrows on the chosen kind of path. The layout, roles and
#' labels are unchanged; only the arrows' colour, width or linetype change,
#' exactly as with `edge_style`. Requires the optional dagitty package.
#'
#' A dense graph can have millions of paths, most of them closed. If there are
#' more than `limit` between two nodes, metrodag looks for the chosen kind of
#' path alone, by the same rules as DAGitty, and still highlights every arrow
#' on one. The table of paths then holds only that kind, the shortest first.
#'
#' A valid adjustment set must close every biasing path, but closing them is
#' not enough: adjusting for a mediator, or for a descendant of a mediator or
#' of the outcome, can bias the total effect without opening any biasing
#' path, so the biasing view does not show such over-adjustment. With
#' `paths = "biasing"`, a warning names any such variable in the conditioning
#' set and a causal path it lies on or descends from;
#' [check_metro_adjustment()] checks the whole adjustment criterion and names
#' what breaks it. The warning has class `metrodag_overadjustment_warning`, so a
#' figure that adjusts for a mediator on purpose, for a direct effect, can
#' silence it with
#' `suppressWarnings(classes = "metrodag_overadjustment_warning")`.
#'
#' With several `from` or `to` nodes, the biasing view and that warning
#' concern the joint effect of all `from` nodes on all `to` nodes, as in
#' DAGitty's adjustment criterion: a path through another `from` node is not
#' a biasing path. Closing every biasing path for the joint effect does not
#' show that the set, with or without the other `from` nodes, identifies the
#' total effect of each `from` node on its own; see
#' [check_metro_adjustment()].
#'
#' @param plot A MetroDAG plot from [metro_dag()] or [plot_metro_dag()].
#' @param from,to Node names; default to the plot's exposure and outcome.
#' @param paths Which paths to highlight: `"open"` (the default), every path
#'   that is open given the conditioning set; `"biasing"`, open paths that are
#'   not directed from `from` to `to` and do not pass through another `from`
#'   node (DAGitty's proper paths), which an adjustment set must close but
#'   which do not show over-adjustment (see Details); `"causal"`, open
#'   directed paths from `from` to `to`; or `"all"`, every path whether open
#'   or not.
#' @param colour,width,linetype Appearance of highlighted arrows. `width` in
#'   millimetres defaults to twice the plot's line width; `colour = NULL`
#'   keeps each arrow's colour and `linetype = NULL` its linetype.
#' @param limit Maximum number of paths listed between each pair of nodes; see
#'   Details for graphs with more. In rare cases, the search for the arrows on
#'   the other paths ends before it is certain of all of them. A warning says
#'   so, and a larger `limit` lets it search longer.
#' @param ... Not used. An argument that `highlight_paths()` does not take is
#'   an error that suggests the one it most likely stands for, such as
#'   `colour` for `color`.
#' @return The plot with highlighted arrows. The attribute
#'   `metrodag_paths` holds a data frame of the paths found, whether each is
#'   open, whether it is causal (directed from `from` to `to`) and whether it
#'   was highlighted. Its attribute `truncated` is `TRUE` if the list stopped
#'   at `limit` for some pair and lacks some of the paths to highlight.
#'   Bidirected arcs drawn as hidden latent variables appear as `<->` in the
#'   path text.
#' @family functions to compare analyses and check adjustment
#' @examples
#' if (requireNamespace("dagitty", quietly = TRUE)) {
#'   p <- metro_dag(metrodag_examples("causal"), exposure = "X", outcome = "Y",
#'     unobserved = "U", adjusted = "C")
#'   print(highlight_paths(p, paths = "biasing"))
#'   attr(highlight_paths(p), "metrodag_paths")
#' }
#' @export
highlight_paths <- function(plot, from = NULL, to = NULL, paths = "open",
  colour = "#C0392B", width = NULL, linetype = NULL, limit = 10000, ...) {
  .metro_check_dots(list(...), "highlight_paths()", names(formals(sys.function())))
  .require_dagitty()
  if (!inherits(plot, "metrodag_plot") || inherits(plot, "patchwork"))
    stop("`plot` must be a MetroDAG plot from metro_dag() or plot_metro_dag().", call. = FALSE)
  kind <- .assert_scalar_choice(paths, c("open", "biasing", "causal", "all"), "paths")
  if (!identical(limit, Inf)) .assert_number(limit, "limit", minimum = 1, integer = TRUE)
  limit <- as.integer(min(limit, .Machine$integer.max - 1L))
  layout <- attr(plot, "metrodag_layout")
  analysis <- layout$analysis
  graph <- layout$graph
  nm <- igraph::V(graph)$name
  hidden <- .metro_hidden_nodes(graph)
  if (is.null(from)) from <- analysis$exposure
  if (is.null(to)) to <- analysis$outcome
  for (key in c("from", "to")) {
    value <- get(key)
    if (!is.character(value) || !length(value) || anyNA(value) || any(!value %in% setdiff(nm, hidden)))
      stop(sprintf("`%s` must name existing nodes; set exposure/outcome or supply it.", key), call. = FALSE)
  }
  index <- which(vapply(plot$layers, function(l) inherits(l$geom, "GeomMetroDag"), logical(1)))
  if (length(index) != 1L) stop("`plot` has no MetroDAG layer to highlight.", call. = FALSE)
  layer <- plot$layers[[index]]
  if (is.null(width)) width <- 2 * layer$geom_params$config$line_width
  .assert_number(width, "width", strict = TRUE)
  if (!is.null(colour) && (!is.character(colour) || length(colour) != 1L || is.na(colour) ||
      inherits(try(grDevices::col2rgb(colour), silent = TRUE), "try-error")))
    stop(paste("`colour` must be one valid colour, such as \"#C0392B\" or \"red\",",
      "or NULL to keep each arrow's colour."), call. = FALSE)
  if (!is.null(linetype) && (!is.character(linetype) || length(linetype) != 1L ||
      is.na(linetype) || !.metro_valid_linetype(linetype)))
    stop(paste("`linetype` must be NULL or one of solid, dashed, dotted, dotdash, longdash,",
      "twodash or a hex dash pattern such as \"44\"."), call. = FALSE)
  translated <- .metro_dagitty_graph(graph, union(analysis$unobserved, hidden))
  ids <- translated$ids
  conditioned_names <- c(analysis$adjusted, analysis$selected)
  conditioned <- unname(ids[conditioned_names])
  names_of <- stats::setNames(names(ids), ids)
  found <- list(); on_paths <- list(); truncated <- FALSE; uncertain <- character()
  for (a in from) for (b in to) if (a != b) {
    # A quick count spares dense graphs DAGitty's list, which can take long. If
    # the count ends early without more than `limit` paths, that list decides.
    dense <- .metro_more_paths(
      .metro_path_moves(graph, a, b, if (kind == "causal") kind else "all"), limit)
    if (!dense) {
      # One path more than `limit` shows whether the list was cut off.
      result <- dagitty::paths(translated$dag, ids[[a]], ids[[b]], Z = conditioned,
        limit = limit + 1L, directed = kind == "causal")
      dense <- length(result$paths) > limit
      if (!dense && length(result$paths)) found[[length(found) + 1L]] <-
        data.frame(from = a, to = b, path = result$paths, open = result$open)
    }
    if (dense) {
      search <- .metro_paths_of_kind(graph, a, b, kind, conditioned_names, from, limit, ids)
      if (nrow(search$paths)) found[[length(found) + 1L]] <- cbind(from = a, to = b, search$paths)
      on_paths[[length(on_paths) + 1L]] <- search$arrows
      truncated <- truncated || search$truncated
      if (!search$certain) uncertain <- c(uncertain, paste(a, "and", b))
    }
  }
  table <- if (length(found)) do.call(rbind, found) else
    data.frame(from = character(), to = character(), path = character(), open = logical())
  tokens <- lapply(table$path, function(text) strsplit(text, " ", fixed = TRUE)[[1L]])
  table$causal <- vapply(tokens, function(t) length(t) < 2L ||
    all(t[seq.int(2L, length(t) - 1L, by = 2L)] == "->"), logical(1))
  # As in DAGitty's adjustment criterion, a path through another `from` node
  # is not a biasing path for the joint effect of all of them.
  from_ids <- unname(ids[from])
  proper <- vapply(tokens, function(t) {
    nodes <- t[seq.int(1L, length(t), by = 2L)]
    !any(nodes[-c(1L, length(nodes))] %in% from_ids)
  }, logical(1))
  table$highlighted <- switch(kind, open = table$open, biasing = table$open & !table$causal & proper,
    causal = table$open & table$causal, all = rep(TRUE, nrow(table)))
  # Arrows are kept as from/to pairs: node names may themselves contain "->".
  listed <- lapply(tokens[table$highlighted], function(t) {
    k <- seq.int(2L, length(t) - 1L, by = 2L)
    forward <- t[k] == "->"
    rbind(ifelse(forward, t[k - 1L], t[k + 1L]), ifelse(forward, t[k + 1L], t[k - 1L]))
  })
  listed <- matrix(as.character(unlist(listed)), nrow = 2L)
  arrows <- unique(do.call(rbind, c(list(data.frame(from = unname(names_of[listed[1L, ]]),
    to = unname(names_of[listed[2L, ]]), stringsAsFactors = FALSE)), on_paths)))
  # Show readable paths with the plot's node names, not DAGitty identifiers.
  table$path <- vapply(tokens, function(t) {
    nodes <- seq.int(1L, length(t), by = 2L)
    .metro_path_text(names_of[t[nodes]], t[-nodes], hidden)
  }, character(1), USE.NAMES = FALSE)
  table <- table[c("from", "to", "path", "open", "causal", "highlighted")]
  attr(table, "truncated") <- truncated
  description <- switch(kind, open = "open ", biasing = "open biasing ", causal = "open causal ", all = "")
  between <- paste(paste(from, collapse = ", "), "and", paste(to, collapse = ", "))
  if (length(uncertain)) {
    warning(sprintf(if (nrow(arrows))
      "The path search stopped at `limit` = %d between %s; some %spaths may not be highlighted. Increase `limit` to check every path." else
      "The path search stopped at `limit` = %d between %s and found no %spaths among those listed. Increase `limit` to check every path.",
      limit, paste(uncertain, collapse = ", "), description), call. = FALSE)
  } else if (!nrow(arrows)) warning("No ", description, "paths found between ", between, ".", call. = FALSE)
  # Over-adjustment need not open a biasing path, so the view cannot show it.
  if (kind == "biasing") {
    overadjusted <- .metro_overadjustment_warning(graph, from, to, conditioned_names,
      selection = length(analysis$selected) > 0L)
    # A classed warning, so that deliberate mediator adjustment can silence it.
    if (!is.null(overadjusted)) warning(structure(list(message = overadjusted, call = NULL),
      class = c("metrodag_overadjustment_warning", "warning", "condition")))
  }
  if (nrow(arrows)) {
    styles <- arrows
    if (!is.null(colour)) styles$colour <- colour
    styles$width <- width
    if (!is.null(linetype)) styles$linetype <- linetype
    # Layers are environments; give the plot its own copy before changing it.
    copy <- ggplot2::ggproto(NULL, layer)
    params <- layer$geom_params
    params$edges <- .metro_apply_edge_style(params$edges, styles)
    copy$geom_params <- params
    plot$layers[[index]] <- copy
    attr(plot, "metrodag_edge_style") <- .metro_merge_edge_style(attr(plot, "metrodag_edge_style"), styles)
  }
  attr(plot, "metrodag_paths") <- table
  plot
}

# A path as text, such as "X <- C -> Y", from its nodes and the arrows between
# them. A hidden latent variable between two arrowheads is a bidirected arc.
.metro_path_text <- function(nodes, arrows, hidden = character()) {
  text <- c(rbind(nodes, c(arrows, "")))[-2L * length(nodes)]
  for (k in rev(which(nodes %in% hidden))) if (k > 1L && k < length(nodes) &&
      arrows[k - 1L] == "<-" && arrows[k] == "->")
    text <- c(text[seq_len(2L * k - 3L)], "<->", text[-seq_len(2L * k)])
  paste(text, collapse = " ")
}

# Steps along the arrows `tail` -> `head` from the nearest `start` node to each
# of `n` nodes, Inf where no walk leads there, and the node before it on the
# way. With `tail` and `head` swapped, the walks go against the arrows.
.metro_steps <- function(tail, head, start, n) {
  steps <- rep(Inf, n); before <- rep(NA_integer_, n)
  steps[start] <- 0
  while (length(start)) {
    hit <- which(tail %in% start & is.infinite(steps[head]))
    hit <- hit[!duplicated(head[hit])]
    start <- head[hit]
    steps[start] <- steps[tail[hit]] + 1
    before[start] <- tail[hit]
  }
  list(steps = steps, before = before)
}

# The proper causal paths from `from` to `to`: directed paths that pass no
# other `from` node. Gives the graph as numbered nodes and arrows, the steps
# of each node from `from` (`out`) and to `to` (`back`) along such paths, and
# whether it lies on one, beyond its first node.
.metro_causal_paths <- function(graph, from, to) {
  nm <- igraph::V(graph)$name
  ends <- igraph::as_edgelist(graph, names = FALSE)
  tail <- as.integer(ends[, 1L]); head <- as.integer(ends[, 2L])
  from <- match(from, nm); to <- match(to, nm)
  proper <- !head %in% from
  out <- .metro_steps(tail[proper], head[proper], from, length(nm))
  back <- .metro_steps(head[proper], tail[proper], to, length(nm))
  on_path <- is.finite(out$steps) & is.finite(back$steps)
  on_path[from] <- FALSE
  list(names = nm, tail = tail, head = head, from = from, to = to, out = out, back = back,
    on_path = on_path)
}

# Conditioning on a node that lies on a proper causal path, or descends from
# one that does, can bias the total effect even when it opens no biasing path;
# DAGitty's adjustment criterion forbids such nodes. Gives each forbidden node
# in `conditioned`, and as the reason the shortest causal path it lies on or,
# for a descendant, the last node on that path that it descends from.
.metro_forbidden_nodes <- function(causal, conditioned) {
  nm <- causal$names
  reasons <- vapply(match(conditioned, nm), function(node) {
    above <- .metro_steps(causal$head, causal$tail, node, length(nm))$steps
    via <- if (causal$on_path[node]) node else which(causal$on_path & is.finite(above))
    if (!length(via)) return(NA_character_)
    path <- via[which.min(causal$out$steps[via] + causal$back$steps[via])]
    while (!is.na(node_before <- causal$out$before[path[1L]])) path <- c(node_before, path)
    while (!is.na(node_after <- causal$back$before[path[length(path)]])) path <- c(path, node_after)
    where <- paste("the causal path", paste(nm[path], collapse = " -> "))
    if (causal$on_path[node]) paste("lies on", where) else
      sprintf("descends from %s, which lies on %s", nm[path[max(which(path %in% via))]], where)
  }, character(1))
  found <- !is.na(reasons)
  data.frame(node = conditioned[found], reason = reasons[found], stringsAsFactors = FALSE)
}

# A warning for highlight_paths(), whose biasing view does not show
# over-adjustment, or NULL if the conditioning set has no forbidden node.
# check_metro_adjustment() refuses plots with `selection`, so the warning then
# points to DAGitty instead.
.metro_overadjustment_warning <- function(graph, from, to, conditioned, selection = FALSE) {
  conditioned <- setdiff(conditioned, c(from, to))
  if (!length(conditioned) || length(intersect(from, to))) return(NULL)
  forbidden <- .metro_forbidden_nodes(.metro_causal_paths(graph, from, to), conditioned)
  if (!nrow(forbidden)) return(NULL)
  shown <- forbidden[seq_len(min(nrow(forbidden), 5L)), ]
  effect <- if (length(from) > 1L || length(to) > 1L)
    sprintf("the joint total effect of {%s} on {%s}", paste(from, collapse = ", "), paste(to, collapse = ", ")) else
    sprintf("the total effect of %s on %s", from, to)
  advice <- if (selection)
    "check_metro_adjustment() does not model selection, so check the conditioning set with DAGitty directly." else
    "check the adjustment set with check_metro_adjustment()."
  sprintf("Conditioning on %s can bias %s: %s. Biasing paths do not show this; %s",
    .metro_quote_list(forbidden$node, quote = ""), effect,
    paste(shown$node, shown$reason, collapse = "; "), advice)
}

# How the paths of one `kind` run from one node to another, for
# .metro_search_paths(): "open", "biasing", "causal" or "all", as in
# highlight_paths(). A path passes no node to `avoid`.
#
# A path is open if every collider on it is conditioned on or has a
# conditioned descendant, and no other node inside it is conditioned on. What
# can follow a node thus depends on the arrow that led there. The search moves
# between three states of each of the `n` nodes: reached along an arrow, on a
# path whose arrows all point forward so far (the node's number); reached along
# an arrow, on any other path (n more); and reached against an arrow (2n more).
#
# Returns the `moves` between states that a path may use, each with its
# `arrow`, and the least number of arrows `left` from each state to the end.
# Every arrow on such a path is among them. The other way round, each move lies
# on a walk of that kind, which might pass a node twice.
.metro_path_moves <- function(graph, from, to, kind, conditioned = character(), avoid = character()) {
  nm <- igraph::V(graph)$name; n <- length(nm)
  ends <- igraph::as_edgelist(graph, names = FALSE)
  tail <- as.integer(ends[, 1L]); head <- as.integer(ends[, 2L])
  start <- match(from, nm); end <- match(to, nm); given <- match(conditioned, nm)
  free <- !seq_len(n) %in% given
  collider <- is.finite(.metro_steps(head, tail, given, n)$steps)
  passable <- if (kind == "all") rep(TRUE, n) else free
  meeting <- if (kind == "all") rep(TRUE, n) else collider
  inside <- !seq_len(n) %in% c(start, end, match(avoid, nm))
  # As in DAGitty, no path from a conditioned node is open.
  first <- which(tail == start & passable[start]); back <- which(head == start & passable[start])
  on <- which((inside & passable)[tail]); against <- which((inside & passable)[head])
  meet <- which((inside & meeting)[head])
  moves <- data.frame(arrow = c(first, back, on, on, on, against, meet, meet),
    state = c(rep(start, length(first) + length(back)), tail[on], n + tail[on], 2L * n + tail[on],
      2L * n + head[against], head[meet], n + head[meet]),
    after = c(head[first], 2L * n + tail[back], head[on], n + head[on], n + head[on],
      2L * n + tail[against], rep(2L * n + tail[meet], 2L)))
  if (kind == "causal") moves <- moves[moves$after <= n, ]
  last <- end + switch(kind, causal = 0L, biasing = c(n, 2L * n), c(0L, n, 2L * n))
  repeat {
    gone <- .metro_steps(moves$state, moves$after, start, 3L * n)$steps
    left <- .metro_steps(moves$after, moves$state, last, 3L * n)$steps
    keep <- is.finite(gone[moves$state]) & is.finite(left[moves$after])
    # A path and a detour from its end back to its start form a cycle. The
    # arrows on such cycles make up one block of the graph, so a side branch,
    # which a walk could enter and leave again, is dropped.
    arrows <- unique(moves$arrow[keep])
    blocks <- igraph::biconnected_components(igraph::make_undirected_graph(
      c(start, n + 1L, n + 1L, end, rbind(tail[arrows], head[arrows]))))$component_edges
    block <- Find(function(edges) 1L %in% edges, lapply(blocks, as.integer))
    keep <- keep & moves$arrow %in% arrows[block[block > 2L] - 2L]
    if (all(keep)) break
    moves <- moves[keep, ]
  }
  list(names = nm, tail = tail, head = head, kind = kind, free = free, collider = collider,
    moves = moves, start = start, last = last, left = left)
}

# The paths for `routes` from .metro_path_moves() that have `least` to `most`
# arrows, until there are more than `limit` or the search has tried `work`
# moves.
#
# Paths are extended many at a time: a row of a matrix is a path begun, and its
# columns are the moves so far. `left` keeps the search out of blind alleys,
# except where a path would have to pass a node twice.
#
# Returns the paths as such matrices and their number, the least number of
# arrows of a `longer` path, and the `work` left.
.metro_search_paths <- function(routes, limit, work, least = 1L, most = length(routes$names) - 1L) {
  moves <- routes$moves; n <- length(routes$names)
  ways <- split(seq_len(nrow(moves)), factor(moves$state, levels = seq_along(routes$left)))
  number <- lengths(ways, use.names = FALSE)
  node <- (moves$after - 1L) %% n; rest <- routes$left[moves$after]
  found <- list(); count <- 0; longer <- Inf
  begun <- list(matrix(integer(), nrow = 1L, ncol = 0L))
  while (length(begun) && count <= limit && work > 0) {
    path <- begun[[1L]]; begun <- begun[-1L]
    done <- ncol(path) + 1L
    at <- if (done == 1L) routes$start else moves$after[path[, done - 1L]]
    row <- rep(seq_along(at), number[at])
    move <- unlist(ways[at], use.names = FALSE)
    work <- work - length(move)
    ok <- done + rest[move] < n & (rest[move] > 0 | done >= least)
    row <- row[ok]; move <- move[ok]; total <- done + rest[move]
    ok <- rowSums(matrix(node[path[row, ]] == node[move], nrow = length(move))) == 0
    longer <- min(longer, total[ok & total > most])
    ok <- which(ok & total <= most)
    path <- cbind(path[row[ok], , drop = FALSE], move[ok], deparse.level = 0L)
    ended <- rest[move[ok]] == 0
    if (any(ended)) {
      found[[length(found) + 1L]] <- path[ended, , drop = FALSE]
      count <- count + sum(ended)
    }
    onward <- which(!ended)
    begun <- c(lapply(split(onward, (seq_along(onward) - 1L) %/% 1000L),
      function(rows) path[rows, , drop = FALSE]), begun)
  }
  list(found = found, count = count, longer = longer, work = work)
}

# The same search, but one length after the other, so it finds the shortest
# paths first.
.metro_shortest_paths <- function(routes, limit, work) {
  found <- list(); count <- 0; size <- routes$left[routes$start]
  while (size < length(routes$names) && count <= limit && work > 0) {
    search <- .metro_search_paths(routes, limit - count, work, size, size)
    found <- c(found, search$found); count <- count + search$count
    size <- search$longer; work <- search$work
  }
  list(found = found, count = count, work = work)
}

# Whether there are more than `limit` paths for `routes`, as far as a quick
# count can tell: FALSE may also mean that it ended early.
.metro_more_paths <- function(routes, limit, work = max(1e5, 50 * limit)) {
  # One pass for paths of all lengths soon counts them if they are few. In a
  # dense graph it can get lost in long detours, but short paths abound there.
  search <- .metro_search_paths(routes, limit, work)
  if (search$count <= limit && search$work <= 0) search <- .metro_shortest_paths(routes, limit, work)
  search$count > limit
}

# Lists the paths for `routes` from .metro_path_moves(), the shortest first, and
# at most `limit` of them. Returns each path as a vector of states, with the
# first node in front, the arrows on these paths, and whether there may be more.
.metro_list_paths <- function(routes, limit, work = max(1e6, 100 * limit)) {
  # One pass for paths of all lengths is quicker, if it can list them all.
  search <- .metro_search_paths(routes, limit, work / 2)
  if (search$count > limit || search$work <= 0)
    search <- .metro_shortest_paths(routes, limit, work / 2 + search$work)
  found <- search$found[order(vapply(search$found, ncol, integer(1)))]
  paths <- unlist(lapply(found, function(path) lapply(seq_len(nrow(path)),
    function(row) c(routes$start, routes$moves$after[path[row, ]]))), recursive = FALSE)
  list(paths = paths[seq_len(min(search$count, limit))],
    arrows = unique(routes$moves$arrow[unlist(found)]),
    truncated = search$count > limit || search$work <= 0)
}

# The `routes` that pass an arrow. Every state is there twice, for paths before
# and after they have passed it.
.metro_routes_via <- function(routes, arrow) {
  moves <- routes$moves; size <- length(routes$left)
  routes$moves <- data.frame(arrow = rep(moves$arrow, 2L), state = c(moves$state, moves$state + size),
    after = c(moves$after + size * (moves$arrow == arrow), moves$after + size))
  routes$last <- routes$last + size
  routes$left <- .metro_steps(routes$moves$after, routes$moves$state, routes$last, 2L * size)$steps
  routes
}

# Which arrows lie on a path for `routes`, given what .metro_list_paths()
# `listed`, and whether that is certain. A list that stopped early may lack
# some arrows. A path is then sought for each of these on its own, with an equal
# share of `work`, so that a hard one leaves enough for the others.
.metro_arrows_on_paths <- function(routes, listed, work) {
  possible <- unique(routes$moves$arrow)
  # In a DAG, a directed walk passes no node twice, and in a block, some path
  # between any two nodes passes any given arrow.
  arrows <- if (routes$kind %in% c("causal", "all")) possible else listed$arrows
  unsettled <- if (listed$truncated) setdiff(possible, arrows)
  certain <- TRUE
  for (arrow in unsettled) if (!arrow %in% arrows) {
    via <- .metro_routes_via(routes, arrow)
    one <- .metro_shortest_paths(via, limit = 0L, work = work / length(unsettled))
    arrows <- union(arrows, via$moves$arrow[unlist(one$found)])
    certain <- certain && (one$count > 0 || one$work > 0)
  }
  list(arrows = arrows, certain = certain)
}

# A path of .metro_list_paths() in a graph of `n` nodes: its nodes, the arrows
# between them, and which nodes inside it are colliders and which are not.
.metro_path_parts <- function(states, n) {
  nodes <- (states - 1L) %% n + 1L
  forward <- states[-1L] <= 2L * n
  inside <- nodes[-c(1L, length(nodes))]
  collider <- forward[-length(forward)] & !forward[-1L]
  list(nodes = nodes, arrows = ifelse(forward, "->", "<-"), colliders = inside[collider],
    others = inside[!collider])
}

# The paths of one kind for highlight_paths(), where there are more than
# `limit` paths of all kinds: at most `limit` of them, with the identifiers
# `ids` and the text of dagitty::paths(), and every arrow that lies on one.
.metro_paths_of_kind <- function(graph, from, to, kind, conditioned, exposures, limit, ids) {
  # As in DAGitty's adjustment criterion, a path through another `from` node
  # is not a biasing path.
  routes <- .metro_path_moves(graph, from, to, kind, conditioned,
    avoid = if (kind == "biasing") exposures else character())
  listed <- .metro_list_paths(routes, limit)
  on_paths <- .metro_arrows_on_paths(routes, listed, work = max(1e6, 100 * limit))
  parts <- lapply(listed$paths, .metro_path_parts, n = length(routes$names))
  list(paths = data.frame(
      path = vapply(parts, function(path) .metro_path_text(ids[routes$names[path$nodes]], path$arrows), character(1)),
      open = vapply(parts, function(path) all(routes$free[c(path$nodes[1L], path$others)],
        routes$collider[path$colliders]), logical(1)), stringsAsFactors = FALSE),
    arrows = data.frame(from = routes$names[routes$tail[on_paths$arrows]],
      to = routes$names[routes$head[on_paths$arrows]], stringsAsFactors = FALSE),
    truncated = listed$truncated, certain = on_paths$certain)
}

# Why an adjustment set fails DAGitty's criterion: the covariates that it
# forbids, and the biasing paths that the set leaves open. The criterion holds
# exactly when there are none of either, so a `valid` set needs no search.
.metro_adjustment_reasons <- function(graph, exposure, outcome, adjusted, unobserved, valid = FALSE,
  limit = 100L) {
  none <- data.frame(from = character(), to = character(), path = character(),
    opened_by = character(), closable = logical(), stringsAsFactors = FALSE)
  attr(none, "truncated") <- FALSE
  if (valid) return(list(forbidden = data.frame(node = character(), reason = character(),
    stringsAsFactors = FALSE), open_paths = none))
  causal <- .metro_causal_paths(graph, exposure, outcome)
  nm <- causal$names; n <- length(nm)
  hidden <- .metro_hidden_nodes(graph)
  # Whether each node is, or has below it, each adjusted variable.
  above <- vapply(match(adjusted, nm), function(node)
    is.finite(.metro_steps(causal$head, causal$tail, node, n)$steps), logical(n))
  above <- matrix(above, nrow = n)
  searches <- list()
  for (a in exposure) for (b in outcome) searches[[length(searches) + 1L]] <-
    .metro_list_paths(.metro_path_moves(graph, a, b, "biasing", adjusted, avoid = exposure), limit)
  found <- unlist(lapply(searches, `[[`, "paths"), recursive = FALSE)
  found <- found[order(lengths(found))]
  # Observed variables that the criterion allows in an adjustment set.
  allowed <- is.infinite(.metro_steps(causal$tail, causal$head, which(causal$on_path), n)$steps) &
    !nm %in% c(exposure, outcome, unobserved, hidden)
  paths <- lapply(found[seq_len(min(length(found), limit))], function(states) {
    path <- .metro_path_parts(states, n)
    opened <- adjusted[colSums(above[path$colliders, , drop = FALSE]) > 0]
    data.frame(from = nm[path$nodes[1L]], to = nm[path$nodes[length(path$nodes)]],
      path = .metro_path_text(nm[path$nodes], path$arrows, hidden),
      opened_by = paste(opened, collapse = ", "),
      closable = length(path$colliders) > 0L || any(allowed[path$others]), stringsAsFactors = FALSE)
  })
  open_paths <- do.call(rbind, c(list(none), paths))
  attr(open_paths, "truncated") <- length(found) > limit ||
    any(vapply(searches, `[[`, logical(1), "truncated"))
  list(forbidden = .metro_forbidden_nodes(causal, adjusted), open_paths = open_paths)
}
