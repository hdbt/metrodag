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
#' @param limit Maximum number of paths DAGitty lists between each pair of
#'   nodes. Dense graphs can have very many paths; if the search stops at the
#'   limit, a warning says so. For `"open"` and `"causal"`, whether any such
#'   path exists is still decided exactly, and for `"biasing"` a conditioning
#'   set that meets DAGitty's adjustment criterion is known to leave none
#'   open, so a truncated search is reported only when it may have missed one.
#' @param ... Not used. An argument that `highlight_paths()` does not take is
#'   an error that suggests the one it most likely stands for, such as
#'   `colour` for `color`.
#' @return The plot with highlighted arrows. The attribute
#'   `metrodag_paths` holds a data frame of the paths found, whether each is
#'   open, whether it is causal (directed from `from` to `to`) and whether it
#'   was highlighted. Its attribute `truncated` is `TRUE` if the search
#'   stopped at `limit` for some pair and may have missed a path to
#'   highlight. Bidirected arcs drawn as hidden latent variables appear as
#'   `<->` in the path text.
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
  found <- list(); truncated <- character(); valid <- NULL
  for (a in from) for (b in to) if (a != b) {
    # One path more than `limit` shows whether the search was cut off.
    result <- dagitty::paths(translated$dag, ids[[a]], ids[[b]], Z = conditioned,
      limit = limit + 1L, directed = kind == "causal")
    cut <- length(result$paths) > limit
    keep <- seq_len(min(length(result$paths), limit))
    if (length(keep)) found[[length(found) + 1L]] <-
      data.frame(from = a, to = b, path = result$paths[keep], open = result$open[keep])
    # A complete search is exact. Otherwise ask whether a relevant path exists
    # at all, so a truncated search never claims there is none. A set that
    # meets the adjustment criterion leaves no biasing path open.
    if (cut) {
      if (kind == "biasing" && is.null(valid))
        valid <- .metro_meets_adjustment_criterion(translated, from, to, conditioned_names)
      relevant <- switch(kind,
        open = dagitty::dconnected(translated$dag, ids[[a]], ids[[b]], conditioned),
        biasing = !valid && dagitty::dconnected(translated$dag, ids[[a]], ids[[b]], conditioned),
        causal = .metro_open_directed(graph, a, b, conditioned_names),
        all = TRUE)
      if (relevant) truncated <- c(truncated, paste(a, "and", b))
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
  tail <- character(); head <- character()
  for (t in tokens[table$highlighted]) {
    for (k in seq.int(2L, length(t) - 1L, by = 2L)) {
      ends <- c(names_of[[t[k - 1L]]], names_of[[t[k + 1L]]])
      if (t[k] != "->") ends <- rev(ends)
      tail <- c(tail, ends[1L]); head <- c(head, ends[2L])
    }
  }
  arrows <- unique(data.frame(from = tail, to = head, stringsAsFactors = FALSE))
  # Show readable paths with the plot's node names, not DAGitty identifiers.
  table$path <- vapply(tokens, function(t) {
    nodes <- seq.int(1L, length(t), by = 2L)
    .metro_path_text(names_of[t[nodes]], t[-nodes], hidden)
  }, character(1), USE.NAMES = FALSE)
  table <- table[c("from", "to", "path", "open", "causal", "highlighted")]
  attr(table, "truncated") <- length(truncated) > 0L
  description <- switch(kind, open = "open ", biasing = "open biasing ", causal = "open causal ", all = "")
  between <- paste(paste(from, collapse = ", "), "and", paste(to, collapse = ", "))
  if (length(truncated)) {
    warning(sprintf(if (nrow(arrows))
      "The path search stopped at `limit` = %d between %s; some %spaths may not be highlighted. Increase `limit` to check every path." else
      "The path search stopped at `limit` = %d between %s and found no %spaths among those listed. Increase `limit` to check every path.",
      limit, paste(truncated, collapse = ", "), description), call. = FALSE)
  } else if (!nrow(arrows)) warning("No ", description, "paths found between ", between, ".", call. = FALSE)
  # Over-adjustment need not open a biasing path, so the view cannot show it.
  # A set known to meet the adjustment criterion has no node it forbids.
  if (kind == "biasing" && !isTRUE(valid)) {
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

# Is there a directed path from `from` to `to` that avoids every conditioned
# node? Such a path has no colliders, so it is open exactly then.
.metro_open_directed <- function(graph, from, to, conditioned) {
  blocked <- setdiff(conditioned, c(from, to))
  if (length(blocked)) graph <- igraph::delete_vertices(graph, blocked)
  is.finite(igraph::distances(graph, from, to, mode = "out", weights = NA)[1L, 1L])
}

# Does the conditioning set meet DAGitty's adjustment criterion for the joint
# effect of `from` on `to`? Such a set leaves no biasing path open. The
# criterion needs disjoint sets, so overlapping ones are not called valid.
.metro_meets_adjustment_criterion <- function(translated, from, to, conditioned) {
  if (length(intersect(from, to)) || length(intersect(conditioned, c(from, to)))) return(FALSE)
  ids <- translated$ids
  isTRUE(dagitty::isAdjustmentSet(translated$dag, Z = unname(ids[conditioned]),
    exposure = unname(ids[from]), outcome = unname(ids[to])))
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

# The open biasing paths from the `from` to the `to` nodes of `causal`: those
# that highlight_paths(paths = "biasing") highlights, shortest first.
# dagitty::paths() lists closed paths too: in a graph of 24 variables and 101
# arrows, its first 10,000 can hold no open biasing one. This search follows
# open paths only.
#
# A path is open if every collider on it is conditioned on or has a
# conditioned descendant (`collider` is TRUE for such nodes), and no other node
# inside it is conditioned on (`free`). What can follow a node thus depends on
# the arrow that led there. The search moves between three states of each node:
# reached along an arrow, on a path whose arrows all point forward so far (the
# node's number); reached along an arrow, on any other path (n more); and
# reached against an arrow (2n more). `left` is the least number of arrows from
# a state to the end of a biasing path, so the search enters no blind alley,
# except where a path would have to pass a node twice.
#
# Returns the paths as vectors of states, each with the `from` node first, and
# whether the search stopped at `limit` paths or after `work` steps.
.metro_open_biasing_paths <- function(causal, collider, free, limit = 100L, work = 20000L) {
  tail <- causal$tail; head <- causal$head; n <- length(causal$names)
  searches <- list()
  for (a in causal$from) for (b in causal$to) {
    inside <- !seq_len(n) %in% c(causal$from, b)
    on <- (inside & free)[tail]; against <- (inside & free)[head]
    meet <- (inside & collider)[head]
    state <- c(tail[on], n + tail[on], 2L * n + tail[on], 2L * n + head[against], head[meet], n + head[meet])
    after <- c(head[on], n + head[on], n + head[on], 2L * n + tail[against], rep(2L * n + tail[meet], 2L))
    searches[[length(searches) + 1L]] <- list(from = a,
      first = c(head[tail == a], 2L * n + tail[head == a]),
      after = split(after, factor(state, levels = seq_len(3L * n))),
      left = .metro_steps(after, state, c(n + b, 2L * n + b), 3L * n)$steps)
  }
  found <- list()
  # First all paths of one arrow, then all of two, and so on.
  for (arrows in seq_len(n - 1L)) for (search in searches) {
    begun <- list(search$from)
    while (length(begun) && length(found) <= limit && work > 0L) {
      path <- begun[[1L]]; begun <- begun[-1L]
      states <- if (length(path) == 1L) search$first else search$after[[path[length(path)]]]
      left <- search$left[states]; more <- arrows - length(path)
      states <- states[left <= more & (left > 0) == (more > 0L) & !states %% n %in% (path %% n)]
      longer <- lapply(states, function(state) c(path, state))
      if (more > 0L) begun <- c(longer, begun) else found <- c(found, longer)
      work <- work - length(longer)
    }
  }
  list(paths = found[seq_len(min(length(found), limit))], truncated = length(found) > limit || work < 1L)
}

# Why an adjustment set fails DAGitty's criterion: the covariates that it
# forbids, and the biasing paths that the set leaves open. The criterion holds
# exactly when there are none of either, so a `valid` set needs no search.
.metro_adjustment_reasons <- function(graph, exposure, outcome, adjusted, unobserved, valid = FALSE) {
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
  search <- .metro_open_biasing_paths(causal, collider = rowSums(above) > 0, free = !nm %in% adjusted)
  # Observed variables that the criterion allows in an adjustment set.
  allowed <- is.infinite(.metro_steps(causal$tail, causal$head, which(causal$on_path), n)$steps) &
    !nm %in% c(exposure, outcome, unobserved, hidden)
  paths <- lapply(search$paths, function(states) {
    nodes <- (states - 1L) %% n + 1L
    forward <- states[-1L] <= 2L * n
    inside <- nodes[-c(1L, length(nodes))]
    colliders <- inside[forward[-length(forward)] & !forward[-1L]]
    opened <- adjusted[colSums(above[colliders, , drop = FALSE]) > 0]
    data.frame(from = nm[nodes[1L]], to = nm[nodes[length(nodes)]],
      path = .metro_path_text(nm[nodes], ifelse(forward, "->", "<-"), hidden),
      opened_by = paste(opened, collapse = ", "),
      closable = length(colliders) > 0L || any(allowed[inside]), stringsAsFactors = FALSE)
  })
  open_paths <- do.call(rbind, c(list(none), paths))
  attr(open_paths, "truncated") <- search$truncated
  list(forbidden = .metro_forbidden_nodes(causal, adjusted), open_paths = open_paths)
}
