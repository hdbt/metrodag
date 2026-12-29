# Comparing several DAGs: compare_metro_dags() with a list of them. All their
# variables and arrows together are laid out once. Each panel is the drawing of
# all of them without the variables and arrows that its own DAG lacks, so that
# what the DAGs share is drawn alike in every panel: the place and size of a
# station, the course of an arrow and the place of a label. The layer of a panel
# holds the stations and arrows of all the DAGs, with a column `shown` that says
# which ones its own DAG has. .metro_grob_content() places everything, and
# leaves out the others before it draws or checks anything. The attributes of
# the plot, such as `metrodag_layout`, describe the panel's own DAG, and
# `metrodag_shared` holds the layout of all of them.

# Whether `graph` is a list of DAGs rather than one DAG. A list with vectors as
# `from` and `to` is an edge table in the making, which
# .metro_graph_input_error() explains.
.metro_is_dag_list <- function(graph) is.list(graph) && is.null(attr(graph, "class")) &&
  !(is.atomic(graph[["from"]]) && is.atomic(graph[["to"]]) && all(c("from", "to") %in% names(graph)))

# The names of the elements of `x`, "" for one without a name.
.metro_names_of <- function(x) {
  name <- names(x)
  if (is.null(name)) return(character(length(x)))
  replace(name, is.na(name), "")
}

# The DAGs in the list `graph` as igraphs, checked as metro_dag() checks one.
# Messages say which DAG is at fault. `layout_args` holds the layout arguments
# of compare_metro_dags().
.metro_read_dags <- function(graph, layout_args = list()) {
  if (!length(graph)) stop("`graph` is an empty list. Give the DAGs to compare, such as list(A = dag1, B = dag2).",
    call. = FALSE)
  # The variables of several DAGs have no order that the caller sees.
  if (!is.null(layout_args$rank) && is.null(names(layout_args$rank))) stop(paste(
    "Name the values of `rank` by variable when `graph` is a list of DAGs, for example rank = c(X = 1, Y = 2)."),
    call. = FALSE)
  bidirected <- if (is.null(layout_args$bidirected)) "error" else layout_args$bidirected
  name <- .metro_names_of(graph)
  .metro_match_arcs(lapply(seq_along(graph), function(i) {
    argument <- sprintf("graph[[%s]]", if (nzchar(name[i]) && sum(name == name[i]) == 1L)
      encodeString(name[i], quote = "\"") else i)
    tryCatch(.as_metro_input(graph[[i]], bidirected, argument, layout = FALSE, warn_spaces = FALSE),
      error = function(e) {
        named <- paste0("`", argument, "`")
        if (!grepl(argument, conditionMessage(e), fixed = TRUE))
          e$message[1L] <- if (grepl("`graph`", e$message[1L], fixed = TRUE))
            gsub("`graph`", named, e$message[1L], fixed = TRUE) else paste0(named, ": ", e$message[1L])
        stop(e)
      })
  }))
}

# `layout` with the analysis arguments in the list `given`.
.metro_annotate_dag <- function(layout, given) .annotate_metro_layout(layout, given[["exposure"]],
  given[["outcome"]], given[["adjusted"]], given[["unobserved"]],
  if (is.null(given[["unadjusted"]])) FALSE else given[["unadjusted"]], given[["estimand"]], given[["selected"]])

# Give a bidirected arc between the same two variables the same name in each of
# the `dags`, so that they share the common cause that is drawn for it. Its name
# (.metro_import_dagitty()) depends on the order in which a DAG names the two
# variables, and may be that of another variable or arc in another DAG.
.metro_match_arcs <- function(dags) {
  taken <- unique(unlist(lapply(dags, .metro_visible_nodes), use.names = FALSE))
  known <- character()
  for (i in seq_along(dags)) {
    hidden <- .metro_hidden_nodes(dags[[i]])
    if (!length(hidden)) next
    arcs <- vapply(hidden, function(node) {
      ends <- sort(igraph::neighbors(dags[[i]], node, mode = "out")$name, method = "radix")
      paste(.metro_arrow_key(ends[1L], ends[-1L]), collapse = " ")
    }, character(1), USE.NAMES = FALSE)
    # Two variables can have several arcs.
    arcs <- paste(arcs, stats::ave(seq_along(arcs), arcs, FUN = seq_along))
    new <- which(!arcs %in% names(known))
    if (length(new)) {
      name <- make.unique(c(taken, unname(known), hidden[new]), sep = "_")
      known[arcs[new]] <- utils::tail(name, length(new))
    }
    name <- igraph::V(dags[[i]])$name
    name[match(hidden, name)] <- known[arcs]
    igraph::V(dags[[i]])$name <- name
  }
  dags
}

# All variables and arrows of the `dags` in one graph, in the order in which
# they come first, with the display labels that the DAGs have. `labels` is the
# argument of compare_metro_dags(), and `name` holds the names of the DAGs.
.metro_unite_dags <- function(dags, name, labels = TRUE) {
  nodes <- unique(unlist(lapply(dags, function(dag) igraph::V(dag)$name), use.names = FALSE))
  hidden <- unlist(lapply(dags, .metro_hidden_nodes), use.names = FALSE)
  arrows <- do.call(rbind, lapply(seq_along(dags), function(i) {
    ends <- igraph::as_edgelist(dags[[i]], names = TRUE)
    data.frame(from = as.character(ends[, 1L]), to = as.character(ends[, 2L]), dag = rep(i, nrow(ends)))
  }))
  arrows <- arrows[!duplicated(.metro_arrow_key(arrows$from, arrows$to)), , drop = FALSE]
  graph <- igraph::graph_from_data_frame(arrows[c("from", "to")], directed = TRUE,
    vertices = data.frame(name = nodes))
  if (!igraph::is_dag(graph)) .metro_contradiction_error(graph, arrows, name)
  if (length(hidden)) graph <- igraph::set_vertex_attr(graph, ".metrodag_hidden", value = nodes %in% hidden)
  label <- .metro_unite_labels(dags, nodes, labels)
  if (all(is.na(label))) graph else igraph::set_vertex_attr(graph, "label", value = label)
}

# Arrows of different DAGs that together run in a circle, such as X -> M in one
# and M -> X in another. A layout, in which every arrow points the same way,
# cannot hold them all. Name the DAGs and arrows of the shortest such circle in
# `graph`, their union. `arrows` has the first DAG with each arrow (`dag`).
.metro_contradiction_error <- function(graph, arrows, name) {
  ends <- igraph::as_edgelist(graph, names = FALSE)
  back <- igraph::distances(graph, mode = "out")[ends[, 2:1, drop = FALSE]]
  first <- ends[which.min(back), ]
  path <- as.integer(igraph::shortest_paths(graph, first[2L], first[1L], mode = "out")$vpath[[1L]])
  circle <- igraph::V(graph)$name[c(first[1L], path)]
  from <- circle[-length(circle)]; to <- circle[-1L]
  dag <- arrows$dag[match(.metro_arrow_key(from, to), .metro_arrow_key(arrows$from, arrows$to))]
  text <- split(.metro_arrow_text(from, to), factor(dag, levels = unique(dag)))
  has <- vapply(names(text), function(i) sprintf("%s has %s", .metro_view_label(stats::setNames(name, name),
    as.integer(i), "DAG"), .metro_quote_list(text[[i]], quote = "")), character(1))
  stop(sprintf(paste("These DAGs cannot share a layout, in which every arrow points the same way: %s%s.",
    "Draw DAGs that disagree on the direction of an effect one by one with metro_dag(); with the first plot",
    "as `like`, the others stay the same way up."), .metro_quote_list(has, quote = "", max = length(has)),
    if (length(from) > 2L) ", which form a cycle" else ""), call. = FALSE)
}

# The display label of each of the `nodes`, from the first of the `dags` that
# has one for it, or NA. The panels draw one label for a variable, so DAGs with
# different ones need a decision, which `labels` can give.
.metro_unite_labels <- function(dags, nodes, labels) {
  label <- rep(NA_character_, length(nodes))
  settled <- if (identical(labels, FALSE)) nodes else names(labels)
  for (dag in dags) {
    own <- igraph::vertex_attr(dag, "label")
    if (is.null(own)) next
    own <- as.character(own)
    at <- match(igraph::V(dag)$name, nodes)
    differs <- which(!is.na(own) & !is.na(label[at]) & own != label[at] & !nodes[at] %in% settled)
    if (length(differs)) {
      i <- differs[1L]
      stop(sprintf("The DAGs have different labels for %s: %s. Choose one with `labels`, for example labels = c(%s = %s).",
        .metro_quote_list(nodes[at[i]]), .metro_quote_list(c(label[at[i]], own[i]), quote = "\""),
        if (make.names(nodes[at[i]]) == nodes[at[i]]) nodes[at[i]] else encodeString(nodes[at[i]], quote = "`"),
        encodeString(label[at[i]], quote = "\"")), call. = FALSE)
    }
    new <- is.na(label[at]) & !is.na(own)
    label[at[new]] <- own[new]
  }
  label
}

# The view of each DAG in the list `dags`, from `views` as the caller gave them
# or NULL: matched by name, or in order if the DAGs or the views have no names.
# The names of the result are the titles of the panels. `allowed` holds the
# arguments of a view.
.metro_dag_views <- function(views, dags, allowed) {
  title <- .metro_names_of(dags)
  result <- stats::setNames(rep(list(list()), length(dags)), if (any(nzchar(title))) title)
  if (is.null(views)) return(result)
  if (!is.list(views)) stop("`views` must be a list with a list of analysis arguments for each DAG in `graph`.",
    call. = FALSE)
  name <- .metro_names_of(views)
  if (length(views) && all(name %in% allowed) && !any(name %in% title)) stop(paste(
    "`views` needs a list of analysis arguments for each DAG in `graph`. Give the arguments that all the DAGs",
    "share to compare_metro_dags() itself, as in compare_metro_dags(graph, exposure = \"X\")."), call. = FALSE)
  if (length(views) && all(nzchar(name)) && any(nzchar(title))) {
    unknown <- setdiff(name, title)
    if (length(unknown)) stop(sprintf("`views` names %s, but the DAGs in `graph` are named %s.",
      .metro_quote_list(unknown, quote = "\""), .metro_quote_list(title[nzchar(title)], quote = "\"", max = 20L)),
      call. = FALSE)
    twice <- c(name[duplicated(name)], intersect(name, title[duplicated(title)]))
    if (length(twice)) stop(sprintf(paste("The name %s stands for more than one DAG or view.",
      "Give `views` one element for each DAG, in order and without names."),
      .metro_quote_list(twice, quote = "\"")), call. = FALSE)
    result[match(name, title)] <- views
    return(result)
  }
  if (length(views) != length(dags)) stop(sprintf(paste("`views` has %d element%s for %d DAG%s.",
    "Give one for each DAG in `graph`, in order, or name them as the DAGs are named."),
    length(views), if (length(views) == 1L) "" else "s", length(dags), if (length(dags) == 1L) "" else "s"),
    call. = FALSE)
  result[] <- views
  if (is.null(names(result))) names(result) <- names(views)
  result
}

# The layout of `dag` within `layout`, that of all DAGs of a comparison: an
# ordinary layout of this DAG alone, with its own roles, and with the labels
# and node groups that the DAGs share.
.metro_dag_layout <- function(layout, dag) {
  nm <- igraph::V(dag)$name
  label <- igraph::vertex_attr(layout$graph, "label")
  if (!is.null(label)) dag <- igraph::set_vertex_attr(dag, "label",
    value = label[match(nm, igraph::V(layout$graph)$name)])
  ends <- igraph::as_edgelist(dag, names = TRUE)
  id <- match(.metro_arrow_key(layout$edges$from, layout$edges$to), .metro_arrow_key(ends[, 1L], ends[, 2L]))
  edges <- layout$edges
  edges$edge_id <- id
  edges <- edges[order(id, edges$segment, method = "radix", na.last = NA), , drop = FALSE]
  nodes <- layout$nodes[match(nm, layout$nodes$node), , drop = FALSE]
  rownames(edges) <- rownames(nodes) <- NULL
  groups <- Filter(length, lapply(layout$node_groups, intersect, nm))
  colours <- layout$node_group_colours[names(layout$node_group_colours) %in% names(groups)]
  layout$nodes <- nodes
  layout$edges <- edges
  layout$graph <- dag
  layout$node_groups <- if (length(groups)) groups
  layout$node_group_colours <- if (length(colours)) colours
  layout
}

# The panel of `dag` in a comparison of several DAGs, all laid out in `layout`.
# `view` holds the arguments that this DAG was given, and `analysis` those given
# for all DAGs, which apply where the view has none. Both sets of names are
# those of plot_metro_dag(). `appearance` holds its other arguments.
.metro_draw_dag <- function(layout, dag, labels, view, analysis, appearance) {
  # `adjusted` and `unadjusted` give one set between them.
  if (any(c("adjusted", "unadjusted") %in% names(view)))
    analysis <- analysis[setdiff(names(analysis), c("adjusted", "unadjusted"))]
  analysis <- analysis[setdiff(names(analysis), names(view))]
  nm <- igraph::V(dag)$name
  # Leaving a variable out of an adjustment set would state another analysis than
  # the caller gave.
  for (key in intersect(names(analysis), c("exposure", "outcome", "adjusted", "selected"))) {
    absent <- setdiff(.metro_node_names(analysis[[key]]), nm)
    if (length(absent)) stop(sprintf(paste("`%s` names %s, which this DAG does not have.",
      "Where the DAGs need different sets, give each its own in `views`."), key, .metro_quote_list(absent)),
      call. = FALSE)
  }
  # That a variable is unobserved says nothing about a DAG without it, which
  # keeps the unobserved variables that it came with.
  if (length(analysis[["unobserved"]])) {
    here <- intersect(.metro_node_names(analysis[["unobserved"]]), nm)
    analysis["unobserved"] <- list(if (length(here)) here)
  }
  own <- .metro_annotate_dag(.metro_dag_layout(layout, dag), c(view, analysis))
  # Text for this DAG alone names only its arrows.
  if ("edge_labels" %in% names(view)) {
    .metro_edge_label_table(view[["edge_labels"]], own$edges)
    appearance["edge_labels"] <- view["edge_labels"]
  }
  roles <- own$analysis
  p <- do.call(plot_metro_dag, c(list(layout = layout, labels = labels, legend = FALSE,
    exposure = roles$exposure, outcome = roles$outcome, unobserved = roles$unobserved, selected = roles$selected,
    adjusted = if (roles$adjustment_specified) roles$adjusted, estimand = roles$estimand), appearance))
  .metro_show_dag(p, own, .metro_edge_label_table(appearance[["edge_labels"]], layout$edges))
}

# `p`, a plot of all DAGs of a comparison, as the panel of the one whose layout
# is `own`. `text` holds the text on arrows (.metro_edge_label_table()) or NULL.
.metro_show_dag <- function(p, own, text = NULL) {
  arrows <- .metro_arrow_key(own$edges$from, own$edges$to)
  has <- function(table) .metro_arrow_key(table$from, table$to) %in% arrows
  rows <- function(table) if (!is.null(table) && any(has(table))) table[has(table), , drop = FALSE]
  p <- .metro_map_panels(p, function(params, panel) {
    params$nodes$shown <- params$nodes$node %in% own$nodes$node
    params$edges$shown <- has(params$edges)
    params
  })
  attr(p, "metrodag_shared") <- attr(p, "metrodag_layout")
  attr(p, "metrodag_layout") <- own
  attr(p, "metrodag_analysis") <- own$analysis
  attr(p, "metrodag_edge_style") <- rows(attr(p, "metrodag_edge_style"))
  attr(p, "metrodag_node_groups") <- own$node_groups
  attr(p, "metrodag_codes") <- .metro_own_codes(p, attr(p, "metrodag_codes"))
  p + ggplot2::labs(alt = .metro_alt_text(own, rows(text)))
}

# A square station leaves its neighbours less room than a round one. Give a
# station that a panel leaves out the shape that it has in the first of the
# `plots` that shows it, so that the rest is placed alike in both.
.metro_match_shapes <- function(plots) {
  drawn <- do.call(rbind, lapply(unname(plots), function(p) {
    nodes <- .metro_layer_params(p)$nodes
    nodes[nodes$shown, c("node", "shape"), drop = FALSE]
  }))
  lapply(plots, .metro_map_panels, update = function(params, panel) {
    absent <- !params$nodes$shown
    params$nodes$shape[absent] <- drawn$shape[match(params$nodes$node[absent], drawn$node)]
    params
  })
}

# Of `codes`, those of all DAGs of a comparison, the ones that the panel `plot`
# shows, or NULL if there are none. Any other plot shows all its codes.
.metro_own_codes <- function(plot, codes) {
  if (is.null(codes) || is.null(attr(plot, "metrodag_shared"))) return(codes)
  codes <- codes[codes$node %in% attr(plot, "metrodag_layout")$nodes$node, , drop = FALSE]
  rownames(codes) <- NULL
  if (nrow(codes)) codes
}

# The codes that the key of a comparison with the panels `plots` lists: those
# that any of them shows.
.metro_comparison_codes <- function(plots) {
  codes <- do.call(rbind, lapply(unname(plots), attr, which = "metrodag_codes", exact = TRUE))
  if (is.null(codes)) return(NULL)
  codes <- codes[!duplicated(codes$node), , drop = FALSE]
  codes <- codes[.metro_code_order(codes$code), , drop = FALSE]
  rownames(codes) <- NULL
  codes
}
