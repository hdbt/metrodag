.require_dagitty <- function() {
  if (!.metro_has_namespace("dagitty"))
    stop("Install the optional 'dagitty' package to import DAGitty graphs or check adjustment sets.", call. = FALSE)
}

# DAGitty has no public R accessor for selection status. Its canonical DOT
# serialisation lists node attributes as `id [attr,...]`, with quoted ids for
# names containing spaces. Quoted attribute values are removed before matching
# so display text cannot be mistaken for the bare `selected` flag.
.dagitty_selected <- function(graph) {
  lines <- strsplit(as.character(dagitty::dagitty(as.character(graph))), "\n", fixed = TRUE)[[1L]]
  pattern <- '^\\s*("(?:[^"\\\\]|\\\\.)*"|[^\\s\\[;{}]+)\\s*\\[(.*)\\]\\s*;?\\s*$'
  hits <- regmatches(lines, regexec(pattern, lines, perl = TRUE))
  selected <- character()
  for (hit in hits) if (length(hit) == 3L) {
    attrs <- gsub('"([^"\\\\]|\\\\.)*"', '""', hit[3L], perl = TRUE)
    if (!grepl("(^|,)\\s*selected\\s*(,|$)", attrs, perl = TRUE)) next
    id <- hit[2L]
    # DAGitty puts a backslash before a double quote in a name, and before nothing else.
    if (startsWith(id, '"')) id <- gsub('\\"', '"', substring(id, 2L, nchar(id) - 1L), fixed = TRUE)
    selected <- c(selected, id)
  }
  selected
}

.from_dagitty <- function(graph, bidirected = "error") {
  .require_dagitty()
  bidirected <- .assert_scalar_choice(bidirected, c("error", "latent"), "bidirected")
  # names() of an empty DAGitty graph is an empty list, and edges() has no columns.
  .metro_import_dagitty(dagitty::graphType(graph), as.character(unlist(names(graph), use.names = FALSE)),
    dagitty::edges(graph), list(exposure = dagitty::exposures(graph), outcome = dagitty::outcomes(graph),
      adjusted = dagitty::adjustedNodes(graph), unobserved = dagitty::latents(graph),
      selected = .dagitty_selected(graph)), bidirected, attr(graph, "labels"))
}

# The graph that metrodag lays out for a DAGitty model, whether the dagitty
# package read it (.from_dagitty()) or metrodag's own reader of its code did
# (.from_dagitty_code()), so that both draw the same figure. `edges` has the
# columns `v`, `e` and `w` of dagitty::edges(), and `roles` the names of the
# variables in each role.
.metro_import_dagitty <- function(type, nm, edges, roles, bidirected, labels = NULL) {
  if (NROW(edges) && any(!edges$e %in% c("->", "<->")))
    stop("MetroDAG imports DAGitty DAGs with directed edges only; undirected and partially directed edges are not supported.", call. = FALSE)
  if (type != "dag")
    stop(sprintf(paste("MetroDAG imports DAGitty graphs of type `dag`, and this one is a `%s`.",
      "If its arrows form a DAG, begin its code with `dag` instead."), type), call. = FALSE)
  if (!length(nm)) stop("`graph` must contain at least one node.", call. = FALSE)
  pairs <- edges$e == "<->"
  if (any(pairs) && bidirected == "error")
    stop("This DAGitty graph contains bidirected arcs. Use `bidirected = \"latent\"` to draw each arc as an unobserved common cause, or represent those causes explicitly.", call. = FALSE)
  directed <- edges[!pairs, , drop = FALSE]
  edge_data <- if (nrow(directed)) data.frame(from = directed$v, to = directed$w) else
    data.frame(from = character(), to = character())
  # Each bidirected arc A <-> B becomes an unlabelled unobserved node with
  # arrows into A and B: the same assumption for adjustment and drawing.
  hidden <- character()
  if (any(pairs)) {
    ends <- edges[pairs, , drop = FALSE]
    hidden <- make.unique(c(nm, paste0(".latent_", ends$v, "_", ends$w)), sep = "_")[-seq_along(nm)]
    edge_data <- rbind(edge_data, data.frame(from = c(hidden, hidden), to = c(ends$v, ends$w)))
  }
  g <- igraph::graph_from_data_frame(edge_data, directed = TRUE,
    vertices = data.frame(name = c(nm, hidden)))
  # In one order, so that an error names the same variable for both.
  roles <- lapply(roles, function(role) nm[nm %in% role])
  roles$unobserved <- c(roles$unobserved, hidden)
  .metro_check_role_clash(roles, vapply(roles, function(role) TRUE, logical(1)))
  role <- rep("observed", igraph::vcount(g))
  names_all <- igraph::V(g)$name
  for (key in names(roles)) role[match(roles[[key]], names_all)] <- key
  g <- igraph::set_vertex_attr(g, "role", value = role)
  g <- igraph::set_vertex_attr(g, ".metrodag_hidden", value = names_all %in% hidden)
  .metro_import_labels(g, labels)
}

#' Check a total-effect adjustment set with DAGitty
#'
#' Runs DAGitty's adjustment criterion on the assumed graph, separately from
#' plotting. If the set does not meet the criterion, the result says why. This
#' checks graphical identification by covariate adjustment for a total effect;
#' it does not validate the graph, positivity, measurement, or the statistical
#' estimator. It does not check direct or indirect effects. Plotting never
#' calls this function implicitly.
#'
#' @details
#' A set can fail for two reasons, alone or together, and the result names the
#' variables and paths concerned. It does not recommend another set.
#' * The set holds a variable on a causal path from exposure to outcome, such
#'   as a mediator, or a descendant of such a variable or of the outcome.
#'   Adjusting for it can bias the total effect.
#' * The set leaves a biasing path open, that is, an open path that is not
#'   causal: a backdoor path that no variable in the set blocks, or a path that
#'   adjusting for a collider opens. [highlight_paths()] emphasises these paths
#'   in a figure with `paths = "biasing"`.
#'
#' Graphs with selected (conditioned-on) nodes are rejected: this check
#' covers covariate adjustment only, and selection must not be ignored.
#'
#' With several exposures or outcomes, the check concerns their joint total
#' effect, the effect of setting all the exposures at once, and the printed
#' result says so. Passing it does not make each exposure's coefficient in a
#' model that adjusts the exposures for one another a total effect: when one
#' exposure mediates part of another's effect, for example, adjusting for it
#' removes that part. Check each exposure on its own for its total effect.
#'
#' @param graph Any input accepted by [metro_dag()], or a MetroDAG ggplot. A
#'   patchwork composition of several plots is refused: check each plot in it
#'   on its own.
#' @param exposure,outcome,adjusted,unobserved Character vectors of node names.
#'   NULL inherits roles. Supply `adjusted = character(0)` or `unadjusted = TRUE`
#'   to explicitly check an empty set. An inherited explicit empty set is kept.
#' @param unadjusted Whether to explicitly check no adjustment covariates.
#' @param bidirected For DAGitty input with bidirected arcs: `"error"` (the
#'   default) or `"latent"` to treat each arc as an unobserved common cause,
#'   as in [metro_dag()].
#' @return A `metrodag_adjustment_check` list with `valid`, `effect`, `exposure`,
#'   `outcome`, `adjusted`, `forbidden`, and `open_paths`. `valid` is DAGitty's
#'   logical criterion result. The last two are data frames with the reasons
#'   why a set is not valid, and have no rows for a valid set.
#'
#'   `forbidden` has a row for each adjusted variable that should not be in the
#'   set: its name (`node`) and the `reason`, with the causal path that it lies
#'   on or descends from.
#'
#'   `open_paths` has a row for each biasing path that the set leaves open, the
#'   shortest first: its ends (`from` and `to`), the `path` as text, the
#'   adjusted variables that open it (`opened_by`, empty if it is open without
#'   adjustment), and whether a set that the criterion allows could close it
#'   (`closable`), which no set can if every variable between the ends is
#'   unobserved or a mediator, for example. At most 100 paths are given, of
#'   which five are printed; the attribute `truncated` is `TRUE` if there may be
#'   more.
#' @family functions to compare analyses and check adjustment
#' @examples
#' if (requireNamespace("dagitty", quietly = TRUE)) {
#'   g <- dagitty::dagitty("dag { C -> X; C -> Y; X -> M; M -> Y }")
#'   print(check_metro_adjustment(g, exposure = "X", outcome = "Y", adjusted = "C"))
#'   # Adjusting for M instead fails for two reasons.
#'   check_metro_adjustment(g, exposure = "X", outcome = "Y", adjusted = "M")
#' }
#' @export
check_metro_adjustment <- function(graph, exposure = NULL, outcome = NULL,
  adjusted = NULL, unobserved = NULL, unadjusted = FALSE, bidirected = "error") {
  .require_dagitty()
  # A patchwork composition is its last panel with the others attached, so
  # checking its layout would silently check only that panel. A composition
  # of one plot, such as p + patchwork::plot_annotation(), is that plot.
  if (inherits(graph, "patchwork") && length(graph$patches$plots))
    stop("`graph` is a patchwork composition of several plots. Check each MetroDAG plot in it on its own.",
      call. = FALSE)
  if (inherits(graph, "ggplot") && !is.null(attr(graph, "metrodag_layout")))
    graph <- attr(graph, "metrodag_layout")
  if (inherits(graph, "metrodag_layout")) .assert_metro_layout_format(graph)
  # Reuse validation/annotation rules without computing or drawing a layout.
  layout <- if (inherits(graph, "metrodag_layout")) graph else
    list(graph = .as_metro_input(graph, bidirected, layout = TRUE, plot = TRUE))
  layout <- .annotate_metro_layout(layout, exposure, outcome, adjusted, unobserved, unadjusted, NULL)
  analysis <- layout$analysis
  if (length(analysis$selected))
    stop("The total-effect check does not model selection on ", paste(analysis$selected, collapse = ", "),
      ". Check selection assumptions with DAGitty directly; MetroDAG will not drop them.", call. = FALSE)
  if (!length(analysis$exposure) || !length(analysis$outcome))
    stop("Specify at least one exposure and outcome for the total-effect check.", call. = FALSE)
  if (!analysis$adjustment_specified)
    stop("Specify `adjusted`, or use `unadjusted = TRUE` to check an empty set.", call. = FALSE)
  # Private identifiers avoid quoting/parser ambiguities in arbitrary labels.
  translated <- .metro_dagitty_graph(layout$graph, analysis$unobserved)
  ids <- translated$ids; dg <- translated$dag
  valid <- isTRUE(dagitty::isAdjustmentSet(dg, Z = unname(ids[analysis$adjusted]),
    exposure = unname(ids[analysis$exposure]), outcome = unname(ids[analysis$outcome])))
  reasons <- .metro_adjustment_reasons(layout$graph, analysis$exposure, analysis$outcome,
    analysis$adjusted, analysis$unobserved, valid)
  structure(c(list(valid = valid, effect = "total", exposure = analysis$exposure,
    outcome = analysis$outcome, adjusted = analysis$adjusted), reasons), class = "metrodag_adjustment_check")
}

#' @export
print.metrodag_adjustment_check <- function(x, ...) {
  # Several exposures or outcomes are checked together, for their joint effect.
  if (length(x$exposure) > 1L || length(x$outcome) > 1L) {
    cat(sprintf("<metrodag_adjustment_check> joint total effect of {%s} on {%s}\n",
      paste(x$exposure, collapse = ", "), paste(x$outcome, collapse = ", ")))
  } else {
    cat(sprintf("<metrodag_adjustment_check> total effect: %s -> %s\n",
      paste(x$exposure, collapse = ", "), paste(x$outcome, collapse = ", ")))
  }
  cat("Adjustment set: {", paste(x$adjusted, collapse = ", "), "}\n", sep = "")
  cat("Meets DAGitty's adjustment criterion: ", x$valid, "\n", sep = "")
  if (NROW(x$forbidden)) cat("Should not be adjusted for:\n",
    sprintf("  %s %s\n", x$forbidden$node, x$forbidden$reason), sep = "")
  if (n <- NROW(x$open_paths)) {
    shown <- x$open_paths[seq_len(min(n, 5L)), ]
    note <- ifelse(nzchar(shown$opened_by), sprintf(" (opened by adjusting for %s)", shown$opened_by),
      ifelse(shown$closable, "", " (no valid adjustment can close it)"))
    cut <- isTRUE(attr(x$open_paths, "truncated"))
    more <- if (n > 5L) sprintf("  and %s%d more\n", if (cut) "at least " else "", n - 5L) else
      if (cut) "  and perhaps more\n"
    cat("Open biasing paths:\n", sprintf("  %s%s\n", shown$path, note), more, sep = "")
  }
  invisible(x)
}
