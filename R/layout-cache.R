# Recent layouts, kept in memory for the rest of the R session, so that drawing
# a graph again with other labels or another style needs no new layout.
# ?layout_metro_dag documents this and options(metrodag.layout_cache = FALSE).
.metro_layout_cache <- new.env(parent = emptyenv())
.metro_layout_cache$entries <- list() # the layout used last comes first
.metro_layout_cache_size <- 20L

# Everything that can change a layout: the checked graph with its names, arrows
# and attributes in their order (which include all that was read from a DAGitty
# or ggdag object), the other arguments of layout_metro_dag() and the controls.
# A new argument or option that changes layouts belongs here too. `like` does
# not: it mirrors a layout once it is fetched (R/orientation.R), so the layout
# stored is the one without `like`.
#
# The key is a serialized copy, so that an edit by reference (as data.table
# makes them) to a vector passed as `rank`, say, cannot reach a stored key.
# Version 2 of the format writes 1:3 as it writes c(1L, 2L, 3L).
.metro_layout_key <- function(graph, ...) {
  key <- list(nodes = igraph::vertex_attr(graph),
    arrows = igraph::as_edgelist(graph, names = FALSE), arrow_attributes = igraph::edge_attr(graph),
    graph_attributes = igraph::graph_attr(graph), arguments = list(...), control = .metro_control())
  # serialize() warns when an attribute refers to the environment of an
  # attached package, which another session might lack.
  suppressWarnings(serialize(key, NULL, version = 2L))
}

# The layout stored for `key`, or else `layout`, which is evaluated only then
# and stored. The warnings and messages of its evaluation are stored as well,
# and signalled again with each stored layout. After an error nothing is
# stored. Each stored layout is unpacked from a serialized copy, which edits by
# reference to the layouts returned here cannot reach either.
.metro_cached_layout <- function(key, layout) {
  cache <- .metro_layout_cache
  enabled <- getOption("metrodag.layout_cache", TRUE)
  .assert_flag(enabled, "options(metrodag.layout_cache)")
  if (!enabled) {
    cache$entries <- list()
    return(layout)
  }
  found <- Position(function(entry) identical(entry$key, key), cache$entries)
  if (!is.na(found)) {
    entry <- cache$entries[[found]]
    cache$entries <- c(list(entry), cache$entries[-found])
    for (condition in entry$conditions)
      if (inherits(condition, "warning")) warning(condition) else message(condition)
    return(unserialize(entry$layout))
  }
  conditions <- list()
  note <- function(condition) conditions[[length(conditions) + 1L]] <<- condition
  layout <- withCallingHandlers(layout, warning = note, message = note)
  entry <- list(key = key, layout = serialize(layout, NULL), conditions = conditions)
  cache$entries <- head(c(list(entry), cache$entries), .metro_layout_cache_size)
  layout
}
