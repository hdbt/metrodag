# layout_metro_dag() keeps recent layouts for the session (R/layout-cache.R).
# setup-layout-cache.R switches this off for the other tests.

# Empty the cache, and count the layouts computed until the calling test ends.
# `compute` can stand in for the computation where only their number matters.
.count_layouts <- function(compute = .layout_graph, env = parent.frame()) {
  force(compute)
  cache <- .metro_layout_cache
  cache$entries <- list()
  cache$computed <- 0L
  testthat::local_mocked_bindings(.layout_graph = function(...) {
    cache$computed <- cache$computed + 1L
    compute(...)
  }, .package = "metrodag", .env = env)
  cache
}

.no_layout <- function(...) list(nodes = data.frame(), edges = data.frame(), parameters = list())

# The warnings and messages that `code` gives, in their order.
.conditions_of <- function(code) {
  seen <- list()
  withCallingHandlers(code, warning = function(w) {
    seen[[length(seen) + 1L]] <<- w
    invokeRestart("muffleWarning")
  }, message = function(m) {
    seen[[length(seen) + 1L]] <<- m
    invokeRestart("muffleMessage")
  })
  seen
}

test_that("a stored layout is identical to a newly computed one", {
  old <- options(metrodag.layout_cache = TRUE)
  on.exit(options(old), add = TRUE)
  cache <- .count_layouts()
  waves <- igraph::graph_from_data_frame(data.frame(from = c("X1", "X1", "Y1", "Y1"),
    to = c("X2", "Y2", "X2", "Y2")))
  cases <- list(
    list(metrodag_examples("fork")),
    list(metrodag_examples("fork"), direction = "down", ordering = "median", sweeps = 2),
    list(igraph::graph_from_literal(A -+ B, C -+ D)),
    list(waves, rank = c(X1 = 1, Y1 = 1, X2 = 2, Y2 = 2), align = list(c("X1", "X2"), c("Y1", "Y2"))))
  computed <- lapply(cases, function(case) do.call(layout_metro_dag, case))
  expect_identical(cache$computed, length(cases))
  stored <- lapply(cases, function(case) do.call(layout_metro_dag, case))
  expect_identical(cache$computed, length(cases))
  # Layouts and keys are kept as serialized copies, out of reach of an edit by
  # reference (as data.table makes them) to a returned layout or an argument.
  expect_true(all(vapply(cache$entries, function(entry)
    is.raw(entry$key) && is.raw(entry$layout), logical(1))))
  options(metrodag.layout_cache = FALSE)
  uncached <- lapply(cases, function(case) do.call(layout_metro_dag, case))
  expect_identical(cache$computed, 2L * length(cases))
  for (i in seq_along(cases)) {
    expect_identical(stored[[i]], computed[[i]])
    expect_identical(stored[[i]], uncached[[i]])
  }
})

test_that("figures of one graph share its layout, whatever their labels, roles and style", {
  old <- options(metrodag.layout_cache = TRUE)
  on.exit(options(old), add = TRUE)
  cache <- .count_layouts()
  # Each call builds a new graph object from the table.
  edges <- data.frame(from = c("A", "B"), to = c("B", "C"))
  fixed <- layout_metro_dag(edges)
  first <- metro_dag(edges, labels = c(A = "Age"))
  second <- metro_dag(edges, labels = c(A = "Age at baseline (years)"), exposure = "A",
    outcome = "C", style = "monochrome", label_size = 2.5, row_spacing = 1.5)
  views <- compare_metro_dags(edges, list(
    Crude = list(exposure = "A", outcome = "C", unadjusted = TRUE),
    Adjusted = list(exposure = "A", outcome = "C", adjusted = "B")))
  # The labels of a figure do not stay with the stored layout.
  again <- layout_metro_dag(edges)
  expect_identical(cache$computed, 1L)
  parts <- c("nodes", "edges", "direction", "parameters")
  expect_identical(unclass(again)[parts], unclass(fixed)[parts])
  expect_true(igraph::identical_graphs(again$graph, fixed$graph))
  for (layout in list(attr(first, "metrodag_layout"), attr(second, "metrodag_layout"), views$layout)) {
    expect_identical(layout$nodes, fixed$nodes)
    expect_identical(layout$edges, fixed$edges)
  }
})

test_that("a stored layout gives the warnings and messages of a new one", {
  old <- options(metrodag.layout_cache = TRUE)
  on.exit(options(old), add = TRUE)
  cache <- .count_layouts()
  # One warning comes from the checks of the graph, the other from its layout.
  edges <- data.frame(from = c("Smoking", "Smoking "), to = "Cancer")
  first <- .conditions_of(layout_metro_dag(edges, layering = "shortest"))
  expect_match(vapply(first, conditionMessage, ""), "white space|deprecated")
  expect_length(first, 2L)
  expect_identical(.conditions_of(layout_metro_dag(edges, layering = "shortest")), first)
  expect_identical(.conditions_of(metro_dag(edges, layering = "shortest")), first)
  expect_identical(cache$computed, 1L)
})

test_that("repeated warnings and messages keep their class and order", {
  old <- options(metrodag.layout_cache = TRUE)
  on.exit(options(old), add = TRUE)
  cache <- .count_layouts(function(...) {
    message("one")
    warning(structure(list(message = "two", call = NULL),
      class = c("test_layout_warning", "warning", "condition")))
    message("three")
    .no_layout()
  })
  graph <- metrodag_examples("chain")
  # The caller of the first layout hides them, which must not lose them.
  suppressWarnings(suppressMessages(layout_metro_dag(graph)))
  repeated <- .conditions_of(layout_metro_dag(graph))
  expect_identical(vapply(repeated, conditionMessage, ""), c("one\n", "two", "three\n"))
  expect_warning(suppressMessages(layout_metro_dag(graph)), class = "test_layout_warning")
  expect_identical(cache$computed, 1L)
})

test_that("graphs that differ only in order or attributes are laid out separately", {
  old <- options(metrodag.layout_cache = TRUE)
  on.exit(options(old), add = TRUE)
  cache <- .count_layouts(.no_layout)
  build <- function(nodes = c("A", "B", "C"), from = c("A", "A"), to = c("B", "C"))
    igraph::graph_from_data_frame(data.frame(from, to), vertices = data.frame(name = nodes))
  graphs <- list(
    build(),
    node_order = build(nodes = c("A", "C", "B")),
    arrow_order = build(to = c("C", "B")),
    arrow = build(from = c("A", "B")),
    node = build(nodes = c("A", "B", "C", "D")),
    labels = igraph::set_vertex_attr(build(), "label", value = c("Age", "B", "C")),
    other_labels = igraph::set_vertex_attr(build(), "label", value = c("Sex", "B", "C")),
    roles = igraph::set_vertex_attr(build(), "role", value = c("exposure", "outcome", "observed")),
    arrow_attribute = igraph::set_edge_attr(build(), "weight", value = c(1, 2)),
    graph_attribute = igraph::set_graph_attr(build(), "name", "Study"))
  for (graph in graphs) layout_metro_dag(graph)
  expect_identical(cache$computed, length(graphs))
  for (graph in graphs) layout_metro_dag(graph)
  layout_metro_dag(build())
  expect_identical(cache$computed, length(graphs))
})

test_that("each layout argument, and each layout control, has layouts of its own", {
  old <- options(metrodag.layout_cache = TRUE, metrodag.control = NULL)
  on.exit(options(old), add = TRUE)
  cache <- .count_layouts(.no_layout)
  edges <- data.frame(from = c("A", "B"), to = c("B", "C"))
  changes <- list(direction = "down", rank = c(A = 1, B = 2, C = 3), layering = "sinks",
    ordering = "median", sweeps = 4L, align = list(c("A", "B")), bidirected = "latent")
  # A new argument belongs in .metro_layout_key() and in this test. `like`
  # mirrors a stored layout instead, as the next test checks.
  expect_setequal(names(changes), setdiff(names(formals(layout_metro_dag)), c("graph", "like")))
  for (round in 1:2) {
    layout_metro_dag(edges)
    for (name in names(changes)) do.call(layout_metro_dag, c(list(edges), changes[name]))
    expect_identical(cache$computed, 1L + length(changes))
  }
  # Defaults that are written out give the layout stored without them, and
  # equal ranks the same layout however R holds them.
  layout_metro_dag(edges, direction = "right", rank = NULL, sweeps = 8L)
  expect_identical(cache$computed, 1L + length(changes))
  layout_metro_dag(edges, rank = 1:3)
  layout_metro_dag(edges, rank = c(1L, 2L, 3L))
  expect_identical(cache$computed, 2L + length(changes))
  options(metrodag.control = list(stages = c(half_grid = FALSE)))
  layout_metro_dag(edges)
  expect_identical(cache$computed, 3L + length(changes))
})

test_that("`like` mirrors the stored layout and leaves the stored one as it is", {
  old <- options(metrodag.layout_cache = TRUE)
  on.exit(options(old), add = TRUE)
  cache <- .count_layouts()
  edges <- data.frame(from = c("A", "B", "A"), to = c("B", "C", "C"))
  first <- layout_metro_dag(edges)
  upside <- layout_metro_dag(edges, like = .mirror_layout(first))
  expect_true(upside$parameters$mirrored)
  expect_false(identical(upside$edges, first$edges))
  expect_identical(layout_metro_dag(edges, like = first)$edges, first$edges)
  again <- layout_metro_dag(edges)
  expect_identical(again[c("nodes", "edges", "parameters")], first[c("nodes", "edges", "parameters")])
  expect_identical(cache$computed, 1L)
})

test_that("DAGitty models are stored with their roles and bidirected arcs", {
  skip_if_not_installed("dagitty")
  old <- options(metrodag.layout_cache = TRUE)
  on.exit(options(old), add = TRUE)
  cache <- .count_layouts()
  dag <- dagitty::dagitty("dag { X [exposure]; Y [outcome]; X -> Y; X <-> Y }")
  fixed <- layout_metro_dag(dag, bidirected = "latent")
  # metro_dag() imports the model before it asks for the layout.
  drawn <- attr(metro_dag(dag, bidirected = "latent"), "metrodag_layout")
  expect_identical(cache$computed, 1L)
  expect_identical(drawn$edges, fixed$edges)
  other <- dagitty::dagitty("dag { X [outcome]; Y [exposure]; X -> Y; X <-> Y }")
  expect_identical(igraph::vertex_attr(layout_metro_dag(other, bidirected = "latent")$graph,
    "role", "X"), "outcome")
  expect_identical(cache$computed, 2L)
  # A stored layout does not stand in for the checks of the input.
  expect_error(layout_metro_dag(dag), "bidirected arcs")
})

test_that("storing and returning layouts leaves the random-number state alone", {
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) previous <- get(".Random.seed", envir = .GlobalEnv)
  old <- options(metrodag.layout_cache = TRUE)
  on.exit({
    options(old)
    if (had_seed) assign(".Random.seed", previous, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  cache <- .count_layouts()
  graph <- metrodag_examples("chain")
  set.seed(813)
  before <- .Random.seed
  for (call in 1:2) {
    layout_metro_dag(graph)
    expect_identical(.Random.seed, before)
  }
  rm(".Random.seed", envir = .GlobalEnv)
  for (call in 1:2) {
    layout_metro_dag(graph, direction = "down")
    expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
  }
  expect_identical(cache$computed, 2L)
})

test_that("the layouts used last are kept", {
  old <- options(metrodag.layout_cache = TRUE)
  on.exit(options(old), add = TRUE)
  cache <- .count_layouts(.no_layout)
  draw <- function(i) layout_metro_dag(data.frame(from = paste0("A", i), to = "B"))
  size <- .metro_layout_cache_size
  for (i in seq_len(size)) draw(i)
  draw(1L) # used again, so the second is now the oldest
  draw(size + 1L)
  expect_length(cache$entries, size)
  expect_identical(cache$computed, size + 1L)
  draw(1L)
  expect_identical(cache$computed, size + 1L)
  draw(2L)
  expect_identical(cache$computed, size + 2L)
  # The help page gives this number.
  rd <- tryCatch(tools::Rd_db("metrodag")[["layout_metro_dag.Rd"]], error = function(e) NULL)
  skip_if(is.null(rd), "the help pages of metrodag are not installed")
  text <- gsub("[[:space:]]+", " ", paste(as.character(rd), collapse = ""))
  expect_match(text, sprintf("the %d layouts used last stay in memory", size), fixed = TRUE)
})

test_that("options(metrodag.layout_cache = FALSE) computes every layout and drops the stored ones", {
  old <- options(metrodag.layout_cache = NULL)
  on.exit(options(old), add = TRUE)
  cache <- .count_layouts(.no_layout)
  graph <- metrodag_examples("chain")
  # The cache is on by default.
  for (call in 1:2) layout_metro_dag(graph)
  expect_identical(cache$computed, 1L)
  options(metrodag.layout_cache = FALSE)
  for (call in 1:2) layout_metro_dag(graph)
  expect_identical(cache$computed, 3L)
  expect_identical(cache$entries, list())
  options(metrodag.layout_cache = TRUE)
  layout_metro_dag(graph)
  expect_identical(cache$computed, 4L)
  for (value in list(NA, "no", 0, c(TRUE, FALSE))) {
    options(metrodag.layout_cache = value)
    expect_error(layout_metro_dag(graph),
      "`options(metrodag.layout_cache)` must be TRUE or FALSE.", fixed = TRUE)
  }
})

test_that("a layout that stops with an error is not stored", {
  old <- options(metrodag.layout_cache = TRUE)
  on.exit(options(old), add = TRUE)
  stopped <- TRUE
  cache <- .count_layouts(function(...) {
    warning("unusual graph")
    if (stopped) stop("no layout found")
    .no_layout()
  })
  graph <- metrodag_examples("chain")
  expect_error(suppressWarnings(layout_metro_dag(graph)), "no layout found")
  # A caller can also turn a warning into an error.
  expect_error(tryCatch(layout_metro_dag(graph), warning = function(w) stop("warned")), "warned")
  expect_identical(cache$entries, list())
  stopped <- FALSE
  expect_warning(layout_metro_dag(graph), "unusual graph")
  expect_warning(layout_metro_dag(graph), "unusual graph")
  expect_identical(cache$computed, 3L)
})
