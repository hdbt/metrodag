# compare_metro_dags() with a list of DAGs: all of them share one layout, and
# each panel shows the variables and arrows of its own DAG.

.test_arrows <- function(from, to) data.frame(from = from, to = to)

# Three DAGs that differ in what an unmeasured variable affects.
.test_several_dags <- function() {
  base <- .test_arrows(c("C", "C", "X", "X", "M"), c("X", "Y", "M", "Y", "Y"))
  list(Measured = base, Treatment = rbind(base, .test_arrows("U", c("X", "Y"))),
    Mediator = rbind(base, .test_arrows("U", c("M", "Y"))))
}

# Three small DAGs, for everything that does not depend on the drawing.
.test_small_dags <- function() {
  base <- .test_arrows(c("C", "X"), c("X", "Y"))
  list(Base = base, Confounder = rbind(base, .test_arrows("U", c("X", "Y"))),
    Risk = rbind(base, .test_arrows("U", "Y")))
}

# What each panel of a comparison draws on a page of the given size in mm.
.test_drawn_panels <- function(cmp, width = 120, height = 80) {
  grDevices::pdf(NULL, width = width / 25.4, height = height / 25.4)
  on.exit(grDevices::dev.off(), add = TRUE)
  lapply(cmp$plots, function(p) {
    table <- ggplot2::ggplotGrob(p)
    panel <- table$grobs[[which(table$layout$name == "panel")]]
    grob <- panel$children[[which(vapply(panel$children, inherits, logical(1), "metrodag_grob"))]]
    suppressWarnings(grid::makeContent(grob)$diagnostics)
  })
}

.test_arrow_names <- function(table) sort(unique(paste(table$from, "->", table$to)), method = "radix")

.test_panel_layout <- function(p) attr(p, "metrodag_layout")

test_that("several DAGs are drawn alike where they agree", {
  dags <- .test_several_dags()
  cmp <- compare_metro_dags(dags, exposure = "X", outcome = "Y", unobserved = "U",
    labels = c(X = "Statin use", M = "LDL cholesterol", Y = "Stroke", C = "Age and sex", U = "Frailty"))
  expect_s3_class(cmp, "metrodag_comparison")
  expect_named(cmp$plots, names(dags))
  expect_identical(vapply(cmp$plots, function(p) p$labels$title, character(1), USE.NAMES = FALSE), names(dags))
  drawn <- .test_drawn_panels(cmp)
  for (i in seq_along(dags)) {
    # Each panel has the variables and arrows of its DAG, and no others.
    expect_setequal(drawn[[i]]$nodes$node, unlist(dags[[i]]))
    expect_identical(.test_arrow_names(drawn[[i]]$routes), .test_arrow_names(dags[[i]]))
    expect_identical(drawn[[i]]$drawn_edges, nrow(dags[[i]]))
  }
  centres <- lapply(drawn, function(d) stats::setNames(asplit(cbind(as.matrix(d$nodes[c("x", "y")]),
    d$label_centers), 1), d$nodes$node))
  routes <- lapply(drawn, function(d) split(d$routes[c("x", "y")], paste(d$routes$from, d$routes$to)))
  for (pair in list(c(1, 2), c(1, 3), c(2, 3))) {
    a <- pair[1]; b <- pair[2]
    nodes <- intersect(names(centres[[a]]), names(centres[[b]]))
    arrows <- intersect(names(routes[[a]]), names(routes[[b]]))
    expect_gte(length(nodes), 4L)
    expect_gte(length(arrows), 5L)
    for (node in nodes) expect_identical(unname(c(centres[[a]][[node]])), unname(c(centres[[b]][[node]])))
    for (arrow in arrows) expect_identical(as.matrix(routes[[a]][[arrow]]), as.matrix(routes[[b]][[arrow]]),
      ignore_attr = TRUE)
  }
})

test_that("exported panels have the same places, sizes and one legend", {
  skip_if_not_installed("svglite")
  cmp <- compare_metro_dags(.test_several_dags(), ncol = 3, exposure = "X", outcome = "Y", unobserved = "U")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  suppressWarnings(save_metro_dag(file, cmp, width = 240))
  svg <- readLines(file)
  circles <- function(colour) {
    lines <- grep(paste0("fill: ", colour), grep("<circle", svg, value = TRUE, fixed = TRUE), value = TRUE)
    vapply(c("cx", "cy", "r"), function(key) as.numeric(sub(paste0(".* ", key, "='([^']+)'.*"), "\\1", lines)),
      numeric(length(lines)))
  }
  # Three panels and the key of the legend, which is smaller.
  exposure <- circles("#0072B2"); outcome <- circles("#D55E00")
  expect_identical(c(nrow(exposure), nrow(outcome)), c(4L, 4L))
  for (i in 2:3) {
    expect_equal(outcome[i, "r"], outcome[1, "r"])
    expect_equal(exposure[i, "r"], exposure[1, "r"])
    expect_equal(outcome[i, c("cx", "cy")] - exposure[i, c("cx", "cy")],
      outcome[1, c("cx", "cy")] - exposure[1, c("cx", "cy")], tolerance = 1e-3)
  }
  expect_identical(.svg_arrowheads(file), sum(vapply(.test_several_dags(), nrow, integer(1))))
  # The dashed station of U in two panels and in the legend.
  expect_identical(.svg_dashed_outlines(file), 3L)
  expect_identical(sum(grepl(">Unobserved</text>", svg, fixed = TRUE)), 1L)
})

test_that("the same DAG given twice is drawn as a comparison of its views", {
  skip_if_not_installed("svglite")
  g <- .test_several_dags()$Treatment
  views <- list(Crude = list(exposure = "X", outcome = "Y", unadjusted = TRUE),
    Adjusted = list(exposure = "X", outcome = "Y", adjusted = "C", edge_labels = c("X->M" = "0.4")))
  one <- compare_metro_dags(g, views, codes = TRUE)
  several <- compare_metro_dags(list(Crude = g, Adjusted = g), views, codes = TRUE)
  files <- tempfile(c("one", "several"), fileext = ".svg")
  on.exit(unlink(files), add = TRUE)
  suppressWarnings(save_metro_dag(files[1], one, width = 240))
  suppressWarnings(save_metro_dag(files[2], several, width = 240))
  expect_identical(readLines(files[2]), readLines(files[1]))
  expect_equal(several$layout$nodes, one$layout$nodes)
  expect_equal(several$layout$edges, one$layout$edges)
  for (i in 1:2) {
    expect_equal(attr(several$plots[[i]], "metrodag_analysis"), attr(one$plots[[i]], "metrodag_analysis"))
    expect_identical(ggplot2::get_alt_text(several$plots[[i]]), ggplot2::get_alt_text(one$plots[[i]]))
    expect_equal(.test_panel_layout(several$plots[[i]])$edges, .test_panel_layout(one$plots[[i]])$edges)
    expect_equal(attr(several$plots[[i]], "metrodag_codes"), attr(one$plots[[i]], "metrodag_codes"))
  }
})

test_that("a panel holds an ordinary layout of its own DAG", {
  dags <- .test_small_dags()
  cmp <- compare_metro_dags(dags, exposure = "X", outcome = "Y", unobserved = "U", adjusted = "C",
    labels = c(U = "Frailty"))
  for (i in seq_along(dags)) {
    layout <- .test_panel_layout(cmp$plots[[i]])
    expect_identical(igraph::as_edgelist(layout$graph), unname(as.matrix(dags[[i]])))
    # The number of an arrow is that of its graph, and its steps are in order.
    first <- layout$edges[!duplicated(layout$edges$edge_id), ]
    expect_identical(first$edge_id, seq_len(nrow(dags[[i]])))
    expect_identical(first[c("from", "to")], dags[[i]], ignore_attr = TRUE)
    expect_identical(layout$analysis$unobserved, if (i == 1L) character() else "U")
    # It can be drawn and measured like any other.
    p <- plot_metro_dag(layout)
    expect_identical(p$labels$subtitle, "Adjusted for: C")
    expect_s3_class(layout_metrics(layout), "data.frame")
  }
  expect_match(ggplot2::get_alt_text(cmp$plots$Base), "3 variables and 2 arrows", fixed = TRUE)
  expect_match(ggplot2::get_alt_text(cmp$plots$Confounder), "4 variables and 4 arrows", fixed = TRUE)
  expect_no_match(ggplot2::get_alt_text(cmp$plots$Base), "Frailty")
  # All of them together are the layout of the comparison, which `like` takes.
  expect_setequal(cmp$layout$nodes$node, c("C", "X", "Y", "U"))
  expect_identical(igraph::ecount(cmp$layout$graph), 4)
  expect_s3_class(metro_dag(dags$Risk, like = cmp), "metrodag_plot")
})

test_that("DAGs that disagree on a direction cannot share a layout", {
  a <- .test_arrows(c("C", "X"), c("X", "Y"))
  expect_error(compare_metro_dags(list(A = a, B = .test_arrows("Y", "X"))),
    paste("These DAGs cannot share a layout, in which every arrow points the same way:",
      "DAG \"A\" has X -> Y and DAG \"B\" has Y -> X."), fixed = TRUE)
  # A longer cycle names each DAG once, with its arrows.
  expect_error(compare_metro_dags(list(A = a, B = .test_arrows("Y", "Z"), .test_arrows("Z", "C"))),
    "DAG \"A\" has C -> X and X -> Y, DAG \"B\" has Y -> Z and DAG 3 has Z -> C, which form a cycle.", fixed = TRUE)
  # The plot before stays the last plot.
  before <- metro_dag(a)
  expect_error(compare_metro_dags(list(a, .test_arrows("Y", "X"))), "DAG 1 has X -> Y and DAG 2 has Y -> X")
  expect_identical(ggplot2::last_plot(), before)
})

test_that("analysis arguments apply to all DAGs, or to one in its view", {
  dags <- .test_small_dags()
  # A variable that a DAG lacks cannot be left out of its adjustment set.
  expect_error(compare_metro_dags(dags, exposure = "X", outcome = "Y", adjusted = c("C", "U")),
    "DAG \"Base\": `adjusted` names `U`, which this DAG does not have.", fixed = TRUE)
  cmp <- compare_metro_dags(dags, exposure = "X", outcome = "Y", adjusted = "C", unobserved = "U",
    views = list(Risk = list(adjusted = c("C", "U"), unobserved = character(), estimand = "Total effect"),
      Confounder = list(unadjusted = TRUE)))
  analysis <- lapply(cmp$plots, attr, "metrodag_analysis")
  expect_identical(lapply(analysis, `[[`, "adjusted"),
    list(Base = "C", Confounder = character(), Risk = c("C", "U")))
  expect_identical(lapply(analysis, `[[`, "unobserved"),
    list(Base = character(), Confounder = "U", Risk = character()))
  expect_identical(lapply(analysis, `[[`, "exposure"), list(Base = "X", Confounder = "X", Risk = "X"))
  expect_identical(lapply(cmp$plots, function(p) p$labels$title),
    list(Base = "Base", Confounder = "Confounder", Risk = "Total effect"))
  expect_identical(cmp$plots$Confounder$labels$subtitle, "Unadjusted: no covariates")
  # Mistakes in what all DAGs share are reported once, without naming a DAG.
  expect_error(compare_metro_dags(dags, exposure = "Q"),
    "^`exposure` names a node not in the graph: `Q`. Node names are: C, X, Y, U.$")
  expect_error(compare_metro_dags(dags, unobserved = "Q"), "^`unobserved` names a node not in the graph")
  expect_error(compare_metro_dags(dags, exposure = TRUE), "^`exposure` must be a character vector of node names.$")
  expect_error(compare_metro_dags(dags, exposure = "X", outcome = "X"), "^Node `X` cannot be both exposure and outcome")
  expect_error(compare_metro_dags(dags, style = "nope"), "^`style` must be one of")
  expect_error(compare_metro_dags(dags, estimand = "Total effect"), "`estimand` is the title of one panel")
  expect_error(compare_metro_dags(dags, exposur = "X"), "Unknown argument to compare_metro_dags(): `exposur`.",
    fixed = TRUE)
  # One DAG still has its analysis arguments in the views.
  expect_error(compare_metro_dags(dags$Base, list(A = list()), exposure = "X"),
    "Use `views` for analysis arguments", fixed = TRUE)
})

test_that("roles that come with a DAG apply to its own panel", {
  dags <- list(A = "dag { X [exposure] Y [outcome] L [latent] L -> X L -> Y X -> Y }",
    B = "dag { X [exposure] Y [outcome] C [adjusted] C -> X C -> Y X -> Y }",
    C = "dag { U -> X U -> Y X -> Y }")
  roles <- function(cmp) lapply(cmp$plots, function(p) {
    graph <- .test_panel_layout(p)$graph
    stats::setNames(igraph::V(graph)$role, igraph::V(graph)$name)[order(igraph::V(graph)$name, method = "radix")]
  })
  cmp <- compare_metro_dags(dags)
  expect_identical(roles(cmp), list(A = c(L = "unobserved", X = "exposure", Y = "outcome"),
    B = c(C = "adjusted", X = "exposure", Y = "outcome"), C = c(U = "observed", X = "observed", Y = "observed")))
  # `unobserved` for all says nothing about a DAG without the variable.
  marked <- roles(compare_metro_dags(dags, unobserved = "U"))
  expect_identical(c(marked$A[["L"]], marked$C[["U"]]), c("unobserved", "unobserved"))
  expect_identical(roles(compare_metro_dags(dags["A"], unobserved = character()))$A[["L"]], "observed")
  # The shared legend has the roles of every panel.
  legend <- attr(cmp$legend_plot, "metrodag_legend_labels")
  expect_setequal(names(legend), c("exposure", "outcome", "adjusted", "observed", "unobserved"))
})

test_that("views are matched to DAGs by name or in order", {
  dags <- .test_small_dags()
  first <- function(cmp) lapply(cmp$plots, function(p) attr(p, "metrodag_analysis")$exposure)
  view <- function(node) list(exposure = node)
  expect_identical(first(compare_metro_dags(dags, list(Risk = view("Y"), Base = view("C")))),
    list(Base = "C", Confounder = character(), Risk = "Y"))
  expect_identical(first(compare_metro_dags(dags, list(view("C"), view("X"), view("Y")))),
    list(Base = "C", Confounder = "X", Risk = "Y"))
  # Unnamed DAGs take the names of the views as titles, if they have any.
  expect_identical(first(compare_metro_dags(unname(dags), list(a = view("C"), b = view("X"), c = view("Y")))),
    list(a = "C", b = "X", c = "Y"))
  unnamed <- compare_metro_dags(unname(dags))
  expect_null(names(unnamed$plots))
  expect_null(unnamed$plots[[1L]]$labels$title)
  expect_error(compare_metro_dags(dags, list(Risks = view("Y"))),
    "`views` names \"Risks\", but the DAGs in `graph` are named \"Base\", \"Confounder\" and \"Risk\".",
    fixed = TRUE)
  expect_error(compare_metro_dags(dags, list(view("Y"))), "`views` has 1 element for 3 DAGs.", fixed = TRUE)
  expect_error(compare_metro_dags(dags, list(exposure = "X", outcome = "Y")),
    "Give the arguments that all the DAGs share to compare_metro_dags() itself", fixed = TRUE)
  expect_error(compare_metro_dags(dags, "X"), "`views` must be a list with a list of analysis arguments")
  expect_error(compare_metro_dags(dags, list(Risk = list(legend = FALSE))), "View \"Risk\": views cannot set")
  expect_error(compare_metro_dags(list(A = dags[[1L]], A = dags[[2L]]), list(A = view("X"))),
    "The name \"A\" stands for more than one DAG or view.", fixed = TRUE)
})

test_that("each DAG is checked and named in messages", {
  a <- .test_arrows("X", "Y")
  expect_error(compare_metro_dags(list()), "`graph` is an empty list.", fixed = TRUE)
  expect_error(compare_metro_dags(list(A = a, B = 5)), "`graph[[\"B\"]]` is a numeric vector.", fixed = TRUE)
  expect_error(compare_metro_dags(list(A = a, layout_metro_dag(a))),
    "`graph[[2]]` is a metrodag_layout.", fixed = TRUE)
  expect_error(compare_metro_dags(list(a, rbind(a, .test_arrows("Y", "X")))),
    "`graph[[2]]` contains the directed cycle", fixed = TRUE)
  expect_error(compare_metro_dags(list(A = "dag { }", B = a)),
    "`graph[[\"A\"]]` must contain at least one node.", fixed = TRUE)
  # A message that does not name its input is prefixed.
  expect_error(compare_metro_dags(list(A = a, B = matrix("a", 2, 3))),
    "`graph[[\"B\"]]`: An edge matrix must have two columns.", fixed = TRUE)
  # Two DAGs that are not in a list, and an edge table in the making.
  expect_error(compare_metro_dags(a, a), "To compare several DAGs, give them in one list", fixed = TRUE)
  expect_error(compare_metro_dags(a), "`views` must be a non-empty list", fixed = TRUE)
  expect_error(compare_metro_dags(list(from = "A", to = "B"), list(A = list())), "`graph` is a list.", fixed = TRUE)
  expect_named(compare_metro_dags(list(from = a, to = a))$plots, c("from", "to"))
  # The functions that draw one DAG say where several belong.
  expect_error(metro_dag(list(A = a, B = a)),
    "To draw several DAGs on one layout, pass them to compare_metro_dags().", fixed = TRUE)
  expect_error(compare_metro_dags(list(a, a), rank = c(1, 2)), "Name the values of `rank` by variable", fixed = TRUE)
  ranked <- compare_metro_dags(list(a, .test_arrows("X", "Z")), rank = c(X = 1, Z = 2, Y = 3))
  expect_identical(.test_panel_layout(ranked$plots[[2L]])$nodes$layer, 0:1)
  expect_identical(.test_panel_layout(ranked$plots[[1L]])$nodes$layer, c(0L, 2L))
})

test_that("a variable has one label in all panels", {
  graph <- function(from, to, ...) metro_graph(.test_arrows(from, to), nodes = data.frame(name = c(...),
    label = names(c(...))))
  a <- graph("X", "Y", Statin = "X", Stroke = "Y")
  b <- graph(c("X", "C"), c("Y", "X"), Statins = "X", Stroke = "Y", Age = "C")
  expect_error(compare_metro_dags(list(a, b)), paste("The DAGs have different labels for `X`:",
    "\"Statin\" and \"Statins\". Choose one with `labels`, for example labels = c(X = \"Statin\")."), fixed = TRUE)
  shown <- function(cmp) lapply(cmp$plots, function(p) {
    nodes <- .metro_layer_params(p)$nodes
    stats::setNames(nodes$label, nodes$node)[nodes$shown]
  })
  expect_identical(shown(compare_metro_dags(list(a, b), labels = c(X = "Statin use"))),
    list(c(X = "Statin use", Y = "Stroke"), c(X = "Statin use", Y = "Stroke", C = "Age")))
  expect_no_error(compare_metro_dags(list(a, b), labels = FALSE))
  # A DAG without a label takes that of another one.
  plain <- .test_arrows("X", "Y")
  expect_identical(shown(compare_metro_dags(list(plain, a)))[[1L]], c(X = "Statin", Y = "Stroke"))
  expect_identical(igraph::V(.test_panel_layout(compare_metro_dags(list(plain, a))$plots[[1L]])$graph)$label,
    c("Statin", "Stroke"))
})

test_that("bidirected arcs between the same variables share their common cause", {
  code <- c("dag { A <-> B A -> C B -> C }", "dag { B -> C B <-> A A -> C C <-> A }")
  cmp <- compare_metro_dags(list(code[1], code[2]), bidirected = "latent")
  hidden <- lapply(cmp$plots, function(p) .metro_hidden_nodes(.test_panel_layout(p)$graph))
  expect_length(hidden[[1L]], 1L)
  expect_length(hidden[[2L]], 2L)
  expect_true(hidden[[1L]] %in% hidden[[2L]])
  expect_length(.metro_hidden_nodes(cmp$layout$graph), 2L)
  expect_identical(attr(cmp$plots[[2L]], "metrodag_analysis")$unobserved, hidden[[2L]])
  # A variable may have the name of a hidden node of another DAG.
  taken <- igraph::graph_from_data_frame(.test_arrows(hidden[[1L]], "A"))
  both <- compare_metro_dags(list(code[1], taken), bidirected = "latent")
  expect_length(.metro_hidden_nodes(both$layout$graph), 1L)
  expect_false(.metro_hidden_nodes(both$layout$graph) == hidden[[1L]])
  expect_true(hidden[[1L]] %in% .metro_visible_nodes(both$layout$graph))
  # Two arcs between the same variables stay two.
  parallel <- .metro_match_arcs(rep(list(.as_metro_input(code[2], "latent")), 2L))
  expect_identical(igraph::V(parallel[[1L]])$name, igraph::V(parallel[[2L]])$name)
  expect_error(compare_metro_dags(list(A = code[1], B = "dag { A -> C }")),
    "`graph[[\"A\"]]`: This DAGitty graph contains bidirected arcs.", fixed = TRUE)
})

test_that("codes, groups, styles and text name what any of the DAGs has", {
  dags <- .test_small_dags()
  labels <- c(X = "Statin use", Y = "Stroke", C = "Age and sex", U = "Frailty")
  cmp <- compare_metro_dags(dags, labels = labels, codes = "numbers")
  coded <- lapply(cmp$plots, function(p) {
    table <- attr(p, "metrodag_codes")
    stats::setNames(table$code, table$node)
  })
  # A variable has the same number everywhere, and only the panels with the
  # variable list it. The key of the figure has them all.
  expect_false("U" %in% names(coded$Base))
  for (node in names(coded$Base)) expect_identical(coded$Risk[[node]], coded$Base[[node]])
  key <- .metro_comparison_codes(cmp$plots)
  expect_identical(key$code, as.character(1:4))
  expect_setequal(key$node, names(labels))
  expect_identical(.metro_comparison_codes(cmp$plots["Base"]), attr(cmp$plots$Base, "metrodag_codes"))

  grouped <- compare_metro_dags(dags, node_groups = list(Baseline = "U", Clinical = c("X", "Y")),
    edge_style = data.frame(from = "U", to = "X", colour = "red"), edge_labels = c("U->X" = "0.3", "X->Y" = "0.2"))
  marks <- lapply(grouped$plots, function(p) {
    nodes <- .metro_layer_params(p)$nodes
    stats::setNames(nodes$group_mark, nodes$node)[nodes$shown]
  })
  # The number of a group does not depend on which groups a panel has.
  expect_identical(marks$Base[["Y"]], "2")
  expect_identical(marks$Risk[["U"]], "1")
  expect_named(attr(grouped$plots$Base, "metrodag_node_groups"), "Clinical")
  expect_true(all(c("Baseline", "Clinical") %in% attr(grouped$legend_plot, "metrodag_legend_labels")))
  expect_null(attr(grouped$plots$Base, "metrodag_edge_style"))
  expect_identical(nrow(attr(grouped$plots$Confounder, "metrodag_edge_style")), 1L)
  texts <- lapply(.test_drawn_panels(grouped), function(d) sort(d$edge_labels$label))
  expect_identical(texts, list(Base = "0.2", Confounder = c("0.2", "0.3"), Risk = "0.2"))
  # A view names only the arrows of its DAG.
  expect_error(compare_metro_dags(dags, list(Risk = list(edge_labels = c("U->X" = "0.3")))),
    "DAG \"Risk\": `edge_labels` names an arrow not in the graph: `U -> X`.", fixed = TRUE)
  own <- compare_metro_dags(dags, list(Confounder = list(edge_labels = c("U->X" = "0.3"))),
    edge_labels = c("X->Y" = "0.2"))
  texts <- lapply(.test_drawn_panels(own), function(d) d$edge_labels$label)
  expect_identical(texts, list(Base = "0.2", Confounder = "0.3", Risk = "0.2"))
})

test_that("a panel reports only what it shows", {
  skip_if_not_installed("svglite")
  dags <- .test_several_dags()
  cmp <- compare_metro_dags(dags, ncol = 3)
  # Too small for the arrows, whatever the device.
  report <- suppressWarnings(diagnose_metro_dag(cmp, width = 75, height = 40, device = "svg"))
  expect_false(report$ok)
  for (i in seq_along(dags)) {
    issues <- report$issues[report$issues$panel == as.character(i), ]
    expect_true(all(stats::na.omit(c(issues$node, issues$other_node)) %in% unlist(dags[[i]])))
    arrow <- !is.na(issues$from) & !is.na(issues$to)
    expect_gte(sum(arrow), 1L)
    expect_true(all(paste(issues$from, "->", issues$to)[arrow] %in% .test_arrow_names(dags[[i]])))
  }
  # The stamp of an incomplete drawing counts the arrows of its own DAG.
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  suppressWarnings(save_metro_dag(file, cmp, width = 75, height = 40, on_error = "warn"))
  stamps <- regmatches(readLines(file), regexpr("(?<=Incomplete: )[0-9]+", readLines(file), perl = TRUE))
  drawn <- vapply(as.character(1:3), function(i) length(unique(with(report$routes[report$routes$panel == i, ],
    paste(from, to)))), integer(1))
  expect_identical(as.integer(stamps), unname(vapply(dags, nrow, integer(1)) - drawn))
})

test_that("figures of several DAGs can be fitted, checked and highlighted", {
  dags <- .test_small_dags()[c("Base", "Confounder")]
  draw <- function(...) compare_metro_dags(dags, exposure = "X", outcome = "Y", adjusted = "C", unobserved = "U",
    labels = c(X = "Statin use at baseline", Y = "Stroke within ten years", C = "Age, sex and education",
      U = "Frailty at baseline"), ...)
  cmp <- draw()
  fitted <- suppressMessages(suppressWarnings(fit_metro_dag(cmp, width = 100, device = "svg")))
  expect_s3_class(fitted, "metrodag_comparison")
  expect_named(fitted$plots, names(dags))
  # The settings that a fit tries give what the arguments give.
  settings <- .metro_change_settings(cmp, list(codes = "numbers", row_spacing = 1.5, label_size = 2.5))
  direct <- draw(codes = "numbers", row_spacing = 1.5, label_size = 2.5)
  for (i in seq_along(dags)) {
    expect_identical(attr(settings$plots[[i]], "metrodag_codes"), attr(direct$plots[[i]], "metrodag_codes"))
    expect_identical(settings$plots[[i]]$labels$subtitle, direct$plots[[i]]$labels$subtitle)
  }
  expect_equal(.test_drawn_panels(settings), .test_drawn_panels(direct))
  skip_if_not_installed("dagitty")
  expect_true(check_metro_adjustment(cmp$plots$Base)$valid)
  expect_false(check_metro_adjustment(cmp$plots$Confounder)$valid)
  marked <- highlight_paths(cmp$plots$Confounder, paths = "biasing")
  paths <- attr(marked, "metrodag_paths")
  expect_identical(paths$path[paths$highlighted], "X <- U -> Y")
  cmp$plots$Confounder <- marked
  drawn <- .test_drawn_panels(cmp)
  expect_identical(.test_arrow_names(drawn$Confounder$routes), .test_arrow_names(dags$Confounder))
  both <- c("C", "X", "Y")
  places <- lapply(drawn, function(d) d$label_centers[match(both, d$nodes$node), ])
  expect_identical(places$Confounder, places$Base)
})

test_that("a station that a panel leaves out keeps the shape it has elsewhere", {
  cmp <- compare_metro_dags(.test_small_dags(), list(Risk = list(adjusted = c("C", "U")), Base = list(adjusted = "C")))
  shape <- function(name, node) {
    nodes <- .metro_layer_params(cmp$plots[[name]])$nodes
    nodes$shape[nodes$node == node]
  }
  # U is round where it is first shown, in the second panel, and square in the
  # third. The first panel leaves it out.
  expect_identical(shape("Confounder", "U"), 21L)
  expect_identical(shape("Base", "U"), 21L)
  expect_identical(shape("Risk", "U"), 22L)
})
