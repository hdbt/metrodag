test_that("DAGitty imports retain directed edges, isolated nodes and roles", {
  skip_if_not_installed("dagitty")
  g <- dagitty::dagitty("dag { U [latent]; X [exposure]; Y [outcome]; C [adjusted]; I; U -> C; C -> X; C -> Y; X -> Y }")
  l <- attr(metro_dag(g), "metrodag_layout")
  expect_setequal(l$nodes$node, names(g))
  expect_equal(igraph::ecount(l$graph), nrow(dagitty::edges(g)))
  expect_equal(igraph::vertex_attr(l$graph, "role", "U"), "unobserved")
  expect_equal(igraph::vertex_attr(l$graph, "role", "X"), "exposure")
  expect_equal(igraph::vertex_attr(l$graph, "role", "Y"), "outcome")
  expect_equal(igraph::vertex_attr(l$graph, "role", "C"), "adjusted")
  expect_equal(igraph::degree(l$graph, "I"), c(I = 0))
  expect_error(metro_dag(dagitty::dagitty("dag { X <-> Y }")), "bidirected arcs")
  expect_error(metro_dag(dagitty::dagitty("pdag { X -- Y }")), "directed edges only")
})

test_that("total-effect checks distinguish confounding, mediation and collider adjustment", {
  skip_if_not_installed("dagitty")
  check <- function(syntax, adjusted) check_metro_adjustment(dagitty::dagitty(syntax),
    exposure = "X", outcome = "Y", adjusted = adjusted)$valid
  expect_true(check("dag { C -> X; C -> Y; X -> Y }", "C"))
  expect_false(check("dag { C -> X; C -> Y; X -> Y }", character()))
  expect_true(check("dag { X -> M -> Y }", character()))
  expect_false(check("dag { X -> M -> Y }", "M"))
  expect_false(check("dag { X -> M <- Y; X -> Y }", "M"))
  expect_false(check("dag { U [latent]; U -> X; U -> Y; X -> Y }", character()))
  expect_error(check_metro_adjustment(dagitty::dagitty("dag { X -> Y }"),
    exposure = "X", outcome = "Y"), "empty set")
  p <- metro_dag(dagitty::dagitty("dag { X [exposure]; Y [outcome]; X -> Y }"), unadjusted = TRUE)
  expect_true(check_metro_adjustment(p)$valid)
  expect_equal(check_metro_adjustment(p)$effect, "total")
})

test_that("adjustment checks support arbitrary igraph identifiers", {
  skip_if_not_installed("dagitty")
  g <- igraph::graph_from_edgelist(rbind(c('quoted "C"', "years of smoking"),
    c('quoted "C"', "lung-cancer"), c("years of smoking", "lung-cancer")), directed = TRUE)
  x <- check_metro_adjustment(g, exposure = "years of smoking", outcome = "lung-cancer", adjusted = 'quoted "C"')
  expect_true(x$valid)
  expect_equal(x$adjusted, 'quoted "C"')
  expect_error(check_metro_adjustment(g, exposure = "years of smoking", outcome = "lung-cancer", adjusted = "missing"), "`adjusted` names a node not in the graph: `missing`")
})

test_that("checks of several exposures or outcomes print as joint total effects", {
  skip_if_not_installed("dagitty")
  # X2 mediates part of the effect of X1 on Y, and C confounds X1 and Y.
  g <- dagitty::dagitty("dag { C -> X1; C -> Y; X1 -> X2; X1 -> Y; X2 -> Y }")
  joint <- check_metro_adjustment(g, exposure = c("X1", "X2"), outcome = "Y", adjusted = "C")
  expect_true(joint$valid)
  expect_identical(utils::capture.output(print(joint)), c(
    "<metrodag_adjustment_check> joint total effect of {X1, X2} on {Y}",
    "Adjustment set: {C}", "Meets DAGitty's adjustment criterion: TRUE"))
  outcomes <- check_metro_adjustment(g, exposure = "X1", outcome = c("X2", "Y"), adjusted = "C")
  expect_identical(utils::capture.output(print(outcomes))[[1L]],
    "<metrodag_adjustment_check> joint total effect of {X1} on {X2, Y}")
  single <- utils::capture.output(print(check_metro_adjustment(g, exposure = "X1", outcome = "Y", adjusted = "C")))
  expect_identical(single[[1L]], "<metrodag_adjustment_check> total effect: X1 -> Y")
  expect_false(any(grepl("joint", single, fixed = TRUE)))
  # The joint check passes, yet in a model that also adjusts X1 for X2 the
  # coefficient of X1 is not its total effect.
  expect_false(check_metro_adjustment(g, exposure = "X1", outcome = "Y", adjusted = c("C", "X2"))$valid)
})

test_that("a failed check names the wrong covariates and the open biasing paths", {
  skip_if_not_installed("dagitty")
  check <- function(code, adjusted = character(), ...) check_metro_adjustment(code,
    exposure = "X", outcome = "Y", adjusted = adjusted, ...)
  # The printed lines after the exposure and outcome, the set and the verdict.
  reasons <- function(x) utils::capture.output(print(x))[-(1:3)]
  # The set holds the mediator M and leaves out the confounder C.
  both <- check("C -> {X Y}; X -> M -> Y", "M")
  expect_false(both$valid)
  expect_identical(both$forbidden, data.frame(node = "M", reason = "lies on the causal path X -> M -> Y"))
  expect_identical(as.list(both$open_paths)[c("from", "to", "path", "opened_by", "closable")],
    list(from = "X", to = "Y", path = "X <- C -> Y", opened_by = "", closable = TRUE))
  expect_false(attr(both$open_paths, "truncated"))
  expect_identical(utils::capture.output(print(both)), c(
    "<metrodag_adjustment_check> total effect: X -> Y", "Adjustment set: {M}",
    "Meets DAGitty's adjustment criterion: FALSE",
    "Should not be adjusted for:", "  M lies on the causal path X -> M -> Y",
    "Open biasing paths:", "  X <- C -> Y"))
  # Descendants of the outcome and of a mediator are named with the node that
  # they descend from.
  expect_identical(reasons(check("X -> M -> Y -> D; M -> E", c("D", "E"))), c("Should not be adjusted for:",
    "  D descends from Y, which lies on the causal path X -> M -> Y",
    "  E descends from M, which lies on the causal path X -> M -> Y"))
  # Adjusting for a collider, or for a descendant of one, opens a path.
  bias <- "U1 [latent]; U2 [latent]; U1 -> {X B}; U2 -> {B Y}; B -> D; X -> Y"
  expect_true(check(bias)$valid)
  expect_identical(reasons(check(bias, "B")), c("Open biasing paths:",
    "  X <- U1 -> B <- U2 -> Y (opened by adjusting for B)"))
  expect_identical(reasons(check(bias, c("B", "D"))), c("Open biasing paths:",
    "  X <- U1 -> B <- U2 -> Y (opened by adjusting for B, D)"))
  # Some paths stay open whatever is adjusted for: the only variable between
  # the ends is unobserved or mediates the effect, or there is none.
  never <- " (no valid adjustment can close it)"
  expect_identical(reasons(check("U [latent]; U -> {X Y}; X -> Y")),
    c("Open biasing paths:", paste0("  X <- U -> Y", never)))
  expect_identical(reasons(check("U [latent]; U -> {X M}; X -> M -> Y")),
    c("Open biasing paths:", paste0("  X <- U -> M -> Y", never)))
  expect_identical(reasons(check("Y -> X")), c("Open biasing paths:", paste0("  X <- Y", never)))
  # A bidirected arc is one step of a path, not a variable of its own.
  expect_identical(reasons(check("X -> Y; X <-> Y; X <-> B; B <-> Y", "B", bidirected = "latent")),
    c("Open biasing paths:", paste0("  X <-> Y", never), "  X <-> B <-> Y (opened by adjusting for B)"))
  # Without a causal path nothing is forbidden, and the null effect can still
  # be confounded.
  expect_identical(reasons(check("C -> {X Y}; X -> M", "M")), c("Open biasing paths:", "  X <- C -> Y"))
})

test_that("a failed check of a joint effect names the paths of each exposure", {
  skip_if_not_installed("dagitty")
  # L1 confounds A1 and Y and mediates the effect of A0, so no set works.
  g <- "L0 -> {A0 L1 Y}; A0 -> {L1 A1 Y}; L1 -> {A1 Y}; A1 -> Y"
  check <- function(adjusted) check_metro_adjustment(g, exposure = c("A0", "A1"), outcome = "Y", adjusted = adjusted)
  first <- check("L0")
  expect_identical(nrow(first$forbidden), 0L)
  expect_identical(first$open_paths$path, "A1 <- L1 -> Y")
  expect_false(first$open_paths$closable)
  both <- check(c("L0", "L1"))
  expect_identical(both$forbidden, data.frame(node = "L1", reason = "lies on the causal path A0 -> L1 -> Y"))
  expect_identical(nrow(both$open_paths), 0L)
  # A path through another exposure is not biasing: setting that one closes it.
  none <- check(character())
  expect_setequal(none$open_paths$path, c("A0 <- L0 -> Y", "A0 <- L0 -> L1 -> Y", "A1 <- L1 -> Y", "A1 <- L1 <- L0 -> Y"))
})

test_that("the reasons are empty for a valid set, and an older result still prints", {
  skip_if_not_installed("dagitty")
  valid <- check_metro_adjustment("C -> {X Y}; X -> Y", exposure = "X", outcome = "Y", adjusted = "C")
  failed <- check_metro_adjustment("C -> {X Y}; X -> Y", exposure = "X", outcome = "Y", unadjusted = TRUE)
  expect_true(valid$valid)
  expect_identical(c(nrow(valid$forbidden), nrow(valid$open_paths)), c(0L, 0L))
  expect_identical(names(valid), names(failed))
  expect_identical(lapply(valid$open_paths, class), lapply(failed$open_paths, class))
  expect_identical(lapply(valid$forbidden, class), lapply(failed$forbidden, class))
  # A result saved by version 0.3.0 has no reasons.
  old <- structure(unclass(failed)[c("valid", "effect", "exposure", "outcome", "adjusted")],
    class = "metrodag_adjustment_check")
  expect_identical(utils::capture.output(print(old)), c("<metrodag_adjustment_check> total effect: X -> Y",
    "Adjustment set: {}", "Meets DAGitty's adjustment criterion: FALSE"))
})

test_that("a failed check prints the five shortest open paths and counts the others", {
  skip_if_not_installed("dagitty")
  check <- function(n) {
    confounders <- paste0("C", seq_len(n))
    check_metro_adjustment(data.frame(from = c("A", "B", rep(confounders, 2)), to = c("X", "Y", rep(c("X", "Y"), each = n))),
      exposure = "X", outcome = "Y", unadjusted = TRUE)
  }
  shown <- function(x) utils::capture.output(print(x))[-(1:3)]
  expect_length(shown(check(5)), 6L)
  expect_identical(shown(check(6)), c("Open biasing paths:", sprintf("  X <- C%d -> Y", 1:5), "  and 1 more"))
  # The list stops at 100 paths and says so.
  many <- check(120)
  expect_identical(nrow(many$open_paths), 100L)
  expect_true(attr(many$open_paths, "truncated"))
  expect_identical(utils::tail(shown(many), 1L), "  and at least 95 more")
  # A search that runs out of steps may have missed some.
  graph <- igraph::graph_from_data_frame(data.frame(from = c("C", "C", "D", "D"), to = c("X", "Y", "X", "Y")))
  search <- function(...) .metro_open_biasing_paths(.metro_causal_paths(graph, "X", "Y"),
    collider = logical(4L), free = !logical(4L), ...)
  expect_length(search()$paths, 2L)
  expect_false(search()$truncated)
  expect_true(search(work = 1L)$truncated)
  few <- check(2)
  attr(few$open_paths, "truncated") <- TRUE
  expect_identical(utils::tail(shown(few), 1L), "  and perhaps more")
  # The shortest path comes first, wherever it stands in the graph.
  lengths <- check_metro_adjustment("X <- A -> B -> C -> Y; X <- D -> E -> Y; X <- G -> Y", exposure = "X",
    outcome = "Y", unadjusted = TRUE)
  expect_identical(lengths$open_paths$path, c("X <- G -> Y", "X <- D -> E -> Y", "X <- A -> B -> C -> Y"))
  # dagitty::paths() lists closed paths as well: of its first 10,000 in this
  # graph of 24 variables and 101 arrows none is an open biasing path.
  gaps <- c(1L, 2L, 3L, 5L, 8L)
  from <- unlist(lapply(gaps, function(gap) seq_len(24L - gap)))
  dense <- check_metro_adjustment(data.frame(from = paste0("V", from),
    to = paste0("V", from + rep(gaps, 24L - gaps))), exposure = "V10", outcome = "V20", adjusted = c("V3", "V5"))
  expect_false(dense$valid)
  expect_identical(dense$open_paths$path[[1L]], "V10 <- V9 -> V12 -> V20")
})

test_that("the reasons for a failed check agree with dagitty on random graphs", {
  skip_if_not_installed("dagitty")
  skip_on_cran()
  set.seed(14)
  seen <- c(valid = 0, forbidden = 0, opened = 0, never = 0)
  for (i in seq_len(40)) {
    nodes <- sample(LETTERS[seq_len(5L + i %% 3L)])
    arrows <- t(utils::combn(length(nodes), 2L))
    arrows <- arrows[stats::runif(nrow(arrows)) < 0.55, , drop = FALSE]
    from <- nodes[arrows[, 1L]]; to <- nodes[arrows[, 2L]]
    roles <- sample(nodes)
    exposure <- roles[seq_len(1L + i %% 2L)]; outcome <- roles[3L]
    others <- setdiff(nodes, c(exposure, outcome))
    unobserved <- others[stats::runif(length(others)) < 0.2]
    adjusted <- setdiff(others, unobserved)
    adjusted <- adjusted[stats::runif(length(adjusted)) < 0.4]
    graph <- igraph::graph_from_data_frame(data.frame(from, to), vertices = data.frame(name = nodes))
    dag <- dagitty::dagitty(paste("dag {", paste(c(nodes, paste(unobserved, "[latent]", recycle0 = TRUE),
      paste(from, "->", to)), collapse = "; "), "}"))
    info <- sprintf("%s, {%s} on %s, adjusted for {%s}", paste(from, "->", to, collapse = "; "),
      paste(exposure, collapse = ", "), outcome, paste(adjusted, collapse = ", "))
    reasons <- .metro_adjustment_reasons(graph, exposure, outcome, adjusted, unobserved)
    paths <- reasons$open_paths
    # The set is valid exactly when there is no reason against it.
    valid <- dagitty::isAdjustmentSet(dag, Z = adjusted, exposure = exposure, outcome = outcome)
    expect_identical(valid, !nrow(reasons$forbidden) && !nrow(paths), info = info)
    # Biasing paths are open, not causal, and pass no other exposure.
    listed <- on_causal <- character()
    for (x in exposure) {
      all <- dagitty::paths(dag, x, outcome, Z = adjusted)
      proper <- !Reduce(`|`, lapply(setdiff(exposure, x), grepl, all$paths, fixed = TRUE), logical(length(all$paths)))
      causal <- !grepl("<-", all$paths, fixed = TRUE)
      listed <- c(listed, all$paths[proper & !causal & unlist(all$open)])
      on_causal <- c(on_causal, unlist(strsplit(all$paths[proper & causal], " -> ", fixed = TRUE)))
    }
    expect_identical(sort(paths$path), sort(as.character(listed)), info = info)
    expect_false(is.unsorted(nchar(gsub("[^<>]", "", paths$path))), info = info)
    # Forbidden are the nodes on those causal paths and their descendants.
    on_causal <- setdiff(on_causal, exposure)
    below <- if (length(on_causal)) dagitty::descendants(dag, on_causal) else character()
    expect_setequal(reasons$forbidden$node, intersect(adjusted, below))
    # Without adjustment, just the paths that adjusting opened are closed.
    without <- .metro_adjustment_reasons(graph, exposure, outcome, character(), unobserved)$open_paths$path
    expect_identical(nzchar(paths$opened_by), !paths$path %in% without, info = info)
    # If a path cannot be closed, no set of observed variables is valid.
    if (!all(paths$closable)) expect_length(dagitty::adjustmentSets(dag, exposure, outcome, type = "canonical"), 0L)
    seen <- seen + c(valid, nrow(reasons$forbidden) > 0L, any(nzchar(paths$opened_by)), !all(paths$closable))
  }
  expect_true(all(seen >= 4L))
})

.dagitty_warnings <- function(expr) {
  messages <- character()
  value <- withCallingHandlers(expr, warning = function(w) {
    messages <<- c(messages, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, messages = messages)
}

# Paths depend on the graph, not on the drawing: skip refinement for speed.
.dagitty_layout <- function(graph) {
  old <- options(metrodag.control = list(stages = stats::setNames(
    rep(FALSE, length(.metro_layout_stages)), .metro_layout_stages)))
  on.exit(options(old))
  layout_metro_dag(graph)
}

test_that("highlight_paths() names over-adjustment that the biasing view cannot show", {
  skip_if_not_installed("dagitty")
  # C confounds X and Y, M mediates the effect of X on Y, and D and E descend
  # from the outcome and from the mediator.
  l <- .dagitty_layout(data.frame(from = c("C", "C", "X", "M", "Y", "M"), to = c("X", "Y", "M", "Y", "D", "E")))
  view <- function(...) plot_metro_dag(l, ..., labels = FALSE, legend = FALSE)
  advice <- "Biasing paths do not show this; check the adjustment set with check_metro_adjustment()."
  # Adjusting for the mediator leaves no biasing path open, yet the set fails
  # the adjustment criterion: the warning names the mediator and its path.
  mediator <- view(exposure = "X", outcome = "Y", adjusted = c("C", "M"))
  expect_false(check_metro_adjustment(mediator)$valid)
  result <- .dagitty_warnings(highlight_paths(mediator, paths = "biasing"))
  expect_false(any(attr(result$value, "metrodag_paths")$highlighted))
  expect_identical(result$messages, c("No open biasing paths found between X and Y.",
    paste("Conditioning on M can bias the total effect of X on Y: M lies on the causal path X -> M -> Y.", advice)))
  # The warning is classed, so a figure that adjusts for the mediator on
  # purpose, for a direct effect, can silence it alone.
  classes <- character()
  withCallingHandlers(highlight_paths(mediator, paths = "biasing"), warning = function(w) {
    classes <<- c(classes, class(w)[1L])
    invokeRestart("muffleWarning")
  })
  expect_true("metrodag_overadjustment_warning" %in% classes)
  expect_identical(.dagitty_warnings(suppressWarnings(highlight_paths(mediator, paths = "biasing"),
    classes = "metrodag_overadjustment_warning"))$messages, "No open biasing paths found between X and Y.")
  # Descendants of the outcome and of the mediator are named with the node on
  # the causal path that they descend from.
  descendants <- view(exposure = "X", outcome = "Y", adjusted = c("C", "D", "E"))
  expect_identical(.dagitty_warnings(highlight_paths(descendants, paths = "biasing"))$messages,
    c("No open biasing paths found between X and Y.",
      paste("Conditioning on D and E can bias the total effect of X on Y: D descends from Y, which lies on",
        "the causal path X -> M -> Y; E descends from M, which lies on the causal path X -> M -> Y.", advice)))
  # A list of paths that stops at `limit` still names every such node, with
  # its causal path.
  cut <- .dagitty_warnings(highlight_paths(view(exposure = "X", outcome = "Y", adjusted = c("C", "M", "D")),
    paths = "biasing", limit = 1))
  expect_length(cut$messages, 2L)
  expect_identical(cut$messages[2L], paste("Conditioning on M and D can bias the total effect of X on Y: M lies",
    "on the causal path X -> M -> Y; D descends from Y, which lies on the causal path X -> M -> Y.", advice))
  # A valid set gives no such warning, and the other views never do.
  valid <- view(exposure = "X", outcome = "Y", adjusted = "C")
  expect_true(check_metro_adjustment(valid)$valid)
  expect_identical(.dagitty_warnings(highlight_paths(valid, paths = "biasing"))$messages,
    "No open biasing paths found between X and Y.")
  for (kind in c("open", "causal", "all"))
    expect_false(any(startsWith(.dagitty_warnings(highlight_paths(mediator, paths = kind))$messages,
      "Conditioning on")))
  # Selection on the mediator biases the effect too, but check_metro_adjustment()
  # refuses selected variables, so the warning points to DAGitty instead.
  selection <- view(exposure = "X", outcome = "Y", adjusted = "C", selected = "M")
  expect_error(check_metro_adjustment(selection), "does not model selection")
  expect_identical(.dagitty_warnings(highlight_paths(selection, paths = "biasing"))$messages,
    c("No open biasing paths found between X and Y.",
      paste("Conditioning on M can bias the total effect of X on Y: M lies on the causal path X -> M -> Y.",
        "Biasing paths do not show this; check_metro_adjustment() does not model selection, so check the",
        "conditioning set with DAGitty directly.")))
  # With several exposures the warning concerns their joint effect, and a
  # path through another exposure is not a causal path to name.
  joint <- view(exposure = c("C", "X"), outcome = "Y", adjusted = "M")
  expect_identical(.dagitty_warnings(highlight_paths(joint, paths = "biasing"))$messages,
    c("No open biasing paths found between C, X and Y.",
      paste("Conditioning on M can bias the joint total effect of {C, X} on {Y}: M lies on the causal",
        "path X -> M -> Y.", advice)))
})

test_that("an empty biasing view without over-adjustment is DAGitty's adjustment criterion", {
  skip_if_not_installed("dagitty")
  skip_on_cran()
  cases <- list(
    # Confounding, mediation and a descendant of the outcome.
    list(dag = "dag { C -> X; C -> Y; X -> M; M -> Y; Y -> D }", exposure = "X", outcome = "Y"),
    # M-bias: adjusting for the collider B opens a path through unobserved U2.
    list(dag = "dag { U2 [latent]; U1 -> X; U1 -> B; U2 -> B; U2 -> Y; X -> Y }", exposure = "X", outcome = "Y"),
    # Two exposures, X2 on a causal path from X1, and a mediator of X1.
    list(dag = "dag { C -> X1; C -> Y; X1 -> X2; X2 -> Y; X1 -> M; M -> Y }",
      exposure = c("X1", "X2"), outcome = "Y"))
  for (case in cases) {
    dag <- dagitty::dagitty(case$dag)
    l <- .dagitty_layout(dag)
    candidates <- setdiff(names(dag), c(case$exposure, case$outcome, dagitty::latents(dag)))
    for (k in 0:length(candidates)) for (set in utils::combn(candidates, k, simplify = FALSE)) {
      p <- plot_metro_dag(l, exposure = case$exposure, outcome = case$outcome, adjusted = set,
        labels = FALSE, legend = FALSE)
      result <- .dagitty_warnings(highlight_paths(p, paths = "biasing"))
      rule <- !any(attr(result$value, "metrodag_paths")$highlighted) &&
        !any(startsWith(result$messages, "Conditioning on"))
      expect_identical(rule, dagitty::isAdjustmentSet(dag, Z = set, exposure = case$exposure,
        outcome = case$outcome), info = sprintf("%s, adjusted for {%s}", case$dag, paste(set, collapse = ", ")))
    }
  }
})
