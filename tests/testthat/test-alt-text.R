# Every plot has a default alt text, which restates the numbers of variables
# and arrows and the roles that the caller gave, and nothing else.

.alt_layout <- function() layout_metro_dag(metrodag_examples("causal"))

.alt_labels <- c(C = "Socioeconomic background", X = "Cigarette consumption",
  M = "Tar deposit in lung", Y = "Lung cancer risk", U = "Unmeasured inheritance",
  S = "Occupational hazards")

test_that("the alt text states the variables, arrows and roles given, by label", {
  layout <- .alt_layout()
  p <- plot_metro_dag(layout, labels = .alt_labels, exposure = "X", outcome = "Y",
    adjusted = "C", unobserved = "U", selected = "S")
  expect_identical(ggplot2::get_alt_text(p), paste(
    "Directed acyclic graph with 6 variables and 8 arrows.",
    "Exposure: Cigarette consumption. Outcome: Lung cancer risk.",
    "Adjusted for: Socioeconomic background. Unobserved: Unmeasured inheritance.",
    "Selected (conditioned on): Occupational hazards."))
  # The same call gives the same text, and so does the same graph given with
  # its arrows in another order.
  again <- plot_metro_dag(layout, labels = .alt_labels, exposure = "X", outcome = "Y",
    adjusted = "C", unobserved = "U", selected = "S")
  expect_identical(ggplot2::get_alt_text(again), ggplot2::get_alt_text(p))
  edges <- igraph::as_data_frame(metrodag_examples("causal"))[8:1, c("from", "to")]
  reordered <- metro_dag(edges, labels = .alt_labels, exposure = "X", outcome = "Y",
    adjusted = "C", unobserved = "U", selected = "S")
  expect_identical(ggplot2::get_alt_text(reordered), ggplot2::get_alt_text(p))
  # Several nodes in one role, in the order given; node names without labels.
  both <- plot_metro_dag(layout, exposure = c("X", "C"), outcome = "Y")
  expect_identical(ggplot2::get_alt_text(both),
    "Directed acyclic graph with 6 variables and 8 arrows. Exposures: X and C. Outcome: Y.")
})

test_that("the alt text names only the roles given and infers none", {
  layout <- .alt_layout()
  # C causes X and Y, and M lies between them, but only X and Y are given.
  p <- plot_metro_dag(layout, exposure = "X", outcome = "Y")
  expect_identical(ggplot2::get_alt_text(p),
    "Directed acyclic graph with 6 variables and 8 arrows. Exposure: X. Outcome: Y.")
  views <- list(
    plot_metro_dag(layout),
    p,
    plot_metro_dag(layout, exposure = "X", outcome = "Y", unadjusted = TRUE),
    plot_metro_dag(layout, exposure = "X", outcome = "Y", adjusted = c("C", "M")),
    metro_dag(metrodag_examples("collider")),
    metro_dag(metrodag_examples("fork"), exposure = "B", outcome = "C"))
  for (view in views) expect_false(grepl("confound|mediat|collider|instrument|valid|bias",
    ggplot2::get_alt_text(view), ignore.case = TRUE))
  # Roles inherited from the graph are restated as given there.
  nodes <- data.frame(name = c("A", "B", "C"), role = c("exposure", NA, "outcome"),
    label = c("Treatment", "Dose", "Response"))
  inherited <- metro_dag(metro_graph(nodes, data.frame(from = c("A", "B"), to = c("B", "C"))))
  expect_identical(ggplot2::get_alt_text(inherited), paste(
    "Directed acyclic graph with 3 variables and 2 arrows.",
    "Exposure: Treatment. Outcome: Response."))
})

test_that("a graph without roles, and an empty adjustment set, are described", {
  layout <- .alt_layout()
  expect_identical(ggplot2::get_alt_text(plot_metro_dag(layout)),
    "Directed acyclic graph with 6 variables and 8 arrows.")
  single <- igraph::set_vertex_attr(igraph::make_empty_graph(1), "name", value = "A")
  expect_identical(ggplot2::get_alt_text(metro_dag(single)),
    "Directed acyclic graph with 1 variable and no arrows.")
  crude <- plot_metro_dag(layout, exposure = "X", outcome = "Y", unadjusted = TRUE)
  expect_identical(ggplot2::get_alt_text(crude), paste(
    "Directed acyclic graph with 6 variables and 8 arrows. Exposure: X. Outcome: Y.",
    "Unadjusted: no covariates."))
  # A reused layout keeps its roles, and character(0) clears one.
  latent <- plot_metro_dag(layout, exposure = "X", outcome = "Y", unobserved = "U")
  expect_match(ggplot2::get_alt_text(latent), "Unobserved: U.", fixed = TRUE)
  cleared <- plot_metro_dag(attr(latent, "metrodag_layout"), unobserved = character(0))
  expect_identical(ggplot2::get_alt_text(cleared),
    "Directed acyclic graph with 6 variables and 8 arrows. Exposure: X. Outcome: Y.")
})

test_that("a later labs(alt = ) replaces the default, and other plots keep theirs", {
  layout <- .alt_layout()
  p <- plot_metro_dag(layout, exposure = "X", outcome = "Y")
  own <- p + ggplot2::labs(alt = "Smoking and lung cancer, drawn as a DAG.")
  expect_identical(ggplot2::get_alt_text(own), "Smoking and lung cancer, drawn as a DAG.")
  expect_s3_class(own, "metrodag_plot")
  # Titles do not touch it.
  titled <- p + ggplot2::labs(title = "A title", caption = "A caption")
  expect_identical(ggplot2::get_alt_text(titled), ggplot2::get_alt_text(p))
  # A reused layout gets the text of its new roles.
  reused <- metro_dag(attr(p, "metrodag_layout"), exposure = "M")
  expect_identical(ggplot2::get_alt_text(reused),
    "Directed acyclic graph with 6 variables and 8 arrows. Exposure: M. Outcome: Y.")
  # Each panel of a comparison describes its own view.
  comparison <- compare_metro_dags(layout, list(
    Crude = list(exposure = "X", outcome = "Y", unadjusted = TRUE),
    Adjusted = list(exposure = "X", outcome = "Y", adjusted = "C")))
  texts <- vapply(comparison$plots, ggplot2::get_alt_text, character(1))
  expect_match(texts[["Crude"]], "Unadjusted: no covariates.", fixed = TRUE)
  expect_match(texts[["Adjusted"]], "Adjusted for: C.", fixed = TRUE)
})

test_that("long labels and long role lists stay readable", {
  long <- paste("Confounder", 1:8, "measured at the first visit of the study")
  edges <- rbind(data.frame(from = long, to = "Y"), data.frame(from = "X", to = "Y"))
  p <- metro_dag(edges, exposure = "X", outcome = "Y", adjusted = long)
  text <- ggplot2::get_alt_text(p)
  expect_match(text, paste("Adjusted for: Confounder 1 measured at the first...,",
    "Confounder 2 measured at the first...,"), fixed = TRUE)
  expect_match(text, "Confounder 5 measured at the first... and 3 more.", fixed = TRUE)
  expect_false(grepl("Confounder 6", text, fixed = TRUE))
  expect_lt(nchar(text), 400L)
  # Labels are cut after a word, and line breaks and repeated spaces read as one.
  expect_identical(.metro_alt_label(strrep("a", 50)), paste0(strrep("a", 37), "..."))
  expect_identical(.metro_alt_label("Health consciousness (measured, or perhaps not at all)"),
    "Health consciousness (measured, or...")
  wrapped <- plot_metro_dag(layout_metro_dag(data.frame(from = "X", to = "Y")),
    labels = c(X = "Blood\npressure", Y = "   "), exposure = "X", outcome = "Y")
  expect_identical(ggplot2::get_alt_text(wrapped),
    "Directed acyclic graph with 2 variables and 1 arrow. Exposure: Blood pressure. Outcome: Y.")
})

test_that("knitr 1.53 and later use the alt text of a plot that a chunk shows", {
  skip_if_not_installed("knitr", "1.53")
  directory <- tempfile()
  options <- knitr::opts_chunk$get()
  previous <- ggplot2::last_plot()
  on.exit({
    knitr::opts_chunk$set(options)
    ggplot2::set_last_plot(previous)
    unlink(directory, recursive = TRUE)
  }, add = TRUE)
  knitr::opts_chunk$set(dev = "png", fig.path = paste0(directory, "/plot-"))
  p <- plot_metro_dag(layout_metro_dag(data.frame(from = "X", to = "Y")), exposure = "X", outcome = "Y")
  output <- knitr::knit(text = c("```{r}", "p", "```"), envir = environment(), quiet = TRUE)
  expect_match(paste(output, collapse = "\n"), ggplot2::get_alt_text(p), fixed = TRUE)
})

test_that("a role that already ends a sentence takes no second full stop", {
  xy <- layout_metro_dag(data.frame(from = "X", to = "Y"))
  alt <- function(x, y = "Y") ggplot2::get_alt_text(plot_metro_dag(xy, labels = c(X = x, Y = y),
    exposure = "X", outcome = "Y"))
  start <- "Directed acyclic graph with 2 variables and 1 arrow."
  # A cut label ends a role, and the whole text, with its "...".
  expect_identical(alt("Health consciousness measured at the first study visit"),
    paste(start, "Exposure: Health consciousness measured at the... Outcome: Y."))
  expect_identical(alt("X", "Lung cancer diagnosed within ten years of follow-up"),
    paste(start, "Exposure: X. Outcome: Lung cancer diagnosed within ten..."))
  # So does a label's own full stop, question mark or ellipsis.
  expect_identical(alt("Dose (mg)."), paste(start, "Exposure: Dose (mg). Outcome: Y."))
  expect_identical(alt("Ever smoked?"), paste(start, "Exposure: Ever smoked? Outcome: Y."))
  ellipsis <- paste0("Other", intToUtf8(0x2026))
  expect_identical(alt(ellipsis), paste0(start, " Exposure: ", ellipsis, " Outcome: Y."))
  for (label in c("Dose 2", "Tofu", "Dose (approx.)"))
    expect_identical(alt(label), paste0(start, " Exposure: ", label, ". Outcome: Y."))
  # The fifth of five adjusted labels is cut.
  star <- layout_metro_dag(data.frame(from = c(paste0("C", 1:5), "X"), to = "Y"))
  text <- ggplot2::get_alt_text(plot_metro_dag(star,
    labels = c(C5 = "Confounder 5 measured at the first study visit"),
    exposure = "X", outcome = "Y", adjusted = paste0("C", 1:5)))
  expect_true(endsWith(text, "Adjusted for: C1, C2, C3, C4 and Confounder 5 measured at the first..."))
  expect_false(grepl("....", text, fixed = TRUE))
})

test_that("bidirected arcs are counted as arcs, and highlighting keeps the text", {
  skip_if_not_installed("dagitty")
  graph <- dagitty::dagitty("dag { X -> Y; Z -> X; X <-> Y; Z <-> Y }")
  p <- metro_dag(graph, bidirected = "latent", exposure = "X", outcome = "Y")
  expect_identical(ggplot2::get_alt_text(p), paste(
    "Directed acyclic graph with 3 variables and 2 arrows, and 2 bidirected arcs drawn as",
    "unlabelled unobserved common causes. Exposure: X. Outcome: Y."))
  highlighted <- suppressWarnings(highlight_paths(p))
  expect_identical(ggplot2::get_alt_text(highlighted), ggplot2::get_alt_text(p))
})

test_that("a label that is not valid text is named by its node and stops nothing", {
  # Windows-1252 text that read.csv() reads in a UTF-8 session is not valid
  # there. It stopped the alt text, and so the plot, even with labels hidden.
  # The plots are not printed: such a label is still drawn as "NA", with
  # warnings, as before plots had an alt text.
  bad <- "caf\xe9"
  edges <- data.frame(from = c("A", "B"), to = c("B", "C"))
  nodes <- function(label) data.frame(name = c("A", "B", "C"), label = c(label, "B", "C"))
  given <- metro_dag(edges, labels = c(A = bad), exposure = "A", outcome = "C")
  hidden <- metro_dag(metro_graph(nodes(bad), edges), labels = FALSE, exposure = "A", outcome = "C")
  named <- "Directed acyclic graph with 3 variables and 2 arrows. Exposure: A. Outcome: C."
  for (p in list(given, hidden)) {
    expect_match(ggplot2::get_alt_text(p), "Directed acyclic graph with 3 variables and 2 arrows. Exposure: ",
      fixed = TRUE)
    # In a single-byte locale, such as Latin-1, the label is valid text.
    if (!validEnc(bad)) expect_identical(ggplot2::get_alt_text(p), named)
  }
  # A label marked "bytes" counts as valid, but its characters cannot be counted.
  bytes <- bad
  Encoding(bytes) <- "bytes"
  raw <- metro_dag(metro_graph(nodes(bytes), edges), labels = FALSE, exposure = "A", outcome = "C")
  expect_identical(ggplot2::get_alt_text(raw), named)
})
