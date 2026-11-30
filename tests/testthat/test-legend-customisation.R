# The role legend under ggplot2 additions: a title from the style or labs(),
# and keys that keep their roles' symbols when a shape scale or guide is
# added. The causal example is laid out once for the file.
.legend_causal <- .test_once(function() layout_metro_dag(metrodag_examples("causal")))

# The entries of the legends of `p` drawn `width` mm wide on a PDF device, in
# drawing order: each label with the fill of its key's symbol and whether that
# symbol is dashed. The legend titles are the attribute "title". A label's key
# is the key cell nearest to its left in its row, as in the legends of
# ggplot2 3.4 and later; the symbol is drawn after the key's background, so
# its fill is the last one in the cell.
.legend_entries <- function(p, width = 180) {
  grDevices::pdf(NULL, width = width / 25.4, height = 4)
  on.exit(grDevices::dev.off(), add = TRUE)
  box <- metrodag:::.metro_legend_grob(metrodag:::.metro_prepare_plot(p, width)$table)
  texts <- function(g) c(if (!is.null(g$label)) as.character(g$label),
    unlist(lapply(g$children, texts)), unlist(lapply(g$grobs, texts)))
  gps <- function(g) c(list(g$gp), unlist(lapply(c(g$children, g$grobs), gps), recursive = FALSE))
  entries <- list()
  titles <- character()
  for (guide in Filter(function(g) inherits(g, "gtable"), box$grobs)) {
    layout <- guide$layout
    titles <- c(titles, unlist(lapply(guide$grobs[grepl("title", layout$name)], texts)))
    keys <- which(startsWith(layout$name, "key"))
    labels <- which(startsWith(layout$name, "label"))
    labels <- labels[order(layout$t[labels], layout$l[labels])]
    for (i in labels) {
      left <- keys[layout$t[keys] == layout$t[i] & layout$l[keys] < layout$l[i]]
      cell <- unlist(lapply(guide$grobs[left[layout$l[left] == max(layout$l[left])]], gps),
        recursive = FALSE)
      fills <- unlist(lapply(cell, function(gp) gp$fill))
      fills <- fills[!is.na(fills)]
      ltys <- unlist(lapply(cell, function(gp) as.character(gp$lty)))
      entries[[length(entries) + 1L]] <- data.frame(label = paste(texts(guide$grobs[[i]]), collapse = " "),
        fill = if (length(fills)) fills[[length(fills)]] else NA_character_, dashed = "dashed" %in% ltys)
    }
  }
  structure(do.call(rbind, entries), title = unname(titles))
}

test_that("a shape scale or guide added to the plot keeps each key's symbol with its role", {
  p <- metro_dag(.legend_causal(), exposure = "X", outcome = "Y", adjusted = "C", unobserved = "U")
  fills <- c("#0072B2", "#D55E00", "#DDE2E6", "white", "white")
  drawn <- .legend_entries(p)
  expect_identical(drawn$label, c("Exposure", "Outcome", "Adjusted", "Observed, not adjusted", "Unobserved"))
  expect_identical(drawn$fill, fills)
  expect_identical(drawn$dashed, c(FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_length(attr(drawn, "title"), 0L)
  # A shape scale sorted its breaks, so that the exposure symbol was labelled
  # "adjusted". It now shows the legend's own labels beside their symbols.
  scaled <- .legend_entries(suppressMessages(p + ggplot2::scale_shape_discrete(name = "Role")))
  expect_identical(scaled$label, drawn$label)
  expect_identical(scaled$fill, fills)
  expect_identical(scaled$dashed, drawn$dashed)
  expect_identical(attr(scaled, "title"), "Role")
  # So does a scale that reverses the keys: labels and symbols both follow
  # the legend's order, rather than the exposure symbol being labelled
  # "unobserved".
  reversed <- .legend_entries(suppressMessages(p + ggplot2::scale_shape_discrete(limits = rev)))
  expect_identical(reversed$label, drawn$label)
  expect_identical(reversed$fill, fills)
  expect_identical(reversed$dashed, drawn$dashed)
  # A guide drew every key hollow; the keys now keep their symbols.
  guided <- .legend_entries(p + ggplot2::guides(shape = ggplot2::guide_legend(title = "Role")))
  expect_identical(guided$label, drawn$label)
  expect_identical(guided$fill, fills)
  expect_identical(guided$dashed, drawn$dashed)
  expect_identical(attr(guided, "title"), "Role")
})

test_that("the role legend takes its title from the style or labs()", {
  layout <- .legend_causal()
  p <- metro_dag(layout, exposure = "X", outcome = "Y")
  expect_identical(attr(.legend_entries(p + ggplot2::labs(shape = "Role")), "title"), "Role")
  titled <- metro_dag(layout, exposure = "X", outcome = "Y",
    style = metro_style(legend_title = "Analysis role"))
  expect_identical(attr(.legend_entries(titled), "title"), "Analysis role")
  expect_identical(attr(.legend_entries(titled + ggplot2::labs(shape = "Role")), "title"), "Role")
  # The edge legend below it stays untitled.
  edges <- metro_dag(layout, exposure = "X", outcome = "Y", style = metro_style(legend_title = "Role"),
    edge_style = list("C->Y" = list(linetype = "dotted")), edge_legend = c(dotted = "Assumed"))
  drawn <- .legend_entries(edges)
  expect_identical(attr(drawn, "title"), "Role")
  expect_true("Assumed" %in% drawn$label)
  comparison <- compare_metro_dags(layout, list(A = list(exposure = "X", outcome = "Y")),
    style = metro_style(legend_title = "Role"))
  expect_identical(attr(.legend_entries(comparison$legend_plot), "title"), "Role")
  expect_null(metro_style()$legend_title)
  expect_error(metro_style(legend_title = NA_character_), "legend_title")
  expect_error(metro_style(legend_title = c("A", "B")), "legend_title")
  expect_error(metro_style(legend_title = 1), "legend_title")
})

test_that("legend keys find their style by role name, not by position", {
  p <- metro_dag(.legend_causal(), exposure = "X", outcome = "Y", adjusted = "C")
  values <- attr(p, "metrodag_legend_values")
  keys <- names(attr(p, "metrodag_legend_labels"))
  expect_identical(keys, c("exposure", "outcome", "adjusted", "observed"))
  glyph <- metrodag:::.metro_key_glyph(values, keys)
  fill <- function(key) {
    find <- function(g) if (!is.null(g$gp$fill)) g$gp$fill else unlist(lapply(g$children, find))[1L]
    find(key)
  }
  # metrodag's scale maps each key to its own name.
  expect_identical(fill(glyph(data.frame(shape = "outcome"), list(), c(4, 4))), "#D55E00")
  expect_s3_class(glyph(data.frame(shape = "adjusted"), list(), c(4, 4)), "rect")
  # Another scale maps keys to its own shapes; the role guide then names each.
  expect_identical(fill(glyph(data.frame(shape = 16, metro_key = "exposure"), list(), c(4, 4))), "#0072B2")
  # A key named neither way is drawn from its own aesthetics.
  expect_identical(fill(glyph(data.frame(shape = 16, colour = "black", fill = "grey"), list(), c(4, 4))), "grey")
})

test_that("an added shape scale shows the legend's labels unless it is given its own", {
  label <- "Unmeasured determinants of selection into the study and continued participation"
  p <- metro_dag(metrodag_examples("chain"), node_groups = stats::setNames(list("B"), label))
  # metrodag's own scale is wrapped as before.
  drawn <- .legend_entries(p, 85)
  wrapped <- drawn$label
  expect_identical(wrapped[[1L]], "Observed")
  expect_identical(gsub("\n", " ", wrapped[[2L]], fixed = TRUE), label)
  expect_true(grepl("\n", wrapped[[2L]], fixed = TRUE))
  # A scale with its default labels shows the same labels, wrapped the same
  # way, rather than the keys' internal names.
  scaled <- .legend_entries(suppressMessages(p + ggplot2::scale_shape_discrete(name = "Groups")), 85)
  expect_identical(scaled$label, wrapped)
  expect_identical(scaled$fill, drawn$fill)
  expect_identical(attr(scaled, "title"), "Groups")
  # Labels given to the scale are kept as they are, also when its breaks are
  # the legend's own keys.
  user <- suppressMessages(p + ggplot2::scale_shape_discrete(labels = c("Seen", "Selection")))
  expect_identical(.legend_entries(user, 85)$label, c("Seen", "Selection"))
  keys <- names(attr(p, "metrodag_legend_labels"))
  named <- suppressMessages(p + ggplot2::scale_shape_discrete(breaks = keys, labels = c("Seen", "Selection")))
  expect_identical(.legend_entries(named, 85)$label, c("Seen", "Selection"))
})
