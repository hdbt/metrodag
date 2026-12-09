# Titles, subtitles and captions are wrapped to the room they have on the
# page. The panel keeps its aspect ratio, so on a page shorter than the
# figure's natural height it is narrower than the room beside it, and grid
# centres the figure on the page. The vertical causal example with rank
# headers is about 340 mm tall at 180 mm, and its automatic export height
# 220 mm.
.titles_down <- .test_once(function() layout_metro_dag(metrodag_examples("causal"), direction = "down"))
.titles_headers <- c("Baseline assessment", "Wave 1", "Wave 2", "Wave 3", "End of study")
.titles_long <- "Effect of the exposure on the outcome among people followed up over five waves"

.titles_plot <- function(...) metro_dag(.titles_down(), exposure = "X", outcome = "Y",
  rank_labels = .titles_headers, ...)

# The widths (mm) of the cells of `table` named `names`, as grid lays the
# table out in a viewport `width` mm wide and `height` mm tall, or with
# `edges` the left and right edges of each cell (mm from the viewport's left
# edge) as rows.
.titles_cells <- function(table, width, height, names, edges = FALSE) {
  grid::pushViewport(grid::viewport(width = grid::unit(width, "mm"), height = grid::unit(height, "mm"),
    layout = grid::grid.layout(length(table$heights), length(table$widths), widths = table$widths,
      heights = table$heights, respect = table$respect)))
  on.exit(grid::popViewport())
  origin <- grid::deviceLoc(grid::unit(0, "npc"), grid::unit(0, "npc"), valueOnly = TRUE)$x * 25.4
  cells <- vapply(names, function(name) {
    entry <- table$layout[table$layout$name == name, ]
    grid::pushViewport(grid::viewport(layout.pos.row = entry$t:entry$b, layout.pos.col = entry$l:entry$r))
    on.exit(grid::popViewport())
    left <- grid::deviceLoc(grid::unit(0, "npc"), grid::unit(0, "npc"), valueOnly = TRUE)$x * 25.4 - origin
    width <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
    c(left = left, right = left + width, width = width)
  }, numeric(3))
  if (edges) cells[c("left", "right"), , drop = FALSE] else stats::setNames(cells["width", ], names)
}

# The width (mm) of the title `key` ("title", "subtitle" or "caption") of
# `plot` as drawn: its widest line, in the font of its theme element.
.titles_width <- function(plot, key) {
  label <- plot$labels[[key]]
  if (is.null(label)) return(0)
  element <- ggplot2::calc_element(paste0("plot.", key), ggplot2::theme_get() + plot$theme)
  gp <- grid::gpar(fontsize = element$size, fontfamily = element$family, fontface = element$face,
    lineheight = element$lineheight)
  grid::convertWidth(grid::grobWidth(grid::textGrob(label, gp = gp)), "mm", valueOnly = TRUE)
}

test_that("the room for titles is the width grid gives the cells they span", {
  p <- .titles_plot(estimand = .titles_long) + ggplot2::labs(caption = "Simulated") +
    ggplot2::theme(plot.caption.position = "plot")
  grDevices::pdf(NULL, width = 7, height = 7)
  on.exit(grDevices::dev.off(), add = TRUE)
  table <- ggplot2::ggplotGrob(p)
  aspect <- metrodag:::.metro_panel_aspect(p, table)
  theme <- ggplot2::theme_get() + p$theme
  margin <- grid::convertWidth(ggplot2::calc_element("plot.margin", theme), "mm", valueOnly = TRUE)
  for (size in list(c(180, 400), c(180, 220), c(180, 100), c(85, 60))) {
    expect_equal(metrodag:::.metro_title_room(table, size[1], size[2], aspect)[c("title", "caption")],
      .titles_cells(table, size[1], size[2], c("title", "caption")), tolerance = 1e-6)
    # On the page, the title, aligned left, may reach the right margin, and
    # the caption, aligned right, the left margin.
    edges <- .titles_cells(table, size[1], size[2], c("title", "caption"), edges = TRUE)
    expect_equal(metrodag:::.metro_title_room(table, size[1], size[2], aspect, theme)[c("title", "caption")],
      c(title = size[1] - margin[2L] - edges[["left", "title"]], caption = edges[["right", "caption"]] - margin[4L]),
      tolerance = 1e-6)
  }
})

test_that("titles above a drawing that the page height narrows are wrapped to it where that takes no more lines", {
  legend_right <- metro_style(legend_position = "right")
  plots <- list(.titles_plot(estimand = .titles_long), .titles_plot(estimand = .titles_long, style = legend_right))
  for (p in plots) {
    grDevices::pdf(NULL, width = 180 / 25.4, height = 250 / 25.4)
    prepared <- metrodag:::.metro_prepare_plot(p, 180, height = 250)
    cells <- .titles_cells(prepared$table, 180, 250, c("title", "panel"))
    title <- .titles_width(prepared$plot, "title")
    grDevices::dev.off()
    # The figure is about 340 mm tall. On a page 250 mm tall the drawing is
    # 90 to 100 mm wide, and the title takes two lines there, as in the room
    # the page gives it. Before, it was wrapped to the 131 mm beside the rank
    # headers, wider than the drawing.
    expect_lt(cells[["panel"]], 100)
    expect_equal(cells[["title"]], cells[["panel"]])
    expect_lte(title, cells[["panel"]])
    expect_length(strsplit(prepared$plot$labels$title, "\n", fixed = TRUE)[[1L]], 2L)
  }
})

test_that("height-limited titles and captions are written on the page", {
  skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  # Without rank headers the drawing is centred, and a caption wrapped to
  # the room beside it reached past the left edge of the page.
  captioned <- metro_dag(.titles_down(), exposure = "X", outcome = "Y") +
    ggplot2::labs(caption = .titles_long)
  plots <- list(.titles_plot(estimand = .titles_long),
    .titles_plot(estimand = .titles_long, style = metro_style(legend_position = "right")),
    .titles_plot(legend = FALSE) + ggplot2::labs(title = .titles_long, subtitle = .titles_long),
    captioned)
  for (p in plots) for (width in c(150, 180, 200)) {
    save_metro_dag(file, p, width = width)
    expect_identical(.svg_text_off_page(file), character())
  }
  # An explicit height, in other units and scaled, is the page as well.
  p <- plots[[1L]]
  save_metro_dag(file, p, width = 18, height = 15, units = "cm")
  expect_identical(.svg_text_off_page(file), character())
  save_metro_dag(file, p, width = 90, height = 75, scale = 2)
  expect_identical(.svg_text_off_page(file), character())
})

test_that("titles that would take more lines on the drawing take the room the page gives them", {
  skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  legend_right <- metro_style(legend_position = "right")
  # Each case: the plot, the page height (NULL for the automatic 220 mm) and
  # the most lines its title may take. The page leaves the drawing 25 to
  # 80 mm wide. Wrapped to it, the title would take more lines, and each
  # line narrows the drawing further. Before, with the legend beside the
  # drawing at 102 mm or below it at 112 mm, the title took 11 lines in a
  # column 18 mm wide, and the figure was refused; 6dae2cc wrote both with
  # two lines. Aligned on the drawing, a title reaches past it towards the
  # page's right margin, and a caption towards its left margin.
  three <- ggplot2::labs(title = .titles_long, subtitle = .titles_long, caption = .titles_long)
  cases <- list(
    list(.titles_plot(estimand = .titles_long, style = legend_right), 102, 2L),
    list(.titles_plot(estimand = .titles_long, style = legend_right), 150, 2L),
    list(.titles_plot(estimand = .titles_long), 112, 3L),
    list(.titles_plot(estimand = .titles_long) + ggplot2::labs(caption = .titles_long), 100, 3L),
    list(.titles_plot(legend = FALSE) + three, NULL, 2L))
  for (case in cases) {
    p <- case[[1L]]; height <- case[[2L]]
    page <- if (is.null(height)) 220 else height
    grDevices::pdf(NULL, width = 180 / 25.4, height = page / 25.4)
    prepared <- metrodag:::.metro_prepare_plot(p, 180, height = height)
    room <- metrodag:::.metro_title_room(prepared$table, 180, page,
      metrodag:::.metro_panel_aspect(prepared$plot, prepared$table), ggplot2::theme_get() + prepared$plot$theme)
    cells <- .titles_cells(prepared$table, 180, page, "panel")
    drawn <- c(title = .titles_width(prepared$plot, "title"), subtitle = .titles_width(prepared$plot, "subtitle"),
      caption = .titles_width(prepared$plot, "caption"))
    grDevices::dev.off()
    expect_lte(length(strsplit(prepared$plot$labels$title, "\n", fixed = TRUE)[[1L]]), case[[3L]])
    expect_gt(drawn[["title"]], cells[["panel"]])
    expect_true(all(drawn <= room[names(drawn)]))
    save_metro_dag(file, p, width = 180, height = height)
    expect_identical(.svg_text_off_page(file), character())
  }
})

test_that("a word wider than the room the page gives a title is broken there", {
  skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  word <- "Hospitalisation-associated-selection-mechanisms-in-older-adults"
  # Unspaced text, as in Chinese or Japanese, is one word.
  unspaced <- strrep("暴露对结局的影响", 5)
  # Exported 220 mm tall, the drawing is about 80 mm wide, and a title has
  # about 107 mm from the drawing's left edge to the page's right margin at
  # 180 mm. The word is 120 mm wide. Before, a word was broken only where it
  # was wider than the 131 mm beside the rank headers, and it ran off the
  # page; so did the unspaced estimand at 240 mm.
  for (p in list(.titles_plot() + ggplot2::labs(title = word), .titles_plot(estimand = unspaced)))
    for (width in c(180, 240)) {
      save_metro_dag(file, p, width = width)
      expect_identical(.svg_text_off_page(file), character())
    }
  save_metro_dag(file, .titles_plot() + ggplot2::labs(title = word), width = 180, height = 150)
  expect_identical(.svg_text_off_page(file), character())
  # The same for the titles of comparison panels in their cells.
  views <- stats::setNames(list(list(exposure = "X", outcome = "Y", unadjusted = TRUE),
    list(exposure = "X", outcome = "Y", adjusted = "C")), c(word, unspaced))
  comparison <- compare_metro_dags(.titles_down(), views, ncol = 1, rank_labels = .titles_headers)
  for (width in c(120, 240)) {
    save_metro_dag(file, comparison, width = width)
    expect_identical(.svg_text_off_page(file), character())
  }
})

test_that("titles of comparison panels stay on a page that narrows the panels", {
  skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  views <- list(
    `Unadjusted effect of the exposure on the outcome among people followed up over five waves` =
      list(exposure = "X", outcome = "Y", unadjusted = TRUE),
    `Adjusted for the confounder measured at the baseline assessment of the cohort` =
      list(exposure = "X", outcome = "Y", adjusted = "C"))
  # Two rows of panels, each over 190 mm tall, are exported 220 mm tall, or
  # as tall as given. Before, the titles ran past the page at every width.
  comparison <- compare_metro_dags(.titles_down(), views, ncol = 1, rank_labels = .titles_headers)
  for (width in c(120, 180, 240)) {
    save_metro_dag(file, comparison, width = width)
    expect_identical(.svg_text_off_page(file), character())
  }
  save_metro_dag(file, comparison, width = 180, height = 300)
  expect_identical(.svg_text_off_page(file), character())
})

test_that("a titled panel placed with as_metro_grob() keeps its titles in its cell", {
  skip_if_not_installed("patchwork")
  skip_if_not_installed("svglite")
  skip_if(utils::packageVersion("ggplot2") < "3.5.2", "patchwork needs ggplot2 3.5.2")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  layout <- layout_metro_dag(metrodag_examples("causal"))
  a <- metro_dag(layout, exposure = "X", outcome = "Y", legend = FALSE) +
    ggplot2::labs(title = paste(rep("A long title that must wrap", 5), collapse = " "))
  b <- metro_dag(layout, exposure = "M", outcome = "Y", legend = FALSE)
  # The left cell is 109 mm wide and 55 mm tall, which narrows its drawing to
  # 65 mm. Wrapped to the room beside the drawing, the title reached into the
  # right cell.
  save_metro_dag(file, patchwork::wrap_elements(full = as_metro_grob(a)) + b, width = 228.6, height = 101.6)
  bounds <- .svg_text_bounds(file)
  title <- grepl("must", bounds$text, fixed = TRUE)
  expect_gt(sum(title), 2L)
  expect_lte(max(bounds$right[title]) * 25.4 / 72, 228.6 / 2)
  expect_identical(.svg_text_off_page(file), character())
})
