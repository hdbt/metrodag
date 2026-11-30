# Style and export arguments are checked when they are given, with messages
# that name the argument and say what it takes, rather than failing later in
# a device or being ignored.

.checks_layout <- .test_once(function() layout_metro_dag(metrodag_examples("chain")))

# The text options a plot will be drawn with.
.text_options <- function(p)
  Find(function(l) inherits(l$geom, "GeomMetroDag"), p$layers)$geom_params$config$text_options

test_that("text options are checked when the plot is made", {
  g <- metrodag_examples("chain")
  face <- "`fontface` must be one of: plain, bold, italic, bold.italic, or a number from 1 to 4."
  for (value in list("wobbly", "bo", 5, 2.5, c("bold", "plain"), NA, TRUE))
    expect_error(metro_dag(g, fontface = value), face, fixed = TRUE)
  # Labels with a negative line height were drawn upside down.
  expect_error(metro_dag(g, lineheight = -1), "`lineheight` must be a positive number.", fixed = TRUE)
  expect_error(metro_dag(g, lineheight = 0), "`lineheight` must be a positive number.", fixed = TRUE)
  expect_error(metro_dag(g, lineheight = "1"), "`lineheight` must be a positive number.", fixed = TRUE)
  expect_error(metro_dag(g, lineheight = NA_real_), "`lineheight` must be a finite positive number.",
    fixed = TRUE)
  colour <- "must be one valid colour, such as \"black\" or \"#24292E\"."
  for (value in list("notacolour", NA, NA_character_, c("red", "blue"), -1, factor("red")))
    expect_error(metro_dag(g, colour = value), paste("`colour`", colour), fixed = TRUE)
  expect_error(metro_dag(g, color = "notacolour"), paste("`color`", colour), fixed = TRUE)
  # The same checks apply to a layout drawn again and to every comparison panel.
  layout <- .checks_layout()
  expect_error(plot_metro_dag(layout, fontface = "wobbly"), face, fixed = TRUE)
  expect_error(compare_metro_dags(layout, list(A = list(), B = list()), lineheight = -1),
    "`lineheight` must be a positive number.", fixed = TRUE)
  # Accepted values reach the drawing; NULL keeps the default.
  expect_identical(.text_options(metro_dag(layout, fontface = 2, lineheight = 1.2, colour = "grey20")),
    list(fontface = 2, lineheight = 1.2, colour = "grey20"))
  expect_identical(.text_options(metro_dag(layout, fontface = "bold.italic", color = "#00000080"))[
    c("fontface", "colour")], list(fontface = "bold.italic", colour = "#00000080"))
  expect_identical(.text_options(metro_dag(layout, fontface = NULL, colour = NULL, lineheight = NULL)),
    .text_options(metro_dag(layout)))
  expect_identical(.text_options(metro_dag(layout))$colour, metro_style()$text_colour)
  # A palette number names a colour, as it does in grid.
  expect_identical(.text_options(metro_dag(layout, colour = 1))$colour, 1)
})
