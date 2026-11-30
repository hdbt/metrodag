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

test_that("a font family that systemfonts cannot find gives a warning", {
  skip_if_not_installed("systemfonts")
  layout <- .checks_layout()
  missing <- "No Such Family 7e3"
  # The warning names the font that systemfonts finds instead.
  instead <- systemfonts::font_info(family = missing)$family[1L]
  message <- sprintf(paste0("`family` \"%s\" is not a font that the 'systemfonts' package can find%s, ",
    "so devices may draw the text in another font. Check the name, or use \"sans\", \"serif\" or \"mono\"."),
    missing, if (!is.na(instead) && nzchar(instead)) sprintf("; it finds \"%s\" instead", instead) else "")
  expect_warning(p <- plot_metro_dag(layout, family = missing), message, fixed = TRUE,
    class = "metrodag_font_warning")
  # The plot is still made with that family.
  expect_identical(Find(function(l) inherits(l$geom, "GeomMetroDag"), p$layers)$geom_params$config$family,
    missing)
  expect_warning(metro_dag(metrodag_examples("chain"), family = missing), class = "metrodag_font_warning")
  # Generic families are not checked.
  for (family in c("sans", "serif", "mono")) expect_no_warning(plot_metro_dag(layout, family = family))
  # A comparison warns once, not once for each panel.
  warnings <- 0L
  withCallingHandlers(compare_metro_dags(layout, list(A = list(), B = list(), C = list()), family = missing),
    metrodag_font_warning = function(w) {
      warnings <<- warnings + 1L
      invokeRestart("muffleWarning")
    })
  expect_identical(warnings, 1L)
  # An installed family is found: the one that systemfonts gives for "sans".
  sans <- tryCatch(systemfonts::font_info(family = "sans")$family, error = function(e) NA_character_)
  skip_if(length(sans) != 1L || is.na(sans) || !nzchar(sans), "systemfonts finds no font for \"sans\"")
  expect_no_warning(plot_metro_dag(layout, family = sans))
})

test_that("a font family is found only when systemfonts resolves its name to it", {
  skip_if_not_installed("systemfonts")
  layout <- .checks_layout()
  # The fonts that systemfonts resolves these names to on Windows. It lists
  # "Arial Black" and "Segoe UI Semibold" as styles of Arial and Segoe UI,
  # and "Courier" as a bitmap font, but resolves the names to Arial, and
  # Cairo, ragg and svglite draw them in Arial. They were taken as found.
  # PostScript names such as "Times" resolve to Arial there too, and on Linux
  # to a substitute such as Nimbus Roman, which the warning names.
  resolved <- list("Arial Black" = c("Arial", "Regular"), "Segoe UI Semibold" = c("Arial", "Regular"),
    Courier = c("Arial", "Regular"), Times = c("Nimbus Roman", "Regular"), ARIAL = c("Arial", "Regular"),
    Verdana = c("Verdana", "Regular"))
  testthat::local_mocked_bindings(.metro_resolve_font = function(family)
    data.frame(family = resolved[[family]][1L], style = resolved[[family]][2L]), .package = "metrodag")
  for (family in c("Arial Black", "Segoe UI Semibold", "Courier", "Times"))
    expect_warning(plot_metro_dag(layout, family = family), sprintf(paste0("`family` \"%s\" is not a font ",
      "that the 'systemfonts' package can find; it finds \"%s\" instead, so devices may draw the text in ",
      "another font."), family, resolved[[family]][1L]), fixed = TRUE, class = "metrodag_font_warning")
  # A family is found by its name in any case.
  expect_no_warning(plot_metro_dag(layout, family = "Verdana"))
  expect_no_warning(plot_metro_dag(layout, family = "ARIAL"))
  # A system that resolves the name of a style to that style finds it.
  resolved[["Arial Black"]] <- c("Arial", "Black")
  expect_no_warning(plot_metro_dag(layout, family = "Arial Black"))
})

test_that("exports refuse device arguments that would fail or do nothing", {
  p <- metro_dag(.checks_layout())
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  # These failed in the device ("formal argument matched by multiple actual
  # arguments", "unused argument"), or, for `family` in a PDF, set the font
  # of other plots in a composition only.
  expect_error(save_metro_dag(file, p, res = 300),
    "save_metro_dag() does not take `res`. Set the resolution of PNG and TIFF files with `dpi`.",
    fixed = TRUE)
  expect_error(save_metro_dag(file, p, device = "png"), paste("save_metro_dag() does not take `device`.",
    "The extension of `filename` chooses the format: .pdf, .svg, .eps, .ps, .png or .tiff."), fixed = TRUE)
  expect_error(save_metro_dag(file, p, family = "serif"), paste("save_metro_dag() does not take `family`.",
    "Set the font with `family` in metro_dag() or plot_metro_dag(), and the font of other plots",
    "in a composition with their theme."), fixed = TRUE)
  expect_error(save_metro_dag(file, p, family = "serif", res = 300),
    "does not take `family`. .* save_metro_dag\\(\\) does not take `res`.")
  expect_false(file.exists(file))
  # Diagnostics stop too, rather than report a figure that failed to draw.
  expect_error(diagnose_metro_dag(p, device = "png", res = 300),
    "diagnose_metro_dag() does not take `res`.", fixed = TRUE)
  expect_error(diagnose_metro_dag(p, family = "serif"), "diagnose_metro_dag() does not take `family`.",
    fixed = TRUE)
  # Other device arguments still reach the device.
  expect_no_error(save_metro_dag(file, p, width = 85, bg = "white"))
  expect_true(file.exists(file))
})
