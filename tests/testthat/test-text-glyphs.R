# Devices without font fallback draw text outside Latin-1 wrongly, without a
# message: the base pdf() and postscript() convert it to a single-byte
# encoding, and the Cairo devices of an R without Pango (R for Windows and
# macOS) draw a character that their font lacks as an empty box and do not
# shape text. Figures drawn on them warn about such text, and an export stops
# if it is certain that a character would be lost. The device test, and the
# test of which characters a font has, are replaced here so that the warning
# can be checked on every platform, whatever its fonts; svglite draws the
# files, as it needs no fonts for these characters to be measured without
# warnings.

.glyph_chain <- .test_once(function() layout_metro_dag(metrodag_examples("chain")))

# By default the fonts are not known, as on systems other than Windows.
.without_fallback <- function(device = "cairo_pdf", glyphs = function(...) NULL, env = parent.frame())
  testthat::local_mocked_bindings(.metro_device_without_fallback = function(...) device,
    .metro_font_glyphs = glyphs, .package = "metrodag", .env = env)

# R CMD check --as-cran sets _R_CHECK_MBCS_CONVERSION_FAILURE_. From R 4.4,
# the base pdf() and postscript() devices then stop with an error, instead of
# a warning, at a character that their encoding lacks, whether they measure
# text or draw it. Unless iconv() finds a near equivalent, as Windows does
# for a subscript in the encoding that pdf() uses there by default, no
# figure with such text can then be drawn on them, with or without metrodag.
# The tests below draw such text on these devices on purpose, so they unset
# the variable until the test ends, as in an ordinary session.
.without_conversion_check <- function(env = parent.frame()) {
  value <- Sys.getenv("_R_CHECK_MBCS_CONVERSION_FAILURE_", NA)
  Sys.unsetenv("_R_CHECK_MBCS_CONVERSION_FAILURE_")
  restore <- function() if (!is.na(value)) Sys.setenv(`_R_CHECK_MBCS_CONVERSION_FAILURE_` = value)
  do.call(on.exit, list(as.call(list(restore)), add = TRUE), envir = env)
}

test_that("text outside Latin-1 warns on a device without font fallback", {
  skip_if_not_installed("svglite")
  .without_fallback()
  p <- plot_metro_dag(.glyph_chain(), labels = c(A = "A\u2080", B = "\u672a\u6765"), legend = FALSE)
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  warning <- expect_warning(save_metro_dag(file, p, width = 120), class = "metrodag_render_warning")
  message <- conditionMessage(warning)
  expect_match(message, paste("The cairo_pdf() device draws characters that its font lacks as empty boxes,",
    "and metrodag cannot check the font for these:"), fixed = TRUE)
  # Each character is named once, with its code point, in code point order.
  expect_match(message, "\"\u2080\" (U+2080), \"\u672a\" (U+672A) and \"\u6765\" (U+6765).", fixed = TRUE)
  expect_match(message, "Choose a `family` whose font has them, or save as SVG with svglite or as PNG with ragg.",
    fixed = TRUE)
  expect_identical(warning$issues$type, "text_glyph")
  # It is a warning: the figure is written.
  expect_true(file.exists(file))
})

test_that("the warning says what the device does and what draws the text", {
  skip_if_not_installed("svglite")
  layout <- .glyph_chain()
  glyph_issue <- function(device, labels, cairo = TRUE, pango = TRUE) {
    testthat::local_mocked_bindings(.metro_device_without_fallback = function(...) device,
      .metro_font_glyphs = function(...) NULL, .metro_cairo_available = function() cairo,
      .metro_cairo_pango = function() pango, .package = "metrodag")
    report <- diagnose_metro_dag(plot_metro_dag(layout, labels = labels, legend = FALSE), width = 160,
      device = "svg")
    as.list(report$issues[report$issues$type == "text_glyph", c("message", "suggestion")])
  }
  # The base devices draw every such character as a dot or a similar one.
  # LaTeX cannot include the SVG files of R Markdown's "svglite" device.
  base <- glyph_issue("pdf", c(A = "X\u2081", B = "\u672a\u6765"))
  expect_match(base$message, paste("The pdf() device draws characters outside its single-byte encoding as",
    "dots or similar characters: \"\u2081\" (U+2081), \"\u672a\" (U+672A) and \"\u6765\" (U+6765)."),
    fixed = TRUE)
  markdown <- "in R Markdown, use a device such as \"ragg_png\", or \"svglite\" for HTML output."
  remedy <- paste("Save with save_metro_dag(), which uses Cairo, or as SVG with svglite or as PNG with ragg;",
    markdown)
  expect_match(base$message, remedy, fixed = TRUE)
  expect_identical(base$suggestion, remedy)
  # Where Cairo has no Pango, save_metro_dag() draws such characters only in
  # a family whose font has them, and draws right-to-left text reversed.
  remedy <- paste("Save with save_metro_dag(), which uses Cairo, in a `family` whose font has them, or as SVG",
    "with svglite or as PNG with ragg;", markdown)
  base <- glyph_issue("pdf", c(A = "X\u2081", B = "\u672a\u6765"), pango = FALSE)
  expect_match(base$message, remedy, fixed = TRUE)
  expect_identical(base$suggestion, gsub("`", "", remedy, fixed = TRUE))
  expect_match(glyph_issue("pdf", c(A = "X\u2081", B = "\u05e9\u05dc\u05d5\u05dd"), pango = FALSE)$message,
    paste("(U+2081). Save as SVG with svglite or as PNG with ragg;", markdown), fixed = TRUE)
  # Without Cairo, save_metro_dag() would use the same device.
  expect_match(glyph_issue("postscript", c(A = "X\u2081"), cairo = FALSE)$message,
    paste("(U+2081). Save as SVG with svglite or as PNG with ragg;", markdown), fixed = TRUE)
  # Cairo devices without Pango reverse right-to-left text and do not shape
  # scripts such as Devanagari, whatever the font; only SVG and PNG help.
  cairo <- glyph_issue("cairo_pdf", c(A = "X\u2081", B = "\u05e9\u05dc\u05d5\u05dd", C = "\u0915\u093f"))
  expect_match(cairo$message, paste0("The cairo_pdf() device draws characters that its font lacks as empty boxes,",
    " and metrodag cannot check the font for these: \"\u2081\" (U+2081); it draws right-to-left text, such as",
    " Hebrew or Arabic, reversed in any font: \"\u05d5\" (U+05D5), \"\u05dc\" (U+05DC), \"\u05dd\" (U+05DD)",
    " and \"\u05e9\" (U+05E9); it may not join or reorder letters, or place marks, as scripts such as",
    " Devanagari need, in any font: \"\u0915\" (U+0915) and \"\u093f\" (U+093F)."), fixed = TRUE)
  expect_identical(cairo$suggestion, paste("Save as SVG with svglite or as PNG with ragg; for the other",
    "characters, a family whose font has them also works."))
  rtl <- glyph_issue("svg", c(B = "\u05e9\u05dc\u05d5\u05dd"))
  expect_match(rtl$message, "^The svg\\(\\) device draws right-to-left text")
  expect_identical(rtl$suggestion, "Save as SVG with svglite or as PNG with ragg.")
})

test_that("each text is checked in its own font for characters that need no shaping", {
  skip_if_not_installed("svglite")
  # The font of "Full" has every character, that of "Latin" none outside
  # Latin-1, and others are not known.
  calls <- character()
  .without_fallback(glyphs = function(codes, family, face = 1L) {
    calls <<- c(calls, paste(family, face))
    switch(family, Full = rep(TRUE, length(codes)), Latin = rep(FALSE, length(codes)), NULL)
  })
  testthat::local_mocked_bindings(.metro_check_family = function(...) invisible(TRUE), .package = "metrodag")
  layout <- .glyph_chain()
  glyph_message <- function(plot) {
    report <- diagnose_metro_dag(plot, width = 160, device = "svg")
    report$issues$message[report$issues$type == "text_glyph"]
  }
  labels <- c(A = "X\u2081", B = "\u672a\u6765", C = "\u05e9\u05dc\u05d5\u05dd", D = "\u0915\u093f")
  # A font with the characters leaves right-to-left text and scripts that
  # need shaping, which no font helps.
  full <- glyph_message(plot_metro_dag(layout, labels = labels, legend = FALSE, family = "Full"))
  expect_false(grepl("empty boxes", full, fixed = TRUE))
  expect_match(full, "reversed in any font: \"\u05d5\" (U+05D5)", fixed = TRUE)
  expect_match(full, "Devanagari need, in any font: \"\u0915\" (U+0915)", fixed = TRUE)
  expect_identical(glyph_message(plot_metro_dag(layout, labels = labels[1:2], legend = FALSE, family = "Full")),
    character())
  # Characters that the font lacks are named as such.
  expect_identical(glyph_message(plot_metro_dag(layout, labels = labels[1:2], legend = FALSE, family = "Latin")),
    paste("The cairo_pdf() device draws characters that its font lacks as empty boxes: \"\u2081\" (U+2081),",
      "\"\u672a\" (U+672A) and \"\u6765\" (U+6765). Choose a `family` whose font has them, or save as SVG with",
      "svglite or as PNG with ragg."))
  # A title is checked in the font of its theme element.
  titled <- function(family) plot_metro_dag(layout, labels = labels[1:2], legend = FALSE, family = "Full") +
    ggplot2::labs(title = "\u03b1 level") + ggplot2::theme(plot.title = ggplot2::element_text(family = family))
  expect_identical(glyph_message(titled("Full")), character())
  expect_match(glyph_message(titled("Latin")), "lacks as empty boxes: \"\u03b1\" (U+03B1). Choose", fixed = TRUE)
  expect_match(glyph_message(titled("Other")), "cannot check the font for these: \"\u03b1\" (U+03B1).",
    fixed = TRUE)
  expect_match(glyph_message(plot_metro_dag(layout, labels = labels[1:2], legend = FALSE, family = "Latin") +
    ggplot2::labs(title = "\u03b1 level") + ggplot2::theme(plot.title = ggplot2::element_text(family = "Other"))),
    paste("(U+6765); it may draw these as empty boxes too, as metrodag cannot check their font:",
      "\"\u03b1\" (U+03B1)."), fixed = TRUE)
  # Labels are checked in their face, and rank headers in bold.
  calls <- character()
  glyph_message(plot_metro_dag(layout, rank_labels = c("Wave \u2160", "W2", "W3", "W4"), labels = labels[1L],
    legend = FALSE, family = "Full", fontface = "italic"))
  expect_setequal(calls, c("Full 3", "Full 2"))
})

test_that("an export refuses characters that the font lacks, and writes them as drawn on request", {
  skip_if_not_installed("svglite")
  # The font of "Latin" has no character outside Latin-1; others are not known.
  .without_fallback(glyphs = function(codes, family, face = 1L)
    if (family == "Latin") rep(FALSE, length(codes)))
  testthat::local_mocked_bindings(.metro_check_family = function(...) invisible(TRUE), .package = "metrodag")
  figure <- function(label, family = "Latin") plot_metro_dag(.glyph_chain(), labels = c(A = label), legend = FALSE,
    family = family)
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  writeLines("existing", file)
  error <- expect_error(save_metro_dag(file, figure("X\u2081"), width = 120), class = "metrodag_render_error")
  expect_match(conditionMessage(error), paste("^The cairo_pdf\\(\\) device draws characters that its font lacks as",
    "empty boxes: \"\u2081\" \\(U\\+2081\\)\\. Choose a `family` whose font has them"))
  expect_identical(c(error$issues$type, error$issues$severity), c("text_glyph", "error"))
  expect_identical(readLines(file), "existing")
  warning <- expect_warning(save_metro_dag(file, figure("X\u2081"), width = 120, on_error = "warn"),
    class = "metrodag_render_warning")
  expect_match(conditionMessage(warning), paste("1 drawing problem at this size; the figure was drawn as it is",
    "(on_error = \"warn\"). First: The cairo_pdf() device"), fixed = TRUE)
  expect_true(any(grepl("\u2081", readLines(file, warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
  # A character may be drawn well in a font that cannot be checked, and
  # reversed text loses none: both are exported with a warning.
  for (p in list(figure("X\u2081", "Other"), figure("\u05e9\u05dc\u05d5\u05dd")))
    expect_warning(save_metro_dag(file, p, width = 120), class = "metrodag_render_warning")
  # So is any character in a figure that is printed.
  grDevices::pdf(NULL, width = 120 / 25.4, height = 3)
  on.exit(grDevices::dev.off(), add = TRUE)
  .without_conversion_check()
  printed <- NULL
  withCallingHandlers(print(figure("X\u2081", "sans")), warning = function(w) {
    if (inherits(w, "metrodag_render_warning")) printed <<- rbind(printed, w$issues)
    invokeRestart("muffleWarning")
  })
  expect_identical(c(printed$type, printed$severity), c("text_glyph", "warning"))
})

test_that("an export on the base pdf() device refuses only characters that it cannot convert", {
  .without_conversion_check()
  testthat::local_mocked_bindings(.metro_cairo_available = function() FALSE, .package = "metrodag")
  # Whether R says so depends on the platform's iconv(), which may put a
  # similar character or a question mark in place of one that the encoding
  # lacks without a word.
  says <- function(text) {
    failed <- FALSE
    withCallingHandlers(grid::convertWidth(grid::stringWidth(text), "mm"), warning = function(w) {
      failed <<- TRUE
      invokeRestart("muffleWarning")
    })
    failed
  }
  old <- grDevices::pdf.options()$encoding
  on.exit(grDevices::pdf.options(encoding = old), add = TRUE)
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  # A Polish letter is in the second encoding, and a Chinese one in neither.
  for (encoding in c("ISOLatin1", "ISOLatin2")) for (label in c("\u0142", "\u4e2d")) {
    grDevices::pdf.options(encoding = encoding)
    grDevices::pdf(NULL)
    lost <- says(label)
    # Characters that the encoding has are not lost, nor is one in a font
    # that the device does not have, as nothing can be said about it.
    expect_identical(.metro_unconverted(utf8ToInt(label), "sans", 1L), lost, info = paste(encoding, label))
    expect_false(.metro_unconverted(utf8ToInt("\u00e9"), "sans", 1L))
    expect_false(.metro_unconverted(utf8ToInt(label), "No such family", 1L))
    expect_false(.metro_unconverted(integer(), "sans", 1L))
    grDevices::dev.off()
    p <- plot_metro_dag(.glyph_chain(), labels = c(A = label), legend = FALSE)
    issues <- diagnose_metro_dag(p, width = 120)$issues
    expect_identical(issues$severity[issues$type == "text_glyph"], if (lost) "error" else "warning",
      info = paste(encoding, label))
    if (encoding == "ISOLatin2" && label == "\u0142") expect_false(lost)
  }
})

test_that("the font of a text grob is read by the full names of its fields", {
  # gpar() objects have no `$` method, so `$font` matched `fontfamily` or
  # `fontsize` partially: a family gave the face NA, with a warning about
  # NAs from coercion, and a size gave a face.
  read <- function(gp) .metro_grob_text(grid::gTree(children = grid::gList(grid::textGrob("a", gp = gp)),
    gp = grid::gpar(fontfamily = "Outer", fontface = "italic")))
  run <- function(family, face) data.frame(text = "a", family = family, face = face, stringsAsFactors = FALSE)
  expect_no_warning(serif <- read(grid::gpar(fontfamily = "serif")))
  expect_identical(serif, run("serif", 3L))
  expect_identical(read(grid::gpar(fontsize = 8)), run("Outer", 3L))
  expect_identical(read(grid::gpar(fontsize = 8, fontface = "bold")), run("Outer", 2L))
})

test_that("an annotation with a font family of its own is checked in it, without warnings", {
  skip_if_not_installed("svglite")
  layout <- .glyph_chain()
  note <- function(text, family) ggplot2::annotation_custom(grid::textGrob(text, y = grid::unit(0.15, "npc"),
    gp = grid::gpar(fontfamily = family)))
  # Nothing is reported for SVG files from svglite or for PNG files (from
  # ragg where it is installed), and reading the annotation's font does not
  # warn.
  p <- plot_metro_dag(layout, legend = FALSE) + note("Note", "serif")
  for (ext in c(".svg", ".png")) {
    file <- tempfile(fileext = ext)
    expect_no_warning(save_metro_dag(file, p, width = 140, dpi = 72))
    expect_true(file.exists(file))
    unlink(file)
  }
  expect_identical(diagnose_metro_dag(p, width = 140, device = "svg")$issues$type, character())
  # On a device without font fallback, a character that the annotation's font
  # lacks is named, although the font of the labels has it.
  .without_fallback(glyphs = function(codes, family, face = 1L)
    switch(family, Full = rep(TRUE, length(codes)), Latin = rep(FALSE, length(codes)), NULL))
  testthat::local_mocked_bindings(.metro_check_family = function(...) invisible(TRUE), .package = "metrodag")
  p <- plot_metro_dag(layout, labels = c(A = "X\u2081"), legend = FALSE, family = "Full") + note("T\u2081", "Latin")
  report <- diagnose_metro_dag(p, width = 140, device = "svg")
  expect_identical(report$issues$type, "text_glyph")
  expect_match(report$issues$message, "lacks as empty boxes: \"\u2081\" (U+2081). Choose", fixed = TRUE)
})

test_that("Latin-1 text and typographic punctuation do not warn", {
  skip_if_not_installed("svglite")
  .without_fallback()
  labels <- c(A = "Caf\u00e9 au lait", B = "Gr\u00f6\u00dfe in \u00b5g", C = "\u201cRisk\u201d \u2013 score",
    D = "Cost in \u20ac")
  p <- plot_metro_dag(.glyph_chain(), labels = labels, estimand = "Effect of A on D \u2014 adjusted",
    legend = FALSE)
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  expect_no_warning(save_metro_dag(file, p, width = 140))
  expect_identical(.metro_beyond_latin1(c(labels, "\u00ff", "\u0100", NA)), 0x100L)
})

test_that("a device with font fallback does not warn", {
  skip_if_not_installed("svglite")
  p <- plot_metro_dag(.glyph_chain(), labels = c(A = "A\u2080", B = "\u05e9\u05dc\u05d5\u05dd"),
    legend = FALSE)
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  # svglite falls back to other fonts, whatever the platform.
  expect_identical(.metro_device_without_fallback("devSVG"), "")
  expect_no_warning(save_metro_dag(file, p, width = 120))
  .without_fallback("")
  expect_identical(diagnose_metro_dag(p, width = 120, device = "svg")$issues$type, character())
})

test_that("diagnostics list the characters once, from labels, titles, legends and headers", {
  skip_if_not_installed("svglite")
  .without_fallback()
  layout <- .glyph_chain()
  check <- function(plot, code) {
    report <- diagnose_metro_dag(plot, width = 160, device = "svg")
    expect_true(report$ok)
    glyph <- report$issues[report$issues$type == "text_glyph", , drop = FALSE]
    expect_identical(nrow(glyph), 1L)
    expect_identical(glyph$severity, "warning")
    expect_match(glyph$message, sprintf("(U+%04X)", code), fixed = TRUE)
    expect_match(glyph$suggestion, "save as SVG with svglite or as PNG with ragg", ignore.case = TRUE)
    invisible(report)
  }
  check(plot_metro_dag(layout, estimand = "Effect of A\u2081 on D"), 0x2081L)
  check(plot_metro_dag(layout, exposure = "A", style = metro_style(legend_labels = c(exposure = "\u66b4\u9732"))),
    0x66B4L)
  check(plot_metro_dag(layout, node_groups = list("\u0393roup" = "B")), 0x0393L)
  check(plot_metro_dag(layout, rank_labels = c("Wave \u2160", "Wave 2", "Wave 3", "Wave 4")), 0x2160L)
  check(plot_metro_dag(layout) + ggplot2::labs(caption = "\u05e9\u05dc\u05d5\u05dd"), 0x05E9L)
  # A comparison has one warning for the text of all its panels and its legend.
  comparison <- compare_metro_dags(layout, list(First = list(), "Second \u2192" = list(), Third = list()),
    labels = c(A = "A\u2080"))
  report <- check(comparison, 0x2080L)
  expect_match(report$issues$message[report$issues$type == "text_glyph"], "(U+2192)", fixed = TRUE)
})

test_that("a composition checks the titles of plots placed with as_metro_grob()", {
  skip_if_not_installed("svglite")
  skip_if_not_installed("patchwork")
  .without_fallback()
  layout <- .glyph_chain()
  titled <- plot_metro_dag(layout, labels = c(A = "A\u2080"), legend = FALSE) +
    ggplot2::labs(title = "\u672a\u6765")
  other <- plot_metro_dag(layout, legend = FALSE)
  glyphs <- function(plot) {
    report <- diagnose_metro_dag(plot, width = 160, height = 80, device = "svg")
    paste(report$issues$message[report$issues$type == "text_glyph"], collapse = " ")
  }
  # As the help says, patchwork lays out a plot it holds itself, so only its
  # labels and rank headers are checked, not its title.
  plain <- glyphs(patchwork::wrap_plots(titled, other))
  expect_match(plain, "(U+2080)", fixed = TRUE)
  expect_false(grepl("(U+672A)", plain, fixed = TRUE))
  # metrodag lays out a plot placed with as_metro_grob(), and checks its title.
  wrapped <- glyphs(patchwork::wrap_plots(patchwork::wrap_elements(full = as_metro_grob(titled)), other))
  expect_match(wrapped, "(U+2080)", fixed = TRUE)
  expect_match(wrapped, "(U+672A)", fixed = TRUE)
})

test_that("rank headers drawn without the final theme are taken as text of an unknown font", {
  skip_if_not_installed("svglite")
  # The font of "Full" has every character, that of "Latin" none outside
  # Latin-1, and others are not known.
  families <- character()
  .without_fallback(glyphs = function(codes, family, face = 1L) {
    families <<- c(families, family)
    switch(family, Full = rep(TRUE, length(codes)), Latin = rep(FALSE, length(codes)), NULL)
  })
  testthat::local_mocked_bindings(.metro_check_family = function(...) invisible(TRUE), .package = "metrodag")
  layout <- .glyph_chain()
  # ggplot2 draws the headers with the axis text of the plot's final theme,
  # here in "Latin", which lacks the numeral, not in metrodag's family.
  p <- plot_metro_dag(layout, rank_labels = c("Wave \u2160", "W2", "W3", "W4"), legend = FALSE, family = "Full") +
    ggplot2::theme(axis.text.x.top = ggplot2::element_text(family = "Latin"))
  lacks <- "lacks as empty boxes: \"\u2160\" (U+2160). Choose"
  unknown <- "cannot check the font for these: \"\u2160\" (U+2160). Choose"
  glyphs <- function(plot, width = 160, height = NULL) {
    report <- diagnose_metro_dag(plot, width = width, height = height, device = "svg")
    report$issues$message[report$issues$type == "text_glyph"]
  }
  # metrodag lays out the plot, and so knows its final theme.
  expect_match(glyphs(p), lacks, fixed = TRUE)
  # A bare ggplotGrob(), which gridExtra and cowplot draw, holds the panel
  # without that theme: the headers are taken as text of an unknown font
  # (family ""), not as text in metrodag's family.
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  svglite::svglite(file, width = 7, height = 3)
  families <- warnings <- character()
  tryCatch(withCallingHandlers(grid::grid.draw(ggplot2::ggplotGrob(p)), metrodag_render_warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }), finally = grDevices::dev.off())
  expect_length(warnings, 1L)
  expect_match(warnings, unknown, fixed = TRUE)
  expect_identical(families, "")
  # So does patchwork, unless the plot is placed with as_metro_grob().
  skip_if_not_installed("patchwork")
  other <- plot_metro_dag(layout, legend = FALSE, family = "Full")
  expect_match(glyphs(patchwork::wrap_plots(p, other), 200, 80), unknown, fixed = TRUE)
  expect_match(glyphs(patchwork::wrap_plots(patchwork::wrap_elements(full = as_metro_grob(p)), other), 200, 80),
    lacks, fixed = TRUE)
})

test_that("the base pdf() device reports text outside Latin-1", {
  # The device test is not replaced here: pdf() has no font fallback on any
  # platform. Its encoding here is Latin-1, the default on Linux, in which no
  # platform converts the subscript, and R may warn about it.
  .without_conversion_check()
  p <- plot_metro_dag(.glyph_chain(), labels = c(A = "A\u2080"), legend = FALSE)
  grDevices::pdf(NULL, width = 7, height = 3, encoding = "ISOLatin1")
  on.exit(grDevices::dev.off(), add = TRUE)
  warnings <- list()
  withCallingHandlers(print(p), warning = function(w) {
    warnings[[length(warnings) + 1L]] <<- w
    invokeRestart("muffleWarning")
  })
  ours <- Filter(function(w) inherits(w, "metrodag_render_warning"), warnings)
  expect_length(ours, 1L)
  expect_identical(ours[[1L]]$issues$type, "text_glyph")
  expect_match(conditionMessage(ours[[1L]]), paste("The pdf() device draws characters outside its single-byte",
    "encoding as dots or similar characters: \"\u2080\" (U+2080)."), fixed = TRUE)
  expect_no_warning(print(plot_metro_dag(.glyph_chain(), labels = c(A = "\u00c9tude"), legend = FALSE)))
})

test_that("a knitr chunk is checked for the devices that it names", {
  skip_if_not_installed("knitr")
  skip_if_not(capabilities("tiff") && capabilities("jpeg"), "R cannot write TIFF and JPEG files")
  directory <- tempfile()
  dir.create(directory)
  options <- knitr::opts_chunk$get()
  previous <- ggplot2::last_plot()
  on.exit({
    knitr::opts_chunk$set(options)
    ggplot2::set_last_plot(previous)
    unlink(directory, recursive = TRUE)
  }, add = TRUE)
  knitr::opts_chunk$set(fig.path = paste0(directory, "/plot-"))
  .without_conversion_check()
  p <- plot_metro_dag(.glyph_chain(), labels = c(A = "A\u2080"), legend = FALSE)
  file <- file.path(directory, "saved.pdf")
  env <- environment()
  # The output of a chunk shows the warnings given while it runs, wrapped at
  # spaces. R's own warnings about the subscript, given where pdf() cannot
  # encode it, as on Linux, name it by its code point too, so the check looks
  # for a word of metrodag's warning. R's warnings while knitr writes a PDF
  # figure, after the chunk has run, are not checked.
  knit <- function(...) suppressWarnings(paste(knitr::knit(text = c(...), envir = env, quiet = TRUE),
    collapse = "\n"))
  ours <- "single-byte"
  # knitr draws these chunks on pdf(NULL), and their figures with tiff() and
  # jpeg(), bitmap devices, which are not checked.
  expect_false(grepl(ours, knit("```{r, dev = 'tiff'}", "p", "```"), fixed = TRUE))
  expect_false(grepl(ours, knit("```{r, dev = 'jpeg'}", "p", "```"), fixed = TRUE))
  # The base pdf() device is checked, whether it is the chunk's device or one
  # that the chunk opens with a file.
  expect_match(knit("```{r, dev = 'pdf'}", "p", "```"), ours, fixed = TRUE)
  expect_match(knit("```{r, dev = c('png', 'pdf')}", "p", "```"), ours, fixed = TRUE)
  expect_match(knit("```{r, dev = 'tiff'}", "grDevices::pdf(file)", "print(p)", "invisible(grDevices::dev.off())",
    "```"), ours, fixed = TRUE)
  # From knitr 1.53, a chunk for PNG and PDF is recorded on its png() device.
  # Any version of knitr draws this chunk for PDF on a png() device that
  # records. One that does not writes a PNG of its own, which is not checked.
  picture <- file.path(directory, "saved.png")
  on_png <- function(...) knit("```{r, dev = 'pdf'}", "grDevices::png(picture)", ..., "print(p)",
    "invisible(grDevices::dev.off())", "```")
  expect_match(on_png("grDevices::dev.control('enable')"), ours, fixed = TRUE)
  expect_false(grepl(ours, on_png(), fixed = TRUE))
})

test_that("the devices without font fallback are the base ones and Cairo ones without Pango", {
  expect_identical(.metro_device_without_fallback("pdf"), "pdf")
  expect_identical(.metro_device_without_fallback("postscript"), "postscript")
  for (device in c("devSVG", "agg_png", "png", "windows", "quartz", "RStudioGD", "null device"))
    expect_identical(.metro_device_without_fallback(device), "", info = device)
  for (pango in c(TRUE, FALSE)) testthat::with_mocked_bindings({
    for (device in c("cairo_pdf", "cairo_ps", "svg"))
      expect_identical(.metro_device_without_fallback(device), if (pango) "" else device, info = device)
    # Of the devices of a knitr chunk, a base one is named first.
    expect_identical(.metro_device_without_fallback(c("png", "cairo_ps", "pdf")), "pdf")
  }, .metro_cairo_pango = function() pango, .package = "metrodag")
  # Pango is what gives Cairo fallback fonts. grSoftVersion() names FreeType
  # under "cairoFT" only when Cairo uses it without Pango, as on macOS, where
  # Cairo has no fallback.
  version <- grDevices::grSoftVersion()
  expect_identical(.metro_cairo_pango(), nzchar(version[["pango"]]))
  if (nzchar(version[["cairoFT"]])) expect_false(.metro_cairo_pango())
  # R for Windows builds Cairo without Pango.
  if (.Platform$OS.type == "windows" && .metro_cairo_available())
    expect_false(.metro_cairo_pango())
  # The punctuation that is not reported is what code page 1252 adds to
  # Latin-1.
  bytes <- as.raw(c(0x80, 0x82:0x8C, 0x8E, 0x91:0x9C, 0x9E, 0x9F))
  text <- iconv(rawToChar(bytes), "CP1252", "UTF-8")
  skip_if(is.na(text), "iconv cannot convert from CP1252")
  expect_setequal(utf8ToInt(text), .metro_cp1252_extra)
})

test_that("only static fonts installed in Windows are checked", {
  # Rows as systemfonts::system_fonts() lists them on Windows.
  folders <- c("C:\\WINDOWS/Fonts", "C:\\Users\\me\\AppData\\Local/Microsoft/Windows/Fonts")
  user <- "C:\\Users\\me\\AppData\\Local\\Microsoft\\Windows\\Fonts\\"
  fonts <- data.frame(path = c("C:\\WINDOWS\\Fonts\\arial.ttf", "C:\\WINDOWS\\Fonts\\msyh.ttc",
    "C:\\WINDOWS\\Fonts\\msyh.ttc", paste0(user, "FiraSans-Regular.ttf"), "C:\\WINDOWS\\Fonts\\SegUIVar.ttf",
    paste0(user, "Montserrat-Regular.ttf"), paste0(user, "Montserrat-VariableFont_wght.ttf"),
    "C:\\project\\fonts\\DejaVuSans.ttf"), index = c(0L, 0L, 1L, 0L, 0L, 0L, 0L, 0L),
    family = c("Arial", "Microsoft YaHei", "Microsoft YaHei UI", "Fira Sans", "Segoe UI Variable", "Montserrat",
      "Montserrat", "DejaVu Sans"), variable = c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, TRUE, FALSE),
    stringsAsFactors = FALSE)
  static <- function(font, listed = fonts) .metro_static_windows_font(font, listed, folders)
  # Static fonts in the system's or the user's font folder count, each font
  # of a collection by itself.
  expect_identical(static(fonts[1:4, ]), rep(TRUE, 4L))
  # A variable font does not count, as Windows knows it only by the names of
  # its instances, nor does any font of a family that has one, which Windows
  # may draw instead.
  expect_identical(static(fonts[5:7, ]), rep(FALSE, 3L))
  # Windows does not know the fonts that systemfonts adds itself, such as
  # those in a project's fonts folder.
  expect_false(static(fonts[8, ]))
  # Paths match whatever their case and slashes. A font that systemfonts does
  # not list does not count, nor does any font when systemfonts does not say
  # which fonts are variable.
  expect_true(static(data.frame(path = "c:/windows/fonts/ARIAL.TTF", index = 0L, family = "arial")))
  expect_false(static(data.frame(path = "C:\\WINDOWS\\Fonts\\times.ttf", index = 0L, family = "Times New Roman")))
  expect_false(static(fonts[1L, ], fonts[c("path", "index", "family")]))
})

# The tests below use the fonts of Windows. There, without Pango, Cairo draws
# a family in the font that Windows finds for it, as reading the fonts
# embedded in cairo_pdf() files showed. The fonts are measured on the device.
.open_cairo_pdf <- function() {
  file <- tempfile(fileext = ".pdf")
  grDevices::cairo_pdf(file)
  list(device = grDevices::dev.cur(), file = file)
}

.close_device <- function(open) {
  grDevices::dev.off(open$device)
  unlink(open$file)
}

.skip_unless_windows_cairo <- function() {
  skip_if_not_installed("systemfonts")
  skip_if_not(.Platform$OS.type == "windows" && .metro_cairo_available() && !.metro_cairo_pango(),
    "the fonts that Cairo draws are checked only on Windows")
}

test_that("on Windows, the fonts that Cairo draws are checked with systemfonts", {
  skip_if_not_installed("systemfonts")
  if (.Platform$OS.type != "windows") {
    # Elsewhere Cairo finds fonts with fontconfig, which is not checked.
    expect_null(.metro_font_glyphs(0x2081L, "sans"))
    skip("Cairo draws the fonts that systemfonts finds only on Windows")
  }
  .skip_unless_windows_cairo()
  skip_if_not(all(c("Arial", "Times New Roman", "Microsoft YaHei") %in% systemfonts::system_fonts()$family),
    "Arial, Times New Roman and Microsoft YaHei are not installed")
  # The fonts are measured only on the Cairo device that draws the text.
  grDevices::pdf(NULL)
  expect_null(.metro_font_glyphs(0x2081L, "sans"))
  grDevices::dev.off()
  open <- .open_cairo_pdf()
  on.exit(.close_device(open), add = TRUE)
  # Arial, the font of "sans", lacks subscript digits and Chinese, and has
  # Greek and Hebrew letters, in every face.
  for (face in 1:4) expect_identical(.metro_font_glyphs(c(0x2081L, 0x672AL, 0x03B1L, 0x05E9L), "sans", face),
    c(FALSE, FALSE, TRUE, TRUE), info = face)
  # Times New Roman, the font of "serif", has subscript digits.
  expect_true(.metro_font_glyphs(0x2081L, "serif"))
  # Microsoft YaHei has no italic font; Cairo slants its regular one.
  expect_true(.metro_font_glyphs(0x672AL, "Microsoft YaHei", 3L))
  # The font of these is chosen by the system, or by the device.
  for (family in c("mono", "Times", "No such font family", ""))
    expect_null(.metro_font_glyphs(0x2081L, family), info = family)
})

test_that("on Windows, a font is checked only if the device draws it", {
  .skip_unless_windows_cairo()
  skip_if_not(all(c("Arial", "Times New Roman") %in% systemfonts::system_fonts()$family),
    "Arial and Times New Roman are not installed")
  open <- .open_cairo_pdf()
  on.exit(.close_device(open), add = TRUE)
  # As if the device drew every family in Arial, as Cairo draws a family that
  # Windows does not find: Times New Roman has subscript digits, but is not
  # what the device draws.
  arial <- systemfonts::font_info(family = "Arial")
  testthat::local_mocked_bindings(.metro_device_advances = function(...) .metro_font_advances(arial$path,
    arial$index), .package = "metrodag")
  expect_null(.metro_font_glyphs(0x2081L, "serif"))
  expect_identical(.metro_font_glyphs(c(0x2081L, 0x03B1L), "sans"), c(FALSE, TRUE))
})

test_that("on Windows, families that Cairo draws in another font are not checked", {
  .skip_unless_windows_cairo()
  open <- .open_cairo_pdf()
  on.exit(.close_device(open), add = TRUE)
  # Windows knows the variable fonts of Windows 11 only by the names of their
  # instances, such as "Segoe UI Variable Text", and Office's "Cooper Black"
  # as a weight of "Cooper". Cairo draws these families in Arial, which lacks
  # subscript digits.
  families <- intersect(c("Segoe UI Variable", "Sitka", "Cooper Black"), systemfonts::system_fonts()$family)
  for (family in families) for (face in 1:4)
    expect_null(.metro_font_glyphs(0x2081L, family, face), info = paste(family, face))
  # Nor does Windows know the fonts that systemfonts adds itself, such as
  # those in a project's fonts folder.
  unfont <- system.file("unfont.ttf", package = "systemfonts")
  skip_if_not(nzchar(unfont) && all(c("add_fonts", "clear_local_fonts", "scan_local_fonts") %in%
    getNamespaceExports("systemfonts")), "systemfonts cannot add fonts")
  systemfonts::add_fonts(unfont)
  on.exit({
    suppressMessages(systemfonts::clear_local_fonts())
    systemfonts::scan_local_fonts()
  }, add = TRUE)
  family <- systemfonts::font_info(path = unfont)$family
  expect_identical(systemfonts::font_info(family = family)$family, family)
  expect_null(.metro_font_glyphs(0x41L, family))
})

test_that("a figure in a family that Cairo draws in another font still warns", {
  .skip_unless_windows_cairo()
  family <- intersect(c("Segoe UI Variable", "Sitka", "Cooper Black"), systemfonts::system_fonts()$family)
  skip_if_not(length(family) > 0L, "no family that Cairo draws in another font is installed")
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  p <- plot_metro_dag(.glyph_chain(), labels = c(A = "X\u2081"), legend = FALSE, family = family[1L])
  warning <- expect_warning(save_metro_dag(file, p, width = 140), class = "metrodag_render_warning")
  expect_match(conditionMessage(warning), "cannot check the font for these: \"\u2081\" (U+2081).", fixed = TRUE)
})

test_that("a figure in a font that has its characters exports without the warning", {
  skip_if_not_installed("systemfonts")
  skip_if_not(.Platform$OS.type == "windows" && .metro_cairo_available() && !.metro_cairo_pango(),
    "the fonts that Cairo draws are checked only on Windows")
  skip_if_not("Microsoft YaHei" %in% systemfonts::system_fonts()$family, "Microsoft YaHei is not installed")
  layout <- .glyph_chain()
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  chinese <- plot_metro_dag(layout, labels = c(B = "\u672a\u6765"), legend = FALSE, family = "Microsoft YaHei")
  expect_no_warning(save_metro_dag(file, chinese, width = 140))
  # Arial lacks them, so the export stops.
  arial <- plot_metro_dag(layout, labels = c(B = "\u672a\u6765"), legend = FALSE)
  error <- expect_error(save_metro_dag(file, arial, width = 140), class = "metrodag_render_error")
  expect_match(conditionMessage(error), paste("The cairo_pdf() device draws characters that its font lacks as",
    "empty boxes: \"\u672a\" (U+672A) and \"\u6765\" (U+6765)."), fixed = TRUE)
})
