# Devices without font fallback draw text outside Latin-1 wrongly, without a
# message: the base pdf() and postscript() convert it to a single-byte
# encoding, and the Cairo devices of an R without Pango (R for Windows and
# macOS) draw a character that their font lacks as an empty box and do not
# shape text. Figures drawn on them warn about such text. The device test is
# replaced here so that the warning can be checked on every platform; svglite
# draws the files, as it needs no fonts for these characters to be measured
# without warnings.

.glyph_chain <- .test_once(function() layout_metro_dag(metrodag_examples("chain")))

.without_fallback <- function(device = "cairo_pdf", env = parent.frame())
  testthat::local_mocked_bindings(.metro_device_without_fallback = function(...) device,
    .package = "metrodag", .env = env)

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
  glyph_issue <- function(device, labels, cairo = TRUE) {
    testthat::local_mocked_bindings(.metro_device_without_fallback = function(...) device,
      .metro_cairo_available = function() cairo, .package = "metrodag")
    report <- diagnose_metro_dag(plot_metro_dag(layout, labels = labels, legend = FALSE), width = 160,
      device = "svg")
    as.list(report$issues[report$issues$type == "text_glyph", c("message", "suggestion")])
  }
  # The base devices draw every such character as a dot or a similar one.
  base <- glyph_issue("pdf", c(A = "X\u2081", B = "\u672a\u6765"))
  expect_match(base$message, paste("The pdf() device draws characters outside its single-byte encoding as",
    "dots or similar characters: \"\u2081\" (U+2081), \"\u672a\" (U+672A) and \"\u6765\" (U+6765)."),
    fixed = TRUE)
  remedy <- paste("Save with save_metro_dag(), which uses Cairo, or as SVG with svglite or as PNG with ragg;",
    "in R Markdown, use a device such as \"ragg_png\" or \"svglite\".")
  expect_match(base$message, remedy, fixed = TRUE)
  expect_identical(base$suggestion, remedy)
  # Without Cairo, save_metro_dag() would use the same device.
  expect_false(grepl("save_metro_dag", glyph_issue("postscript", c(A = "X\u2081"), cairo = FALSE)$message,
    fixed = TRUE))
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

test_that("the base pdf() device reports text outside Latin-1", {
  # The device test is not replaced here: pdf() has no font fallback on any
  # platform. It also warns about each character it cannot encode.
  p <- plot_metro_dag(.glyph_chain(), labels = c(A = "A\u2080"), legend = FALSE)
  grDevices::pdf(NULL, width = 7, height = 3)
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
  p <- plot_metro_dag(.glyph_chain(), labels = c(A = "A\u2080"), legend = FALSE)
  file <- file.path(directory, "saved.pdf")
  env <- environment()
  knit <- function(...) paste(knitr::knit(text = c(...), envir = env, quiet = TRUE), collapse = "\n")
  # knitr draws these chunks on pdf(NULL), and their figures with tiff() and
  # jpeg(), bitmap devices, which are not checked.
  expect_false(grepl("(U+2080)", knit("```{r, dev = 'tiff'}", "p", "```"), fixed = TRUE))
  expect_false(grepl("(U+2080)", knit("```{r, dev = 'jpeg'}", "p", "```"), fixed = TRUE))
  # The base pdf() device is checked, whether it is the chunk's device or one
  # that the chunk opens with a file.
  expect_match(knit("```{r, dev = 'pdf'}", "p", "```"), "(U+2080)", fixed = TRUE)
  expect_match(knit("```{r, dev = c('png', 'pdf')}", "p", "```"), "(U+2080)", fixed = TRUE)
  expect_match(knit("```{r, dev = 'tiff'}", "grDevices::pdf(file)", "print(p)", "invisible(grDevices::dev.off())",
    "```"), "(U+2080)", fixed = TRUE)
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
