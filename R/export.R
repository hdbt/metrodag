.metro_cairo_available <- function() {
  # Compile-time support can be TRUE when runtime libraries are absent (macOS
  # without XQuartz). A failed capability probe should select the PDF fallback.
  tryCatch(isTRUE(capabilities("cairo")) &&
      isTRUE(nzchar(grDevices::grSoftVersion()[["cairo"]])),
    warning = function(w) FALSE, error = function(e) FALSE)
}

# svglite writes text as <text> elements; grDevices::svg() draws every glyph
# as an outline, which cannot be edited or searched.
.metro_svglite_available <- function() requireNamespace("svglite", quietly = TRUE)

# Whether R's Cairo devices draw text with Pango, as on most Linux systems.
# Pango takes a character that the requested font lacks from another font,
# and shapes right-to-left text. Without Pango, as in R for Windows and
# macOS, Cairo draws each string in the one font that it matched for the
# family. grSoftVersion() reports "cairoFT" only when Cairo uses FreeType
# without Pango, so that entry does not show fallback.
.metro_cairo_pango <- function()
  isTRUE(tryCatch(nzchar(grDevices::grSoftVersion()[["pango"]]), error = function(e) FALSE))

# The name of the device `device` (by default the current one) if it has no
# font fallback, and "" otherwise. These are the base pdf() and postscript()
# devices, which convert text to a single-byte encoding, and the Cairo
# devices cairo_pdf(), cairo_ps() and svg() of an R whose Cairo does not use
# Pango, which draw each character from the requested font alone and do not
# shape text. Cairo bitmaps share their names with other bitmap devices, so
# they are not detected. `device` may name several devices, as for a knitr
# chunk; then a base device is named first. Tests replace this function to
# check the warning about such text on any platform.
.metro_device_without_fallback <- function(device = .metro_current_device()) {
  base <- intersect(device, c("pdf", "postscript"))
  if (length(base)) return(base[1L])
  cairo <- intersect(device, c("cairo_pdf", "cairo_ps", "svg"))
  if (length(cairo) && !.metro_cairo_pango()) cairo[1L] else ""
}

# The name of the current device. knitr records a chunk on one device and
# then draws the recorded figure on each device that the chunk's option
# `dev` names. It records on pdf(NULL), or on a device such as png() or
# svglite() if the chunk names that one alone or, from knitr 1.53, first. So
# while knitr records a chunk, all the chunk's devices are returned instead.
# A device that the chunk itself opens with a file, such as one opened by
# ggsave(), does not record and is returned as itself.
.metro_current_device <- function() {
  current <- grDevices::dev.cur()
  name <- names(current)
  if (!isTRUE(getOption("knitr.in.progress")) || !requireNamespace("knitr", quietly = TRUE)) return(name)
  # A PDF device without a file is knitr's even before its first page.
  null_pdf <- identical(name, "pdf") &&
    is.null(attr(get(".Devices", envir = baseenv())[[current]], "filepath"))
  if (!null_pdf && !.metro_device_records()) return(name)
  devices <- knitr::opts_current$get("dev")
  if (is.character(devices) && length(devices)) devices else name
}

# Whether the current device has begun a page and records what is drawn on
# it, to be drawn again. A device that writes a file records only if
# dev.control() tells it to.
.metro_device_records <- function()
  grDevices::dev.cur() > 1L && !is.null(grDevices::recordPlot()[[1L]])

# The characters that Windows code page 1252 adds to Latin-1: typographic
# punctuation such as dashes and curly quotes, the euro sign and a few
# letters. Common text fonts have them, as does the encoding of the base
# pdf() device on Windows, so they are not reported.
.metro_cp1252_extra <- c(0x152L, 0x153L, 0x160L, 0x161L, 0x178L, 0x17DL, 0x17EL, 0x192L, 0x2C6L,
  0x2DCL, 0x2013L, 0x2014L, 0x2018L, 0x2019L, 0x201AL, 0x201CL, 0x201DL, 0x201EL, 0x2020L, 0x2021L,
  0x2022L, 0x2026L, 0x2030L, 0x2039L, 0x203AL, 0x20ACL, 0x2122L)

# The code points of `text` outside Latin-1 (above 255), other than those
# above, in increasing order.
.metro_beyond_latin1 <- function(text) {
  text <- as.character(text)
  codes <- unlist(lapply(enc2utf8(text[!is.na(text)]), utf8ToInt), use.names = FALSE)
  codes <- codes[!is.na(codes) & codes > 255L & !codes %in% .metro_cp1252_extra]
  sort(unique(as.integer(codes)))
}

# The Unicode blocks of right-to-left scripts: Hebrew, Arabic, Syriac,
# Thaana, N'Ko and others, with their presentation forms, as rows of first
# and last code points.
.metro_rtl_blocks <- matrix(c(0x0590L, 0x08FFL, 0xFB1DL, 0xFDFFL, 0xFE70L, 0xFEFCL,
  0x10800L, 0x10FFFL, 0x1E800L, 0x1EFFFL), ncol = 2L, byrow = TRUE)

# The Unicode blocks whose characters need no shaping, so that a device
# without it draws them correctly, one glyph per character from left to
# right, when its font has them: Latin, Greek, Cyrillic, Armenian and
# Georgian letters, spaces and punctuation, subscripts and superscripts,
# currency, arrows, mathematical and other symbols, and Chinese, Japanese and
# Korean characters. Other characters, such as combining marks and the
# letters of Devanagari or Thai, need a device to join, reorder or place them.
.metro_unshaped_blocks <- matrix(c(0x0100L, 0x02FFL, 0x0370L, 0x0482L, 0x048AL, 0x058FL,
  0x10A0L, 0x10FFL, 0x1E00L, 0x1FFFL, 0x2000L, 0x200AL, 0x2010L, 0x2027L, 0x202FL, 0x205FL,
  0x2070L, 0x20CFL, 0x2100L, 0x2BFFL, 0x2E80L, 0x9FFFL, 0xAC00L, 0xD7A3L, 0xF900L, 0xFAFFL,
  0xFF01L, 0xFFEFL, 0x1D400L, 0x1D7FFL, 0x20000L, 0x3FFFFL), ncol = 2L, byrow = TRUE)

# Whether each code point of `codes` lies in one of the blocks `blocks`.
.metro_in_blocks <- function(codes, blocks)
  vapply(codes, function(code) any(code >= blocks[, 1L] & code <= blocks[, 2L]), logical(1))

# The font folders of Windows: the system's and the user's.
.metro_windows_font_folders <- function()
  c(file.path(Sys.getenv("WINDIR"), "Fonts"),
    file.path(Sys.getenv("LOCALAPPDATA"), "Microsoft", "Windows", "Fonts"))

# Whether each font of `font`, rows of systemfonts::system_fonts() or
# font_info(), is a static font installed in Windows: its file is in one of
# the font folders `folders`, and by the rows of systemfonts::system_fonts()
# `fonts`, neither it nor any font of its family is variable. Windows does
# not know the fonts that systemfonts adds itself, such as those in a
# project's fonts folder, and knows a variable font only by the names of its
# instances, such as "Segoe UI Variable Text" for the family "Segoe UI
# Variable". Tests pass their own `fonts` and `folders`.
.metro_static_windows_font <- function(font, fonts = systemfonts::system_fonts(),
  folders = .metro_windows_font_folders()) {
  key <- function(path) tolower(sub("/+$", "", gsub("\\", "/", as.character(path), fixed = TRUE)))
  paths <- key(fonts$path)
  families <- tolower(fonts$family)
  variable <- if (is.logical(fonts$variable)) fonts$variable else rep(NA, length(paths))
  vapply(seq_along(font$path), function(i) {
    path <- key(font$path[i])
    own <- !is.na(paths) & paths == path & fonts$index %in% font$index[i]
    family <- !is.na(families) & families == tolower(font$family[i])
    isTRUE(dirname(path) %in% key(folders)) && any(own) && all(variable[own | family] %in% FALSE)
  }, logical(1))
}

# The letters whose advances tell fonts apart (.metro_font_glyphs()).
.metro_probe_text <- c(letters, LETTERS)

# The advances of the letters .metro_probe_text on the current device, in
# big points, in the family `family` and the face `face` at 1000 points.
# Tests replace this function to check .metro_font_glyphs() on any device.
.metro_device_advances <- function(family, face) {
  grid::pushViewport(grid::viewport(gp = grid::gpar(fontfamily = family, fontface = face, fontsize = 1000,
    cex = 1)))
  on.exit(grid::popViewport())
  grid::convertWidth(grid::stringWidth(.metro_probe_text), "bigpts", valueOnly = TRUE)
}

# The advances of the letters .metro_probe_text in the font file `path` and
# face `index`, in big points at 1000 points, kept for the session, as
# systemfonts::glyph_info() takes a while.
.metro_font_advance_cache <- new.env(parent = emptyenv())
.metro_font_advances <- function(path, index) {
  key <- paste(path, index)
  if (is.null(.metro_font_advance_cache[[key]])) assign(key, systemfonts::glyph_info(.metro_probe_text,
    path = path, index = index, size = 1000, res = 72)$x_advance, envir = .metro_font_advance_cache)
  .metro_font_advance_cache[[key]]
}

# Whether the font in which the current device draws text of the family
# `family` and the face `face` (1 to 4) has the characters `codes`: a
# logical vector, or NULL where that is not known. Only the Cairo devices of
# R for Windows are checked, with the optional systemfonts package. Without
# Pango, Cairo draws each string in the one font that Windows finds for the
# family and the face, or in Arial where Windows finds no such family, as
# reading the fonts embedded in cairo_pdf() files showed with R 4.5 and
# Cairo 1.18. "sans" and "serif" are Arial and Times New Roman. Windows does
# not find every family that systemfonts lists, such as "Cooper Black",
# which it knows as a weight of "Cooper", and may choose a font of a family
# for a face that systemfonts would not, such as the Black font of Roboto
# for bold. So a font that systemfonts lists for the family counts only if
# it is a static font installed in Windows (.metro_static_windows_font()) and
# the device draws text of the family and the face with its advances: those
# of the letters agree to 1% of the font size. Fonts differ in some of these
# by far more, unless one copies the metrics of another, as Liberation Sans
# copies those of Arial, or all are one width, as in a monospaced family;
# each font that counts must have a character. Elsewhere, and where R's
# Cairo uses FreeType, Cairo finds fonts with fontconfig, which was not
# compared with systemfonts. Tests replace this function to check the
# warning with the fonts of any system.
.metro_font_glyphs <- function(codes, family, face = 1L) {
  # grSoftVersion() names FreeType under "cairoFT" when R's Cairo uses it.
  freetype <- tryCatch(nzchar(grDevices::grSoftVersion()[["cairoFT"]]), error = function(e) NA)
  if (.Platform$OS.type != "windows" || !isFALSE(freetype) || !isTRUE(face %in% 1:4) ||
      !is.character(family) || length(family) != 1L || is.na(family) || !nzchar(family) ||
      !names(grDevices::dev.cur()) %in% c("cairo_pdf", "cairo_ps", "svg") ||
      !requireNamespace("systemfonts", quietly = TRUE)) return(NULL)
  name <- switch(family, sans = "Arial", serif = "Times New Roman", family)
  tryCatch({
    fonts <- systemfonts::system_fonts()
    members <- which(tolower(fonts$family) == tolower(name))
    members <- members[.metro_static_windows_font(list(path = fonts$path[members], index = fonts$index[members],
      family = fonts$family[members]), fonts)]
    if (!length(members)) return(NULL)
    drawn <- .metro_device_advances(family, face)
    has <- NULL
    for (i in members) {
      advance <- .metro_font_advances(fonts$path[i], fonts$index[i])
      if (length(advance) != length(drawn) || !isTRUE(all(abs(advance - drawn) <= 10))) next
      found <- systemfonts::glyph_info(intToUtf8(codes, multiple = TRUE), path = fonts$path[i],
        index = fonts$index[i])$index != 0L
      has <- if (is.null(has)) found else has & found
    }
    has
  }, error = function(e) NULL)
}

# The characters of the text runs `runs` (.metro_text_runs()) that the
# current device may draw wrongly, as a list of the device's name (from
# .metro_device_without_fallback()) and the code points outside Latin-1, by
# what the device does with them. The base devices draw each of them as a
# dot or a similar character (`encoding`). Cairo devices without Pango draw
# right-to-left text reversed (`rtl`) and do not join, reorder or place the
# characters of other scripts that need it (`shaped`), whatever the font. Of
# the characters that need no shaping, they draw those that the font of
# their text lacks as empty boxes (`lacks`); where that font is not known
# (.metro_font_glyphs()), the characters are reported as `unknown`. NULL
# when there is nothing to report. Code points already reported to `state`,
# which collects the drawing problems of a figure, are left out, so that a
# comparison reports its shared text once.
.metro_missing_glyphs <- function(runs, state = NULL) {
  device <- .metro_device_without_fallback()
  if (!nzchar(device)) return(NULL)
  codes <- .metro_beyond_latin1(runs$text)
  if (!is.null(state)) codes <- setdiff(codes, state$glyphs)
  if (!length(codes)) return(NULL)
  found <- if (device %in% c("pdf", "postscript")) list(encoding = codes) else {
    rtl <- .metro_in_blocks(codes, .metro_rtl_blocks)
    unshaped <- codes[.metro_in_blocks(codes, .metro_unshaped_blocks)]
    # A character is drawn well only if the fonts of all its text have it.
    lacks <- doubt <- fine <- integer()
    for (group in split(runs, list(runs$family, runs$face), drop = TRUE)) {
      mine <- intersect(unshaped, .metro_beyond_latin1(group$text))
      if (!length(mine)) next
      has <- .metro_font_glyphs(mine, group$family[1L], group$face[1L])
      if (is.null(has)) doubt <- c(doubt, mine) else {
        lacks <- c(lacks, mine[!has])
        fine <- c(fine, mine[has])
      }
    }
    fine <- setdiff(fine, c(lacks, doubt))
    list(lacks = intersect(unshaped, lacks), unknown = setdiff(unshaped, c(lacks, fine)), rtl = codes[rtl],
      shaped = setdiff(codes[!rtl], unshaped))
  }
  reported <- unlist(found, use.names = FALSE)
  if (!length(reported)) return(NULL)
  if (!is.null(state)) state$glyphs <- c(state$glyphs, reported)
  c(list(device = device), found)
}

# Whether the current device loses a character of `found`, from
# .metro_missing_glyphs() for the text runs `runs`, for certain, so that an
# export stops: a character that the font lacks, or one that a base device
# cannot convert to its encoding (.metro_unconverted()). It is not certain
# for a character whose font could not be checked, nor for one that a base
# device converts: under another encoding than Latin-1, or in a CID-keyed
# family such as "Japan1", it draws the character itself. Text that is
# reversed or not joined loses no character.
.metro_loses_glyphs <- function(found, runs) length(found$lacks) > 0L ||
  (length(found$encoding) > 0L && names(grDevices::dev.cur()) %in% c("pdf", "postscript") &&
    any(vapply(split(runs, list(runs$family, runs$face), drop = TRUE), function(group)
      .metro_unconverted(intersect(found$encoding, .metro_beyond_latin1(group$text)), group$family[1L],
        group$face[1L]), logical(1))))

# Whether the current device, a base pdf() or postscript(), says that it
# cannot convert one of the characters `codes` in the font of the family
# `family` and the face `face`. It then draws a dot in its place, and warns
# as soon as it measures the character, or stops where R is told to
# (_R_CHECK_MBCS_CONVERSION_FAILURE_). A font in which it does not measure
# "M" without a warning says nothing about the characters.
.metro_unconverted <- function(codes, family, face) {
  if (!length(codes)) return(FALSE)
  fails <- function(text) {
    failed <- FALSE
    tryCatch(withCallingHandlers(grid::convertWidth(grid::stringWidth(text), "mm"), warning = function(w) {
      failed <<- TRUE
      invokeRestart("muffleWarning")
    }), error = function(e) failed <<- TRUE)
    failed
  }
  grid::pushViewport(grid::viewport(gp = grid::gpar(fontfamily = family, fontface = face)))
  on.exit(grid::popViewport())
  !fails("M") && any(vapply(intToUtf8(codes, multiple = TRUE), fails, logical(1)))
}

# What a device without font fallback does with each kind of character of
# .metro_missing_glyphs().
.metro_glyph_problems <- c(
  encoding = "draws characters outside its single-byte encoding as dots or similar characters",
  lacks = "draws characters that its font lacks as empty boxes",
  unknown = paste("draws characters that its font lacks as empty boxes, and metrodag cannot check the",
    "font for these"),
  rtl = "draws right-to-left text, such as Hebrew or Arabic, reversed in any font",
  shaped = paste("may not join or reorder letters, or place marks, as scripts such as Devanagari need, in",
    "any font"))

# The message and the suggestion for `found`, from .metro_missing_glyphs():
# what the device does with the characters, and what draws them correctly.
.metro_glyph_message <- function(found) {
  kinds <- intersect(names(.metro_glyph_problems), names(found)[lengths(found) > 0L])
  problems <- .metro_glyph_problems
  if ("lacks" %in% kinds)
    problems[["unknown"]] <- "may draw these as empty boxes too, as metrodag cannot check their font"
  problem <- paste(vapply(kinds, function(kind) sprintf("%s: %s", problems[[kind]],
    .metro_quote_list(sprintf("\"%s\" (U+%04X)", vapply(found[[kind]], intToUtf8, character(1)), found[[kind]]),
      max = 6L, quote = "")), character(1)), collapse = "; it ")
  svg_png <- "as SVG with svglite or as PNG with ragg"
  # A family helps only with characters that need no shaping.
  family <- if (any(c("lacks", "unknown") %in% kinds))
    "; for the other characters, a `family` whose font has them also works"
  remedy <- if ("encoding" %in% kinds) {
    # save_metro_dag() uses Cairo where R has it, and the same base devices
    # otherwise. Cairo without Pango draws only characters that need no
    # shaping, and only in a family whose font has them. LaTeX cannot
    # include the SVG files of R Markdown's "svglite" device.
    cairo <- if (.metro_cairo_available()) {
      if (.metro_cairo_pango()) "with save_metro_dag(), which uses Cairo, or " else
      if (all(.metro_in_blocks(found$encoding, .metro_unshaped_blocks)))
        "with save_metro_dag(), which uses Cairo, in a `family` whose font has them, or "
    }
    paste0("Save ", cairo, svg_png, "; in R Markdown, use a device such as \"ragg_png\", or \"svglite\" for",
      " HTML output.")
  } else
    if (any(c("rtl", "shaped") %in% kinds)) paste0("Save ", svg_png, family, ".") else
    paste0("Choose a `family` whose font has them, or save ", svg_png, ".")
  list(message = sprintf("The %s() device %s. %s", found$device, problem, remedy),
    suggestion = gsub("`", "", remedy, fixed = TRUE))
}

# Text runs: the strings `text`, with the font family and face (1 to 4) in
# which they are drawn, as a data frame.
.metro_text_runs <- function(text = character(), family = "", face = 1L) {
  text <- as.character(text)
  data.frame(text = text, family = rep(if (is.null(family)) "" else as.character(family)[1L], length(text)),
    face = rep(if (is.null(face)) 1L else as.integer(face)[1L], length(text)), stringsAsFactors = FALSE)
}

# The text of the text grobs in `grob`, a gtable or any other grob, as text
# runs (.metro_text_runs()): the titles, legend entries and axis text (rank
# headers) that ggplot2 builds. A grob without a font family or face of its
# own is drawn in those of the grob holding it. MetroDAG labels are made only
# when their panel is drawn. gpar() objects have no `$` method, so `$font`
# would match `fontfamily` or `fontsize` partially; `[[` matches exactly.
.metro_grob_text <- function(grob) {
  text <- family <- character()
  face <- integer()
  visit <- function(grob, inherited_family, inherited_face) {
    gp <- grob$gp
    if (!is.null(gp[["fontfamily"]])) inherited_family <- as.character(gp[["fontfamily"]])[1L]
    if (!is.null(gp[["font"]])) inherited_face <- as.integer(gp[["font"]])[1L]
    if (inherits(grob, "text")) {
      if (!is.character(grob$label)) return(invisible())
      text <<- c(text, grob$label)
      family <<- c(family, rep(inherited_family, length(grob$label)))
      face <<- c(face, rep(inherited_face, length(grob$label)))
      return(invisible())
    }
    children <- if (inherits(grob, "gtable")) grob$grobs else if (inherits(grob, "gTree")) grob$children
    for (child in children) visit(child, inherited_family, inherited_face)
  }
  visit(grob, "", 1L)
  data.frame(text = text, family = family, face = face, stringsAsFactors = FALSE)
}

.metro_legend_grob <- function(table) {
  ids <- which(grepl("^guide-box", table$layout$name))
  for (id in ids) if (!inherits(table$grobs[[id]], "zeroGrob")) return(table$grobs[[id]])
  NULL
}

# `split_words = FALSE` breaks only at spaces: a word wider than `width` stays
# whole on its own line. `measure` gives the width of a string in mm.
.metro_wrap_text <- function(text, width, gp, split_words = TRUE, measure = function(s)
  grid::convertWidth(grid::grobWidth(grid::textGrob(s, gp = gp)), "mm", valueOnly = TRUE)) {
  if (is.null(text) || !is.character(text) || length(text) != 1L) return(text)
  wrap_line <- function(line) {
    words <- strsplit(trimws(line), "[[:space:]]+")[[1L]]
    if (!length(words)) return("")
    lines <- character(); current <- ""
    for (word in words) {
      candidate <- if (nzchar(current)) paste(current, word) else word
      if (measure(candidate) <= width) { current <- candidate; next }
      if (nzchar(current)) { lines <- c(lines, current); current <- "" }
      if (!split_words) { current <- word; next }
      # Long identifiers still need to fit, even without spaces.
      for (letter in strsplit(word, "", fixed = TRUE)[[1L]]) {
        candidate <- paste0(current, letter)
        if (nzchar(current) && measure(candidate) > width) {
          lines <- c(lines, current); current <- letter
        } else current <- candidate
      }
    }
    paste(.metro_numeric_orphans(c(lines, current), function(s) measure(s) <= width), collapse = "\n")
  }
  paste(vapply(strsplit(text, "\n", fixed = TRUE)[[1L]], wrap_line, character(1)), collapse = "\n")
}

# Labels may extend into the plot margin beside the panel. A title, subtitle
# or caption placed directly against the panel would sit in that margin, so
# give it at least the same distance from the panel. A caption below the key
# of the codes keeps as much room from the key as the key does from a legend.
.metro_annotation_room <- function(plot, theme, table) {
  margin <- grid::convertHeight(ggplot2::calc_element("plot.margin", theme), "mm", valueOnly = TRUE)
  layer <- Find(function(l) inherits(l$geom, "GeomMetroDag"), plot$layers)
  headers <- if (is.null(layer)) NULL else layer$geom_params$config$rank_header
  flipped <- inherits(plot$coordinates, "CoordFlip")
  # The sides on which a legend is actually drawn. ggplot2 before 3.5 names
  # every legend box "guide-box"; its side is then the theme's position.
  boxes <- grepl("^guide-box", table$layout$name) &
    !vapply(table$grobs, inherits, logical(1), "zeroGrob")
  legend <- sub("^guide-box-?", "", table$layout$name[boxes])
  position <- ggplot2::calc_element("legend.position", theme)
  legend[!nzchar(legend)] <- if (is.character(position)) position else "inside"
  header_top <- !is.null(headers) && headers$side == "top" && !flipped
  # Headers keep at least the label room from the panel. The element styled
  # for the other orientation (kept so that coord_flip() shows the headers)
  # is blanked, so a scale added for the other axis draws no numbers.
  if (!is.null(headers)) {
    unused <- .metro_header_element(headers$side, !flipped)[1L]
    plot <- plot + do.call(ggplot2::theme, stats::setNames(list(ggplot2::element_blank()), unused))
    element <- .metro_header_element(headers$side, flipped)
    drawn <- ggplot2::calc_element(element[1L], theme)
    room <- margin[[c(b = 1L, l = 2L, t = 3L, r = 4L)[[element[2L]]]]] + 0.5
    if (inherits(drawn, "element_text") && !is.null(drawn$margin)) {
      current <- grid::convertHeight(drawn$margin, "mm", valueOnly = TRUE)
      index <- c(t = 1L, r = 2L, b = 3L, l = 4L)[[element[2L]]]
      if (current[index] < room) {
        current[index] <- room
        plot <- plot + do.call(ggplot2::theme, stats::setNames(list(ggplot2::element_text(
          margin = ggplot2::margin(current[1L], current[2L], current[3L], current[4L], unit = "mm"))),
          element[1L]))
      }
    }
  }
  present <- function(key) !is.null(plot$labels[[key]]) &&
    !inherits(ggplot2::calc_element(paste0("plot.", key), theme), "element_blank")
  widen <- function(plot, key, side, room) {
    element <- ggplot2::calc_element(paste0("plot.", key), theme)
    current <- grid::convertHeight(element$margin, "mm", valueOnly = TRUE)
    index <- c(t = 1L, b = 3L)[[side]]
    if (current[index] >= room) return(plot)
    current[index] <- room
    plot + do.call(ggplot2::theme, stats::setNames(list(ggplot2::element_text(
      margin = ggplot2::margin(current[1L], current[2L], current[3L], current[4L], unit = "mm"))),
      paste0("plot.", key)))
  }
  # A legend keeps the label room from the panel too: box spacing plus the
  # legend margin on the side facing the panel.
  spacing <- ggplot2::calc_element("legend.box.spacing", theme)
  spacing <- if (is.null(spacing)) 0 else grid::convertHeight(spacing, "mm", valueOnly = TRUE)
  # plot.margin side next to the legend, and the legend.margin side facing
  # the panel (both in top, right, bottom, left order).
  facing <- c(bottom = 3L, top = 1L, left = 4L, right = 2L)
  for (side in intersect(legend, names(facing))) {
    element <- ggplot2::calc_element("legend.margin", theme)
    current <- if (is.null(element)) rep(0, 4L) else grid::convertHeight(element, "mm", valueOnly = TRUE)
    index <- c(bottom = 1L, top = 3L, left = 2L, right = 4L)[[side]]
    needed <- margin[[facing[[side]]]] + 0.5 - spacing
    if (current[index] < needed) {
      current[index] <- needed
      plot <- plot + ggplot2::theme(legend.margin = ggplot2::margin(current[1L], current[2L],
        current[3L], current[4L], unit = "mm"))
    }
  }
  if (!header_top && !"top" %in% legend) {
    key <- if (present("subtitle")) "subtitle" else if (present("title")) "title" else NULL
    if (!is.null(key)) plot <- widen(plot, key, "b", margin[1L] + 0.5)
  }
  keyed <- "key" %in% table$layout$name
  if ((keyed || !"bottom" %in% legend) && present("caption"))
    plot <- widen(plot, "caption", "t", if (keyed) .metro_key_gaps[["row"]] else margin[3L] + 0.5)
  plot
}

# Whether a unit converts to a length that depends on the size of the
# viewport it is converted in (npc, snpc, native and the like), rather than
# being absolute or relative to the font only.
.metro_relative_unit <- function(value) {
  if (!grid::is.unit(value)) return(FALSE)
  types <- unlist(grid::unitType(value, recurse = TRUE), use.names = FALSE)
  !all(types %in% c("mm", "cm", "inches", "points", "picas", "bigpts", "dida",
    "cicero", "scaledpts", "lines", "char", "null"))
}

# Whether any unit of a complete theme, or any element's margin, is such a
# unit. Preparing a plot converts theme units to fixed lengths on the page it
# is prepared on: .metro_annotation_room() converts margins and spacing, and
# ggplot2 converts legend key sizes, legend spacing and text margins while it
# builds the gtable. Elements without a margin of their own inherit one from
# an element that is scanned too.
.metro_theme_relative <- function(theme) {
  for (name in names(theme)) {
    element <- theme[[name]]
    if (.metro_relative_unit(element)) return(TRUE)
    margin <- tryCatch(element$margin, error = function(e) NULL)
    if (.metro_relative_unit(margin)) return(TRUE)
  }
  FALSE
}

# Rank headers are the breaks of one position scale. A scale added after
# metro_dag() (for example scale_x_reverse()) replaces them with numbers;
# put the headers back on a copy of that scale.
.metro_restore_headers <- function(plot) {
  layer <- Find(function(l) inherits(l$geom, "GeomMetroDag"), plot$layers)
  headers <- if (is.null(layer)) NULL else layer$geom_params$headers
  side <- if (is.null(layer)) NULL else layer$geom_params$config$rank_header
  if (is.null(headers) || is.null(side) || !nrow(headers)) return(plot)
  axis <- if (is.null(side$axis)) (if (side$side == "top") "x" else "y") else side$axis
  index <- which(vapply(plot$scales$scales, function(s) axis %in% s$aesthetics, logical(1)))
  if (!length(index)) return(plot)
  scale <- plot$scales$scales[[index[1L]]]
  if (is.numeric(scale$breaks) && isTRUE(all.equal(unname(scale$breaks), headers[[axis]])) &&
      identical(unname(scale$labels), headers$label)) return(plot)
  plot$scales <- plot$scales$clone()
  scale <- plot$scales$scales[[index[1L]]]
  scale$breaks <- headers[[axis]]
  scale$labels <- headers$label
  scale$position <- if (axis == "x") "top" else "left"
  plot
}

# The room beside a thin horizontal drawing. plot_metro_dag() gives it the
# five grid units that every drawing has at its ends, and marks that
# expansion of the y scale (`metrodag_side`). Once the width of the figure is
# known, .metro_fit_padding() reduces it to the room that the labels need,
# and .metro_fill_padding() gives back what a legend beside the drawing needs
# or a page taller than the plot has left. An automatic export height so
# leaves little blank space beside a small drawing, a short page draws it
# larger, and a page with room for all five units draws it with them. A y
# scale added to the plot is left as it is, unless it takes over the marked
# expansion, and so are a flipped drawing, which is vertical, and one with a
# legend inside its panel, which may stand in this room.

# The marked expansion of `plot`: the index of its scale, the units on each
# side now (`add`) and at most (`most`), how far apart the rows are drawn
# (`row_spacing`) and the units between the two sides (`span`), once
# .metro_fit_padding() has measured them. NULL for any other plot.
.metro_side_padding <- function(plot) {
  if (inherits(plot$coordinates, "CoordFlip")) return(NULL)
  index <- which(vapply(plot$scales$scales, function(s) "y" %in% s$aesthetics, logical(1)))
  if (!length(index)) return(NULL)
  expand <- plot$scales$scales[[index[1L]]]$expand
  mark <- attr(expand, "metrodag_side")
  if (is.null(mark)) return(NULL)
  c(list(index = index[1L], add = expand[2L]), mark)
}

# `plot` with `add` units on each side in place of those in `side`
# (.metro_side_padding()).
.metro_pad_side <- function(plot, side, add) {
  if (abs(add - side$add) < 1e-8) return(plot)
  plot$scales <- plot$scales$clone()
  plot$scales$scales[[side$index]]$expand <- structure(ggplot2::expansion(mult = 0, add = add),
    metrodag_side = side[c("most", "row_spacing", "span")])
  extent <- attr(plot, "metrodag_extent")
  extent[2L] <- extent[2L] + 2 * (add - side$add) * side$row_spacing
  attr(plot, "metrodag_extent") <- extent
  plot
}

# The height in mm of a unit of the y scale in a panel `panel` mm wide.
.metro_side_unit <- function(plot, table, side, panel)
  panel * .metro_panel_aspect(plot, table) / (side$span + 2 * side$add)

# `plot`, whose built form is `built` and whose gtable is `table`, with the
# marked room fitted to its labels in a figure `width` mm wide. A label above
# or below a station needs the radius of the station, the lines of the label,
# its `label_nudge` and 3.6 mm, which is the second nearest distance that
# .place_labels() tries. Every station gets the room of the one that needs
# most: at least the two units beside other drawings, and at most the five.
# Lines are counted rather than measured, so the height of a figure does not
# depend on the device.
.metro_fit_padding <- function(plot, built, table, width) {
  side <- .metro_side_padding(plot)
  layer <- Find(function(l) inherits(l$geom, "GeomMetroDag"), plot$layers)
  if (is.null(side) || is.null(layer) || .metro_legend_inside(table)) return(plot)
  n <- layer$geom_params$nodes; e <- layer$geom_params$edges; cfg <- layer$geom_params$config
  panel <- max(1, width - grid::convertWidth(sum(table$widths), "mm", valueOnly = TRUE))
  side$span <- abs(diff(built$layout$panel_params[[1L]]$y.range)) - 2 * side$add
  unit <- .metro_side_unit(plot, table, side, panel)
  if (!isTRUE(unit > 0)) return(plot)
  # Codes are drawn at the stations in place of their labels.
  label <- if (is.null(n$code)) n$label else ifelse(is.na(n$code), n$label, n$code)
  if (!is.null(cfg$label_wrap)) label <- vapply(label, .metro_wrap_label, character(1),
    width = .metro_label_characters(cfg, panel))
  lines <- ifelse(nzchar(label), 1L + nchar(gsub("[^\n]", "", label)), 0L)
  first <- e[!duplicated(e$edge_id), , drop = FALSE]
  degree <- pmax(tabulate(match(first$from, n$node), nrow(n)), tabulate(match(first$to, n$node), nrow(n)))
  need <- .metro_station_radius(degree, cfg$node_size, cfg$style$station_scaling) + 3.6 +
    lines * cfg$label_size * cfg$text_options$lineheight + abs(cfg$label_nudge[n$node, "dy"])
  .metro_pad_side(plot, side, min(side$most, max(2 / side$row_spacing, max(need) / unit)))
}

# Whether the gtable `table` of a plot draws a legend inside the panel, which
# then lies in the cell of the panel.
.metro_legend_inside <- function(table) {
  cell <- c("t", "l", "b", "r")
  panel <- unlist(table$layout[match("panel", table$layout$name), cell])
  boxes <- which(grepl("^guide-box", table$layout$name) & !vapply(table$grobs, inherits, logical(1), "zeroGrob"))
  any(vapply(boxes, function(i) identical(unlist(table$layout[i, cell]), panel), logical(1)))
}

# Whether the gtable `table` of a plot draws an axis left or right of the panel.
# The column of an axis that is not drawn can be a tiny fraction wider than 0.
.metro_axis_beside <- function(table) {
  columns <- table$layout$l[grepl("^axis-[lr]", table$layout$name)]
  any(grid::convertWidth(table$widths[columns], "mm", valueOnly = TRUE) > 1e-6)
}

# `plot` with `spare` mm more height, in a panel `panel` mm wide.
.metro_fill_padding <- function(plot, table, panel, spare) {
  side <- .metro_side_padding(plot)
  if (is.null(side$span) || !is.finite(spare) || spare < 0.01) return(plot)
  unit <- .metro_side_unit(plot, table, side, panel)
  .metro_pad_side(plot, side, min(side$most, side$add + spare / (2 * unit)))
}

# Called on the actual output device: font metrics are device-specific.
.metro_wrap_annotations <- function(plot, width) .metro_prepare_plot(plot, width, keep_table = FALSE)$plot

# R's graphics engine remembers the metrics of the letter "M", from which it
# computes the height of every string, for the last device and font that
# asked for them, and recognises that device by its address. A device opened
# at the address of one closed earlier can then be given the closed device's
# metrics: after a 300 dpi PNG export, a PDF export in the same session could
# measure its subtitle several times too tall and so get a taller page, and
# text is placed with the same metrics. Measuring "M" at two different sizes
# replaces the remembered entry with one from the current device, whatever it
# was. Call this before measuring or drawing on a device, with a page open:
# grid starts a page on a device that has none.
# The font is the device's default, plain, whatever the enclosing viewport
# sets: measuring in a caller's family could load that font into the file or
# warn that the device does not know it.
# Returns the two heights measured (mm), invisibly.
.metro_reset_text_metrics <- function() {
  heights <- vapply(c(6, 7), function(size) grid::convertHeight(grid::grobHeight(grid::textGrob("M",
    gp = grid::gpar(fontsize = size, fontfamily = "", fontface = "plain"))), "mm", valueOnly = TRUE),
    numeric(1))
  invisible(heights)
}

# The title, subtitle and caption of `plot` as given, NULL where there is
# none.
.metro_plot_titles <- function(plot)
  lapply(c(title = "title", subtitle = "subtitle", caption = "caption"), function(key) plot$labels[[key]])

# The graphical parameters of the title `key` ("title", "subtitle" or
# "caption") in the complete theme `theme`, or NULL when the theme leaves it
# blank.
.metro_title_gp <- function(theme, key) {
  element <- ggplot2::calc_element(paste0("plot.", key), theme)
  if (inherits(element, "element_blank")) return(NULL)
  grid::gpar(fontsize = element$size, fontfamily = element$family,
    fontface = element$face, lineheight = element$lineheight)
}

# `plot` with its title, subtitle and caption wrapped to `width` mm, from
# `titles`, their text as the caller gave it (NULL where there is none).
# `width` is one width for all of them, or a width for each, named by title.
# With `most`, also one width or a width for each, lines break only at
# spaces unless a word is wider than `most` (.metro_wrap_words()). A title
# that the theme leaves blank is left as it is.
.metro_wrap_titles <- function(plot, theme, width, titles, most = NULL) {
  pick <- function(x, key) if (is.null(names(x))) x else x[[key]]
  for (key in names(titles)) {
    gp <- .metro_title_gp(theme, key)
    if (is.null(gp)) next
    text <- titles[[key]]
    value <- if (is.null(most) || !is.character(text) || length(text) != 1L || is.na(text))
      .metro_wrap_text(text, pick(width, key), gp) else
      .metro_wrap_words(text, pick(width, key), pick(most, key), gp)
    if (!identical(value, plot$labels[[key]]))
      plot <- plot + do.call(ggplot2::labs, stats::setNames(list(value), key))
  }
  plot
}

# The widths (mm) that the title, subtitle and caption of `table` have when
# the table is drawn on a page `width` mm wide and `height` mm tall, named
# by title, or Inf for one that the table does not place. grid gives each
# column its fixed width and the panel the rest. A table that keeps its
# panel's aspect ratio `aspect` (height to width, .metro_panel_aspect()), as
# coord_equal() does, gives the panel the smaller of the width and the
# height left beside the fixed widths and heights, so on a page shorter than
# the table's natural height the panel is narrower than the room beside it,
# and grid centres the table on the page. A title spans the panel
# (plot.title.position = "panel", the default) or the whole plot within its
# margins ("plot"), and so does the caption, by plot.caption.position; its
# room is the width it spans. Given the plot's complete `theme`, the room is
# instead the widest the title can be and stay within the page's plot
# margins, aligned on what it spans as the theme aligns it (hjust).
.metro_title_room <- function(table, width, height, aspect, theme = NULL) {
  rooms <- c(title = Inf, subtitle = Inf, caption = Inf)
  panel <- table$layout[table$layout$name == "panel", , drop = FALSE]
  if (nrow(panel) != 1L) return(rooms)
  # The panel's null width and height count as nothing here.
  drawn <- grid::convertWidth(table$widths, "mm", valueOnly = TRUE)
  room <- max(0, width - sum(drawn))
  if (any(table$respect) && is.finite(aspect) && aspect > 0) room <- min(room,
    max(0, height - grid::convertHeight(sum(table$heights), "mm", valueOnly = TRUE)) / aspect)
  drawn[panel$l] <- drawn[panel$l] + room
  # The left edge of each column on the page, and the right edge of the last.
  edges <- (width - sum(drawn)) / 2 + cumsum(c(0, drawn))
  if (!is.null(theme))
    margin <- grid::convertWidth(ggplot2::calc_element("plot.margin", theme), "mm", valueOnly = TRUE)
  for (key in names(rooms)) {
    entry <- table$layout[table$layout$name == key, , drop = FALSE]
    if (nrow(entry) != 1L) next
    span <- edges[c(entry$l, entry$r + 1L)]
    rooms[[key]] <- span[2L] - span[1L]
    if (is.null(theme)) next
    element <- ggplot2::calc_element(paste0("plot.", key), theme)
    hjust <- if (inherits(element, "element_blank")) NULL else element$hjust
    hjust <- if (is.numeric(hjust) && length(hjust) == 1L && is.finite(hjust)) min(1, max(0, hjust)) else 0.5
    anchor <- span[1L] + hjust * (span[2L] - span[1L])
    rooms[[key]] <- min(if (hjust > 0) (anchor - margin[4L]) / hjust else Inf,
      if (hjust < 1) (width - margin[2L] - anchor) / (1 - hjust) else Inf)
  }
  rooms
}

# The height (mm) of the page on which a plot `width` mm wide, with the
# gtable `table`, is drawn: `height`, when it is known, or otherwise the
# height at which save_metro_dag() exports the plot.
.metro_page_height <- function(plot, width, table, height = NULL)
  if (is.null(height)) .metro_automatic_height(.metro_plot_height(plot, width, table)) else height

# One pass of .metro_fit_titles(): `plot` with the titles of `titles` (as
# given) that are wrapped wider than their room `rooms` (.metro_title_room())
# wrapped again to that room, less 1 mm as in .metro_prepare_plot(), and the
# widths to which the titles are now wrapped. `wrapped` holds the widths to
# which they were wrapped, and `most` the widths to which they were wrapped
# for the room beside the panel, both named by title: lines break only at
# spaces, unless a word is wider than that or than the room. A word wider
# than the room, or unspaced text such as Chinese or Japanese, is broken at
# the room, so that it stays on the page. NULL when every title is within
# its room.
.metro_narrow_titles <- function(plot, titles, wrapped, most, rooms) {
  given <- names(titles)[!vapply(titles, is.null, logical(1))]
  if (!length(given)) return(NULL)
  room <- pmax(1, rooms[given] - 1)
  narrower <- room < wrapped[given] - 1e-6
  if (!any(narrower)) return(NULL)
  wrapped[given[narrower]] <- room[narrower]
  most[given] <- pmin(most[given], room)
  list(plot = .metro_wrap_titles(plot, ggplot2::theme_get() + plot$theme, wrapped, titles, most),
    wrapped = wrapped)
}

# `plot` with each of its titles `titles` (as given) that is wider than the
# width it spans, `spans` (.metro_title_room() without a theme), wrapped to
# that width instead, where it then takes as many lines as it does now. A
# word is broken only where it is wider than `pages`, the room that the page
# gives the title. With as many lines, the gtable keeps its heights and the
# panel its size. A title that is not a single string is left as it is.
# NULL when no title changes.
.metro_span_titles <- function(plot, titles, spans, pages) {
  theme <- ggplot2::theme_get() + plot$theme
  breaks <- function(text) nchar(gsub("[^\n]", "", text))
  changed <- FALSE
  for (key in names(titles)) {
    given <- titles[[key]]
    text <- plot$labels[[key]]
    gp <- .metro_title_gp(theme, key)
    if (is.null(gp) || !is.character(given) || length(given) != 1L || is.na(given) ||
        !is.character(text) || length(text) != 1L || is.na(text)) next
    if (grid::convertWidth(grid::grobWidth(grid::textGrob(text, gp = gp)), "mm", valueOnly = TRUE) <=
      spans[[key]] + 1e-6) next
    value <- .metro_wrap_words(given, max(1, spans[[key]] - 1), max(1, pages[[key]] - 1), gp)
    if (identical(value, text) || breaks(value) != breaks(text)) next
    plot <- plot + do.call(ggplot2::labs, stats::setNames(list(value), key))
    changed <- TRUE
  }
  if (changed) plot
}

# `plot`, whose titles `titles` (as given) are wrapped to the widths
# `wrapped`, named by title, and its gtable `table`, with the titles fitted
# to the room they have on a page `width` mm wide and `height` mm tall, or,
# without `height`, as tall as save_metro_dag() exports it
# (.metro_page_height()). The panel keeps its aspect ratio, so on a page
# shorter than the plot's natural height it is narrower than the room beside
# it, and grid centres the figure on the page. A title wrapped to that room
# can then run off the page. Such a title is wrapped again to the room that
# the page gives it, aligned on what it spans as the theme aligns it
# (.metro_title_room()). More lines take height from the panel and narrow
# it, which moves what the titles span, so this is repeated until the lines
# no longer change, at most six times. A title that is then still wider than
# what it spans, the drawing or the whole plot, is wrapped to that width
# where it takes no more lines there (.metro_span_titles()). Wrapping every
# title to the drawing could take many more lines, and each line narrows
# the drawing further. A page as tall as the plot needs leaves the titles as
# they are. Returns the plot, its gtable and the widths to which its titles
# are wrapped.
.metro_fit_titles <- function(plot, table, width, height, titles, wrapped) {
  if (all(vapply(titles, is.null, logical(1)))) return(list(plot = plot, table = table, wrapped = wrapped))
  rooms <- function(p, g, page = FALSE) .metro_title_room(g, width, .metro_page_height(p, width, g, height),
    .metro_panel_aspect(p, g), if (page) ggplot2::theme_get() + p$theme)
  most <- wrapped
  for (pass in seq_len(6L)) {
    step <- .metro_narrow_titles(plot, titles, wrapped, most, rooms(plot, table, page = TRUE))
    if (is.null(step)) break
    wrapped <- step$wrapped
    if (identical(step$plot$labels, plot$labels)) break
    plot <- step$plot
    table <- .metro_table(plot)
  }
  spanned <- .metro_span_titles(plot, titles, rooms(plot, table), rooms(plot, table, page = TRUE))
  if (!is.null(spanned)) {
    plot <- spanned
    table <- .metro_table(plot)
  }
  list(plot = plot, table = table, wrapped = wrapped)
}

# Whether the theme `after`, which .metro_annotation_room() made from the
# theme `before` of a plot, can give the plot's gtable other widths. Titles,
# subtitles and captions take rows of the gtable, and the top and bottom
# margins of a legend set only the height of its box, so changes to them
# cannot.
.metro_widths_changed <- function(before, after) {
  rows <- c("plot.title", "plot.subtitle", "plot.caption")
  for (name in setdiff(union(names(before), names(after)), rows)) {
    old <- before[[name]]
    new <- after[[name]]
    if (identical(old, new)) next
    if (name != "legend.margin" || !grid::is.unit(old) || !grid::is.unit(new) ||
        length(old) != 4L || length(new) != 4L) return(TRUE)
    sides <- c(2L, 4L)
    if (!identical(grid::unitType(old)[sides], grid::unitType(new)[sides]) ||
        !identical(as.numeric(old)[sides], as.numeric(new)[sides])) return(TRUE)
  }
  FALSE
}

# The plot with its annotations wrapped for `width` mm, as
# .metro_wrap_annotations() returns it, and its gtable. Fitting the legend
# builds that gtable already, which is then kept rather than built again.
# A comparison draws the legend of its legend plot below its panels, centred
# on the whole figure, whatever side the style names: with `below`, the
# legend is fitted there, in the room that the drawing has below it.
# `height` is the height of the page in mm, when it is known; otherwise the
# plot is prepared for the height at which save_metro_dag() exports it. The
# titles are fitted to the room they have on that page (.metro_fit_titles());
# a comparison, whose cells take their height from the whole figure, passes
# Inf, and shares the height that its page leaves between its panels itself.
# The result also holds the widths to which the titles are wrapped
# (`wrapped`). Without `key`, a plot with codes is prepared without their
# key, as a panel of a comparison, which draws one key for all its panels.
.metro_prepare_plot <- function(plot, width, keep_table = TRUE, below = FALSE, height = NULL, key = TRUE) {
  last <- ggplot2::last_plot()
  on.exit(ggplot2::set_last_plot(last), add = TRUE)
  theme <- ggplot2::theme_get() + plot$theme
  # Judged from the theme as given: the steps below convert some of its units.
  relative <- .metro_theme_relative(theme)
  titles <- .metro_plot_titles(plot)
  # The room for the titles and the legend is measured on the plot as it
  # will be drawn. Restoring the rank headers and keeping room around the
  # panel can change the widths beside the panel: an added scale draws
  # numbers where the headers go, and a wide plot margin widens the headers'
  # margin. The plot is then built again, unless these steps changed nothing
  # that sets widths (.metro_widths_changed()). The first gtable shows on
  # which sides a legend is drawn. The key of the plot's codes is laid out
  # once, with it, and every gtable built from here on has it.
  built <- ggplot2::ggplot_build(plot)
  table <- ggplot2::ggplot_gtable(built)
  padded <- .metro_fit_padding(plot, built, table, width)
  if (!identical(padded, plot)) {
    plot <- padded
    # Only the widths and the legends of this gtable are used below, and the
    # room above and below the drawing changes neither, unless an axis is
    # drawn beside it: its labels can then be wider or narrower.
    if (.metro_axis_beside(table)) table <- ggplot2::ggplotGrob(plot)
  }
  if (key) {
    plot <- .metro_prepare_key(plot, width, theme, table)
    table <- .metro_add_key(table, attr(plot, "metrodag_key"))
  }
  restored <- .metro_restore_headers(plot)
  annotated <- .metro_annotation_room(restored, theme, table)
  if (!identical(restored, plot) || .metro_widths_changed(plot$theme, annotated$theme))
    table <- .metro_table(annotated)
  plot <- annotated
  theme <- ggplot2::theme_get() + plot$theme
  fixed <- grid::convertWidth(sum(table$widths), "mm", valueOnly = TRUE)
  available <- max(1, width - fixed - 1)
  # The titles span the panel. A legend beside it may still be narrowed,
  # which widens the panel; the titles are then wrapped again
  # (.metro_fit_legend()).
  plot <- .metro_wrap_titles(plot, theme, available, titles)
  room <- available
  page <- .metro_legend_page(table, width)
  if (below) {
    page <- width - 1
    # A legend beside the drawing takes part of its width; the room below
    # the drawing is measured without it.
    position <- ggplot2::calc_element("legend.position", theme)
    if (is.character(position) && any(position %in% c("left", "right"))) room <- max(1, width - 1 -
      grid::convertWidth(sum(.metro_table(plot + ggplot2::theme(legend.position = "none"))$widths),
        "mm", valueOnly = TRUE))
  }
  fitted <- .metro_fit_legend(plot, theme, width, room, page, below, titles, height)
  # Without a role legend, the titles are fitted to the page here.
  if (is.null(fitted$table)) fitted <- .metro_fit_titles(fitted$plot, .metro_table(fitted$plot), width,
    height, titles, c(title = available, subtitle = available, caption = available))
  plot <- fitted$plot; table <- fitted$table
  panel <- max(1, width - grid::convertWidth(sum(table$widths), "mm", valueOnly = TRUE))
  spare <- .metro_page_height(plot, width, table, height) - .metro_plot_height(plot, width, table)
  # An automatic height follows the panel, which a legend beside it may need
  # to be taller than the drawing does.
  if (is.null(height) && .metro_legend_beside(table$layout, table$grobs)) spare <- max(spare,
    grid::convertHeight(grid::grobHeight(.metro_legend_grob(table)), "mm", valueOnly = TRUE) -
      panel * .metro_panel_aspect(plot, table))
  filled <- .metro_fill_padding(plot, table, panel, spare)
  if (!identical(filled, plot)) {
    plot <- filled
    if (keep_table) table <- .metro_table(plot)
  }
  list(plot = plot, table = if (keep_table) table, relative = relative, wrapped = fitted$wrapped)
}

# The widest a legend above or below the panel of `table` can be and still
# lie on a page `width` mm wide. ggplot2 centres such a legend on the panel,
# so this is the page width less the difference between the widths left and
# right of the panel, and less 1 mm, as for the panel itself.
.metro_legend_page <- function(table, width) {
  panel <- table$layout[table$layout$name == "panel", , drop = FALSE]
  if (nrow(panel) != 1L) return(width - 1)
  widths <- grid::convertWidth(table$widths, "mm", valueOnly = TRUE)
  width - abs(sum(widths[seq_len(panel$l - 1L)]) - sum(widths[-seq_len(panel$r)])) - 1
}

# The tallest a legend beside the panel of `table` can be and still lie on a
# page `height` mm tall. ggplot2 centres such a legend on the panel, which
# takes the height that the rows above and below it leave, so this is the
# page height less the difference between the heights above and below the
# panel: a title above the drawing leaves the legend less room below it.
.metro_side_legend_room <- function(table, height) {
  panel <- table$layout[table$layout$name == "panel", , drop = FALSE]
  if (nrow(panel) != 1L) return(height)
  heights <- grid::convertHeight(table$heights, "mm", valueOnly = TRUE)
  height - abs(sum(heights[seq_len(panel$t - 1L)]) - sum(heights[-seq_len(panel$b)]))
}

# `text` broken at spaces into lines no wider than `width` mm, or than its
# widest word when that is wider. A word is broken inside only when it is
# wider than `most` mm, the room the figure has for it; the lines are then
# filled up to that room.
.metro_wrap_words <- function(text, width, most, gp) {
  measure <- function(s) grid::convertWidth(grid::grobWidth(grid::textGrob(s, gp = gp)), "mm", valueOnly = TRUE)
  words <- strsplit(trimws(text), "[[:space:]]+")[[1L]]
  widest <- max(0, vapply(words, measure, numeric(1)))
  .metro_wrap_text(text, max(width, min(widest, most)), gp, split_words = widest > most)
}

# The gap, in millimetres, to which a role legend too wide for its figure may
# close its columns: about ggplot2's default, and still wider than the gap
# between a key and its label.
.metro_close_key_spacing <- 2

# The gap between legend columns set by `theme`, in millimetres. It is
# legend.key.spacing.x from ggplot2 3.5.0; before that version it cannot be
# changed, and 0 is returned.
.metro_key_spacing <- function(theme) {
  if (utils::packageVersion("ggplot2") < "3.5.0") return(0)
  spacing <- ggplot2::calc_element("legend.key.spacing.x", theme)
  if (!grid::is.unit(spacing)) return(0)
  grid::convertWidth(spacing, "mm", valueOnly = TRUE)
}

# `label` broken at the space that best balances its two lines, as measured
# by `measure`, or `label` itself when it has one word or several lines.
.metro_two_lines <- function(label, measure) {
  if (grepl("\n", label, fixed = TRUE)) return(label)
  words <- strsplit(trimws(label), "[[:space:]]+")[[1L]]
  if (length(words) < 2L) return(label)
  splits <- vapply(seq_len(length(words) - 1L), function(i) paste0(
    paste(words[seq_len(i)], collapse = " "), "\n", paste(words[-seq_len(i)], collapse = " ")),
    character(1))
  splits[[which.min(vapply(splits, measure, numeric(1)))]]
}

# The title of the role legend of `plot`, where it can be changed: the shape
# scale's name, unless the scale has none, or else the plot's label for the
# shape, which labs(shape = ) and metro_style(legend_title = ) set. NULL
# draws no title.
.metro_legend_title <- function(plot) {
  name <- plot$scales$get_scales("shape")$name
  if (inherits(name, "waiver")) plot$labels$shape else name
}

# `plot` without the title of its role legend where that title is empty
# (.metro_legend_title()). ggplot2 draws an empty title as a blank line
# above the keys: beside the drawing, and from ggplot2 3.5.0, where the
# theme puts the title above the keys (.metro_role_legend()), above or below
# it too. A title given to a shape guide added to the plot is left as it is.
.metro_drop_empty_legend_title <- function(plot) {
  if (!identical(.metro_legend_title(plot), "")) return(plot)
  if (inherits(plot$scales$get_scales("shape")$name, "waiver")) return(plot + ggplot2::labs(shape = NULL))
  # Scale objects are mutable ggproto objects: never rename the caller's copy.
  plot$scales <- plot$scales$clone()
  scale <- plot$scales$get_scales("shape")
  scale$name <- NULL
  plot
}

# `plot` with the title of its role legend wrapped to `width` mm where it is
# set (.metro_legend_title()), unless it fits. Only a word wider than `most`
# mm is broken.
.metro_wrap_legend_title <- function(plot, theme, width, most) {
  element <- ggplot2::calc_element("legend.title", theme)
  title <- .metro_legend_title(plot)
  if (!inherits(element, "element_text") || !is.character(title) || length(title) != 1L || is.na(title))
    return(plot)
  gp <- grid::gpar(fontsize = element$size, fontfamily = element$family,
    fontface = element$face, lineheight = element$lineheight)
  if (grid::convertWidth(grid::grobWidth(grid::textGrob(title, gp = gp)), "mm", valueOnly = TRUE) <= width)
    return(plot)
  wrapped <- .metro_wrap_words(title, width, most, gp)
  if (inherits(plot$scales$get_scales("shape")$name, "waiver")) return(plot + ggplot2::labs(shape = wrapped))
  # Scale objects are mutable ggproto objects: never rename the caller's copy.
  plot$scales <- plot$scales$clone()
  scale <- plot$scales$get_scales("shape")
  scale$name <- wrapped
  plot
}

# Whether the guide of the role legend of `plot`, above or below its panel,
# must put the legend's title above the keys. Before ggplot2 3.5.0 the guide
# places the title, and puts it left of the keys there; from 3.5.0 the theme
# puts it above them (.metro_role_legend()). An untitled legend is left
# alone, as before 3.5.0 the place of a missing title still changes the
# legend's size. ggplot2 looks for the title in the guide, a list before
# 3.5.0, then in the scale and the plot's labels.
.metro_title_above <- function(plot) {
  if (utils::packageVersion("ggplot2") >= "3.5.0") return(FALSE)
  guide <- plot$guides$shape
  title <- if (is.list(guide) && !inherits(guide$title, "waiver")) guide$title else .metro_legend_title(plot)
  length(title) > 0L && !identical(title, "")
}

# Fit the role legend of `plot` into a figure `width` mm wide whose panel, as
# first drawn, is `available` mm wide, and on which a legend above or below
# the panel can be `page` mm wide (.metro_legend_page()). With `below`, the
# legend is fitted as one below the panel wherever the plot places it, as
# the shared legend of a comparison is drawn. `titles` holds the plot's
# title, subtitle and caption as given (.metro_wrap_titles()), and `height`
# the height of the page, if it is known (.metro_prepare_plot()).
# An empty legend title is first dropped (.metro_drop_empty_legend_title()).
# A legend above or below the panel fits when it is no wider than
# `available`; there, its title goes above the keys and is wrapped to that
# width, and every label is first wrapped to fit a single column. A legend
# beside the panel takes its width from the drawing, and fits when it is no
# wider than the panel left beside it; each of its arrangements is drawn
# with the plot's titles wrapped to that panel. In every arrangement, above,
# below or beside the panel, the titles are then fitted to the room they
# have on the page (.metro_fit_titles()). One that fits as the plot
# arranges it is kept; otherwise it takes one column, and every label is
# first wrapped to the width of the panel left beside it, unless the legend
# would then reach past the top or bottom of the page
# (.metro_side_legend_room()). A column that, so drawn, still reaches past
# the page is not taken: the legend keeps the plot's arrangement and its
# labels. Nor does any other line break, or another row, take it there.
# A legend still too wide keeps as many keys per row as it can: first its
# longest labels are broken onto two balanced lines, widest first and only
# as many as needed; then, from ggplot2 3.5.0, its columns are moved closer
# together; and only then do keys move to another row. Labels break only at
# spaces, unless a word is wider than the room the page gives a label beside
# its key. A shape scale added to the plot with labels of its own keeps
# them, but its keys may still move. Each number of rows is drawn once as
# it is.
# Since each column is as wide as its widest label, the width with some
# labels on two lines or the columns closer is predicted from the widths of
# the labels; the first arrangement predicted to fit is drawn, and kept if it
# fits. When nothing fits, the plain arrangement with the most rows is kept,
# of those beside the panel that lie on the page, or else the plot's own;
# and a figure too narrow for it fails its size checks. Returns the plot, its
# gtable and the widths to which its titles are wrapped, or a NULL gtable
# when the plot has no role legend.
.metro_fit_legend <- function(plot, theme, width, available, page, below = FALSE, titles = list(),
  height = NULL) {
  labels <- attr(plot, "metrodag_legend_labels")
  if (is.null(attr(plot, "metrodag_legend_values")) || is.null(labels))
    return(list(plot = plot, table = NULL))
  plot <- .metro_drop_empty_legend_title(plot)
  keys <- names(labels)
  n <- length(keys)
  element <- ggplot2::calc_element("legend.text", theme)
  gp <- grid::gpar(fontsize = element$size, fontfamily = element$family,
    fontface = element$face, lineheight = element$lineheight)
  measure <- function(text) grid::convertWidth(grid::grobWidth(grid::textGrob(text, gp = gp)),
    "mm", valueOnly = TRUE)
  relabel <- function(p, text) {
    # Scale objects are mutable ggproto objects: never relabel the caller's copy.
    p$scales <- p$scales$clone()
    scale <- p$scales$get_scales("shape")
    scale$labels <- unname(text)
    p
  }
  position <- ggplot2::calc_element("legend.position", theme)
  beside <- !below && is.character(position) && any(position %in% c("left", "right"))
  # `room` is the width a legend drawn in `table` may take. Beside the panel,
  # that is the panel's width. The titles span the panel, so they are
  # wrapped to it again. Then, in every arrangement, they are fitted to the
  # page (.metro_fit_titles()), and `table` has the rows they will take.
  draw <- function(p) {
    table <- .metro_table(p)
    room <- available
    if (beside) {
      room <- width - grid::convertWidth(sum(table$widths), "mm", valueOnly = TRUE) - 1
      wrapped <- .metro_wrap_titles(p, theme, max(1, room), titles)
      if (!identical(wrapped$labels, p$labels)) {
        p <- wrapped
        table <- .metro_table(p)
      }
    }
    wrap <- if (beside) max(1, room) else available
    fitted <- .metro_fit_titles(p, table, width, height, titles,
      c(title = wrap, subtitle = wrap, caption = wrap))
    p <- fitted$plot
    table <- fitted$table
    box <- .metro_legend_grob(table)
    list(plot = p, table = table,
      width = if (is.null(box)) 0 else grid::convertWidth(grid::grobWidth(box), "mm", valueOnly = TRUE),
      height = if (is.null(box)) 0 else grid::convertHeight(grid::grobHeight(box), "mm", valueOnly = TRUE),
      room = room, wrapped = fitted$wrapped)
  }
  # Whether a legend `w` mm wide fits, judged from the arrangement `drawn`: a
  # legend beside the panel that is narrower than that one leaves the panel
  # as much more room.
  fits <- function(drawn, w = drawn$width) w <= drawn$room + beside * (drawn$width - w)
  # Whether the legend of `drawn` lies on the page: on a page `height` mm
  # tall or, when that is not known, as tall as save_metro_dag() exports the
  # figure. A legend beside the panel that reaches past the top or bottom of
  # the page is cut off there, which only text_bounds reports, so it takes
  # one column, its labels more lines and its keys more rows only when it
  # stays on the page.
  short <- function(drawn) {
    if (!beside) return(TRUE)
    drawn$height <= .metro_side_legend_room(drawn$table,
      .metro_page_height(drawn$plot, width, drawn$table, height))
  }
  # The title of a legend above or below the panel goes above its keys, so
  # it has the width of the whole legend, less the legend's margins. Before
  # ggplot2 3.5.0, `top` asks each role guide to put it there.
  top <- FALSE
  if (!beside) {
    margin <- ggplot2::calc_element("legend.margin", theme)
    sides <- if (is.null(margin)) 0 else sum(grid::convertWidth(margin, "mm", valueOnly = TRUE)[c(2L, 4L)])
    plot <- .metro_wrap_legend_title(plot, theme, available - sides, page - sides)
    top <- .metro_title_above(plot)
    if (top && is.list(plot$guides$shape) && is.null(plot$guides$shape$title.position))
      plot$guides$shape$title.position <- "top"
  }
  start <- attr(plot, "metrodag_legend_rows")
  start <- min(if (is.null(start)) 1L else start, n)
  plain <- two <- labels
  # The legend labels its own shape scale, and a shape scale added to the
  # plot that keeps its default labels, which would show the keys' internal
  # names. It labels them in its own order, which is the order in which the
  # role guide styles the keys, so that each label stays beside its symbol
  # even when such a scale reorders the keys. Labels given to an added scale
  # are kept, also when its breaks are the keys: metrodag's own scale is the
  # one with both the keys as breaks and the legend's labels.
  scale <- plot$scales$get_scales("shape")
  own <- identical(scale$breaks, keys) && identical(scale$labels, unname(labels))
  relabelled <- own || inherits(scale$labels, "waiver")
  if (relabelled) plot <- relabel(plot, labels)
  drawn <- NULL
  # The plot's own arrangement of a legend beside the panel, while one
  # column is tried.
  arrangement <- NULL
  if (beside) {
    # A legend beside the panel that does not fit as the plot arranges it
    # takes one column, as metro_style() arranges a legend there: a theme
    # that moved it beside the panel leaves the rows of a legend below it.
    # The column is judged as drawn once its labels are wrapped below: they
    # make it taller, but also narrower, and the wider drawing beside it
    # makes the page taller.
    drawn <- draw(plot)
    if (fits(drawn)) return(drawn)
    if (start < n) {
      arrangement <- list(plot = plot, drawn = drawn, start = start)
      start <- n
      plot <- plot + ggplot2::guides(shape = .metro_role_guide(n, keys))
      drawn <- draw(plot)
    }
  }
  if (relabelled) {
    # A label wider than its room goes on two balanced lines when they fit,
    # and otherwise on as many lines as it needs. Its room is a single
    # column's above or below the panel, and beside the panel the width of
    # the panel left beside the legend as drawn, less the key and its gap:
    # the key's width and less than 4 mm, so 8 mm for the role legend's own
    # keys and more for the wider keys of an edge legend. Lines break at
    # spaces and are filled up to the room, or up to the width of the
    # label's widest word when that is wider. A word is broken only when it
    # is wider than the room the page gives a label beside its key. Beside
    # the panel, labels that would take the legend off the page stay as they
    # were.
    key <- ggplot2::calc_element("legend.key.width", theme)
    key <- if (grid::is.unit(key)) grid::convertWidth(key, "mm", valueOnly = TRUE) else 4
    limit <- max(1, (if (beside) drawn$room else available) - key - 4)
    most <- max(1, (if (beside) width - 1 else page) - key - 4)
    plain <- vapply(labels, function(label) {
      if (measure(label) <= limit) return(label)
      lines <- .metro_two_lines(label, measure)
      if (measure(lines) <= limit) return(lines)
      .metro_wrap_words(label, limit, most, gp)
    }, character(1))
    if (!identical(plain, labels)) {
      relaid <- draw(relabel(plot, plain))
      # The titles of `relaid` are fitted to its arrangement; the arrangements
      # tried below start from the plot's own.
      if (short(relaid)) {
        plot <- relabel(plot, plain)
        drawn <- relaid
      } else plain <- labels
    }
  }
  # A column that still reaches past the top or bottom of the page is not
  # taken. The legend keeps the plot's arrangement, and its labels are left
  # to the search over rows below.
  if (!is.null(arrangement) && !short(drawn)) {
    plot <- arrangement$plot
    drawn <- arrangement$drawn
    start <- arrangement$start
    plain <- labels
  }
  if (relabelled) two <- vapply(plain, .metro_two_lines, character(1), measure = measure)
  if (is.null(drawn)) drawn <- draw(plot)
  if (fits(drawn)) return(drawn)
  # The labels that two lines make narrower, widest first. Choice i puts the
  # first i - 1 of them on two lines; `widths` holds the label widths of each.
  label_width <- vapply(plain, measure, numeric(1))
  narrower <- vapply(two, measure, numeric(1))
  wrap <- which(narrower < label_width)
  wrap <- wrap[order(-label_width[wrap], wrap)]
  wrapped <- lapply(c(0L, seq_along(wrap)), function(k) wrap[seq_len(k)])
  widths <- lapply(wrapped, function(i) replace(label_width, i, narrower[i]))
  spacing <- .metro_key_spacing(theme)
  close <- min(spacing, .metro_close_key_spacing)
  rows <- seq.int(start, n)
  # Of the row counts that give the same number of columns, the fewest.
  rows <- rows[!duplicated(ceiling(n / rows))]
  # More rows make a legend beside the panel taller: an arrangement is kept
  # only if it lies on the page.
  kept <- NULL
  for (r in rows) {
    columns <- ceiling(n / r)
    arranged <- plot + ggplot2::guides(shape = .metro_role_guide(r, keys, top))
    trial <- if (r == rows[[1L]]) drawn else draw(arranged)
    if (short(trial)) {
      if (fits(trial)) return(trial)
      kept <- trial
    }
    # ggplot2 fills the rows in turn, so key i is in column (i - 1) %% columns + 1.
    column <- (seq_len(n) - 1L) %% columns + 1L
    total <- vapply(widths, function(w) sum(tapply(w, column, max)), numeric(1))
    predicted <- trial$width - total[[1L]] + total
    saving <- (columns - 1L) * (spacing - close)
    for (closer in c(FALSE, TRUE)) {
      if (closer && saving <= 0) next
      choices <- which(fits(trial, predicted - closer * saving))
      # Without closer columns, at least one label must go on two lines.
      if (!closer) choices <- choices[choices > 1L]
      if (!length(choices)) next
      choice <- choices[[1L]]
      candidate <- if (choice > 1L) relabel(arranged,
        replace(plain, wrapped[[choice]], two[wrapped[[choice]]])) else arranged
      if (closer) candidate <- candidate + ggplot2::theme(legend.key.spacing.x = grid::unit(close, "mm"))
      tried <- draw(candidate)
      if (fits(tried) && short(tried)) return(tried)
    }
  }
  # Nothing fits: keep the plain arrangement with the most rows that lies on
  # the page, or else the first one, as the plot arranges it.
  if (is.null(kept)) drawn else kept
}

# The gtable's null-unit ratio already includes coord_fixed(), transformed
# ranges and theme(aspect.ratio). Free coordinates use the routed extent as
# their preferred aspect, accounting for a displayed axis swap.
.metro_panel_aspect <- function(plot, table) {
  panel <- which(table$layout$name == "panel")
  if (length(panel) == 1L && any(table$respect)) {
    position <- table$layout[panel, ]
    width <- table$widths[position$l]; height <- table$heights[position$t]
    if (grid::unitType(width) == "null" && grid::unitType(height) == "null" &&
        as.numeric(width) > 0) return(as.numeric(height) / as.numeric(width))
  }
  extent <- attr(plot, "metrodag_extent")
  if (inherits(plot$coordinates, "CoordFlip")) extent <- rev(extent)
  extent[2L] / extent[1L]
}

.metro_plot_height <- function(plot, width, table = .metro_table(plot)) {
  fixed_width <- grid::convertWidth(sum(table$widths), "mm", valueOnly = TRUE)
  fixed_height <- grid::convertHeight(sum(table$heights), "mm", valueOnly = TRUE)
  max(1, width - fixed_width) * .metro_panel_aspect(plot, table) + fixed_height
}

# The height (mm) at which save_metro_dag() exports a figure without a given
# `height`: its natural height, from .metro_plot_height(), kept within 45 to
# 220 mm.
.metro_automatic_height <- function(natural) max(45, min(220, natural))

# Carry the final theme into the device-space layer, including themes added
# after metro_dag(). A bare ggplotGrob() uses the conservative panel bounds.
# Given the figure size (mm) when the plot is the whole figure, also record
# which dimension limits the panel and the room available to it, so size
# errors can name the dimension that helps.
.metro_plot_gtable <- function(plot, size = NULL)
  .metro_configure_gtable(.metro_table(plot), plot, size)

# The configuration step of .metro_plot_gtable() for a gtable built already.
# A comparison passes each panel its cell as `size`, the fixed widths and
# heights shared by its panels as `fixed` (mm), and its grid of panels as
# `comparison` (columns, rows, gap, the height of the shared legend and key),
# so that size advice can be given for the whole figure, and the text of the
# whole figure as `text` (text runs, from .metro_grob_text()). Each panel
# learns whether the figure has a key of its codes (`keyed`), without which
# it draws none, and the text drawn around it, which it checks for characters
# that the device may not draw (.metro_missing_glyphs()). Given a `record`
# (.metro_text_record()), the titles, legends, key and rank headers are
# measured where they are drawn (.metro_probe_table()), the panels record
# what they draw (.metro_record_drawing()), and the record keeps the
# configuration of the first MetroDAG panel as `config`.
.metro_configure_gtable <- function(table, plot, size = NULL, fixed = NULL, comparison = NULL,
  text = NULL, record = NULL) {
  margin <- ggplot2::calc_element("plot.margin", ggplot2::theme_get() + plot$theme)
  limiting <- available <- NULL
  if (!is.null(size)) {
    if (is.null(fixed)) fixed <- c(grid::convertWidth(sum(table$widths), "mm", valueOnly = TRUE),
      grid::convertHeight(sum(table$heights), "mm", valueOnly = TRUE))
    available <- size - fixed
    # Automatic export heights fit the panel exactly; a tie means the width
    # limits it, since a wider export also grows the height.
    limiting <- if (available[1L] * .metro_panel_aspect(plot, table) <=
      available[2L] + 0.5) "width" else "height"
  }
  # The text that actually draws the rank headers, for the overlap and glyph
  # checks. A panel drawn without this function does not know it.
  final <- ggplot2::theme_get() + plot$theme
  header_text <- function(config) {
    if (is.null(config$rank_header)) return(NULL)
    element <- ggplot2::calc_element(.metro_header_element(config$rank_header$side,
      inherits(plot$coordinates, "CoordFlip"))[1L], final)
    if (!inherits(element, "element_text")) return(list(blank = TRUE))
    list(size = element$size, face = element$face, family = element$family,
      lineheight = element$lineheight, angle = if (is.null(element$angle)) 0 else element$angle)
  }
  figure_text <- unique(rbind(.metro_grob_text(table), text))
  config <- NULL
  set_margin <- function(grob) {
    if (inherits(grob, "metrodag_grob")) {
      grob$config$label_margin <- margin
      grob$config$limiting <- limiting
      grob$config$figure_size <- size
      grob$config$available <- available
      grob$config$comparison <- comparison
      grob$config$header_text <- header_text(grob$config)
      grob$config$figure_text <- figure_text
      grob$config$keyed <- "key" %in% table$layout$name || isTRUE(comparison$keyed)
      grob$config$figure_record <- record
      if (is.null(config)) config <<- grob$config
    }
    if (inherits(grob, "gTree"))
      grob$children <- do.call(grid::gList, lapply(grob$children, set_margin))
    grob
  }
  table$grobs <- lapply(table$grobs, set_margin)
  if (is.null(record) || is.null(config)) return(table)
  if (is.null(record$config)) record$config <- config
  .metro_probe_table(table, plot, config, record)
}

# Wrap at draw time, not when the ggplot is constructed, so resizing, print(),
# viewports and ordinary ggsave() all use the actual device's font metrics.
#' @export
#' @importFrom grid makeContent
makeContent.metrodag_plot_grob <- function(x) {
  if (.metro_take_prebuilt(x)) return(x)
  .metro_capture_draw_error(.metro_collecting_state(x$plot), x, {
    .metro_reset_text_metrics()
    width <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
    height <- grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
    prepared <- .metro_prepared(x$plot, width, function() .metro_prepare_plot(x$plot, width, height = height))
    # Size advice applies only when this plot is the whole figure, not a
    # cell of a composition or a user viewport.
    device <- grDevices::dev.size("in") * 25.4
    whole <- all(abs(c(width, height) - device) < 0.5)
    # Its titles, legends and rank headers are measured as they are drawn,
    # and those that run off the page are reported once the plot is drawn.
    record <- .metro_text_record()
    grid::setChildren(x, if (is.null(prepared)) grid::gList() else grid::gList(
      .metro_configure_gtable(prepared$table, prepared$plot, if (whole) c(width, height), record = record),
      .metro_text_reporter(record)))
  })
}

# The export token of a plot or comparison drawn by save_metro_dag(): an
# environment shared by its MetroDAG panels, or NULL.
.metro_export_token <- function(plot) {
  token <- NULL
  .metro_map_panels(plot, function(params, panel) {
    if (is.null(token)) token <<- params$config$export$prepared
    params
  })
  token
}

# The content of a plot or comparison at `width` mm, from `prepare()`. When
# save_metro_dag() has measured the figure at this width on the same device
# type, its final render uses the content prepared then, once, instead of
# preparing it again, unless that content depends on the height of the
# preflight page (a theme unit in npc, say). An export with an explicit height has no preflight:
# its render prepares the content, and an error doing so is kept for
# save_metro_dag() to raise once the device is closed, as a preflight error
# is; nothing is drawn (NULL).
.metro_prepared <- function(plot, width, prepare) {
  token <- .metro_export_token(plot)
  if (is.null(token)) return(prepare())
  if (!is.null(token$content) && identical(token$width, width) && !isTRUE(token$content$relative)) {
    content <- token$content
    token$content <- NULL
    return(content)
  }
  if (!isTRUE(token$explicit)) return(prepare())
  tryCatch(prepare(), error = function(e) {
    token$error <- e
    NULL
  })
}

# Problems found while drawing are collected and raised once drawing has
# returned, as for exports. With R 4.6, an error raised inside makeContent()
# leaves the device locked: the next dev.off() then warns
# "Killing locked device".
# An error from ggplot2 or an added layer is raised as it was.
#' @export
#' @importFrom grid grid.draw
grid.draw.metrodag_plot <- function(x, recording = TRUE) {
  # patchwork copies the last plot's class onto the composition; let patchwork
  # draw every panel rather than only the last MetroDAG plot.
  if (inherits(x, "patchwork")) return(.metro_draw_composition(x))
  grid::grid.draw(as_metro_grob(x), recording = recording)
}

# save_metro_dag() marks a composition whose last plot is not a MetroDAG plot,
# and a wrap_elements() composition, with this class, so that it is drawn the
# same way.
#' @export
grid.draw.metrodag_composition <- function(x, recording = TRUE) .metro_draw_composition(x)

# patchwork draws a composition, every panel of it, once the text metrics are
# reset (see .metro_reset_text_metrics()) on the page that the reset starts.
# It is drawn as print() draws it, from the table that patchworkGrob()
# builds, with its text measured as it is drawn: the text that runs off the
# page is reported once the composition has been drawn.
.metro_draw_composition <- function(x) {
  # Drawing prints an internal copy; the caller's plot stays the last plot.
  on.exit(ggplot2::set_last_plot(x), add = TRUE)
  .metro_draw_collected(x, function(p) {
    .metro_reset_text_metrics()
    if (!inherits(p, "patchwork")) return(print(p, newpage = FALSE))
    owner <- NULL
    .metro_map_panels(p, function(params, panel) {
      if (is.null(owner)) owner <<- list(config = params$config, header = "", beside = FALSE)
      params
    })
    owner$config$diagnostic_panel <- NA_character_
    record <- .metro_text_record()
    table <- .metro_probe_composition(patchwork::patchworkGrob(p), record, owner)
    grDevices::recordGraphics(requireNamespace("patchwork", quietly = TRUE), list(),
      getNamespace("patchwork"))
    # As print() does, patchwork says when a viewport is too small, and
    # other errors leave what was drawn.
    tryCatch(grid::grid.draw(table), error = function(e) {
      if (inherits(e, "simpleError") && identical(deparse(conditionCall(e)[[1L]]), "grid.Call"))
        stop("The viewport may be too small to show this patchwork. Please make the window larger.",
          call. = FALSE)
    })
    grid::grid.draw(.metro_text_reporter(record))
    invisible(p)
  })
}

# The grob from as_metro_grob() is drawn the same way, unless it is part of a
# figure whose problems are already being collected, such as a composition
# that save_metro_dag() draws.
# Grid draws the children of a grob without recording them: a composition
# that patchwork prints, gridExtra::grid.arrange(), a gtable and a gTree
# draw the grob with `recording = FALSE`. An error raised then would stop
# the other grob half drawn, and patchwork's print() drops such errors
# without a word, so the grob only warns there, and marks what it leaves
# out (see .metro_draw_collected()).
#' @export
grid.draw.metrodag_plot_grob <- function(x, recording = TRUE) {
  if (.metro_drawn_by_grid(x$plot)) return(NextMethod())
  .metro_draw_collected(x$plot, function(p) {
    x$plot <- p
    .metro_draw_whole(x, .metro_collecting_state(p), recording)
  }, rethrow = TRUE, nested = !isTRUE(recording))
}

#' @export
print.metrodag_plot <- function(x, newpage = is.null(vp), vp = NULL, ...) {
  ggplot2::set_last_plot(x)
  if (newpage) grid::grid.newpage()
  # Match ggplot's recording boundary so knitr/evaluate capture consecutive
  # plots independently and replay can resolve our grid methods.
  grDevices::recordGraphics(requireNamespace("metrodag", quietly = TRUE), list(), getNamespace("metrodag"))
  if (!is.null(vp)) {
    if (is.character(vp)) {
      grid::seekViewport(vp)
      on.exit(grid::upViewport(), add = TRUE)
    } else {
      grid::pushViewport(vp)
      on.exit(grid::popViewport(), add = TRUE)
    }
  }
  grid::grid.draw(x)
  invisible(x)
}

# Use the S3 method directly so both classes retain its graphics recording
# behaviour, including notebooks that draw and diagnose plots in later chunks.
#' @export
print.metrodag_comparison <- print.metrodag_plot

#' @export
plot.metrodag_comparison <- function(x, ...) print(x, ...)

#' @export
plot.metrodag_plot <- function(x, ...) print(x, ...)

# Render beside the destination, then publish only a complete figure. POSIX
# rename replaces atomically; platforms that cannot replace an existing file
# retain a recoverable backup until the new file has been installed.
.metro_replace_file <- function(temporary, filename) {
  # Checked again: the file may have been made read-only while rendering.
  .metro_check_writable(filename)
  if (.metro_rename_file(temporary, filename)) return(invisible(filename))
  if (!file.exists(filename) || dir.exists(filename))
    stop(sprintf("Could not move the completed figure to %s.", filename), call. = FALSE)
  backup <- tempfile(pattern = ".metrodag-backup-", tmpdir = dirname(filename))
  if (!.metro_rename_file(filename, backup)) stop(sprintf(
    "Could not replace %s (is it open in another program?); the existing file is unchanged.",
    filename), call. = FALSE)
  if (.metro_rename_file(temporary, filename)) {
    if (!.metro_remove_file(backup)) warning(sprintf(
      "Saved %s, but could not delete the previous version, kept as %s.", filename, backup), call. = FALSE)
    return(invisible(filename))
  }
  if (!.metro_rename_file(backup, filename)) stop(sprintf(paste(
    "Could not replace %s (is it open in another program?) or restore it.",
    "The original file is preserved at %s."), filename, backup), call. = FALSE)
  stop(sprintf("Could not replace %s (is it open in another program?); the existing file has been restored.",
    filename), call. = FALSE)
}

# The file operations of .metro_replace_file(), kept apart so that tests can
# make each one fail. Removal clears a read-only attribute (Windows) first.
.metro_rename_file <- function(from, to) suppressWarnings(file.rename(from, to))
.metro_remove_file <- function(path) {
  unlink(path, force = TRUE)
  !file.exists(path)
}

# ggsave() cannot open a read-only file. Renaming over one would succeed
# (on Windows by way of a backup), leaving a writable file where a read-only
# one was, so an existing file must be writable.
.metro_check_writable <- function(filename) {
  if (file.exists(filename) && !.metro_writable(filename)) stop(sprintf(
    "Cannot replace %s: the file is read-only. Make it writable or choose another `filename`.",
    filename), call. = FALSE)
  invisible(TRUE)
}

# Whether the existing file `filename` can be written. file.access() only
# advises: on Windows it sees nothing but the read-only attribute, on network
# shares it can be wrong, and for root it always succeeds. So a file that it
# reports as not writable (`advised` FALSE) is opened to append, which
# neither truncates nor writes it, and is writable if that succeeds.
.metro_writable <- function(filename, advised = file.access(filename, 2L) == 0L) {
  if (advised) return(TRUE)
  suppressWarnings(tryCatch({
    con <- file(filename, open = "ab")
    close(con)
    TRUE
  }, error = function(e) FALSE))
}

# A blank preflight page measures annotations with exactly the chosen device,
# including user-supplied fonts/device options. It never draws a reduced DAG.
# Errors are kept for save_metro_dag() to raise after the page is closed,
# rather than raised here, which with R 4.6 would leave the device locked.
# The content prepared for the measurement is kept, with its width, for the
# final render.
#' @export
#' @importFrom grid makeContent
makeContent.metrodag_measure_grob <- function(x) {
  width <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  state <- x$state
  tryCatch({
    .metro_reset_text_metrics()
    if (inherits(x$plot, "metrodag_comparison")) {
      measured <- .metro_measure_comparison(x$plot, width)
      state$height <- measured$height
      state$rows <- measured$rows
      state$content <- measured
    } else {
      prepared <- .metro_prepare_plot(x$plot, width)
      state$height <- .metro_plot_height(prepared$plot, width, prepared$table)
      state$content <- prepared
    }
    state$width <- width
  }, error = function(e) state$error <- e)
  grid::setChildren(x, grid::gList())
}

# Journal column presets, converted to the caller's units.
.metro_width_presets <- c(single = 85, `1.5` = 120, double = 180)

.metro_width <- function(width, units) {
  if (is.character(width) && length(width) == 1L && !is.na(width)) {
    if (!width %in% names(.metro_width_presets))
      stop(sprintf("`width` must be a positive number or one of: %s.",
        paste0('"', names(.metro_width_presets), '"', collapse = ", ")), call. = FALSE)
    return(.metro_width_presets[[width]] / switch(units, mm = 1, cm = 10, `in` = 25.4))
  }
  .assert_number(width, "width", strict = TRUE)
  width
}

# Device arguments in the `...` of save_metro_dag() or diagnose_metro_dag()
# (`where`) that would fail in the device or are not the way to set what they
# set: the file extension chooses the device and `dpi` sets the resolution.
# MetroDAG text has a font family of its own, so a device's default font
# reaches only other plots in a composition, whose themes can set it. Stop
# with what to use instead.
.metro_check_device_dots <- function(dots, where) {
  instead <- c(
    device = "The extension of `filename` chooses the format: .pdf, .svg, .eps, .ps, .png or .tiff",
    res = "Set the resolution of PNG and TIFF files with `dpi`",
    family = paste("Set the font with `family` in metro_dag() or plot_metro_dag(), and the font",
      "of other plots in a composition with their theme"))
  given <- intersect(names(dots), names(instead))
  if (!length(given)) return(invisible(TRUE))
  stop(paste(sprintf("%s does not take `%s`. %s.", where, given, instead[given]), collapse = " "),
    call. = FALSE)
}

# The font families that the text of a figure asks for: the `family` of each
# MetroDAG panel, every family set in the themes of its plots, whether or not
# that element is drawn, and every family given to a layer, as in
# annotate("text", family = "serif"). The empty family is the device's
# default.
.metro_figure_families <- function(plot) {
  families <- character()
  add <- function(family) if (is.character(family)) families <<- c(families, family)
  add_theme <- function(theme) for (name in names(theme)) {
    element <- theme[[name]]
    if (inherits(element, "element_text")) add(element$family)
  }
  visit <- function(x) {
    if (inherits(x, "metrodag_comparison")) {
      for (panel in c(x$plots, list(x$legend_plot))) visit(panel)
      return(invisible(NULL))
    }
    if (inherits(x, "patchwork")) {
      for (patch in x$patches$plots) visit(patch)
      add_theme(x$patches$annotation$theme)
    }
    if (inherits(x, "wrapped_patch")) for (grob in attr(x, "grobs")) {
      if (inherits(grob, "metrodag_plot_grob")) visit(grob$plot)
      if (inherits(grob, "metrodag_comparison_grob")) visit(grob$comparison)
      if (inherits(grob, c("ggplot", "patchwork"))) visit(grob)
    }
    if (inherits(x, "ggplot")) {
      add_theme(ggplot2::theme_get() + x$theme)
      for (layer in x$layers) {
        add(layer$aes_params$family)
        if (inherits(layer$geom, "GeomMetroDag")) add(layer$geom_params$config$family)
      }
    }
    invisible(NULL)
  }
  visit(plot)
  unique(families[!is.na(families) & nzchar(families)])
}

# Vector devices prefer Cairo for font embedding; warn once per fallback so
# the user knows the PDF/EPS will reference fonts instead of embedding them.
# The base devices draw only the families in their font databases, and
# postscript() only those it is opened with, so it is opened with R's
# standard families and those of `plot`. Any other family stops the export:
# pdf() would fail while drawing it, and postscript() would draw it in its
# default font, measured with other metrics. Without svglite,
# grDevices::svg() draws text as outlines; that is warned once per export too.
.metro_export_device <- function(ext, plot = NULL) {
  cairo <- .metro_cairo_available()
  # Stop unless the base device `name` can draw every family of `plot`; then
  # warn that it does not embed fonts, and return those families.
  fallback <- function(name, database) {
    families <- .metro_figure_families(plot)
    unknown <- setdiff(families, names(database))
    if (length(unknown)) stop(sprintf(paste0(
      "Cairo is not available, and grDevices::%s() cannot draw font %s %s. Use R with Cairo ",
      "support, save as SVG (with svglite) or PNG, or choose a family listed by ",
      "grDevices::%sFonts(), such as \"sans\"."), name,
      if (length(unknown) == 1L) "family" else "families",
      paste0("\"", unknown, "\"", collapse = ", "), name), call. = FALSE)
    warning(sprintf("Cairo is not available; using grDevices::%s(), which does not embed fonts.", name), call. = FALSE)
    families
  }
  switch(ext,
    pdf = if (cairo) grDevices::cairo_pdf else { fallback("pdf", grDevices::pdfFonts()); grDevices::pdf },
    svg = if (.metro_svglite_available()) svglite::svglite else {
      warning("'svglite' is not installed; using grDevices::svg(), which draws text as outlines. ",
        "Install the optional 'svglite' package for editable, searchable text.", call. = FALSE)
      grDevices::svg
    },
    eps = , ps = if (cairo) function(filename, width, height, ...)
      grDevices::cairo_ps(filename, width = width, height = height, ..., onefile = FALSE, fallback_resolution = 600)
    else {
      required <- unique(c("sans", "serif", "mono", fallback("postscript", grDevices::postscriptFonts())))
      # Fonts given as a device argument are included too.
      function(filename, width, height, ..., fonts = NULL)
        grDevices::postscript(filename, width = width, height = height, ..., fonts = unique(c(required, fonts)),
          onefile = FALSE, horizontal = FALSE, paper = "special")
    },
    png = "png", tiff = "tiff", tif = "tiff", NULL)
}

#' Convert a MetroDAG figure to a grid grob for composition
#'
#' The returned grob wraps titles, places labels and checks clearances when it
#' is drawn, using the size it is given, exactly as printing the plot does.
#' Use it to combine MetroDAG figures with other plots, for example with
#' `patchwork::wrap_elements(full = as_metro_grob(p))`, or place it with
#' `grid::grid.draw()` inside a viewport.
#'
#' Plain `ggplot2::ggplotGrob()` and patchwork's default handling also work,
#' and labels then keep the plot's default margins; but titles are not
#' re-wrapped to the final width, a plot with `codes` is drawn with its full
#' labels and no key, and a shape scale added to the plot shows
#' the keys' internal names in the legend (see the `legend` argument of
#' [plot_metro_dag()]), so prefer this function for titled panels and for
#' such plots.
#' Drawn on its own, the grob raises its problems once drawing returns, as a
#' printed plot does. Drawn inside another grob (a patchwork composition,
#' `gridExtra::grid.arrange()` or a `gTree`), it only warns, whatever its
#' `on_error`: an error raised there would stop the other grob half drawn,
#' and patchwork's `print()` method drops such errors without a message. A
#' figure too small for its cell is drawn as `on_error = "warn"` draws it,
#' with what fits and marked in one corner (for example "Incomplete: 2
#' arrows not drawn"), and the warning says that it is incomplete. A
#' MetroDAG plot added to a composition directly, when the composition is
#' printed, and one drawn from `ggplot2::ggplotGrob()` are drawn and
#' reported the same way. A figure
#' that cannot be drawn at all, because a layer added to it fails, say,
#' leaves its cell empty, and the warning gives the error.
#' [save_metro_dag()] still refuses such a composition, and
#' [diagnose_metro_dag()] reports every panel's problems (both with an
#' explicit `height`).
#'
#' The grob has no alt text: `ggplot2::get_alt_text()` fails on it, and
#' returns `""` for a patchwork composition whose last plot it is. Give the
#' composition the plot's text with
#' `+ ggplot2::labs(alt = ggplot2::get_alt_text(p))`, or pass a text where
#' the figure is shown, as the knitr chunk option `fig.alt` or as
#' `shiny::renderPlot(..., alt = )`.
#'
#' @param plot A MetroDAG plot, layout or result of [compare_metro_dags()].
#' @return A grid `gTree` of class `metrodag_plot_grob`, or
#'   `metrodag_comparison_grob` for a comparison. It holds the figure and lays
#'   it out each time it is drawn, at the size of the viewport it is drawn in.
#' @family functions to inspect and export figures
#' @examples
#' p <- metro_dag(metrodag_examples("causal"), exposure = "X", outcome = "Y")
#' g <- as_metro_grob(p)
#' grid::grid.newpage()
#' grid::grid.draw(g)
#' @export
as_metro_grob <- function(plot) {
  if (inherits(plot, "patchwork"))
    stop("`plot` is a patchwork composition; place it with patchwork::wrap_elements(full = <composition>) instead of as_metro_grob().", call. = FALSE)
  if (inherits(plot, "metrodag_layout")) plot <- plot_metro_dag(plot)
  if (inherits(plot, "metrodag_comparison"))
    return(grid::gTree(comparison = plot, cl = "metrodag_comparison_grob"))
  if (!inherits(plot, "metrodag_plot"))
    stop("`plot` must be a MetroDAG plot, layout or comparison.", call. = FALSE)
  grid::gTree(plot = plot, cl = "metrodag_plot_grob")
}
