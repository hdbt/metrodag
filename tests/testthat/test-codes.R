# `codes` draws a short code at each station and gives the labels in a key
# below the drawing. The key is part of the figure: its automatic height, the
# checks of its text and a comparison's shared rows all count it.

.test_codes_labels <- c(U = "Childhood circumstances", C = "Educational attainment",
  S = "Smoking history", X = "Physical activity", M = "Systolic blood pressure",
  Y = "Cardiovascular disease")
.test_codes_layout <- .test_once(function() layout_metro_dag(metrodag_examples("causal")))
.test_codes_plot <- function(..., labels = .test_codes_labels)
  metro_dag(.test_codes_layout(), labels = labels, exposure = "X", outcome = "Y", ...)
.test_codes_views <- list(Crude = list(exposure = "X", outcome = "Y", unadjusted = TRUE),
  Adjusted = list(exposure = "X", outcome = "Y", adjusted = c("C", "S")))

# The codes of a plot, named by node, in the order of its key.
.test_codes <- function(p) {
  key <- attr(p, "metrodag_codes")
  if (is.null(key)) NULL else stats::setNames(key$code, key$node)
}

# The text of an SVG file: each string, its left and right edges, its
# baseline, its font size and whether it is bold.
.test_svg_text <- function(file) {
  bounds <- .svg_text_bounds(file)
  value <- function(pattern) as.numeric(sub(pattern, "\\1", bounds$text))
  data.frame(text = sub(".*>([^<]*)</text>.*", "\\1", bounds$text), left = bounds$left,
    right = bounds$right, y = value(".* y='([^']+)'.*"), size = value(".*font-size: *([0-9.]+)px.*"),
    bold = grepl("font-weight: bold", bounds$text, fixed = TRUE), stringsAsFactors = FALSE)
}

.test_exported_text <- function(p, ...) {
  skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  save_metro_dag(file, p, ...)
  expect_identical(.svg_text_off_page(file), character())
  .test_svg_text(file)
}

# What `draw()` draws on an svglite page, as text, and its warnings.
.test_drawn_text <- function(draw, width = 180, height = 110) {
  skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  warned <- list()
  svglite::svglite(file, width / 25.4, height / 25.4)
  tryCatch(withCallingHandlers(draw(), warning = function(w) {
    warned[[length(warned) + 1L]] <<- w
    invokeRestart("muffleWarning")
  }), finally = grDevices::dev.off())
  list(text = .test_svg_text(file), warnings = warned)
}

# The height of the key of `p` laid out in `width` mm on a base PDF device.
.test_key_height <- function(p, width) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  .metro_key_grob(attr(p, "metrodag_codes"), width, ggplot2::theme_get() + p$theme)$height
}

test_that("codes are the node names when these are short, and numbers otherwise", {
  p <- .test_codes_plot(codes = TRUE)
  nodes <- c("C", "M", "S", "U", "X", "Y")
  expect_identical(attr(p, "metrodag_codes"), data.frame(node = nodes, code = nodes,
    label = unname(.test_codes_labels[nodes]), stringsAsFactors = FALSE))
  # The codes annotate the layout, which stays as it is.
  expect_identical(attr(p, "metrodag_layout"), attr(.test_codes_plot(), "metrodag_layout"))
  # Four characters are short, and five are not.
  labels <- c(Diet = "Dietary pattern", BMI = "Body mass index")
  short <- data.frame(from = "Diet", to = "BMI")
  expect_identical(.test_codes(metro_dag(short, labels = labels, codes = TRUE)),
    c(BMI = "BMI", Diet = "Diet"))
  long <- data.frame(from = "Drink", to = "BMI")
  key <- attr(metro_dag(long, codes = TRUE), "metrodag_codes")
  expect_identical(key$code, c("1", "2"))
  expect_identical(key$label, c("Drink", "BMI"))
  expect_identical(.test_codes(metro_dag(long, labels = c(Drink = "Alcohol use", BMI = "Body mass index"),
    codes = "names")), c(BMI = "BMI", Drink = "Drink"))
  # Names that differ only by white space at their ends look alike.
  alike <- data.frame(from = c("A ", "A"), to = "B")
  expect_identical(unname(.test_codes(suppressWarnings(metro_dag(alike, codes = TRUE)))), c("1", "2", "3"))
})

test_that("numbers and letters follow the drawing in every direction", {
  layouts <- .test_layouts_by_direction(metrodag_examples("causal"))
  for (d in .test_directions) {
    numbers <- attr(metro_dag(layouts[[d]], codes = "numbers"), "metrodag_codes")
    expect_identical(numbers$code, as.character(1:6), info = d)
    at <- layouts[[d]]$nodes[match(numbers$node, layouts[[d]]$nodes$node), ]
    along <- switch(d, right = at$x, left = -at$x, up = at$y, down = -at$y)
    across <- if (d %in% c("right", "left")) -at$y else at$x
    expect_true(all(diff(along) > 0 | (diff(along) == 0 & diff(across) > 0)), info = d)
    small <- attr(metro_dag(layouts[[d]], codes = "letters"), "metrodag_codes")
    expect_identical(small$code, letters[1:6], info = d)
    expect_identical(small$node, numbers$node, info = d)
  }
  many <- .metro_letters(800L)
  expect_identical(many[c(1L, 26L, 27L, 52L, 53L, 702L, 703L)], c("a", "z", "aa", "az", "ba", "zz", "aaa"))
  expect_false(anyDuplicated(many) > 0L)
})

test_that("the caller's own codes are sorted, and other stations keep their labels", {
  own <- .test_codes_plot(codes = c(Y = "L10", X = "L2", M = "l1", S = " P  A "))
  expect_identical(.test_codes(own), c(M = "l1", X = "L2", Y = "L10", S = "P A"))
  expect_identical(.test_codes(.test_codes_plot(codes = c(Y = 10, X = 2))), c(X = "2", Y = "10"))
  expect_identical(.test_codes(.test_codes_plot(codes = factor(c(X = "PA")))), c(X = "PA"))
  # A label that is already the code needs no entry.
  mixed <- .test_codes_plot(labels = .test_codes_labels["X"], codes = TRUE)
  expect_identical(.test_codes(mixed), c(X = "X"))
  text <- .test_exported_text(.test_codes_plot(codes = c(X = "PA"), legend = FALSE), width = 180)
  expect_identical(text$text[text$bold], "PA")
  expect_identical(sum(text$text == "PA"), 2L)
  expect_identical(sum(text$text == "Physical activity"), 1L)
  expect_false(any(grepl("Educational", text$text[text$y >= min(text$y[text$bold])], fixed = TRUE)))
  expect_true(any(grepl("Educational", text$text, fixed = TRUE)))
})

test_that("a code can be told from every other mark in the figure", {
  refused <- function(codes, message, ...)
    expect_error(.test_codes_plot(codes = codes, ...), message, fixed = TRUE)
  refused(c(X = "A", Y = "A"), "`codes` gives `X` and `Y` the same code, \"A\".")
  refused(c(X = "Smoking history"), paste("`codes` gives `X` the code \"Smoking history\", which is the",
    "label of `S`; choose another code."))
  # Node groups are marked with numbers in the drawing and the legend.
  groups <- list("Early life" = c("U", "C"))
  expect_identical(.test_codes(.test_codes_plot(codes = TRUE, node_groups = groups)),
    .test_codes(.test_codes_plot(codes = TRUE)))
  refused("numbers", "a number, but numbers mark the `node_groups`; use codes = \"letters\" or codes of your own.",
    node_groups = groups)
  refused(c(X = "7"), "`codes` gives `X` a number, but numbers mark the `node_groups`", node_groups = groups)
  long <- data.frame(from = "Drink", to = "BMI")
  expect_identical(.test_codes(metro_dag(long, codes = TRUE, node_groups = list(Habit = "Drink"))),
    c(Drink = "a", BMI = "b"))
  numbered <- data.frame(from = 1, to = 2)
  labels <- c("1" = "Alcohol use", "2" = "Body mass index")
  expect_identical(.test_codes(metro_dag(numbered, labels = labels, codes = TRUE)), c("1" = "1", "2" = "2"))
  expect_identical(.test_codes(metro_dag(numbered, labels = labels, codes = TRUE,
    node_groups = list(Habit = "1"))), c("1" = "a", "2" = "b"))
})

test_that("codes are checked as labels are", {
  refused <- function(codes, message, ...)
    expect_error(.test_codes_plot(codes = codes, ...), message, fixed = TRUE)
  form <- paste("`codes` must be TRUE, FALSE, \"names\", \"numbers\", \"letters\" or codes named by node,",
    "for example c(X = \"BMI\").")
  for (value in list(NA, "number", c("a", "b"), list(X = "a"), character(), 1)) refused(value, form)
  refused(c(Z = "z"), "`codes` names a node not in the graph: `Z`.")
  refused(stats::setNames(c("a", "b"), c("X", "")), "`codes` has `b` without a node name.")
  refused(c(X = "a", X = "b"), "`codes` names `X` more than once.")
  broken <- "caf\xe9"
  Encoding(broken) <- "UTF-8"
  for (value in c("", " ", "a\nb", NA, broken)) refused(c(X = value),
    "`codes` needs a code on one line for `X`; leave a node out to keep its label.")
  refused(TRUE, "`codes` stand in for the labels, which `labels = FALSE` leaves out", labels = FALSE)
  expect_error(.test_codes_plot(code = TRUE), "Did you mean `codes`?", fixed = TRUE)
  expect_error(compare_metro_dags(.test_codes_layout(), list(Crude = list(exposure = "X", codes = TRUE))),
    "`codes` applies to every panel: give it to compare_metro_dags() itself.", fixed = TRUE)
})

test_that("stations without a label take no code", {
  # A blank label takes only a code of the caller's, which stands for the name.
  expect_identical(.test_codes(.test_codes_plot(labels = c(C = "", X = "Physical activity"), codes = TRUE)),
    c(X = "X"))
  expect_identical(attr(.test_codes_plot(labels = c(C = ""), codes = c(C = "Edu")), "metrodag_codes"),
    data.frame(node = "C", code = "Edu", label = "C", stringsAsFactors = FALSE))
  # Neither do the unlabelled common causes drawn for bidirected arcs.
  skip_if_not_installed("dagitty")
  arcs <- dagitty::dagitty("dag { X -> M -> Y ; X <-> Y }")
  p <- metro_dag(arcs, bidirected = "latent", codes = "numbers")
  expect_identical(.test_codes(p), c(X = "1", M = "2", Y = "3"))
  hidden <- setdiff(attr(p, "metrodag_layout")$nodes$node, c("X", "M", "Y"))
  expect_length(hidden, 1L)
  expect_error(metro_dag(arcs, bidirected = "latent", codes = stats::setNames("u", hidden)),
    "`codes` names a node not in the graph", fixed = TRUE)
})

test_that("figures without anything to explain stay as they are", {
  skip_if_not_installed("svglite")
  # The labels are the node names, and so are the codes.
  same <- .test_codes_plot(codes = TRUE, labels = TRUE)
  for (p in list(same, .test_codes_plot(codes = FALSE), .test_codes_plot(codes = NULL)))
    expect_null(attr(p, "metrodag_codes"))
  drawn <- lapply(list(same, .test_codes_plot(labels = TRUE)), function(p) {
    file <- tempfile(fileext = ".svg")
    on.exit(unlink(file), add = TRUE)
    save_metro_dag(file, p, width = 180)
    readLines(file, warn = FALSE)
  })
  expect_identical(drawn[[1L]], drawn[[2L]])
})

test_that("a figure has its codes at the stations and their labels in the key", {
  skip_if_not_installed("svglite")
  p <- .test_codes_plot(codes = TRUE)
  key <- attr(p, "metrodag_codes")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  save_metro_dag(file, p, width = 180)
  text <- .test_svg_text(file)
  shapes <- .svg_primitives(file, c("circle", "polyline", "polygon"))
  # Each code is drawn at its station and, in bold, in the key, which reads
  # down its columns.
  bold <- text[text$bold, ]
  expect_identical(bold$text[order(bold$left, bold$y)], key$code)
  legend <- c("Exposure", "Outcome", "Observed")
  expect_true(all(legend %in% text$text))
  for (i in seq_len(nrow(key))) {
    entry <- bold[bold$text == key$code[i], ]
    label <- text[text$text == key$label[i], ]
    expect_identical(c(sum(text$text == key$code[i]), nrow(label)), c(2L, 1L), info = key$code[i])
    expect_equal(label$y, entry$y, info = key$code[i])
    expect_gt(label$left, entry$right)
    expect_gt(entry$y, max(text$y[text$text %in% legend]))
  }
  # It has the text of the legend, and follows the theme as the legend does.
  expect_identical(unique(text$size[text$text %in% c(legend, key$label)]), 8)
  smaller <- .test_exported_text(p + ggplot2::theme(legend.text = ggplot2::element_text(size = 6)), width = 180)
  expect_identical(unique(smaller$size[smaller$text %in% c(legend, key$label) | smaller$bold]), 6)
  # Stations and arrows are where they are without codes.
  save_metro_dag(file, .test_codes_plot(), width = 180)
  expect_identical(.svg_primitives(file, c("circle", "polyline", "polygon")), shapes)
})

test_that("the subtitle gives names with their codes, and the alt text names", {
  p <- .test_codes_plot(adjusted = c("C", "S"), codes = c(C = "Edu"))
  expect_identical(p$labels$subtitle, "Adjusted for: Educational attainment (Edu), Smoking history")
  expect_identical(.test_codes_plot(adjusted = "C", codes = TRUE)$labels$subtitle,
    "Adjusted for: Educational attainment (C)")
  alt <- p$labels$alt
  expect_identical(alt, .test_codes_plot(adjusted = c("C", "S"))$labels$alt)
  expect_match(alt, "Educational attainment", fixed = TRUE)
  # A blank label gives way to the node's name, with its code.
  blank <- .test_codes_plot(labels = c(C = ""), adjusted = "C", codes = c(C = "Edu"))
  expect_identical(blank$labels$subtitle, "Adjusted for: C (Edu)")
})

test_that("automatic heights include the key", {
  # Measured on base pdf(), with the same font metrics everywhere. A PDF page
  # measures a whole number of points, 0.35 mm each.
  testthat::local_mocked_bindings(.metro_cairo_available = function() FALSE, .package = "metrodag")
  height <- function(p, width) diagnose_metro_dag(p, width = width, device = "pdf")$dimensions[["height"]]
  added <- function(width, legend) {
    p <- .test_codes_plot(codes = TRUE, legend = legend)
    height(p, width) - height(.test_codes_plot(labels = FALSE, legend = legend), width) -
      .test_key_height(p, width - 11)
  }
  expect_lt(abs(added(85, TRUE) - 2.5), 0.4)
  expect_lt(abs(added(180, TRUE) - 2.5), 0.4)
  # Below the drawing itself, the key leaves the labels the plot's margin.
  expect_lt(abs(added(180, FALSE) - 5.5), 0.4)
  # Six entries take three columns at 180 mm and two at 85 mm.
  expect_equal(.test_key_height(.test_codes_plot(codes = TRUE), 74), 3 * 1.2 * 8 * 25.4 / 72.27)
  expect_equal(.test_key_height(.test_codes_plot(codes = TRUE), 169), 2 * 1.2 * 8 * 25.4 / 72.27)
})

test_that("the key wraps to its width in columns as short as they can be", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  plain <- grid::gpar(fontsize = 8, fontfamily = "sans")
  bold <- grid::gpar(fontsize = 8, fontfamily = "sans", fontface = "bold")
  key <- attr(.test_codes_plot(codes = TRUE), "metrodag_codes")
  lines <- vapply(c(30, 40, 60, 80, 120, 220), function(width) {
    drawn <- .metro_arrange_key(key, width, bold, plain)
    expect_identical(vapply(drawn$text, paste, character(1), collapse = " "), key$label)
    expect_false(is.unsorted(drawn$column))
    expect_equal(drawn$lines, max(tapply(lengths(drawn$text), drawn$column, sum)))
    expect_lte(sum(drawn$code_width + drawn$label_width) + 1.6 * length(drawn$code_width) +
      5 * (length(drawn$code_width) - 1L), width + 1e-6)
    drawn$lines
  }, numeric(1))
  expect_false(is.unsorted(rev(lines)))
  expect_gt(lines[1L], 6)
  expect_identical(lines[4:6], c(3, 2, 1))
  # Entries fill the columns in order, by lines rather than by entries.
  expect_identical(.metro_fill_columns(rep(1L, 11L), 2L), rep(1:2, c(6L, 5L)))
  expect_identical(.metro_fill_columns(c(1L, 2L, 1L, 2L, 2L, 2L, 1L, 1L, 1L), 2L), rep(1:2, c(4L, 5L)))
  expect_identical(.metro_fill_columns(c(1L, 1L, 4L, 1L), 3L), c(1L, 1L, 2L, 3L))
  # A narrow column keeps its width, and the others share what it leaves.
  expect_equal(.metro_share_room(c(10, 40, 50), 70), c(10, 30, 30))
  expect_equal(.metro_share_room(c(10, 20), 70), c(10, 20))
})

test_that("identifiers break in the key where they do at the stations", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  gp <- grid::gpar(fontsize = 8, fontfamily = "sans")
  measure <- .metro_text_measure(gp)
  wrap <- function(label, width) .metro_wrap_entry(label, width, measure)
  expect_identical(wrap("ConnectiveTissueDisorder", 40), "ConnectiveTissueDisorder")
  expect_identical(wrap("ConnectiveTissueDisorder", 28), c("ConnectiveTissue", "Disorder"))
  expect_identical(wrap("systolic_pressure_at_visit_2", 28), c("systolic_pressure_at_", "visit_2"))
  expect_identical(wrap("use of beta-adrenoceptor-antagonists", 28),
    c("use of", "beta-adrenoceptor-", "antagonists"))
  # A capital inside a word of a longer label starts no part.
  expect_identical(wrap("use of McDonaldRestaurants", 28), c("use of", "McDonaldRestaurants"))
  # Only a word wider than the line is broken anywhere.
  cut <- wrap(strrep("m", 40), 28)
  expect_identical(paste(cut, collapse = ""), strrep("m", 40))
  expect_true(all(measure(cut) <= 28))
  # The long names of each half break, so that two columns hold them all.
  names <- c("ConnectiveTissueDisorder", "Genetics", "Coach", "FitnessLevel", "IntraGameProprioception",
    "Injury", "ContactSport", "WarmUpExercises")
  key <- data.frame(node = names, code = as.character(1:8), label = names, stringsAsFactors = FALSE)
  expect_gt(sum(measure(names[c(1L, 5L)])) + 5, 68)
  drawn <- .metro_arrange_key(key, 68, gp, gp)
  expect_identical(drawn$column, rep(1:2, each = 4L))
  expect_identical(lengths(drawn$text)[c(1L, 5L)], c(2L, 2L))
  expect_identical(vapply(drawn$text, paste, character(1), collapse = ""), names)
})

test_that("a narrow figure keeps the whole key on the page", {
  p <- .test_codes_plot(codes = TRUE)
  key <- attr(p, "metrodag_codes")
  text <- .test_exported_text(p, width = 60)
  bold <- text[text$bold, ]
  expect_identical(bold$text[order(bold$left, bold$y)], key$code)
  # The lines of each entry start at one edge, to the right of its code.
  first <- match(key$code, bold$text)
  words <- text[text$y >= min(bold$y) & !text$bold, ]
  expect_true(all(unlist(strsplit(key$label, " ")) %in% unlist(strsplit(words$text, " "))))
  expect_lte(length(unique(round(words$left, 1))), length(unique(round(bold$left[first], 1))))
})

test_that("the key keeps clear of a legend beside the drawing and of a caption", {
  style <- metro_style(legend_position = "right")
  groups <- stats::setNames(as.list(names(.test_codes_labels)), paste("Group", 1:6))
  p <- .test_codes_plot(codes = TRUE, style = style, adjusted = "C", unobserved = "U", node_groups = groups)
  text <- .test_exported_text(p + ggplot2::labs(caption = "Source: simulated data."), width = 180)
  legend <- text[text$text %in% c("Exposure", "Outcome", "Unobserved", names(groups)), ]
  expect_identical(nrow(legend), 9L)
  key <- attr(p, "metrodag_codes")
  entries <- text[text$text %in% key$label | (text$bold & text$text %in% key$code), ]
  expect_identical(nrow(entries), 12L)
  expect_lt(max(entries$right), min(legend$left))
  caption <- text[text$text == "Source: simulated data.", ]
  expect_gt(caption$y, max(entries$y) + 1.5 * 8)
})

test_that("the text of the key is checked", {
  testthat::local_mocked_bindings(.metro_cairo_available = function() FALSE, .package = "metrodag")
  report <- diagnose_metro_dag(.test_codes_plot(codes = c(X = strrep("M", 60))), width = 85, device = "pdf")
  key <- report$issues[startsWith(report$issues$message, "The key runs"), ]
  expect_identical(nrow(key), 1L)
  expect_identical(c(key$type, key$severity), c("text_bounds", "error"))
  expect_identical(key$suggestion, "Increase the export width, or shorten the codes or labels.")
  # A character that the device may draw wrongly, here only in the key.
  report <- diagnose_metro_dag(.test_codes_plot(labels = c(X = "Age \u2265 65 years"), codes = TRUE),
    width = 85, device = "pdf")
  expect_match(report$issues$message[report$issues$type == "text_glyph"], "U+2265", fixed = TRUE)
})

test_that("a comparison has one key for all its panels", {
  for (legend in c(TRUE, FALSE)) {
    compared <- compare_metro_dags(.test_codes_layout(), .test_codes_views, labels = .test_codes_labels,
      codes = TRUE, legend = legend)
    key <- attr(compared$plots[[1L]], "metrodag_codes")
    expect_identical(attr(compared$plots[[2L]], "metrodag_codes"), key)
    text <- .test_exported_text(compared, width = 180)
    bold <- text[text$bold & !text$text %in% names(.test_codes_views), ]
    expect_identical(bold$text[order(bold$left, bold$y)], key$code)
    # Each code is at its station in both panels, and each label only here.
    for (i in seq_len(nrow(key)))
      expect_identical(c(sum(text$text == key$code[i]), sum(text$text == key$label[i])), c(3L, 1L),
        info = key$code[i])
    expect_gt(min(bold$y), max(text$y[!text$text %in% c(key$label, bold$text)]))
    grDevices::pdf(NULL)
    built <- tryCatch(.build_metro_comparison(compared, 180), finally = grDevices::dev.off())
    expect_identical(built$grob$layout$name,
      c("view-1", "view-2", if (legend) "shared-legend", "shared-key"))
    expect_false(any(vapply(built$tables, function(table) "key" %in% table$layout$name, logical(1))))
  }
  # A panel drawn on its own has the key.
  alone <- .test_exported_text(compared$plots$Adjusted, width = 180)
  expect_identical(sort(setdiff(alone$text[alone$bold], "Adjusted")), key$code)
})

test_that("the height and the size advice of a comparison include its key", {
  testthat::local_mocked_bindings(.metro_cairo_available = function() FALSE, .package = "metrodag")
  compare <- function(...) compare_metro_dags(.test_codes_layout(), .test_codes_views, ncol = 1, ...)
  height <- function(x) diagnose_metro_dag(x, width = 85, device = "pdf")$dimensions[["height"]]
  coded <- compare(labels = .test_codes_labels, codes = TRUE)
  key <- .test_key_height(coded$plots[[1L]], 74)
  # The adjusted panel's subtitle takes two lines in both: the codes (C and
  # S) fit on them.
  expect_lt(abs(height(coded) - height(compare(labels = .test_codes_labels)) - key - 4), 0.4)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  built <- .build_metro_comparison(coded, 85, 180)
  legend <- .metro_measure_comparison(coded, 85, 180)$legend_height
  arrangement <- NULL
  visit <- function(grob) {
    if (inherits(grob, "metrodag_grob")) arrangement <<- grob$config$comparison
    for (child in c(grob$grobs, grob$children)) visit(child)
  }
  visit(built$grob)
  expect_true(arrangement$keyed)
  expect_equal(arrangement$legend, legend + key + 4)
})

test_that("a plot that metrodag does not draw has its labels, and says so", {
  p <- .test_codes_plot(codes = TRUE, legend = FALSE)
  key <- attr(p, "metrodag_codes")
  dropped <- function(warnings) Filter(function(w) "codes_dropped" %in% w$issues$type, warnings)
  foreign <- .test_drawn_text(function() grid::grid.draw(ggplot2::ggplotGrob(p)))
  expect_false(any(key$code %in% foreign$text$text))
  expect_true(any(grepl("Childhood", foreign$text$text, fixed = TRUE)))
  expect_length(dropped(foreign$warnings), 1L)
  expect_match(conditionMessage(dropped(foreign$warnings)[[1L]]),
    "patchwork::wrap_elements(full = as_metro_grob(p))", fixed = TRUE)
  # metrodag's own drawings have the key, also as a grob in a composition.
  has_key <- function(drawn) {
    expect_length(drawn$warnings, 0L)
    expect_identical(sort(drawn$text$text[drawn$text$bold]), key$code)
    expect_true(all(key$label %in% drawn$text$text))
  }
  has_key(.test_drawn_text(function() print(p)))
  # As ggplot2::ggsave() draws it.
  has_key(.test_drawn_text(function() grid::grid.draw(p)))
  has_key(.test_drawn_text(function() grid::grid.draw(as_metro_grob(p))))
  skip_if_not_installed("patchwork")
  has_key(.test_drawn_text(function() print(patchwork::wrap_elements(full = as_metro_grob(p)) +
    patchwork::plot_spacer() + patchwork::plot_layout(widths = c(20, 1)))))
  direct <- .test_drawn_text(function() print(p + patchwork::plot_spacer()))
  expect_false(any(key$code %in% direct$text$text))
  expect_gte(length(dropped(direct$warnings)), 1L)
})

test_that("functions that take a plot or a layout keep its codes", {
  expect_identical(.test_codes(ggplot2::autoplot(.test_codes_layout(), codes = "numbers")),
    .test_codes(metro_dag(.test_codes_layout(), codes = "numbers")))
  p <- .test_codes_plot(codes = TRUE)
  expect_identical(.test_codes(p + ggplot2::labs(title = "A title")), .test_codes(p))
  # The layout that a plot stores has no codes.
  reused <- metro_dag(attr(p, "metrodag_layout"))
  expect_null(.test_codes(reused))
  skip_if_not_installed("dagitty")
  open <- highlight_paths(.test_codes_plot(codes = TRUE, adjusted = "C"), paths = "open")
  expect_identical(.test_codes(open), .test_codes(p))
  expect_true("(C)" %in% regmatches(open$labels$subtitle, regexpr("\\(C\\)", open$labels$subtitle)))
})

test_that("codes let a dense DAG fit a single column", {
  skip_on_cran()
  testthat::local_mocked_bindings(.metro_cairo_available = function() FALSE, .package = "metrodag")
  # At 85 mm the arrows need rows further apart. With its full labels, four of
  # them would still lie on arrows.
  report <- diagnose_metro_dag(.test_gallery_plot(4, codes = TRUE, row_spacing = 1.5), width = 85, device = "pdf")
  expect_true(report$ok)
  # Only the stand-in for a missing Cairo is reported.
  expect_identical(setdiff(report$issues$type, "render_warning"), character())
  expect_lt(report$dimensions[["height"]], 115)
})
