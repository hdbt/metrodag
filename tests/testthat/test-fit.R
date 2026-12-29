# fit_metro_dag() changes the settings of a finished plot until it fits a
# width. The layout, and everything added to the plot, stays as it is.

# The search on its own, with made-up results in place of drawings. `results`
# gives the numbers of errors, label problems and overlapping arrowheads by
# "spacing size" or "spacing codes", after the number of columns if there is
# one, `arrows` the errors of arrows and stations by spacing, and `full` the
# drawings as tall as a page.
.test_search <- function(results, arrows = c("1" = 0, "1.5" = 0, "2" = 0), ncol = NA, codes = TRUE,
  label_size = c(3, 2.5), full = character()) {
  drawn <- character()
  found <- .metro_search_settings(list(ncol = ncol, row_spacing = c(1, 1.5, 2), label_size = label_size,
    codes = codes), function(settings) {
    key <- paste(settings$row_spacing, if (settings$codes) "codes" else settings$label_size)
    if (!is.na(settings$ncol)) key <- paste(settings$ncol, key)
    drawn <<- c(drawn, key)
    result <- results[[key]]
    list(errors = result[1L], labels = result[2L], heads = result[3L],
      arrows = arrows[[as.character(settings$row_spacing)]], full = key %in% full)
  })
  list(drawn = drawn, chosen = drawn[found$chosen])
}
.test_bad <- c(0, 3, 0)
.test_good <- c(0, 0, 0)

test_that("settings are tried in the order of what they cost the reader", {
  bad <- .test_bad; good <- .test_good
  # A figure that fits is drawn once.
  expect_identical(.test_search(list("1 3" = good)), list(drawn = "1 3", chosen = "1 3"))
  # Rows, in the order given.
  expect_identical(.test_search(list("1 3" = bad, "1.5 3" = good))$drawn, c("1 3", "1.5 3"))
  expect_identical(.test_search(list("1 3" = bad, "1.5 3" = bad, "2 3" = good))$chosen, "2 3")
  # Smaller labels first with the widest rows, then with closer ones.
  smaller <- .test_search(list("1 3" = bad, "1.5 3" = bad, "2 3" = bad, "2 2.5" = good, "1 2.5" = bad,
    "1.5 2.5" = good))
  expect_identical(smaller$drawn, c("1 3", "1.5 3", "2 3", "2 2.5", "1 2.5", "1.5 2.5"))
  expect_identical(smaller$chosen, "1.5 2.5")
  expect_identical(.test_search(list("1 3" = bad, "1.5 3" = bad, "2 3" = bad, "2 2.5" = good, "1 2.5" = bad,
    "1.5 2.5" = bad))$chosen, "2 2.5")
  # Codes last, with labels of the first size and rows as close as they were.
  coded <- .test_search(list("1 3" = bad, "1.5 3" = bad, "2 3" = bad, "2 2.5" = bad, "1 codes" = good))
  expect_identical(coded$drawn, c("1 3", "1.5 3", "2 3", "2 2.5", "1 codes"))
  expect_identical(coded$chosen, "1 codes")
})

test_that("codes start from the closest rows that give the arrows room", {
  bad <- c(2, 3, 0)
  tried <- list("1 3" = bad, "1.5 3" = bad, "2 3" = bad, "2 2.5" = bad, "1.5 codes" = c(0, 1, 0),
    "2 codes" = .test_good)
  # Two arrows do not fit at the default spacing, so codes are not tried there.
  found <- .test_search(tried, arrows = c("1" = 2, "1.5" = 0, "2" = 0))
  expect_identical(found$drawn[5:6], c("1.5 codes", "2 codes"))
  expect_identical(found$chosen, "2 codes")
  # Where the arrows never fit, the widest rows leave them the most room.
  tried[["2 codes"]] <- c(1, 0, 0)
  expect_identical(.test_search(tried, arrows = c("1" = 3, "1.5" = 2, "2" = 1))$drawn[-(1:4)], "2 codes")
  # Nor are codes tried in wider rows that leave the arrows less room, or
  # more than once where the arrows do not fit in any rows.
  expect_identical(.test_search(tried, arrows = c("1" = 1, "1.5" = 0, "2" = 1))$drawn[-(1:4)], "1.5 codes")
  expect_identical(.test_search(tried, arrows = c("1" = 3, "1.5" = 2, "2" = 2))$drawn[-(1:4)], "1.5 codes")
  # Arrowheads that overlap in close rows count too.
  tried <- list("1 3" = c(0, 1, 3), "1.5 3" = c(0, 5, 0), "2 3" = c(0, 4, 0), "1 2.5" = c(0, 1, 3),
    "1.5 codes" = .test_good)
  expect_identical(.test_search(tried)$drawn, names(tried))
})

test_that("only wider rows are tried for arrowheads that overlap", {
  tried <- list("1 3" = c(0, 0, 2), "1.5 3" = .test_good)
  expect_identical(.test_search(tried)$chosen, "1.5 3")
  # Smaller labels and codes would not part them, so the figure stays as it
  # is where wider rows do not help either.
  found <- .test_search(list("1 3" = c(0, 0, 2), "1.5 3" = c(0, 0, 2), "2 3" = c(0, 1, 0)))
  expect_identical(found, list(drawn = c("1 3", "1.5 3", "2 3"), chosen = "1 3"))
  # Smaller labels do not go back to rows in which arrowheads overlap.
  closer <- .test_search(list("1 3" = c(0, 4, 2), "1.5 3" = c(0, 3, 0), "2 3" = c(0, 2, 0), "2 2.5" = .test_good,
    "1 2.5" = c(0, 0, 2), "1.5 2.5" = .test_good))
  expect_identical(closer$chosen, "1.5 2.5")
})

test_that("the version with the fewest problems is chosen where none fits", {
  # Errors count before label problems, and of equals the first is taken.
  tried <- list("1 3" = c(1, 0, 0), "1.5 3" = c(0, 5, 0), "2 3" = c(0, 5, 0), "2 2.5" = c(0, 2, 0),
    "1 codes" = c(0, 2, 0), "1.5 codes" = c(1, 0, 0), "2 codes" = c(1, 0, 0))
  expect_identical(.test_search(tried)$chosen, "2 2.5")
  expect_identical(.test_search(tried, codes = FALSE, label_size = 3)$chosen, "1.5 3")
  # Rows that make a figure worse, as in a given height, are not kept for the
  # smaller labels.
  worse <- .test_search(list("1 3" = c(0, 1, 0), "1.5 3" = c(0, 4, 0), "2 3" = c(2, 4, 0), "1 2.5" = .test_good))
  expect_identical(worse$drawn, c("1 3", "1.5 3", "2 3", "1 2.5"))
})

test_that("a comparison has fewer columns before anything else changes", {
  expect_identical(.test_search(list("2 1 3" = .test_bad, "1 1 3" = .test_good), ncol = 2:1)$drawn,
    c("2 1 3", "1 1 3"))
  # Equally many problems are left with more room in fewer columns.
  found <- .test_search(list("3 1 3" = .test_bad, "2 1 3" = c(0, 1, 0), "1 1 3" = c(0, 1, 0),
    "1 1.5 3" = .test_good), ncol = 3:1)
  expect_identical(found$drawn, c("3 1 3", "2 1 3", "1 1 3", "1 1.5 3"))
})

test_that("wider rows are tried where the page has height left for them", {
  tried <- list("3 1 3" = c(9, 0, 0), "2 1 3" = c(4, 0, 0), "1 1 3" = c(0, 3, 0), "2 1.5 3" = c(1, 1, 0),
    "2 2 3" = .test_good)
  expect_identical(.test_search(tried, ncol = 3:1, full = "1 1 3")$drawn, names(tried))
  # The page may also fill up on the way, or in every number of columns.
  tried <- list("2 1 3" = c(4, 0, 0), "1 1 3" = c(0, 3, 0), "1 1.5 3" = c(0, 3, 0), "2 1.5 3" = .test_good)
  expect_identical(.test_search(tried, ncol = 2:1, full = "1 1.5 3")$drawn, names(tried))
  full <- c("2 1 3", "1 1 3")
  expect_identical(.test_search(c(tried[full], list("1 1 2.5" = .test_good)), ncol = 2:1, full = full)$drawn,
    c(full, "1 1 2.5"))
  # The smaller labels and the codes start from the best of all these.
  tried <- list("2 1 3" = c(4, 0, 0), "1 1 3" = c(0, 3, 0), "2 1.5 3" = c(1, 0, 0), "2 2 3" = c(1, 0, 0),
    "1 1 2.5" = c(0, 1, 0), "1 1 codes" = .test_good)
  expect_identical(.test_search(tried, ncol = 2:1, full = "1 1 3")$drawn, names(tried))
  # Without columns to choose from, a full page ends the search for rows.
  expect_identical(.test_search(list("1 3" = .test_bad, "1.5 3" = .test_bad, "1.5 2.5" = .test_good,
    "1 2.5" = .test_good), full = "1.5 3")$drawn, c("1 3", "1.5 3", "1.5 2.5", "1 2.5"))
})

# The search for a size on its own. `fits` says whether a size is large
# enough, and `needs` which one a drawing that is too small asks for.
.test_sizes <- function(size, fits, needs, height = 45, step = 5, most = 6L) {
  drawn <- list()
  judge <- function(size) list(fits = fits(size), needs = needs(size), height = height)
  found <- .metro_search_size(size, judge(size), function(size) {
    drawn[[length(drawn) + 1L]] <<- size
    judge(size)
  }, step, most)
  list(drawn = drawn, size = found$size, fits = found$fits)
}
.test_widths <- function(width, enough, needs, ...) {
  found <- .test_sizes(c(width = width), function(size) size[["width"]] >= enough,
    function(size) c(width = needs(size[["width"]])), ...)
  list(drawn = vapply(found$drawn, `[[`, numeric(1), "width"), named = found$size[["width"]], fits = found$fits)
}

test_that("the width named for a figure that does not fit is the narrowest that does", {
  # The estimate, then half the way back again and again, to 5 mm.
  expect_identical(.test_widths(60, 85, function(w) 85), list(drawn = c(85, 75, 80), named = 85, fits = TRUE))
  expect_identical(.test_widths(60, 100, function(w) 120),
    list(drawn = c(120, 90, 105, 100, 95), named = 100, fits = TRUE))
  # Where an estimate is too small, the next one.
  expect_identical(.test_widths(60, 160, function(w) if (w < 120) 120 else 160),
    list(drawn = c(120, 160, 140, 150, 155), named = 160, fits = TRUE))
  # An estimate no larger than the figure does not hold up the search.
  expect_identical(.test_widths(85, 95, function(w) 85)$drawn, c(90, 95))
  # Widths are whole multiples of the step, wherever the search starts.
  expect_identical(.test_widths(61.5, 70, function(w) 72)$drawn, c(75, 70, 65))
  expect_equal(.test_widths(2.4, 3.3, function(w) 3.55, step = 0.2)$drawn, c(3.6, 3, 3.4, 3.2))
  # Once the drawings are used up: the narrowest that fits, or the last one.
  expect_identical(.test_widths(60, 100, function(w) 120, most = 2L), list(drawn = c(120, 90), named = 120, fits = TRUE))
  expect_identical(.test_widths(60, 500, function(w) w + 10, most = 3L),
    list(drawn = c(70, 80, 90), named = 90, fits = FALSE))
  # Nothing is drawn where a larger figure would not help.
  expect_identical(.test_sizes(c(width = 60), function(size) FALSE, function(size) NULL)$drawn, list())
})

test_that("a height is named only where the figure lacks one", {
  # In a given height. A width that is large enough stays as it was given.
  given <- .test_sizes(c(width = 86.5, height = 40), function(size) size[["height"]] >= 50, function(size) c(height = 55))
  expect_identical(vapply(given$drawn, `[[`, numeric(1), "height"), c(55, 50, 45))
  expect_identical(given$size, c(width = 86.5, height = 50))
  both <- .test_sizes(c(width = 60, height = 45), function(size) all(size >= c(75, 55)),
    function(size) c(width = 85, height = 60))
  expect_identical(both$drawn, list(c(width = 85, height = 60), c(width = 75, height = 55), c(width = 70, height = 55)))
  expect_identical(both$size, c(width = 75, height = 55))
  # In place of an automatic height that was limited to 220 mm.
  limited <- .test_sizes(c(width = 60), function(size) isTRUE(size["height"] >= 280), function(size) c(height = 290),
    height = 220)
  expect_identical(vapply(limited$drawn, `[[`, numeric(1), "height"), c(290, 255, 275, 285, 280))
  expect_identical(limited$size, c(width = 60, height = 280))
})

test_that("the closest version is enlarged unless it fills the page", {
  # A trial with an error, as .metro_trial() returns it. `needs` is the
  # estimate, and `height` the automatic height without the limit of 220 mm.
  trial <- function(type = "edge_short", needs = NULL, height = 90, larger = NULL) list(
    issues = list(data.frame(type = type, severity = "error", message = paste("A problem of", type))),
    min_size = needs, larger = larger, dimensions = c(width = 60, height = min(height, 220)),
    limited = if (height > 220) list(height = height, scale = 1, factor = 1, columns = TRUE))
  # The versions and the sizes drawn, up to the first drawing that fits.
  # `later` are the trials before it.
  enlarged <- function(states, closest, size = c(width = 60), units = "mm", later = list()) {
    drawn <- list()
    .metro_fitting_size(size, states, closest, function(version, size) {
      drawn[[length(drawn) + 1L]] <<- list(version, size)
      if (length(drawn) > length(later)) list(dimensions = c(width = 100, height = 120)) else later[[length(drawn)]]
    }, units)
    utils::head(drawn, length(later) + 1L)
  }
  low <- trial(needs = c(width = 130)); high <- trial(needs = c(width = 150), height = 120)
  full <- trial(needs = c(height = 265), height = 300)
  expect_identical(enlarged(list(low, high), 1L), list(list(1L, c(width = 130))))
  # A wider page does not help a version that fills it. The tallest of the
  # others needs the least width.
  expect_identical(enlarged(list(low, high, full), 3L), list(list(2L, c(width = 150))))
  # The page may fill up on the way. Versions that would then fill it as well
  # are not drawn: the closest has nearly doubled in height.
  found <- enlarged(list(high, low, trial(needs = c(width = 120), height = 160)), 3L, later = list(full))
  expect_identical(found[[1L]], list(3L, c(width = 120)))
  expect_identical(found[[2L]], list(2L, c(width = 130)))
  # Where all of them do, the closest has a height of its own.
  expect_identical(enlarged(list(full, full), 2L), list(list(2L, c(width = 60, height = 265))))
  # An automatic height is left to follow the width where it can.
  both <- trial(needs = c(width = 130, height = 235))
  expect_identical(enlarged(list(both), 1L), list(list(1L, c(width = 130))))
  # In a given height the closest version grows both ways if it has to.
  expect_identical(enlarged(list(low, both), 2L, c(width = 60, height = 45)),
    list(list(2L, c(width = 130, height = 235))))
  # An error without an estimate asks for a quarter more, and a label at the
  # wrong station for the size that its drawing gives.
  expect_identical(enlarged(list(trial("edge_endpoint")), 1L), list(list(1L, c(width = 75))))
  expect_identical(enlarged(list(trial("label_association", larger = c(width = 70))), 1L),
    list(list(1L, c(width = 70))))
  # Estimates are in millimetres, whatever the units of the call.
  expect_identical(enlarged(list(low), 1L, c(width = 6), "cm"), list(list(1L, c(width = 13))))
  # No size parts stations drawn at one point, or brings back a lost character.
  expect_identical(enlarged(list(c(trial("station_overlap"), coincident = TRUE)), 1L), list())
  expect_identical(enlarged(list(trial("text_glyph")), 1L), list())
})

test_that("a figure that is fitted exports without a problem and keeps its layout", {
  p <- .test_fit_plot()
  before <- p$layers[[2L]]$geom_params
  expect_message(fitted <- fit_metro_dag(p, width = 85), "^Fitted with `.+`: 85 x [0-9]+ mm \\(width x height\\)\\.")
  expect_identical(ggplot2::last_plot(), fitted)
  expect_s3_class(fitted, "metrodag_plot")
  expect_identical(attr(fitted, "metrodag_layout"), attr(p, "metrodag_layout"))
  report <- diagnose_metro_dag(fitted, width = 85)
  expect_true(report$ok)
  expect_false(any(grepl("^label_|^arrowhead_", report$issues$type)))
  # Every version drawn has a row, and the one chosen has no problem.
  tried <- attr(fitted, "metrodag_fit")
  expect_named(tried, c("row_spacing", "label_size", "codes", "errors", "labels", "arrowheads", "height", "chosen"))
  expect_identical(sum(tried$chosen), 1L)
  expect_gt(tried$labels[1L], 0)
  expect_identical(unlist(tried[tried$chosen, c("errors", "labels", "arrowheads")]),
    c(errors = 0L, labels = 0L, arrowheads = 0L))
  expect_equal(tried$height[tried$chosen], report$dimensions[["height"]])
  expect_identical(unlist(tried[1L, c("row_spacing", "label_size", "codes")]),
    c(row_spacing = 1, label_size = 3.2, codes = 0))
  # The plot given is not changed, and one that fits is returned as it is.
  expect_identical(p$layers[[2L]]$geom_params, before)
  expect_identical(p$coordinates$ratio, 1)
  skip_on_cran()
  expect_message(again <- fit_metro_dag(fitted, width = "single"), "^The figure fits as it is: 85 x ")
  expect_identical(nrow(attr(again, "metrodag_fit")), 1L)
  expect_identical(again$layers[[2L]]$geom_params, fitted$layers[[2L]]$geom_params)
})

test_that("a comparison is fitted in fewer columns", {
  skip_on_cran()
  # Five stations in a row do not fit half of 60 mm.
  compared <- compare_metro_dags(cbind(1:4, 2:5), list(First = list(exposure = "1", outcome = "5"),
    Second = list(exposure = "2", outcome = "5")))
  expect_message(fitted <- fit_metro_dag(compared, width = 60), "^Fitted with `ncol = 1`: 60 x ")
  expect_s3_class(fitted, "metrodag_comparison")
  expect_identical(c(compared$ncol, fitted$ncol), c(2L, 1L))
  expect_identical(attr(fitted, "metrodag_fit")[c("ncol", "chosen")],
    data.frame(ncol = 2:1, chosen = c(FALSE, TRUE)))
})

# Ten stations in a row, which need more than 60 mm whatever their labels.
.test_fit_row <- .test_once(function() layout_metro_dag(cbind(1:9, 2:10)))

test_that("a figure that no setting fits stops with the closest version", {
  # Every setting is drawn before the search gives up. CRAN checks a figure
  # that can be fitted, above.
  skip_on_cran()
  p <- plot_metro_dag(.test_fit_row())
  previous <- ggplot2::last_plot()
  failed <- tryCatch(fit_metro_dag(p, width = 60), error = identity)
  expect_s3_class(failed, "metrodag_render_error")
  said <- conditionMessage(failed)
  expect_match(said, "makes the figure fit\\. The closest is the figure as it is, 60 x ")
  expect_match(said, "9 drawing problems at this size\\. First: ")
  expect_identical(failed$issues$type, rep("edge_short", 9L))
  expect_identical(ggplot2::last_plot(), previous)
  # It names a width at which the figure fits, and no estimate.
  expect_match(said, " At `width = [0-9]+`, this version fits: [0-9]+ x [0-9]+ mm \\(width x height\\)\\.$")
  expect_false(any(grepl("about", c(said, failed$issues$message), fixed = TRUE)))
  needed <- as.numeric(sub(".* At `width = ([0-9]+)`.*", "\\1", said))
  expect_true(diagnose_metro_dag(p, width = needed)$ok)
  expect_false(diagnose_metro_dag(p, width = needed - 5)$ok)
  # A draft is returned with a warning. Without labels there are none to
  # shrink or to replace by codes.
  draft <- plot_metro_dag(.test_fit_row(), labels = FALSE, on_error = "warn")
  expect_warning(fitted <- fit_metro_dag(draft, width = 60), "No setting tried makes the figure fit",
    class = "metrodag_render_warning")
  # Drawings at other widths are not versions of the figure.
  expect_identical(attr(fitted, "metrodag_fit")$errors, 9L)
  expect_identical(ggplot2::last_plot(), fitted)
  # Of a width given in the wrong unit, the unit is named instead.
  wrong <- tryCatch(fit_metro_dag(draft, width = 3.3), warning = conditionMessage)
  expect_match(wrong, "asks for a figure 3.3 mm wide", fixed = TRUE)
  expect_false(grepl("At `width", wrong, fixed = TRUE))
  # Where the figure fits, the codes that it has are kept.
  coded <- plot_metro_dag(.test_fit_row(), codes = "letters")
  expect_message(fitted <- fit_metro_dag(coded, width = 120), "^The figure fits as it is: 120 x ")
  expect_identical(attr(fitted, "metrodag_fit")[c("codes", "chosen")], data.frame(codes = TRUE, chosen = TRUE))
  expect_identical(attr(fitted, "metrodag_codes"), attr(coded, "metrodag_codes"))
  # No setting is tried for a plot that cannot be drawn.
  broken <- p + ggplot2::geom_point(data = data.frame(x = 1), ggplot2::aes(x = x, y = no_such_column))
  expect_error(fit_metro_dag(broken, width = 120), "^No drawing setting makes this figure fit\\. .*no_such_column")
})

test_that("a size is named for whatever a larger figure can clear", {
  skip_on_cran()
  said <- function(plot, ..., row_spacing = NULL)
    tryCatch(fit_metro_dag(plot, ..., row_spacing = row_spacing), error = conditionMessage)
  # Sizes are named in the units of the call.
  expect_match(said(.test_fit_row(), width = 2.4, units = "in"),
    " At `width = [0-9.]+`, this version fits: [0-9.]+ x [0-9.]+ in \\(width x height; [0-9]+ x [0-9]+ mm\\)\\.$")
  # An entry of the legend that runs off the page has no estimate.
  p <- plot_metro_dag(.test_fit_row(), edge_style = list("1->2" = list(linetype = "dotted")),
    edge_legend = c(dotted = strrep("Unbreakable", 6)))
  message <- said(p, width = 90)
  expect_match(message, "The legend runs .* At `width = [0-9]+`, this version fits: ")
  needed <- as.numeric(sub(".* At `width = ([0-9]+)`.*", "\\1", message))
  expect_true(diagnose_metro_dag(p, width = needed)$ok)
  expect_false(diagnose_metro_dag(p, width = needed - 5)$ok)
  # Stations as large as these need more than 220 mm down the page.
  down <- plot_metro_dag(layout_metro_dag(cbind(1:15, 2:16), direction = "down"), node_size = 12, labels = FALSE)
  expect_match(said(down, width = 60), " At `width = 60, height = 2[3-9][05]`, this version fits: 60 x 2")
  # Two such panels fill the page in one column, so the width named is one for
  # two columns.
  pair <- compare_metro_dags(layout_metro_dag(cbind(1:9, 2:10), direction = "down"),
    list(First = list(), Second = list()), labels = FALSE, node_size = 10)
  message <- said(pair, width = 40)
  expect_match(message, "The closest is `ncol = 1`, 40 x 220 mm")
  expect_match(message, " At `width = [0-9]+`, the figure as it is fits: [0-9]+ x 1[0-9]{2} mm ")
  # Limits that cut the graph cut it at any size.
  cut <- suppressMessages(plot_metro_dag(.test_fit_row(), labels = FALSE) +
    ggplot2::scale_x_continuous(limits = c(5, 40)))
  expect_match(said(cut, width = 120), " At `width = [0-9]+`, this version does not fit either: Station .* visible figure")
})

test_that("only the settings asked for are tried", {
  skip_on_cran()
  # Drafts, as the labels may not fit in every font.
  p <- .test_fit_plot(row_spacing = 1.2, label_size = 2.8, on_error = "warn")
  tried <- function(...) attr(suppressMessages(suppressWarnings(fit_metro_dag(p, width = 85, ...))), "metrodag_fit")
  kept <- tried(row_spacing = NULL, label_size = NULL, codes = FALSE)
  expect_identical(kept[c("row_spacing", "label_size", "codes")],
    data.frame(row_spacing = 1.2, label_size = 2.8, codes = FALSE))
  # Rows are never drawn closer, nor labels larger, than they were.
  expect_identical(tried(row_spacing = 1, label_size = 3.2, codes = NULL), kept)
})

test_that("wrong arguments are named before anything is drawn", {
  p <- .test_fit_plot()
  expect_error(fit_metro_dag(p), "width")
  expect_error(fit_metro_dag(p, width = "wide"), "`width` must be a positive number or one of")
  expect_error(fit_metro_dag(p, width = 85, row_spacing = c(1.5, -1)), "`row_spacing`")
  expect_error(fit_metro_dag(p, width = 85, label_size = "small"), "`label_size`")
  expect_error(fit_metro_dag(p, width = 85, codes = c(Q = "1")), "`codes`")
  expect_error(fit_metro_dag(p, width = 85, res = 300), "fit_metro_dag() does not take `res`", fixed = TRUE)
  expect_error(fit_metro_dag(ggplot2::ggplot(), width = 85), "must be a MetroDAG plot")
  skip_if_not_installed("patchwork")
  expect_error(fit_metro_dag(patchwork::wrap_plots(p, p), width = 85), "patchwork composition")
})
