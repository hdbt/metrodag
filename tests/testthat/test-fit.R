# fit_metro_dag() changes the settings of a finished plot until it fits a
# width. The layout, and everything added to the plot, stays as it is.

# The search on its own, with made-up results in place of drawings. `results`
# gives the numbers of errors, label problems and overlapping arrowheads by
# "spacing size" or "spacing codes", after the number of columns if there is
# one, and `arrows` the errors of arrows and stations by spacing.
.test_search <- function(results, arrows = c("1" = 0, "1.5" = 0, "2" = 0), ncol = NA, codes = TRUE,
  label_size = c(3, 2.5)) {
  drawn <- character()
  found <- .metro_search_settings(list(ncol = ncol, row_spacing = c(1, 1.5, 2), label_size = label_size,
    codes = codes), function(settings) {
    key <- paste(settings$row_spacing, if (settings$codes) "codes" else settings$label_size)
    if (!is.na(settings$ncol)) key <- paste(settings$ncol, key)
    drawn <<- c(drawn, key)
    result <- results[[key]]
    list(errors = result[1L], labels = result[2L], heads = result[3L],
      arrows = arrows[[as.character(settings$row_spacing)]])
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
  p <- plot_metro_dag(.test_fit_row())
  previous <- ggplot2::last_plot()
  failed <- tryCatch(fit_metro_dag(p, width = 60), error = identity)
  expect_s3_class(failed, "metrodag_render_error")
  expect_match(conditionMessage(failed), "makes the figure fit\\. The closest is the figure as it is, 60 x ")
  expect_match(conditionMessage(failed), "9 drawing problems at this size\\. First: .* needs about [0-9]+ mm width")
  expect_identical(failed$issues$type, rep("edge_short", 9L))
  expect_identical(ggplot2::last_plot(), previous)
  # A draft is returned with a warning. Without labels there are none to
  # shrink or to replace by codes.
  draft <- plot_metro_dag(.test_fit_row(), labels = FALSE, on_error = "warn")
  expect_warning(fitted <- fit_metro_dag(draft, width = 60), "No setting tried makes the figure fit",
    class = "metrodag_render_warning")
  expect_identical(attr(fitted, "metrodag_fit")$errors, 9L)
  expect_identical(ggplot2::last_plot(), fitted)
  # A width given in the wrong unit is named.
  expect_warning(fit_metro_dag(draft, width = 3.3), "asks for a figure 3.3 mm wide", fixed = TRUE)
  # Where the figure fits, the codes that it has are kept.
  coded <- plot_metro_dag(.test_fit_row(), codes = "letters")
  expect_message(fitted <- fit_metro_dag(coded, width = 120), "^The figure fits as it is: 120 x ")
  expect_identical(attr(fitted, "metrodag_fit")[c("codes", "chosen")], data.frame(codes = TRUE, chosen = TRUE))
  expect_identical(attr(fitted, "metrodag_codes"), attr(coded, "metrodag_codes"))
  # No setting is tried for a plot that cannot be drawn.
  broken <- p + ggplot2::geom_point(data = data.frame(x = 1), ggplot2::aes(x = x, y = no_such_column))
  expect_error(fit_metro_dag(broken, width = 120), "^No drawing setting makes this figure fit\\. .*no_such_column")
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
