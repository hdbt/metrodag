# Inputs whose answer used to mislead or fail without a word: a patchwork
# composition given to the adjustment check, `+` on a comparison, layouts of
# an unknown format, and a plot given where a layout is needed.

# The causal example is laid out once for the file.
.safety_layout <- .test_once(function() layout_metro_dag(metrodag_examples("causal")))

test_that("check_metro_adjustment() refuses a patchwork composition", {
  skip_if_not_installed("dagitty")
  skip_if_not_installed("patchwork")
  fixed <- .safety_layout()
  crude <- metro_dag(fixed, exposure = "X", outcome = "Y", unobserved = "U", unadjusted = TRUE)
  adjusted <- metro_dag(fixed, exposure = "X", outcome = "Y", unobserved = "U",
    adjusted = c("C", "S"))
  expect_error(check_metro_adjustment(crude + adjusted), "patchwork composition")
  expect_error(check_metro_adjustment(adjusted + crude), "patchwork composition")
  # Each plot on its own is still checked, and so is a composition of one
  # plot, which is that plot.
  expect_true(check_metro_adjustment(adjusted)$valid)
  expect_true(check_metro_adjustment(adjusted + patchwork::plot_annotation(title = "t"))$valid)
})

test_that("adding to a comparison stops instead of returning NULL", {
  cmp <- compare_metro_dags(.safety_layout(), list(
    Total = list(exposure = "X", outcome = "Y"),
    Mediator = list(exposure = "M", outcome = "Y")))
  if (getRversion() >= "4.3.0") {
    expect_error(cmp + ggplot2::labs(title = "x"), "cmp\\$plots")
    expect_error(cmp + ggplot2::theme_minimal(), "not a ggplot")
  } else {
    # Before R 4.3 the error is metrodag's when only the comparison has a `+`
    # method, and R's own when the component has one too, so only check
    # that the addition stops.
    expect_error(suppressWarnings(cmp + ggplot2::labs(title = "x")))
  }
  # The documented route changes every panel.
  cmp$plots[] <- lapply(cmp$plots, function(p) p + ggplot2::labs(caption = "Source: test"))
  expect_true(all(vapply(cmp$plots, function(p) identical(p$labels$caption, "Source: test"),
    logical(1))))
  file <- tempfile(fileext = ".pdf")
  grDevices::pdf(file, width = 6, height = 3)
  on.exit({
    grDevices::dev.off()
    unlink(file)
  }, add = TRUE)
  expect_no_error(plot(cmp))
})

test_that("layouts record their format, and an unknown format stops", {
  layout <- .safety_layout()
  expect_identical(layout$parameters$format, 1L)
  # A layout from before the format number existed still draws.
  old <- layout
  old$parameters$format <- NULL
  expect_s3_class(plot_metro_dag(old), "metrodag_plot")
  expect_identical(layout_metrics(old), layout_metrics(layout))
  newer <- layout
  newer$parameters$format <- 2L
  expect_error(plot_metro_dag(newer), "format 2")
  expect_error(metro_dag(newer), "format 2")
  expect_error(layout_metrics(newer), "format 2")
  expect_error(count_crossings(newer), "format 2")
  expect_error(compare_metro_dags(newer, list(A = list(exposure = "X", outcome = "Y"))),
    "format 2")
  if (requireNamespace("dagitty", quietly = TRUE))
    expect_error(check_metro_adjustment(newer, exposure = "X", outcome = "Y",
      unadjusted = TRUE), "format 2")
})

test_that("a plot given where a layout is needed gets a hint", {
  p <- metro_dag(.safety_layout())
  expect_error(layout_metrics(p), "attr(plot, \"metrodag_layout\")", fixed = TRUE)
  expect_error(plot_metro_dag(p), "attr(plot, \"metrodag_layout\")", fixed = TRUE)
  expect_error(count_crossings(p), "attr(plot, \"metrodag_layout\")", fixed = TRUE)
  # Other inputs keep the plain message.
  expect_error(layout_metrics(list()), "must be a metrodag_layout.$")
})

test_that("the deprecated shortest layering works but is no longer listed", {
  g <- metrodag_examples("diamond")
  err <- tryCatch(layout_metro_dag(g, layering = "x"), error = conditionMessage)
  expect_match(err, "longest, sinks")
  expect_no_match(err, "shortest")
  expect_warning(old <- layout_metro_dag(g, layering = "shortest"), "deprecated")
  expect_identical(old$nodes, layout_metro_dag(g, layering = "sinks")$nodes)
})
