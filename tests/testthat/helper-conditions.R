# Run `code`, which draws one figure, without the warning about arrows that
# touch a station. Such arrows are drawn, so this warning comes apart from the
# condition about what the drawing leaves out, and once for all of them.
.test_quiet_touching <- function(code) {
  touching <- 0L
  withCallingHandlers(code, metrodag_render_warning = function(w) {
    if (!identical(unique(w$issues$type), "edge_touch")) return()
    touching <<- touching + 1L
    testthat::expect_identical(touching, 1L)
    invokeRestart("muffleWarning")
  })
}
