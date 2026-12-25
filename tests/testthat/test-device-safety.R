test_that("rendered routes cannot hide behind unrelated stations", {
  skip_if_not_installed("svglite")
  g <- metrodag_examples("random", n = 12, probability = 0.3, seed = 5)
  p <- metro_dag(g, labels = FALSE)
  expect_equal(layout_metrics(attr(p, "metrodag_layout"))$node_edge_collisions, 0)
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  report <- diagnose_metro_dag(p, width = 85, device = "svg")
  expect_true(any(with(report$issues, type == "edge_station" & from == "v7" & to == "v12" & node == "v4")))
  expect_error(save_metro_dag(file, p, width = 85), "station")
  expect_false(file.exists(file))
  expect_no_warning(save_metro_dag(file, p, width = 340, height = 220))
  expect_equal(.svg_count(file, "polygon"), igraph::ecount(g))
})

test_that("clearance includes station shape, stroke and arrowhead interiors", {
  node <- data.frame(x = 0, y = 0, shape = 21L)
  diagonal <- rbind(c(-2, 0), c(0, 2))
  expect_length(.route_station_collisions(diagonal, node, 1, integer(), 0), 0)
  node$shape <- 22L
  expect_identical(.route_station_collisions(diagonal, node, 1, integer(), 0), 1L)
  node <- data.frame(x = 0, y = 1.2, shape = 21L)
  route <- rbind(c(-5, 0), c(5, 0))
  expect_length(.route_station_collisions(route, node, 1, integer(), 0.1), 0)
  expect_identical(.route_station_collisions(route, node, 1, integer(), 0.5), 1L)
  route <- rbind(c(0, 0), c(10, 0))
  for (shape in c(21L, 22L)) {
    node <- data.frame(x = 8.3, y = 0.7, shape = shape)
    expect_length(.route_station_collisions(route, node, 0.02, integer(), 0.01), 0)
    expect_identical(.route_station_collisions(route, node, 0.02, integer(), 0.01, 2), 1L)
    expect_length(.route_station_collisions(route, node, 0.02, 1L, 0.01, 2), 0)
  }
})

test_that("path exports preserve existing files on failure and replace on success", {
  skip_if_not_installed("svglite")
  directory <- paste0(tempfile(), " with spaces")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  p <- metro_dag(cbind(1:17, 2:18), labels = FALSE)
  for (ext in c("svg", "png", "pdf")) {
    name <- paste0(basename(tempfile()), ".", ext)
    file <- file.path(directory, name)
    expect_false(file.exists(name))
    expect_identical(save_metro_dag(name, p, path = directory, width = 180, dpi = 72), file)
    expect_false(file.exists(name))
    expect_gt(file.info(file)$size, 100)
    original <- readBin(file, "raw", n = file.info(file)$size)
    expect_error(save_metro_dag(name, p, path = directory, width = 85, dpi = 72), "too small to draw edge")
    expect_identical(readBin(file, "raw", n = file.info(file)$size), original)
    expect_no_warning(save_metro_dag(name, metro_dag(metrodag_examples("chain")), path = directory, dpi = 72))
    expect_false(identical(readBin(file, "raw", n = file.info(file)$size), original))
  }
  expect_length(list.files(directory, all.files = TRUE, no.. = TRUE), 3L)
  expect_error(save_metro_dag("dag.svg", p, path = NA_character_), "output directory")
  expect_error(save_metro_dag("dag.svg", p, path = file.path(directory, "missing")), "does not exist")
})

test_that("a failed export of any kind leaves an existing figure untouched", {
  skip_if_not_installed("svglite")
  # Each kind of export failure, in every vector and raster format: a layout
  # rejected before drawing, a figure too small to draw, a comparison too
  # narrow for its panels, drawing problems in a composition (drawn without the
  # size preflight) and stations outside the visible figure. The tests of
  # these errors check the messages; this one checks the existing file and
  # that no staging file is left behind.
  chain <- layout_metro_dag(metrodag_examples("chain"))
  broken <- chain
  broken$edges <- broken$edges[broken$edges$segment != 1L, ]
  p <- metro_dag(chain, labels = FALSE, legend = FALSE)
  failures <- list(
    list(broken, list(width = 120), "Layout routes must be continuous"),
    list(metro_dag(cbind(1:17, 2:18), labels = FALSE), list(width = 85), "too small to draw edge"),
    list(compare_metro_dags(chain, list(list(), list()), labels = FALSE), list(width = 15),
      "too narrow"),
    list(suppressMessages(p + ggplot2::coord_cartesian(xlim = c(0, 1))),
      list(width = 85, height = 55), "visible figure bounds"))
  if (requireNamespace("patchwork", quietly = TRUE))
    failures <- c(failures, list(list(p | p, list(width = 30, height = 15), "drawing problems")))
  for (ext in c("svg", "pdf", "png")) for (failure in failures) {
    file <- tempfile(fileext = paste0(".", ext))
    .expect_failed_export_keeps_file(file, function(file) suppressWarnings(do.call(save_metro_dag,
      c(list(file, failure[[1L]], dpi = 72), failure[[2L]]))), failure[[3L]],
      info = paste(ext, failure[[3L]]))
    unlink(file)
  }
})

test_that("a read-only figure is refused before rendering and left as it was", {
  directory <- tempfile("read-only")
  dir.create(directory)
  file <- file.path(directory, "figure.pdf")
  original <- charToRaw("existing figure")
  writeBin(original, file)
  Sys.chmod(file, "0444")
  on.exit({
    Sys.chmod(list.files(directory, all.files = TRUE, full.names = TRUE, no.. = TRUE), "0644")
    unlink(directory, recursive = TRUE)
  }, add = TRUE)
  # Root writes read-only files, and some file systems ignore Sys.chmod().
  skip_if(identical(unname(Sys.info()["effective_user"]), "root"), "root can write read-only files")
  skip_if(.metro_writable(file), "Sys.chmod() does not make files read-only here")
  p <- metro_dag(metrodag_examples("chain"), labels = FALSE, legend = FALSE)
  testthat::local_mocked_bindings(.metro_draw_collected = function(...) stop("The figure was drawn."),
    .package = "metrodag")
  expect_error(save_metro_dag(file, p, width = 85),
    sprintf("Cannot replace %s: the file is read-only.", file), fixed = TRUE)
  # Neither replaced by a writable file nor moved aside to a backup.
  expect_identical(readBin(file, "raw", n = 100L), original)
  expect_false(file.access(file, 2L) == 0L)
  expect_identical(list.files(directory, all.files = TRUE, no.. = TRUE), "figure.pdf")
})

test_that("a file reported as read-only is opened to confirm it, without being written", {
  # file.access() can report a writable file as read-only, on a network share
  # for example. Opening it to append shows that it can be written, and
  # leaves it as it was.
  directory <- tempfile("writable")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  file <- file.path(directory, "figure.pdf")
  original <- charToRaw("existing figure")
  writeBin(original, file)
  modified <- file.mtime(file)
  expect_true(.metro_writable(file, advised = FALSE))
  expect_identical(readBin(file, "raw", n = 100L), original)
  expect_identical(file.mtime(file), modified)
  # A file that cannot be opened is not writable.
  expect_false(.metro_writable(file.path(directory, "missing", "figure.pdf"), advised = FALSE))
  # So an export is refused only when the file cannot be opened either.
  p <- metro_dag(metrodag_examples("chain"), labels = FALSE, legend = FALSE)
  writable <- .metro_writable
  testthat::local_mocked_bindings(.metro_writable = function(filename, advised)
    writable(filename, advised = FALSE), .package = "metrodag")
  expect_no_error(save_metro_dag(file, p, width = 85))
  expect_false(identical(readBin(file, "raw", n = 100L), original))
  expect_identical(list.files(directory, all.files = TRUE, no.. = TRUE), "figure.pdf")
})

test_that("replacing a figure falls back to a backup and says where each file is", {
  directory <- tempfile("replace")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  target <- file.path(directory, "figure.svg")
  read <- function(path) rawToChar(readBin(path, "raw", n = 100L))
  backups <- function() list.files(directory, pattern = "^[.]metrodag-backup-", all.files = TRUE,
    full.names = TRUE)
  # Replace "old" with a staged "new" figure while the renames numbered in
  # `failing` fail (the first moves the figure in place, the second moves the
  # old file aside, the third moves the figure in after that and the fourth
  # restores the old file), and removing the backup fails unless `removed`.
  replace <- function(failing, removed = TRUE, existing = TRUE) {
    unlink(c(target, backups()))
    if (existing) writeBin(charToRaw("old"), target)
    staged <- tempfile(".metrodag-", tmpdir = directory, fileext = ".svg")
    writeBin(charToRaw("new"), staged)
    calls <- 0L
    testthat::local_mocked_bindings(
      .metro_rename_file = function(from, to) {
        calls <<- calls + 1L
        !calls %in% failing && file.rename(from, to)
      },
      .metro_remove_file = function(path) removed && unlink(path) == 0L && !file.exists(path),
      .package = "metrodag")
    on.exit(unlink(staged), add = TRUE)
    tryCatch(.metro_replace_file(staged, target), error = conditionMessage)
  }
  expect_identical(replace(integer()), target)
  expect_identical(read(target), "new")
  # A file that cannot be replaced in one step is moved aside first.
  expect_identical(replace(1L), target)
  expect_identical(read(target), "new")
  expect_length(backups(), 0L)
  expect_warning(replace(1L, removed = FALSE), "could not delete the previous version, kept as", fixed = TRUE)
  expect_identical(read(target), "new")
  expect_identical(read(backups()), "old")
  busy <- sprintf("Could not replace %s (is it open in another program?)", target)
  expect_identical(replace(1:2), paste0(busy, "; the existing file is unchanged."))
  expect_identical(read(target), "old")
  expect_identical(replace(c(1L, 3L)), paste0(busy, "; the existing file has been restored."))
  expect_identical(read(target), "old")
  expect_length(backups(), 0L)
  message <- replace(c(1L, 3L, 4L))
  expect_match(message, paste(busy, "or restore it. The original file is preserved at"), fixed = TRUE)
  expect_false(file.exists(target))
  kept <- sub("^.* preserved at (.*)[.]$", "\\1", message)
  expect_identical(normalizePath(kept), normalizePath(backups()))
  expect_identical(read(kept), "old")
  expect_identical(replace(1L, existing = FALSE),
    sprintf("Could not move the completed figure to %s.", target))
})

test_that("ordinary ggsave and viewport printing wrap annotations at draw time", {
  skip_if_not_installed("svglite")
  p <- metro_dag(metrodag_examples("chain"), exposure = "A", outcome = "D", adjusted = c("B", "C"),
    estimand = "Total effect of smoking on lung cancer risk") +
    ggplot2::labs(caption = "A long supplementary caption that also needs to fit within a single journal column.")
  original <- p$labels
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  expect_s3_class(p, "metrodag_plot")
  expect_no_warning(ggplot2::ggsave(file, p, width = 85, height = 85, units = "mm"))
  bounds <- .svg_text_bounds(file)
  expect_true(all(bounds$left >= -0.1))
  expect_true(all(bounds$right <= 85 / 25.4 * 72 + 0.1))
  expect_gt(sum(grepl("font-weight: bold", bounds$text, fixed = TRUE)), 1L)
  svglite::svglite(file, width = 170 / 25.4, height = 85 / 25.4)
  tryCatch({
    expect_no_warning(print(p, newpage = TRUE,
      vp = grid::viewport(x = 0.75, width = 0.5)))
    expect_true(identical(ggplot2::last_plot(), p))
  }, finally = grDevices::dev.off())
  bounds <- .svg_text_bounds(file)
  expect_true(all(bounds$left >= 85 / 25.4 * 72 - 0.1))
  expect_true(all(bounds$right <= 170 / 25.4 * 72 + 0.1))
  expect_identical(p$labels, original)
})

test_that("long labels fit zero and asymmetric margins, including ordinary ggsave", {
  skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  for (margin in list(c(0, 0, 0, 0), c(2, 0, 4, 12), c(2, 12, 4, 0))) {
    p <- metro_dag(metrodag_examples("chain"), labels = c(A = "Socioeconomic background"),
      label_wrap = NULL) + ggplot2::theme(plot.margin = ggplot2::margin(
        margin[1], margin[2], margin[3], margin[4], unit = "mm"))
    expect_no_warning(save_metro_dag(file, p, width = 85))
    bounds <- .svg_text_bounds(file)
    expect_true(all(bounds$left >= -0.1))
    expect_true(all(bounds$right <= 85 / 25.4 * 72 + 0.1))
    expect_no_warning(ggplot2::ggsave(file, p, width = 85, height = 55, units = "mm"))
    bounds <- .svg_text_bounds(file)
    expect_true(all(bounds$left >= -0.1))
    expect_true(all(bounds$right <= 85 / 25.4 * 72 + 0.1))
  }
  # A label moved to above the legend beside the drawing reaches past the zero
  # margin but stays on the page, which only warns. The other labels, which
  # are now nearer its station, are reported first.
  p <- metro_dag(metrodag_examples("causal"), exposure = "X", outcome = "Y",
    style = metro_style(legend_position = "right"), label_nudge = list(Y = c(15, 15))) +
    ggplot2::theme(plot.margin = ggplot2::margin(0, 0, 0, 0))
  warning <- expect_warning(save_metro_dag(file, p, width = 85), class = "metrodag_render_warning")
  bounds <- warning$issues[warning$issues$type == "label_bounds", ]
  expect_identical(bounds$node, "Y")
  expect_match(bounds$message, "beyond the figure margin", fixed = TRUE)
})

test_that("consecutive notebook plots are both recorded and replayed", {
  skip_if_not_installed("knitr")
  skip_if_not_installed("svglite")
  directory <- tempfile()
  dir.create(directory)
  previous <- knitr::opts_chunk$get()
  on.exit({
    knitr::opts_chunk$set(previous)
    unlink(directory, recursive = TRUE)
  }, add = TRUE)
  knitr::opts_chunk$set(dev = "svglite", fig.path = paste0(directory, "/plot-"))
  p <- metro_dag(metrodag_examples("chain"))
  knitr::knit(text = c("```{r}", "p", "p + ggplot2::labs(title = 'Second plot')", "```"),
    envir = environment(), quiet = TRUE)
  files <- list.files(directory, pattern = "[.]svg$", full.names = TRUE)
  expect_length(files, 2L)
  for (file in files)
    expect_equal(.svg_count(file, "polygon"), 3L)
})
