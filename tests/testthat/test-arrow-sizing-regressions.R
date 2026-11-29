test_that("arrowheads remain above all route casings in exported figures", {
  skip_if_not_installed("svglite")
  # The port-ordering case below is defined on the routes from before the
  # larger half-grid budget, which reroutes this graph with fewer crossings.
  old <- options(metrodag.control = list(budgets = c(half_grid = 12000)))
  on.exit(options(old), add = TRUE)
  p <- metro_dag(metrodag_examples("random", n = 12, probability = 0.3, seed = 11),
    labels = FALSE, legend = FALSE)
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  # Station v10 reports its touching heads (arrowhead_overlap; the narrow fan
  # left them as close, unreported); nothing else may warn.
  reported <- character()
  expect_no_warning(withCallingHandlers(save_metro_dag(file, p, width = 260, height = 220),
    metrodag_render_warning = function(w) {
      reported <<- c(reported, w$issues$type)
      invokeRestart("muffleWarning")
    }))
  expect_true(all(reported == "arrowhead_overlap"))
  svg <- readLines(file)
  heads <- which(grepl("<polygon", svg, fixed = TRUE))
  casings <- which(grepl("<polyline", svg, fixed = TRUE) & grepl("stroke: #FFFFFF", svg, fixed = TRUE))
  expect_length(heads, igraph::ecount(attr(p, "metrodag_layout")$graph))
  expect_length(casings, length(heads))
  expect_lt(max(casings), min(heads))
  # Geometric port ordering separates these two arrows, whose terminal casing
  # previously met the earlier head. Retain that clearance as well as painting
  # every head above all casings, which protects other crowded intersections.
  points <- function(line) matrix(as.numeric(strsplit(
    trimws(sub(".* points='([^']+)'.*", "\\1", line)), "[, ]+")[[1L]]), ncol = 2L, byrow = TRUE)
  edges <- attr(p, "metrodag_layout")$edges
  edges <- edges[!duplicated(edges$edge_id), ]
  # Exported arrows follow endpoint order rather than input edge IDs.
  edges <- edges[order(edges$from, edges$to), ]
  i <- which(edges$from == "v5" & edges$to == "v10")
  j <- which(edges$from == "v6" & edges$to == "v10")
  triangle <- points(svg[heads[i]]); later <- points(svg[casings[j]])
  distance <- min(.point_segment_distance(triangle[1L, 1L], triangle[1L, 2L],
    head(later[, 1L], -1L), head(later[, 2L], -1L), tail(later[, 1L], -1L), tail(later[, 2L], -1L)))
  stroke <- function(line) as.numeric(sub(".*stroke-width: ([0-9.]+);.*", "\\1", line))
  expect_gt(distance, (stroke(svg[heads[i]]) + stroke(svg[casings[j]])) / 2)
  # Fanned heads should point into the destination, with their wings outside
  # its fill, even when the shaft's final segment approaches at another angle.
  circles <- svg[grepl("<circle", svg, fixed = TRUE)]
  id <- match("v10", attr(p, "metrodag_layout")$nodes$node)
  center <- c(as.numeric(sub(".* cx='([^']+)'.*", "\\1", circles[id])),
    as.numeric(sub(".* cy='([^']+)'.*", "\\1", circles[id])))
  for (edge in c(i, j)) {
    head <- points(svg[heads[edge]])
    direction <- head[1L, ] - colMeans(head[-1L, , drop = FALSE])
    target <- center - head[1L, ]
    expect_gt(sum(direction * target) / sqrt(sum(direction^2) * sum(target^2)), 0.999)
  }
  expect_true(diagnose_metro_dag(p, width = 260, height = 220, device = "svg")$ok)
  p <- metro_dag(metrodag_examples("chain"), labels = FALSE, arrows = FALSE)
  save_metro_dag(file, p)
  expect_false(any(grepl("<polygon", readLines(file), fixed = TRUE)))
})

test_that("attachments cannot enter their own station interiors", {
  # Station scaling does not move stations: lay the star out once.
  edges <- layout_metro_dag(cbind(paste0("P", seq_len(15L)), "Y"))
  # Unbounded degree scaling makes Y large enough that a fanned attachment
  # turns back through its interior; the capped default renders cleanly.
  p <- metro_dag(edges, labels = FALSE, legend = FALSE,
    style = metro_style(station_scaling = "degree"))
  report <- diagnose_metro_dag(p, width = 220, height = 200)
  expect_false(report$ok)
  capped <- metro_dag(edges, labels = FALSE, legend = FALSE)
  expect_true(diagnose_metro_dag(capped, width = 220, height = 200)$ok)
  conflict <- report$issues[report$issues$type == "edge_endpoint", ]
  expect_gt(nrow(conflict), 0L)
  expect_true(any(conflict$from == "P9" & conflict$to == "Y" & conflict$node == "Y"))
  expect_true(all(conflict$severity == "error"))
  expect_null(p$layers[[2L]]$geom_params$config$diagnostic_state)
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  expect_error(save_metro_dag(file, p, width = 220, height = 200), "enters endpoint station")
  expect_false(file.exists(file))
})

test_that("automatic sizing follows fixed and themed panel proportions", {
  skip_if_not_installed("svglite")
  p <- metro_dag(igraph::make_ring(12, directed = TRUE, circular = FALSE),
    labels = FALSE, legend = FALSE)
  for (change in list(ggplot2::coord_fixed(ratio = 3, clip = "off"),
      ggplot2::theme(aspect.ratio = 1))) {
    q <- suppressMessages(p + change)
    report <- diagnose_metro_dag(q, width = 180, device = "svg")
    expect_true(report$ok)
    expect_gt(report$dimensions[["height"]], 100)
    expect_equal(report$panels$width, 170, tolerance = 0.1)
    expect_gt(report$panels$height, 90)
    file <- tempfile(fileext = ".svg")
    expect_no_warning(save_metro_dag(file, q, width = 180))
    expect_equal(.svg_count(file, "polygon"), 11L)
    unlink(file)
  }
})

test_that("comparison sizing follows the displayed coordinates in every panel", {
  skip_if_not_installed("svglite")
  g <- igraph::make_ring(12, directed = TRUE, circular = FALSE)
  comparison <- compare_metro_dags(g, list(First = list(), Second = list()), labels = FALSE)
  comparison$plots <- lapply(comparison$plots, function(p)
    suppressMessages(p + ggplot2::coord_flip()))
  report <- diagnose_metro_dag(comparison, width = 180, device = "svg")
  expect_true(report$ok)
  expect_gt(report$dimensions[["height"]], 200)
  expect_gt(min(report$panels$height), 190)
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  expect_no_warning(save_metro_dag(file, comparison, width = 180))
  expect_equal(.svg_count(file, "polygon"), 22L)
})

test_that("route, arrowhead and station strokes use their physical widths", {
  skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  for (width in c(0.45, 1)) {
    p <- metro_dag(metrodag_examples("chain"), labels = FALSE, legend = FALSE, line_width = width)
    save_metro_dag(file, p, width = 180)
    svg <- readLines(file)
    stroke <- function(lines) as.numeric(sub(".*stroke-width: ([0-9.]+);.*", "\\1", lines)) * 25.4 / 72
    shafts <- svg[grepl("<polyline", svg, fixed = TRUE) & grepl("stroke: #58636D", svg, fixed = TRUE)]
    heads <- svg[grepl("<polygon", svg, fixed = TRUE)]
    stations <- svg[grepl("<circle", svg, fixed = TRUE)]
    expect_length(shafts, 3L)
    expect_length(heads, 3L)
    expect_length(stations, 4L)
    expect_true(all(abs(stroke(shafts) - width) < 0.003))
    expect_true(all(abs(stroke(heads) - width) < 0.003))
    expect_true(all(abs(stroke(stations) - max(0.32, width * 0.8)) < 0.003))
  }
})

test_that("arrows wider than the line width keep pointed heads", {
  skip_if_not_installed("svglite")
  # highlight_paths() draws arrows twice the line width, and edge_style can
  # draw them wider still. Their heads were outlined at the route width, and
  # their shafts ran to the tip: blunt heads that merged with their
  # neighbours. Heads are outlined at the line width. Where there is room, a
  # wider arrow's head is drawn three times as long as the arrow is wide, and
  # longer at a narrow angle, where such a head would be narrower than the
  # shaft; the shaft and its casing end at the head's base.
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  mm <- 25.4 / 72
  stroke <- function(lines) as.numeric(sub(".*stroke-width: ([0-9.]+);.*", "\\1", lines)) * mm
  points <- function(line) matrix(as.numeric(strsplit(trimws(sub(".* points='([^']+)'.*", "\\1",
    line)), "[, ]+")[[1L]]), ncol = 2L, byrow = TRUE) * mm
  expect_equal(.metro_visible_head_length(0.9), 2.7)
  expect_equal(.metro_visible_head_length(0.9, 8), 1 / sin(16 * pi / 180))
  for (angle in c(25, 8)) {
    p <- metro_dag(metrodag_examples("chain"), labels = FALSE, legend = FALSE,
      style = metro_style(arrow_angle = angle),
      edge_style = list(`A->B` = list(width = 0.9), `B->C` = list(width = 1.5)))
    save_metro_dag(file, p, width = 180)
    svg <- readLines(file)
    # In drawing order: A -> B, B -> C and C -> D.
    polylines <- svg[grepl("<polyline", svg, fixed = TRUE)]
    shafts <- polylines[grepl("stroke: #58636D", polylines, fixed = TRUE)]
    casings <- polylines[grepl("stroke: #FFFFFF", polylines, fixed = TRUE)]
    heads <- svg[grepl("<polygon", svg, fixed = TRUE)]
    expect_equal(stroke(shafts), c(0.9, 1.5, 0.45), tolerance = 0.01)
    expect_equal(stroke(heads), rep(0.45, 3L), tolerance = 0.01)
    # At 25 degrees, the wider arrows have heads 2.7 and 4.5 mm long. C -> D
    # keeps its 2 mm head (in-degree 1), with a shaft and casing drawn to the
    # tip, inside the head's outline.
    lengths <- c(.metro_visible_head_length(0.9, angle), .metro_visible_head_length(1.5, angle), 2)
    for (i in 1:3) {
      head <- points(heads[i])
      base <- colMeans(head[-1L, ])
      extent <- sqrt(sum((head[1L, ] - base)^2)) / cos(angle * pi / 180)
      expect_equal(extent, lengths[i], tolerance = 0.01, info = paste(angle, i))
      for (line in c(shafts[i], casings[i])) {
        end <- points(line)[nrow(points(line)), ]
        expect_lt(sqrt(sum((end - if (i < 3L) base else head[1L, ])^2)), 0.01)
      }
      # The base of a wider arrow's head is wider than its shaft.
      if (i < 3L) expect_gt(sqrt(sum((head[2L, ] - head[3L, ])^2)), stroke(shafts[i]))
    }
  }
})

test_that("a wide arrow's head is drawn no longer than its final straight run", {
  # The head keeps its base on the arrow's final straight run, so that it
  # never reaches round a bend, and 0.2 mm of the arrow stays beyond it.
  expect_equal(.metro_wide_head_limit(rbind(c(0, 0), c(10, 0), c(10, 1)), 0.9), 1 / cos(25 * pi / 180))
  expect_equal(.metro_wide_head_limit(rbind(c(0, 0), c(10, 0), c(10, 10)), 1.5), 4.5)
  straight <- rbind(c(0, 0), c(1, 0), c(3, 0))
  expect_equal(.metro_wide_head_limit(straight, 0.9), 2.7)
  expect_equal(.metro_wide_head_limit(straight, 1.5), 2.8)
})

# The arrows of an SVG export in painting order, with coordinates in mm: the
# triangle of each head, painted after every route in the same order, and
# the pieces of its casing and shaft, polylines and the polygons that fill
# flat ends, in a casing's white or the shaft's colour.
.test_arrow_shapes <- function(file) {
  mm <- 25.4 / 72
  shapes <- grep("<polyline|<polygon", readLines(file), value = TRUE)
  xy <- lapply(shapes, function(line) matrix(as.numeric(strsplit(trimws(sub(".* points='([^']+)'.*",
    "\\1", line)), "[, ]+")[[1L]]), ncol = 2L, byrow = TRUE) * mm)
  stroke <- as.numeric(sub(".*stroke-width: ([0-9.]+);.*", "\\1", shapes)) * mm
  polygon <- grepl("<polygon", shapes, fixed = TRUE)
  heads <- which(polygon & vapply(xy, nrow, integer(1)) == 3L)
  casing <- grepl("#FFFFFF", shapes, fixed = TRUE)
  routes <- seq_len(min(heads) - 1L)
  arrow <- cumsum(casing[routes] & !c(FALSE, casing[routes][-length(routes)]))
  lapply(seq_along(heads), function(i) list(head = xy[[heads[i]]], head_stroke = stroke[heads[i]],
    pieces = lapply(routes[arrow == i], function(j) list(xy = xy[[j]], polygon = polygon[j],
      casing = casing[j], stroke = stroke[j],
      butt = grepl("stroke-linecap: butt", shapes[j], fixed = TRUE)))))
}

# How far a piece from .test_arrow_shapes() reaches beyond the line across
# `along` through `base`: a polygon to its corners, a round-ended polyline
# half its stroke beyond its points, and a flat-ended one to the corners of
# its ends.
.test_reach <- function(piece, base, along) {
  ahead <- function(xy) drop((xy - rep(base, each = nrow(xy))) %*% along)
  xy <- piece$xy
  if (piece$polygon) return(max(ahead(xy)))
  if (!piece$butt) return(max(ahead(xy)) + piece$stroke / 2)
  max(vapply(list(c(1L, 2L), c(nrow(xy), nrow(xy) - 1L)), function(end) {
    d <- xy[end[2L], ] - xy[end[1L], ]
    side <- c(-d[2L], d[1L]) / sqrt(sum(d^2)) * piece$stroke / 2
    max(ahead(rbind(xy[end[1L], ] + side, xy[end[1L], ] - side)))
  }, numeric(1)))
}

test_that("a wide shaft ends flat where its head cannot cover its round end", {
  skip_if_not_installed("svglite")
  # The round end of a shaft is a disc as wide as the shaft, centred on the
  # head's base. A 1.3 mm head cannot cover it on a 2 mm arrow, nor on a
  # 0.9 mm arrow at a 10 degree angle, when it has no room to grow: that
  # shaft and its casing end flat at the base, and nothing of them reaches
  # beyond it.
  testthat::local_mocked_bindings(.metro_wide_head_limit = function(xy, width, angle) 0,
    .package = "metrodag")
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  for (case in list(c(width = 2, angle = 25), c(width = 0.9, angle = 10))) {
    p <- metro_dag(metrodag_examples("chain"), labels = FALSE, legend = FALSE,
      style = metro_style(arrow_length = 1.3, arrow_angle = case[["angle"]], casing_width = 0.8),
      edge_style = list(`A->B` = list(width = case[["width"]])))
    save_metro_dag(file, p, width = 180)
    arrows <- .test_arrow_shapes(file)
    expect_length(arrows, 3L)
    head <- arrows[[1L]]$head
    base <- colMeans(head[-1L, ])
    along <- (head[1L, ] - base) / sqrt(sum((head[1L, ] - base)^2))
    expect_equal(sqrt(sum((head[1L, ] - base)^2)), 1.3 * cos(case[["angle"]] * pi / 180),
      tolerance = 0.01)
    # A -> B: its casing, then its shaft, each as a round-ended polyline and
    # the outline of its flat end, filled. B -> C and C -> D are drawn whole.
    pieces <- arrows[[1L]]$pieces
    expect_identical(vapply(pieces, `[[`, logical(1), "polygon"), c(FALSE, TRUE, FALSE, TRUE))
    expect_identical(vapply(pieces, `[[`, logical(1), "casing"), c(TRUE, TRUE, FALSE, FALSE))
    expect_equal(c(pieces[[1L]]$stroke, pieces[[3L]]$stroke), case[["width"]] + c(0.8, 0),
      tolerance = 0.01)
    for (arrow in arrows[-1L])
      expect_identical(vapply(arrow$pieces, `[[`, logical(1), "polygon"), c(FALSE, FALSE))
    expect_false(any(unlist(lapply(arrows, function(arrow) lapply(arrow$pieces, `[[`, "butt")))))
    ahead <- function(xy) drop((xy - rep(base, each = nrow(xy))) %*% along)
    across <- function(xy) drop((xy - rep(base, each = nrow(xy))) %*% c(-along[2L], along[1L]))
    for (i in c(1L, 3L)) {
      round <- pieces[[i]]$xy
      outline <- pieces[[i + 1L]]$xy
      # The round end stops (width + casing_width) / 2 before the base, and
      # so stays behind it; the outline takes the stroke on to the base,
      # flush with it across the stroke's width, and no further.
      expect_equal(ahead(round)[nrow(round)], -(case[["width"]] + 0.8) / 2, tolerance = 0.01)
      expect_lt(.test_reach(pieces[[i]], base, along), 0.01)
      expect_lt(.test_reach(pieces[[i + 1L]], base, along), 0.01)
      expect_equal(min(ahead(outline)), ahead(round)[nrow(round)], tolerance = 0.01)
      flush <- abs(ahead(outline)) < 0.01
      expect_equal(range(across(outline[flush, , drop = FALSE])),
        c(-1, 1) * pieces[[i]]$stroke / 2, tolerance = 0.02)
    }
  }
})

test_that("a wide shaft that bends into its head ends flush with the head's base", {
  skip_if_not_installed("svglite")
  # In this figure at 85 mm U -> Y, 2 mm wide, bends by 11 degrees where its
  # head, grown as far as its final straight run allows, starts, after a
  # blend of segments shorter than its casing is wide. Cut square to its last
  # segment and drawn round-ended up to a fixed length before the head, its
  # shaft and casing reached up to 0.35 mm beyond the head's base and left a
  # notch beside it. Their ends are now cut along the line of the base. (E ->
  # Y does not fit at this size and is left out.)
  ex <- .metro_gallery_examples[[5L]]
  into <- ex$edges[ex$edges[, 2L] == ex$outcome, , drop = FALSE]
  styles <- stats::setNames(lapply(seq_len(nrow(into)), function(i)
    list(width = c(1.5, 2)[i %% 2L + 1L])), paste0(into[, 1L], "->", into[, 2L]))
  p <- metro_dag(ex$edges, labels = ex$labels, exposure = ex$exposure, outcome = ex$outcome,
    adjusted = ex$adjusted, unobserved = ex$unobserved, edge_style = styles)
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  suppressWarnings(save_metro_dag(file, p, width = 85, on_error = "warn"),
    classes = "metrodag_render_warning")
  flat <- 0L
  bent <- 0L
  for (arrow in .test_arrow_shapes(file)) {
    head <- arrow$head
    base <- colMeans(head[-1L, ])
    along <- (head[1L, ] - base) / sqrt(sum((head[1L, ] - base)^2))
    shaft <- Filter(function(piece) !piece$casing && !piece$polygon, arrow$pieces)[[1L]]
    # A head covers the round end where its sides keep half the shaft's
    # width from the centre of its base.
    if (sqrt(sum((head[1L, ] - base)^2)) * sin(25 * pi / 180) + arrow$head_stroke / 2 >=
      shaft$stroke / 2) next
    flat <- flat + 1L
    expect_lt(max(vapply(arrow$pieces, .test_reach, numeric(1), base = base, along = along)), 0.01)
    expect_true(any(vapply(arrow$pieces, `[[`, logical(1), "polygon")))
    for (piece in Filter(function(piece) piece$polygon, arrow$pieces)) {
      ahead <- drop((piece$xy - rep(base, each = nrow(piece$xy))) %*% along)
      across <- drop((piece$xy - rep(base, each = nrow(piece$xy))) %*% c(-along[2L], along[1L]))
      width <- if (piece$casing) shaft$stroke + 0.8 else shaft$stroke
      expect_gt(diff(range(across[abs(ahead) < 0.01])), width - 0.02)
    }
    last <- diff(shaft$xy[nrow(shaft$xy) - 1:0, ])
    if (sum(last * along) / sqrt(sum(last^2)) < cos(5 * pi / 180)) bent <- bent + 1L
  }
  expect_gt(flat, 0L)
  expect_gt(bent, 0L)
})

test_that("a flat shaft end is the stroke of its route cut along the head's base", {
  # .metro_flat_end() draws the end of a wide shaft or casing as the outline
  # of its stroke, cut along the head's base: exactly the ink of the round-
  # ended stroke behind that line, however the route bends there, as one
  # polygon wherever it can and as overlapping pieces where an outline would
  # cross itself or cut into the stroke.
  inside <- function(p, polygon) {
    hit <- logical(nrow(p))
    j <- nrow(polygon)
    for (i in seq_len(nrow(polygon))) {
      a <- polygon[i, ]; b <- polygon[j, ]
      if (a[2L] != b[2L]) hit <- xor(hit, ((a[2L] > p[, 2L]) != (b[2L] > p[, 2L])) &
        (p[, 1L] < (b[1L] - a[1L]) * (p[, 2L] - a[2L]) / (b[2L] - a[2L]) + a[1L]))
      j <- i
    }
    hit
  }
  distance <- function(p, xy) Reduce(pmin, lapply(seq_len(nrow(xy) - 1L), function(i)
    .point_segment_distance(p[, 1L], p[, 2L], xy[i, 1L], xy[i, 2L], xy[i + 1L, 1L],
      xy[i + 1L, 2L])))
  theta <- 17 * pi / 180
  routes <- list(
    # A 17 degree bend at the head's base.
    kink = rbind(c(-8 * cos(theta), -8 * sin(theta)), c(0, 0), c(1.341, 0)),
    # The end of U -> Y above at 85 mm: turns of up to 22.5 degrees between
    # segments of 0.36 mm, tighter than a 2.8 mm casing is wide.
    blend = rbind(c(40.0862, 21.9828), c(45.2586, 21.9828), c(46.5261, 21.9828),
      c(46.9418, 22.0070), c(47.3874, 22.0632), c(47.8447, 22.1263), c(48.2955, 22.1716),
      c(48.7215, 22.1742), c(49.1045, 22.1090), c(49.4265, 21.9513), c(49.6690, 21.6762),
      c(50.3380, 20.5132)),
    # A zigzag of segments much shorter than the stroke is wide.
    zigzag = rbind(c(-12, 2.5), c(-3.704, 0.321), c(-3.428, 0.380), c(-2.796, 0.157),
      c(-2.678, 0.048), c(-2.608, 0), c(0, 0)),
    # A route that starts nearer the base than the stroke's round end would
    # reach: its outline has the round start.
    short = rbind(c(-0.9, -0.3), c(0, 0), c(1.341, 0)))
  outlines <- integer()
  for (name in names(routes)) for (width in c(2, 2.8)) {
    xy <- routes[[name]]
    n <- nrow(xy)
    axis <- (xy[n, ] - xy[n - 1L, ]) / sqrt(sum((xy[n, ] - xy[n - 1L, ])^2))
    base <- xy[n, ] - axis * 1.341
    end <- .metro_flat_end(xy, width, base, axis, 1.4)
    r <- width / 2
    outlines[paste(name, width)] <- length(end$flat)
    expect_identical(is.null(end$round), name == "short")
    ahead <- function(p) drop((p - rep(base, each = nrow(p))) %*% axis)
    if (!is.null(end$round)) expect_lt(max(ahead(end$round)) + r, 1e-9)
    expect_lt(max(vapply(end$flat, function(polygon) max(ahead(polygon)), numeric(1))), 1e-9)
    grid <- as.matrix(expand.grid(seq(-3, 1, by = 0.02), seq(-3, 3, by = 0.02)))
    grid <- grid %*% rbind(axis, c(-axis[2L], axis[1L])) + rep(base, each = nrow(grid))
    stroke <- distance(grid, xy)
    ink <- Reduce(`|`, lapply(end$flat, function(polygon) inside(grid, polygon)))
    if (!is.null(end$round)) ink <- ink | distance(grid, end$round) <= r
    # Away from the edges, by more than the steps of round joins can cut off.
    expect_false(any(ink & (ahead(grid) > 0.01 | stroke > r + 0.01)), info = paste(name, width))
    expect_false(any(!ink & ahead(grid) < -0.01 & stroke < r - 0.01), info = paste(name, width))
  }
  expect_true(all(outlines[c("kink 2", "kink 2.8", "blend 2", "blend 2.8", "short 2", "short 2.8")] ==
    1L))
  expect_true(any(outlines[c("zigzag 2", "zigzag 2.8")] > 1L))
})

test_that("a figure that fits with regular arrows fits with wide ones", {
  # Heads drawn longer on wide arrows once lengthened the route each arrow
  # needs too: from 48 to 51 mm this chain fitted with plain arrows but not
  # with arrows twice the line width, which failed with edge_short.
  chain <- function(...) metro_dag(metrodag_examples("chain"), labels = FALSE, legend = FALSE,
    node_size = 3.5, ...)
  wide <- chain(edge_style = list(`A->B` = list(width = 0.9), `B->C` = list(width = 0.9),
    `C->D` = list(width = 0.9)))
  expect_true(diagnose_metro_dag(chain(), width = 50)$ok)
  expect_true(diagnose_metro_dag(wide, width = 50)$ok)
})

test_that("longer heads of wide arrows change neither routes nor reported problems", {
  skip_on_cran()
  skip_if_not_installed("dagitty")
  # Highlighted arrows are twice the line width. Their heads are drawn longer
  # where there is room, but ports, routes, label placement and every check
  # use the regular head: the longer head never moves where an arrow ends or
  # decides whether a figure fits, and meets no head, label or station that
  # the regular one does not.
  edges <- data.frame(from = c(paste0("P", 1:4), "X"), to = c(rep("X", 4L), "Y"))
  star <- highlight_paths(metro_dag(edges, exposure = "X", outcome = "Y"), from = paste0("P", 1:4),
    to = "Y")
  ex <- .metro_gallery_examples[[5L]]
  crowded <- highlight_paths(metro_dag(ex$edges, labels = ex$labels, exposure = ex$exposure,
    outcome = ex$outcome, adjusted = ex$adjusted, unobserved = ex$unobserved))
  regular <- function(p, width) {
    testthat::local_mocked_bindings(.metro_visible_head_length = function(width, angle) 0,
      .package = "metrodag")
    diagnose_metro_dag(p, width = width)
  }
  for (p in list(star, crowded)) for (width in c(85, 120)) {
    drawn <- diagnose_metro_dag(p, width = width)
    expected <- regular(p, width)
    expect_identical(drawn$routes, expected$routes)
    expect_identical(drawn$issues, expected$issues)
  }
})

test_that("longer heads of wide arrows do not depend on the order they are drawn in", {
  skip_on_cran()
  skip_if_not_installed("dagitty")
  # A longer head keeps clear of the longest heads that the other wide arrows
  # may be drawn with, not of the heads drawn before it. Grown one after
  # another, the four highlighted arrivals at heart failure in this figure
  # at 120 mm were drawn with two lengths, in the order of their sources.
  grow <- .metro_wide_head_lengths
  calls <- list()
  testthat::local_mocked_bindings(.metro_wide_head_lengths = function(wide, ...) {
    calls[[length(calls) + 1L]] <<- list(wide = wide, ...)
    grow(wide, ...)
  }, .package = "metrodag")
  edges <- data.frame(from = c(paste0("P", 1:4), "X"), to = c(rep("X", 4L), "Y"))
  star <- highlight_paths(metro_dag(edges, exposure = "X", outcome = "Y"), from = paste0("P", 1:4),
    to = "Y")
  ex <- .metro_gallery_examples[[5L]]
  crowded <- highlight_paths(metro_dag(ex$edges, labels = ex$labels, exposure = ex$exposure,
    outcome = ex$outcome, adjusted = ex$adjusted, unobserved = ex$unobserved))
  limited <- 0L
  for (p in list(star, crowded)) {
    calls <- list()
    diagnose_metro_dag(p, width = 120)
    expect_gt(length(calls), 0L)
    for (call in calls) {
      lengths <- do.call(grow, call)
      expect_identical(do.call(grow, c(list(rev(call$wide)), call[-1L])), rev(lengths))
      # Heads that grew, but not as far as their final runs allow.
      regular <- vapply(call$wide, function(arrow) arrow$length, numeric(1))
      limit <- vapply(call$wide, function(arrow) .metro_wide_head_limit(arrow$xy, arrow$width),
        numeric(1))
      limited <- limited + sum(lengths > regular + 1e-6 & lengths < limit - 1e-6)
    }
  }
  expect_gt(limited, 0L)
})

test_that("a longer head keeps clear of a route beside its arrow", {
  skip_if_not_installed("svglite")
  # The unrelated route B -> C runs beside the final run of the wide arrow
  # A -> Y, 1.55 mm from its centreline. The regular 2 mm head keeps 0.7 mm
  # from it; a head 2.7 mm long came within 0.41 mm, less than the outlines
  # of head and route need. The longer head stops 0.1 mm beyond them.
  beside <- function(d, ...) {
    layout <- layout_metro_dag(rbind(c("A", "Y"), c("B", "C")), direction = "down")
    at <- match(c("A", "Y", "B", "C"), layout$nodes$node)
    layout$nodes$x[at] <- layout$nodes$label_x[at] <- c(0, 0, 5, 5)
    layout$nodes$y[at] <- layout$nodes$label_y[at] <- c(6, 0, 3, -3)
    route <- function(from, to, id, xy) data.frame(from = from, to = to, edge_id = id,
      segment = seq_len(nrow(xy) - 1L), x = xy[-nrow(xy), 1L], y = xy[-nrow(xy), 2L],
      xend = xy[-1L, 1L], yend = xy[-1L, 2L], bend = c(FALSE, rep(TRUE, nrow(xy) - 2L)),
      path_id = NA_integer_)
    layout$edges <- rbind(route("A", "Y", 1L, rbind(c(0, 6), c(0, 0))),
      route("B", "C", 2L, rbind(c(5, 3), c(d, 3), c(d, -3), c(5, -3))))
    metro_dag(layout, labels = FALSE, legend = FALSE, node_size = 2, ...)
  }
  # Millimetres per layout unit, from the bend of B -> C one unit beside A.
  probe <- diagnose_metro_dag(beside(1), width = 85, height = 85, device = "svg")$routes
  step <- probe$x[probe$from == "B"][2L] - probe$x[probe$from == "A"][1L]
  p <- beside(1.55 / step, edge_style = list(`A->Y` = list(width = 0.9)))
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  # The export stops with an error if B -> C does not keep clear of Y.
  save_metro_dag(file, p, width = 85, height = 85)
  svg <- readLines(file)
  points <- function(line) matrix(as.numeric(strsplit(trimws(sub(".* points='([^']+)'.*", "\\1",
    line)), "[, ]+")[[1L]]), ncol = 2L, byrow = TRUE) * 25.4 / 72
  # Painting order is A -> Y, then B -> C.
  head <- points(svg[grepl("<polygon", svg, fixed = TRUE)][1L])
  shafts <- svg[grepl("<polyline", svg, fixed = TRUE) & grepl("stroke: #58636D", svg, fixed = TRUE)]
  route <- points(shafts[length(shafts)])
  extent <- sqrt(sum((head[1L, ] - colMeans(head[-1L, ]))^2)) / cos(25 * pi / 180)
  expect_gt(extent, 2.2)
  expect_lt(extent, 2.6)
  closed <- rbind(head, head[1L, ])
  gap <- min(vapply(1:3, function(i) min(.segments_distance(closed[i, 1L], closed[i, 2L],
    closed[i + 1L, 1L], closed[i + 1L, 2L], route[-nrow(route), 1L], route[-nrow(route), 2L],
    route[-1L, 1L], route[-1L, 2L])), numeric(1)))
  expect_false(any(.points_in_triangle(route, head)))
  expect_gt(gap, (0.45 + 0.45) / 2 + 0.1 - 0.01)
})
