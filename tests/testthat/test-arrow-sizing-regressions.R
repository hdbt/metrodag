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
  # Station scaling does not move stations: lay the star out once. The routes
  # of the `uncross` stage leave Y room at either size, so do without it.
  edges <- .test_layout_without(cbind(paste0("P", seq_len(15L)), "Y"), ".uncross_routes",
    direction = "right")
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
  # A row of stations without labels has two units above and below it, so only
  # a large ratio makes its panel tall.
  for (change in list(ggplot2::coord_fixed(ratio = 9, clip = "off"),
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

test_that("a wide arrow's head keeps in proportion to it at a wide angle", {
  # Three times as long as the arrow is wide, and longer still where its
  # sides had to clear the shaft's round end, a head on a 2 mm arrow was
  # 12 mm long and 24 mm wide at its base at 85 degrees. A head is no wider
  # at its base than at 25 degrees, 2.5 times the arrow; at a narrow angle it
  # is still long enough to cover the round end.
  base <- function(angle) 2 * .metro_visible_head_length(2, angle) * sin(angle * pi / 180)
  expect_equal(.metro_visible_head_length(2, 25), 6)
  expect_equal(base(25), 12 * sin(25 * pi / 180))
  expect_equal(.metro_visible_head_length(2, 10), 2.1 / sin(20 * pi / 180))
  for (angle in c(30, 45, 60, 85)) expect_equal(base(angle), base(25), info = paste("angle", angle))
  # The length changes smoothly with the angle, also on a thin arrow.
  for (width in c(0.1, 2)) expect_equal(.metro_visible_head_length(width, 44.99),
    .metro_visible_head_length(width, 45.01), tolerance = 1e-3, info = paste("width", width))
})

# The arrows of an SVG export in painting order, with coordinates in mm: the
# triangle of each head, painted after every route in the same order, and
# the pieces of its casing and shaft, in a casing's white or the shaft's
# colour: polylines with round ends, and the butt-ended ones of flat ends.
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
      butt = grepl("stroke-linecap: butt", shapes[j], fixed = TRUE),
      dash = sub(".*stroke-dasharray: ([^;]+);.*|.*", "\\1", shapes[j])))))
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
    # a butt-ended one over its last (width + casing_width) / 2 before the
    # base. B -> C and C -> D are drawn whole.
    pieces <- arrows[[1L]]$pieces
    expect_false(any(vapply(pieces, `[[`, logical(1), "polygon")))
    expect_identical(vapply(pieces, `[[`, logical(1), "casing"), c(TRUE, TRUE, FALSE, FALSE))
    expect_identical(vapply(pieces, `[[`, logical(1), "butt"), c(FALSE, TRUE, FALSE, TRUE))
    expect_equal(vapply(pieces, `[[`, numeric(1), "stroke"), case[["width"]] + c(0.8, 0.8, 0, 0),
      tolerance = 0.01)
    for (arrow in arrows[-1L]) {
      expect_length(arrow$pieces, 2L)
      expect_false(any(vapply(arrow$pieces, function(piece) piece$butt || piece$polygon,
        logical(1))))
    }
    ahead <- function(xy) drop((xy - rep(base, each = nrow(xy))) %*% along)
    for (i in c(1L, 3L)) {
      round <- pieces[[i]]$xy
      flat <- pieces[[i + 1L]]$xy
      # The round end stops (width + casing_width) / 2 before the base, and so
      # stays behind it; the butt-ended piece takes the stroke on to the base
      # and no further.
      expect_equal(ahead(round)[nrow(round)], -(case[["width"]] + 0.8) / 2, tolerance = 0.01)
      expect_lt(sqrt(sum((round[nrow(round), ] - flat[1L, ])^2)), 0.01)
      expect_lt(sqrt(sum((flat[nrow(flat), ] - base)^2)), 0.01)
      expect_lt(.test_reach(pieces[[i]], base, along), 0.01)
      expect_lt(.test_reach(pieces[[i + 1L]], base, along), 0.01)
    }
  }
})

test_that("the flat end of a dashed shaft keeps its linetype", {
  skip_if_not_installed("svglite")
  # Filled as an outline, the flat end of a dashed shaft was drawn solid. Its
  # butt-ended piece is drawn with the shaft's colour, width and linetype.
  testthat::local_mocked_bindings(.metro_wide_head_limit = function(xy, width, angle) 0,
    .package = "metrodag")
  p <- metro_dag(metrodag_examples("chain"), labels = FALSE, legend = FALSE,
    style = metro_style(arrow_length = 1.3, casing_width = 0.8),
    edge_style = list(`A->B` = list(width = 2, linetype = "dashed")))
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file), add = TRUE)
  save_metro_dag(file, p, width = 120)
  arrows <- .test_arrow_shapes(file)
  shaft <- Filter(function(piece) !piece$casing, arrows[[1L]]$pieces)
  expect_false(any(vapply(arrows[[1L]]$pieces, `[[`, logical(1), "polygon")))
  expect_identical(vapply(shaft, `[[`, logical(1), "butt"), c(FALSE, TRUE))
  expect_true(all(nzchar(vapply(shaft, `[[`, character(1), "dash"))))
  expect_identical(shaft[[1L]]$dash, shaft[[2L]]$dash)
  expect_equal(shaft[[1L]]$stroke, shaft[[2L]]$stroke)
  # Casings stay solid.
  expect_false(any(nzchar(vapply(Filter(function(piece) piece$casing, arrows[[1L]]$pieces),
    `[[`, character(1), "dash"))))
})

test_that("a wide shaft that bends into its head ends square to it", {
  skip_if_not_installed("svglite")
  # In this figure at 85 mm U -> Y, 2 mm wide, bends by 11 degrees where its
  # head, grown as far as its final straight run allows, starts, after a
  # blend of segments shorter than its casing is wide. Ended at the bend, its
  # shaft and casing were cut square to the blend, askew to the head, with a
  # corner beyond the head's base and a notch beside it. They run on 0.1 mm
  # into the head's straight run instead, and end square to the head. (E -> Y
  # does not fit at this size and is left out.)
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
    butt <- Filter(function(piece) piece$butt, arrow$pieces)
    shaft <- Filter(function(piece) !piece$casing, arrow$pieces)[[1L]]
    # A head covers the round end where its sides keep half the shaft's
    # width from the centre of its base.
    covered <- sqrt(sum((head[1L, ] - base)^2)) * sin(25 * pi / 180) + arrow$head_stroke / 2 >=
      shaft$stroke / 2
    expect_identical(length(butt), if (covered) 0L else 2L)
    if (covered) next
    flat <- flat + 1L
    for (piece in butt) {
      xy <- piece$xy
      m <- nrow(xy)
      # The butt-ended piece ends square to the head, on its axis, at most
      # 0.1 mm past the centre of its base.
      last <- (xy[m, ] - xy[m - 1L, ]) / sqrt(sum((xy[m, ] - xy[m - 1L, ])^2))
      expect_gt(sum(last * along), cos(2 * pi / 180))
      end <- xy[m, ] - base
      expect_lt(abs(sum(end * c(-along[2L], along[1L]))), 0.01)
      expect_gt(sum(end * along), -0.01)
      expect_lt(sum(end * along), 0.11)
      if (m > 2L && sum((xy[m - 1L, ] - xy[m - 2L, ]) * along) /
        sqrt(sum((xy[m - 1L, ] - xy[m - 2L, ])^2)) < cos(5 * pi / 180)) bent <- bent + 1L
    }
  }
  expect_gt(flat, 0L)
  expect_gt(bent, 0L)
})

# Each wide arrow drawn when `p` is diagnosed at `width` x `height` mm: its
# route as drawn, the length its head is drawn with, its head's outline
# width, and its casing and shaft, each a list of polylines (coordinates in
# mm, like the route, and graphical parameters).
.test_wide_drawing <- function(p, width, height, angle = 25) {
  content <- .metro_grob_content
  grow <- .metro_wide_head_lengths
  grobs <- list()
  calls <- list()
  testthat::local_mocked_bindings(
    .metro_grob_content = function(x) {
      g <- content(x)
      grobs[[length(grobs) + 1L]] <<- g
      g
    },
    .metro_wide_head_lengths = function(wide, heads, ...) {
      lengths <- grow(wide, heads, ...)
      calls[[length(calls) + 1L]] <<- list(wide = wide, heads = heads, lengths = lengths)
      lengths
    }, .package = "metrodag")
  report <- diagnose_metro_dag(p, width = width, height = height, device = "svg")
  call <- calls[[length(calls)]]
  children <- grobs[[length(grobs)]]$children
  pieces <- function(g) lapply(if (inherits(g, "gTree")) as.list(g$children) else list(g),
    function(piece) list(polyline = inherits(piece, "polyline"),
      xy = cbind(as.numeric(piece$x), as.numeric(piece$y)), gp = piece$gp))
  lapply(seq_along(call$wide), function(k) {
    arrow <- call$wide[[k]]
    list(report = report, xy = arrow$xy, width = arrow$width, length = call$lengths[k],
      outline = call$heads[[arrow$drawn]]$width, gp = arrow$gp,
      casing = pieces(children[[arrow$slot]]), shaft = pieces(children[[arrow$slot + 1L]]))
  })
}

test_that("a flat shaft end leaves the rest of the shaft as its route draws it", {
  skip_if_not_installed("svglite")
  # The flat end of a wide shaft was cut along the line of its head's base
  # from the first point of its route that came near that line, and the
  # stroke lost whatever lay beyond the line. A route that turned into its
  # head at the base lost half its width along its whole run, one that ran
  # past its station first lost its run below the station, and one that
  # crossed the line before folding back into its head lost that stretch.
  # Only the last (width + casing_width) / 2 of the route is drawn butt-ended
  # now, ending along the base, square to the head; the rest is drawn as the
  # round-ended route draws it, at its full width.
  # A -> Y along `route` (layout units) beside the unrelated B -> C, 85 mm
  # square: 2 mm wide, with 1.3 mm heads and 0.8 mm casings.
  build <- function(route, at) {
    layout <- layout_metro_dag(rbind(c("A", "Y"), c("B", "C")), direction = "right")
    i <- match(c("A", "Y", "B", "C"), layout$nodes$node)
    layout$nodes$x[i] <- layout$nodes$label_x[i] <- at[, 1L]
    layout$nodes$y[i] <- layout$nodes$label_y[i] <- at[, 2L]
    edge <- function(from, to, id, xy) data.frame(from = from, to = to, edge_id = id,
      segment = seq_len(nrow(xy) - 1L), x = xy[-nrow(xy), 1L], y = xy[-nrow(xy), 2L],
      xend = xy[-1L, 1L], yend = xy[-1L, 2L], bend = c(FALSE, rep(TRUE, nrow(xy) - 2L)),
      path_id = NA_integer_)
    layout$edges <- rbind(edge("A", "Y", 1L, route), edge("B", "C", 2L, at[3:4, ]))
    metro_dag(layout, labels = FALSE, legend = FALSE, node_size = 2,
      style = metro_style(arrow_length = 1.3, casing_width = 0.8),
      edge_style = list(`A->Y` = list(width = 2)))
  }
  # Millimetres per layout unit: B -> C runs 12 units between ports 1.53 mm
  # from its stations' centres.
  at <- rbind(A = c(0, 0), Y = c(8, 3), B = c(-1, 9), C = c(11, 9))
  probe <- diagnose_metro_dag(build(rbind(c(0, 0), c(8, 0), c(8, 3)), at), width = 85,
    height = 85, device = "svg")$routes
  unit <- (diff(range(probe$x[probe$from == "B"])) + 2 * 1.53) / 12
  # A final run of about 1.55 mm after the station clearance, short enough
  # that the head, grown as far as that run allows, cannot cover the round
  # end: the base of the head is at the bend.
  run <- (1.55 + 1.53) / unit
  cases <- list(
    # Up, along under Y, then up into it: a right-angled turn at the base.
    turn = rbind(c(0, 0), c(0, 3 - run), c(8, 3 - run), c(8, 3)),
    # Right under Y and past it, up, and back into Y from the right.
    past = rbind(c(0, 0), c(8 + run, 0), c(8 + run, 3), c(8, 3)),
    # Down from beyond Y, across the line of the base, and back into Y.
    back = rbind(c(0, 0), c(0, 6), c(9, 6), c(8 - run, 3), c(8, 3)))
  half <- 25 * pi / 180
  for (name in names(cases)) {
    arrow <- .test_wide_drawing(build(cases[[name]], at), 85, 85)[[1L]]
    expect_true(arrow$report$ok, info = name)
    xy <- arrow$xy[c(TRUE, rowSums(diff(arrow$xy)^2) > 0), , drop = FALSE]
    n <- nrow(xy)
    axis <- (xy[n, ] - xy[n - 1L, ]) / sqrt(sum((xy[n, ] - xy[n - 1L, ])^2))
    reach <- arrow$length * cos(half)
    base <- xy[n, ] - axis * reach
    # The head cannot cover the round end, and its base is at the bend: the
    # head has grown as far as the final straight run allows.
    expect_lt(reach * sin(half) + arrow$outline / 2, arrow$width / 2)
    expect_equal(sqrt(sum((xy[n, ] - xy[.metro_final_run(xy), ])^2)), reach, tolerance = 1e-6,
      info = name)
    ahead <- drop((xy - rep(base, each = n)) %*% axis)
    if (name == "back") expect_gt(max(ahead), 5)
    cap <- (arrow$width + 0.8) / 2
    trimmed <- .trim_polyline(xy, 0, reach)
    lengths <- c(0, cumsum(sqrt(rowSums(diff(trimmed)^2))))
    for (part in c("casing", "shaft")) {
      pieces <- arrow[[part]]
      gp <- arrow$gp[[part]]
      r <- (arrow$width + if (part == "casing") 0.8 else 0) / 2
      info <- paste(name, part)
      expect_length(pieces, 2L)
      expect_true(all(vapply(pieces, `[[`, logical(1), "polyline")), info = info)
      round <- pieces[[1L]]$xy
      flat <- pieces[[2L]]$xy
      # The round-ended piece is the route up to `cap` before the base, drawn
      # as the arrow draws it; the butt-ended one is the route from there on,
      # 0.1 mm into the head's straight run, past the bend at its base, so
      # that its end is square to the head.
      expect_equal(round, .trim_polyline(xy, 0, reach + cap), tolerance = 1e-9,
        ignore_attr = TRUE, info = info)
      expect_identical(unclass(pieces[[1L]]$gp), unclass(gp), info = info)
      expect_equal(flat, .trim_polyline(xy, lengths[length(lengths)] - cap, reach - 0.1),
        tolerance = 1e-9, ignore_attr = TRUE, info = info)
      butt <- gp
      butt$lineend <- "butt"
      expect_identical(unclass(pieces[[2L]]$gp), unclass(butt), info = info)
      m <- nrow(flat)
      last <- flat[m, ] - flat[m - 1L, ]
      expect_lt(abs(last[1L] * axis[2L] - last[2L] * axis[1L]), 1e-9, label = info)
      expect_equal(sum((flat[m, ] - base) * axis), 0.1, tolerance = 1e-6, label = info)
      # Away from the head the stroke keeps its full width: every cut across
      # the route up to 0.2 mm before the butt-ended piece is inked across it.
      across <- seq(-r + 0.01, r - 0.01, by = 0.02)
      full <- vapply(seq(0, lengths[length(lengths)] - cap - 0.2, by = 0.25), function(s) {
        i <- min(findInterval(s, lengths), nrow(trimmed) - 1L)
        step <- (trimmed[i + 1L, ] - trimmed[i, ]) / (lengths[i + 1L] - lengths[i])
        cut <- outer(across, c(-step[2L], step[1L])) +
          rep(trimmed[i, ] + step * (s - lengths[i]), each = length(across))
        inked <- Reduce(`|`, lapply(seq_len(nrow(round) - 1L), function(j)
          .point_segment_distance(cut[, 1L], cut[, 2L], round[j, 1L], round[j, 2L],
            round[j + 1L, 1L], round[j + 1L, 2L]) <= r))
        all(inked)
      }, logical(1))
      expect_true(all(full), info = info)
    }
  }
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
  # of head and route need. The longer head stops 0.1 mm beyond them. The
  # route turns away `end` above Y, before it comes near that station.
  beside <- function(d, end, ...) {
    layout <- layout_metro_dag(rbind(c("A", "Y"), c("B", "C")), direction = "down")
    at <- match(c("A", "Y", "B", "C"), layout$nodes$node)
    layout$nodes$x[at] <- layout$nodes$label_x[at] <- c(0, 0, 5, 5)
    layout$nodes$y[at] <- layout$nodes$label_y[at] <- c(6, 0, 3, end)
    route <- function(from, to, id, xy) data.frame(from = from, to = to, edge_id = id,
      segment = seq_len(nrow(xy) - 1L), x = xy[-nrow(xy), 1L], y = xy[-nrow(xy), 2L],
      xend = xy[-1L, 1L], yend = xy[-1L, 2L], bend = c(FALSE, rep(TRUE, nrow(xy) - 2L)),
      path_id = NA_integer_)
    layout$edges <- rbind(route("A", "Y", 1L, rbind(c(0, 6), c(0, 0))),
      route("B", "C", 2L, rbind(c(5, 3), c(d, 3), c(d, end), c(5, end))))
    metro_dag(layout, labels = FALSE, legend = FALSE, node_size = 2, ...)
  }
  # Millimetres per layout unit, from the bend of B -> C one unit beside A.
  probe <- diagnose_metro_dag(beside(1, 1), width = 85, height = 85, device = "svg")$routes
  step <- probe$x[probe$from == "B"][2L] - probe$x[probe$from == "A"][1L]
  p <- beside(1.55 / step, 2.3 / step, edge_style = list(`A->Y` = list(width = 0.9)))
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

test_that("a longer head adds nothing to what its regular head meets", {
  # A head grew over any route or label that its regular head met at all: a
  # route crossing the 0.9 mm shaft 0.44 mm behind the base of its 2 mm head,
  # which grazed the head's outline, was covered by a head 2.7 mm long. Only
  # the length that a head adds behind its regular base has to keep clear, so
  # what the regular head meets near its tip does not stop it from growing.
  xy <- rbind(c(0, 30), c(0, 1.5))
  regular <- .metro_arrow_triangle(xy, 2)
  base <- regular[2L, 2L]
  turn <- function(xy, by) {
    by <- by * pi / 180
    cbind(xy[, 1L] * cos(by) - xy[, 2L] * sin(by), xy[, 1L] * sin(by) + xy[, 2L] * cos(by))
  }
  # The length of the head of the arrow along `xy`, 0.9 mm wide with a 2 mm
  # head, beside other routes and heads (0.45 mm wide), label boxes and
  # `others`, stations of 1 mm radius, with all but the boxes turned by `by`
  # degrees.
  grown <- function(paths = list(), heads = list(), boxes = matrix(numeric(), 0L, 4L), by = 0, others = NULL) {
    route <- turn(xy, by)
    stations <- turn(rbind(c(0, 31.5), c(0, 0), others), by)
    wide <- list(list(xy = route, width = 0.9, length = 2, drawn = 1L, path = 1L, from = 1L,
      to = 2L))
    .metro_wide_head_lengths(wide,
      lapply(c(list(regular), heads), function(h) list(triangle = turn(h, by), width = 0.45)),
      c(list(list(xy = route, width = 0.9)), lapply(paths, function(p)
        list(xy = turn(p, by), width = 0.45))), boxes,
      data.frame(x = stations[, 1L], y = stations[, 2L], shape = 21L), rep(1, nrow(stations)), 0.225,
      c(-50, 50, -50, 50), 0.45)
  }
  crossing <- function(at) list(rbind(c(-20, at), c(20, at)))
  for (by in c(0, 30, 135)) {
    info <- paste("turned by", by)
    expect_equal(grown(by = by), 2.7, info = info)
    # Head and route outlines need 0.45 mm between centrelines, and a
    # longer head keeps 0.1 mm more.
    for (gap in c(0.44, 0.46, 0.3, 0, -0.5))
      expect_equal(grown(crossing(base + gap), by = by), 2, info = paste(info, "gap", gap))
    expect_equal(grown(crossing(base + 0.6), by = by), 2 + 0.05 / cos(25 * pi / 180),
      tolerance = 0.005, info = info)
    expect_equal(grown(crossing(base + 3), by = by), 2.7, info = info)
    expect_equal(grown(crossing(base - 1.5), by = by), 2.7, info = info)
    # A route that only the far corner of the longer head would come near:
    # the head stops where that corner keeps 0.55 mm from it.
    expect_equal(grown(list(rbind(c(1.6, 3.7), c(1.6, 8))), by = by), 1.05 / sin(25 * pi / 180),
      tolerance = 0.005, info = info)
    # The head of another arrow, beside that corner.
    other <- .metro_arrow_triangle(rbind(c(10, 4.1), c(1.6, 4.1)), 1)
    near <- grown(heads = list(other), by = by)
    expect_gt(near, 2.01)
    expect_lt(near, 2.69)
    # A station level with that corner, which would have 0.42 or 0.38 mm in
    # view beside a head 2.7 mm long. An arrow that comes within 0.4 mm of a
    # station it does not belong to seems to end there.
    beside <- function(gap) rbind(c(2.7 * sin(25 * pi / 180) + 0.225 + gap + 0.225 + 1,
      1.5 + 2.7 * cos(25 * pi / 180)))
    expect_equal(grown(others = beside(0.42), by = by), 2.7, info = info)
    nearer <- grown(others = beside(0.38), by = by)
    expect_gt(nearer, 2.6)
    expect_lt(nearer, 2.69)
  }
  # A label box over a corner of the regular head's base, and one beside its
  # tip.
  corner <- regular[2L, ]
  expect_equal(grown(boxes = matrix(c(corner[1L] - 0.2, corner[1L] + 2, corner[2L] - 0.2,
    corner[2L] + 2), 1L)), 2)
  expect_equal(grown(boxes = matrix(c(0.3, 2, 1.8, 2.4), 1L)), 2.7)
})
