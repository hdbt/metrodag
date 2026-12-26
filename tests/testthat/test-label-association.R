test_that("labels that read as another station's are found", {
  nodes <- data.frame(node = c("A", "B", "C"), x = c(0, 10, 20), y = 0)
  radius <- rep(1.5, 3L)
  # Each label sits just above its own station.
  boxes <- rbind(c(-2, 2, 2, 4), c(8, 12, 2, 4), c(18, 22, 2, 4))
  expect_equal(nrow(.metro_label_ambiguity(nodes, boxes, radius)), 0L)
  # A's label drifts over B: nearer B than A, and nearer B than B's own label.
  drifted <- boxes; drifted[1L, ] <- c(8, 12, -4, -2)
  found <- .metro_label_ambiguity(nodes, drifted, radius)
  expect_equal(found$node, "A")
  expect_equal(found$other_node, "B")
  expect_equal(found$relation, "nearer")
  # B's label is far above B while C's label sits beside B.
  far <- boxes; far[2L, ] <- c(8, 12, 12, 14); far[3L, ] <- c(12, 16, -1, 1)
  found <- .metro_label_ambiguity(nodes, far, radius)
  expect_true(any(found$node == "C" & found$other_node == "B"))
  # Unlabelled stations still count as stations a label can be nearer to.
  blank <- boxes; blank[2L, ] <- NA
  blank[1L, ] <- c(8, 12, -4, -2)
  expect_equal(.metro_label_ambiguity(nodes, blank, radius)$other_node, "B")
})

test_that("labels cut off from their station by another arrow are found", {
  nodes <- data.frame(node = c("A", "B", "C"), x = c(0, -10, 10), y = c(0, 2.5, 2.5))
  radius <- rep(1.5, 3L)
  boxes <- rbind(c(-3, 3, 9, 11), NA, NA)
  route <- function(from, to, x, xend) data.frame(edge_id = 1L, from = from, to = to,
    x = x, y = 2.5, xend = xend, yend = 2.5)
  # B -> C runs between station A and its label 7.5 mm above the rim.
  found <- .metro_label_ambiguity(nodes, boxes, radius, edges = route("B", "C", -10, 10),
    line_width = 0.45)
  expect_equal(found$node, "A")
  expect_equal(found$relation, "cut off")
  expect_true(is.na(found$other_node))
  expect_equal(c(found$from, found$to), c("B", "C"))
  # A's own arrow does not cut its label off, nor does one beside the line
  # of sight; without routes only nearness is checked.
  expect_equal(nrow(.metro_label_ambiguity(nodes, boxes, radius, edges = route("A", "C", -10, 10),
    line_width = 0.45)), 0L)
  expect_equal(nrow(.metro_label_ambiguity(nodes, boxes, radius, edges = route("B", "C", 4, 10),
    line_width = 0.45)), 0L)
  expect_equal(nrow(.metro_label_ambiguity(nodes, boxes, radius)), 0L)
  # 3.5 mm from the rim, just beyond an arrow one lane from its station,
  # the label still reads as A's.
  expect_equal(nrow(.metro_label_ambiguity(nodes, boxes - c(0, 0, 4, 4), radius,
    edges = route("B", "C", -10, 10), line_width = 0.45)), 0L)
})

test_that("a cut-off label stays where it is not reported rather than gain a little clearance", {
  # B -> C and H -> I cut off every slot above A (the bounds leave no other
  # room); the slots of the first two rings touch H -> I. In the third ring,
  # 5.6 mm from the rim, the label passes 1 mm from the short arrows F -> G
  # and J -> K; in the fourth, 9.2 mm out and reported cut off, it is clear
  # of them. A little clearance must not move a label to where it reads as
  # a stray.
  nodes <- data.frame(node = "A", label = "A label", x = 0, y = 0)
  route <- function(id, from, to, x, y, xend, yend) data.frame(edge_id = id, from = from, to = to,
    x = x, y = y, xend = xend, yend = yend)
  edges <- rbind(route(1L, "B", "C", -40, 2, 40, 2), route(2L, "H", "I", -40, 5, 40, 5),
    route(3L, "F", "G", 4.4, 5, 4.4, 9), route(4L, "J", "K", -4.4, 5, -4.4, 9))
  placed <- .place_labels(nodes, edges, rbind(c(6, 2)), 1.5, c(-3.8, 3.8, -0.5, 30), line_width = 0.45)
  rim <- .metro_rim_distance(placed$boxes[1L, ], nodes, 1.5)
  expect_gt(rim, 3)
  expect_lte(rim, .metro_cut_off_rim)
  others <- data.frame(node = c("A", "Z"), x = c(0, 30), y = 0)
  expect_equal(nrow(.metro_label_ambiguity(others, rbind(placed$boxes, NA), 1.5, edges = edges,
    line_width = 0.45)), 0L)
})

test_that("labels keep clear of routes they do not touch when a clear slot exists", {
  # An unrelated arrow passes just above the station: the slot above clears
  # its stroke by less than 0.1 mm, the slot below by far more.
  nodes <- data.frame(node = c("A", "U", "V"), label = c("A label", "", ""),
    x = c(0, -30, 30), y = c(0, 6.4, 6.4))
  edges <- data.frame(edge_id = 1L, from = "U", to = "V", x = -30, y = 6.4, xend = 30, yend = 6.4)
  sizes <- rbind(c(10, 3), c(0, 0), c(0, 0))
  placed <- .place_labels(nodes, edges, sizes, 1.5, c(-50, 50, -50, 50), line_width = 0.45)
  expect_lt(placed$centers[1L, 2L], 0)
  expect_gte(.segment_rectangle_distance(edges, placed$boxes[1L, ]) - 0.45 / 2, 1.5)
})

# Labels whose line of sight, from the station centre to the nearest point of
# the label, meets the stroke of an arrow that neither starts nor ends at the
# station, sampled along the segment independently of the renderer's
# detector. Their gaps to the station rim are attached as an attribute.
.cut_off_labels <- function(scene) {
  found <- character(); rim <- numeric()
  for (i in which(!is.na(scene$boxes[, 1L]))) {
    x0 <- scene$nodes$x[i]; y0 <- scene$nodes$y[i]; b <- scene$boxes[i, ]
    t <- seq(0, 1, length.out = 401L)
    px <- x0 + t * (min(max(x0, b[1L]), b[2L]) - x0)
    py <- y0 + t * (min(max(y0, b[3L]), b[4L]) - y0)
    e <- scene$edges[scene$edges$from != scene$nodes$node[i] & scene$edges$to != scene$nodes$node[i], ]
    gap <- vapply(seq_len(nrow(e)), function(k)
      min(.point_segment_distance(px, py, e$x[k], e$y[k], e$xend[k], e$yend[k])), numeric(1))
    if (!any(gap <= scene$line_width / 2)) next
    found <- c(found, scene$nodes$node[i])
    rim <- c(rim, .metro_rim_distance(b, scene$nodes[i, ], rep_len(scene$radius, nrow(scene$nodes))[i]))
  }
  structure(found, rim = rim)
}

# Diagnose `p` and keep the stations, label boxes and routes that the
# label_association check saw on the first drawing (the reflow checks
# nearness alone, without routes).
.diagnose_label_scene <- function(p, ...) {
  scenes <- list()
  detector <- .metro_label_ambiguity
  report <- with_mocked_bindings(diagnose_metro_dag(p, ...),
    .metro_label_ambiguity = function(nodes, boxes, radius, ...) {
      if (!is.null(list(...)$edges))
        scenes[[length(scenes) + 1L]] <<- list(nodes = nodes, boxes = boxes, radius = radius, ...)
      detector(nodes, boxes, radius, ...)
    })
  list(report = report, scene = scenes[[1L]])
}

test_that("a mediator label just beyond its bypass is not reported cut off", {
  skip_on_cran()
  # The vignettes' mediator. At 85 and 120 mm the wrapped label of M does
  # not fit between M and the X -> Y bypass one lane above, and sits just
  # beyond the bypass, in line with M.
  edges <- data.frame(from = c("C", "C", "X", "X", "M"), to = c("X", "Y", "M", "Y", "Y"))
  p <- metro_dag(edges, labels = c(C = "Socioeconomic background",
    X = "Cigarettes per day", M = "Tar deposits", Y = "Lung cancer"), exposure = "X", outcome = "Y")
  for (width in c(85, 120)) {
    checked <- .diagnose_label_scene(p, width = width)
    cut <- .cut_off_labels(checked$scene)
    expect_equal(as.vector(cut), "M", label = paste("cut-off labels at", width))
    expect_lte(attr(cut, "rim"), 7)
    expect_equal(nrow(checked$report$issues), 0L, label = paste("issues at", width))
  }
})

test_that("gallery labels are cut off only without a clear slot, and far ones are reported", {
  skip_on_cran()
  # Before round 2, Diabetes in 05 at 120 mm was also cut off although a slot
  # on its station's side was clear; the others have no slot that is clear
  # of routes, and a label across a route would be worse.
  most <- c("04_statin_events 120" = 3L, "04_statin_events 180" = 1L,
    "05_obesity_admission 120" = 1L, "05_obesity_admission 180" = 1L)
  for (example in .metro_gallery_examples[4:5]) {
    arguments <- example[intersect(names(example),
      c("labels", "exposure", "outcome", "adjusted", "unobserved"))]
    p <- do.call(metro_dag, c(list(graph = example$edges), arguments))
    for (width in c(120, 180)) {
      checked <- .diagnose_label_scene(p, width = width, device = "png", dpi = 150)
      case <- paste(example$id, width)
      cut <- .cut_off_labels(checked$scene)
      issues <- checked$report$issues
      reported <- issues[issues$type == "label_association" & is.na(issues$other_node), ]
      # Those more than 7 mm from their station's rim are reported.
      expect_setequal(unique(reported$node), cut[attr(cut, "rim") > 7])
      expect_lte(length(cut), most[[case]], label = case)
      expect_false(any(reported$from == reported$node | reported$to == reported$node))
      first <- issues[issues$type == "label_association", ][1L, ]
      if (nrow(reported) && is.na(first$other_node)) expect_match(first$message,
        sprintf("The label of %s is cut off from its station by arrow %s -> %s;",
          first$node, first$from, first$to), fixed = TRUE)
      # At the two-column width no label crosses another station's route.
      # Without a clear slot, R's label in 04 lies either beyond U -> O,
      # reported cut off, or beside R across its own arrow R -> A; the font's
      # metrics decide which. Either way only that one label is affected.
      if (width == 180) {
        route <- issues[issues$type == "label_route", ]
        expect_true(all(route$from == route$node | route$to == route$node), label = case)
        expect_lte(length(unique(c(cut, route$node))), most[[case]], label = case)
      }
    }
  }
})

test_that("camelCase labels are wrapped at spaces only where two lines would read as another station's", {
  skip_on_cran()
  skip_if_not_installed("dagitty")
  # In the compact layering of DAGitty's Shrier example, the two-line labels
  # of NeuromuscularFatigue, PreGameProprioception and WarmUpExercises found
  # slots only beside other stations from 85 to 100 mm; on one line each fits
  # beside its own station. Which of them need one line depends on the width
  # and the device, so they are tried one at a time as well as together.
  p <- metro_dag(dagitty::getExample("Shrier"), bidirected = "latent")
  cases <- list(c("png", 85), c("png", 90), c("png", 95), c("png", 100), c("pdf", 90), c("pdf", 95))
  for (case in cases) {
    width <- as.numeric(case[[2L]])
    issues <- if (case[[1L]] == "png") diagnose_metro_dag(p, width = width, device = "png", dpi = 150)$issues else
      diagnose_metro_dag(p, width = width, device = case[[1L]])$issues
    expect_false(any(issues$type == "label_association" & !is.na(issues$other_node)),
      label = paste(case, collapse = " "))
    expect_false(any(issues$type == "label_station"), label = paste(case, collapse = " "))
  }
})

test_that("a label that reads as another station's moves only to a clean slot", {
  # Slot 1 reads as another station's and is the cheapest; slot 2 crosses
  # another station's arrow; slot 3 is clean.
  z <- list(stray = c(TRUE, FALSE, FALSE), clean = c(FALSE, FALSE, TRUE))
  none <- numeric(3L)
  costs <- .label_detour(z, c(1000, 1600, 3000), none, none)
  expect_equal(which.min(costs), 3L)
  expect_true(attr(costs, "detour"))
  # The label stays put rather than cross the arrow when the clean slot costs
  # 2500 more, lies on another label, or is nearer another station than that
  # station's own label.
  expect_equal(which.min(.label_detour(z, c(1000, 1600, 3600), none, none)), 1L)
  expect_equal(which.min(.label_detour(z, c(1000, 1600, 3000), c(0, 0, 0.2), none)), 1L)
  expect_equal(which.min(.label_detour(z, c(1000, 1600, 1000), none, c(0, 0, 2000))), 1L)
  # A label whose cheapest slot reads as its own is left alone, unless the
  # placement passes made the detour and the pair search keeps it.
  costs <- .label_detour(z, c(2000, 1600, 3000), none, none)
  expect_equal(which.min(costs), 2L)
  expect_false(attr(costs, "detour"))
  expect_equal(which.min(.label_detour(z, c(2000, 1600, 3000), none, none, force = TRUE)), 3L)
  expect_false(attr(.label_detour(list(), c(1, 2), c(0, 0), c(0, 0)), "detour"))
})

test_that("a comparison panel keeps a label off its neighbours when its own station is free", {
  skip_on_cran()
  # In the 48 mm panels of gallery 01's comparison at 120 mm, the cheapest
  # slot for "Smoking at baseline" on two lines in the Adjusted panel lies
  # 9 mm from D, beside H, where it reads as H's. The label must
  # go elsewhere, over no station but its own. In both panels the reflow
  # puts it on three lines below X and M, where it still reads as theirs and
  # as I's, so an export is refused at this width.
  # No slot in these panels reads as D's without covering D itself, whatever
  # the other labels do. I and H stand 7.7 mm below and above D, and X as far
  # to its right, with their arrows in between. That leaves the strip between
  # the left edge of the label area and D, which is 12.9 mm wide. "Smoking"
  # on a line of its own, with the 0.4 mm of padding around a label, takes
  # 13.2 mm in Helvetica, 13.3 mm in Arial and 14.8 mm in DejaVu Sans. The
  # nearest other slot off the stations and arrows lies 6.4 mm from D and
  # 0.2 mm from I. That is the result of trying every position on a 0.1 mm
  # grid, with each way to break the label at its spaces, in both panels and
  # the three fonts. In a figure 130 mm wide the label lies beside D in
  # Helvetica and Arial, and at 140 mm in DejaVu Sans too. In one column the
  # panels have room at 120 mm (see the next test).
  # Where it goes depends on the widths of its text, so the figure is drawn
  # on the base pdf() device, as without Cairo, which takes the font metrics
  # of Helvetica on every platform. Even there the margin is small: at
  # label_size 3.1 instead of 3.2 the label reads as H's. A PNG takes its
  # widths from the platform's fonts. ggsave() draws it with ragg where the
  # tests can load ragg, as under covr, and with grDevices::png() otherwise,
  # as under R CMD check --as-cran, which gives the tests only the packages
  # that metrodag declares and their dependencies. On Linux, png() asks for
  # Helvetica, which fontconfig usually matches with a font of the same
  # widths, while ragg takes fontconfig's default sans, such as DejaVu Sans,
  # whose wider text puts the label over station I in both panels.
  testthat::local_mocked_bindings(.metro_cairo_available = function() FALSE, .package = "metrodag")
  example <- .metro_gallery_examples[[1L]]
  roles <- example[intersect(names(example), c("exposure", "outcome", "adjusted", "unobserved"))]
  p <- compare_metro_dags(example$edges, list(Adjusted = roles,
    Crude = list(exposure = example$exposure, outcome = example$outcome)), labels = example$labels)
  report <- diagnose_metro_dag(p, width = 120, device = "pdf")
  # A panel is counted as soon as it starts to draw. An error while its
  # labels are placed is recorded as an issue and leaves no label to check.
  expect_identical(nrow(report$panels), 2L)
  # Every arrow and station is drawn. Apart from arrows that touch a station,
  # labels at other stations are the only errors.
  issues <- report$issues
  expect_identical(setdiff(issues$type[issues$severity == "error"], "edge_touch"), "label_association")
  association <- issues[issues$type == "label_association" & issues$node == "D", ]
  expect_identical(intersect(association$other_node, c("H", "S")), character())
  station <- issues[issues$type == "label_station" & issues$node == "D", ]
  expect_identical(setdiff(station$other_node, "D"), character())
  # An export refuses the figure, and min_size is a width at which every
  # label reads as its own, found by drawing the figure a little wider.
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  error <- expect_error(suppressWarnings(save_metro_dag(file, p, width = 120)), class = "metrodag_render_error")
  expect_match(conditionMessage(error), paste("The label of [XDM] is nearer station [A-Z] than its own station; 3",
    "labels are affected, and readers may attach them to the wrong variable\\."))
  expect_false(file.exists(file))
  expect_named(report$min_size, "width")
  expect_gt(report$min_size[["width"]], 120)
  expect_lte(report$min_size[["width"]], 150)
  expect_true(diagnose_metro_dag(p, width = report$min_size[["width"]], device = "pdf")$ok)
})

test_that("gallery 01's comparison at 120 mm has room for every label in one column", {
  skip_on_cran()
  # Side by side, the panels are 48 mm wide and the label of D has no slot
  # of its own (see above). In one column each panel is 110 mm wide, and
  # every label lies beside its own station, off the other stations and off
  # the arrows. Drawn on base pdf() as above. The margin is wide: the figure
  # is as clean at 110 and 130 mm, and at 120 mm in Arial and DejaVu Sans,
  # drawn through ragg.
  testthat::local_mocked_bindings(.metro_cairo_available = function() FALSE, .package = "metrodag")
  example <- .metro_gallery_examples[[1L]]
  roles <- example[intersect(names(example), c("exposure", "outcome", "adjusted", "unobserved"))]
  p <- compare_metro_dags(example$edges, list(Adjusted = roles,
    Crude = list(exposure = example$exposure, outcome = example$outcome)), labels = example$labels,
    ncol = 1)
  report <- diagnose_metro_dag(p, width = 120, device = "pdf")
  expect_identical(nrow(report$panels), 2L)
  # Without Cairo, the export warns once that pdf() does not embed fonts.
  issues <- report$issues[report$issues$type != "render_warning", ]
  expect_identical(issues$message, character())
})

test_that("label placement keeps labels beside their own stations at single-column width", {
  skip_on_cran()
  fan <- data.frame(from = c("Pre", rep("Exposure", 5), paste("Mediator", 1:5)),
    to = c("Exposure", paste("Mediator", 1:5), rep("Outcome", 5)))
  p <- metro_dag(fan, exposure = "Exposure", outcome = "Outcome")
  for (width in c(85, 120)) {
    report <- diagnose_metro_dag(p, width = width, device = "png", dpi = 150)
    expect_true(report$ok)
    expect_false(any(report$issues$type == "label_association"), label = paste(width, "mm"))
  }
})

test_that("titles, captions and legends keep the label margin clear", {
  # Annotations do not move stations: lay the graph out once.
  causal <- layout_metro_dag(metrodag_examples("causal"))
  p <- metro_dag(causal, exposure = "X", outcome = "Y", adjusted = "C",
    estimand = "Total effect") + ggplot2::labs(caption = "Source: example")
  theme <- function(q) ggplot2::theme_get() + .metro_wrap_annotations(q, 85)$theme
  margin_mm <- function(q, key, side) round(grid::convertHeight(
    ggplot2::calc_element(key, theme(q))$margin, "mm", valueOnly = TRUE)[side], 6)
  # The subtitle is next to the panel, so it moves clear of the 5 mm label room;
  # the title above it keeps its own spacing.
  expect_gte(margin_mm(p, "plot.subtitle", 3L), 5.5)
  expect_lt(margin_mm(p, "plot.title", 3L), 5)
  untitled <- metro_dag(causal, estimand = "Total effect", legend = FALSE)
  expect_gte(margin_mm(untitled, "plot.title", 3L), 5.5)
  # A caption next to the panel moves down only when no legend lies between.
  expect_lt(margin_mm(p, "plot.caption", 1L), 5)
  bare <- metro_dag(causal, legend = FALSE) + ggplot2::labs(caption = "Source")
  expect_gte(margin_mm(bare, "plot.caption", 1L), 5.5)
  # Legends keep their spacing on the side that faces the panel.
  for (position in c("bottom", "top", "left", "right")) {
    q <- metro_dag(causal, exposure = "X", outcome = "Y",
      style = metro_style(legend_position = position))
    m <- grid::convertHeight(ggplot2::calc_element("legend.margin", theme(q)), "mm", valueOnly = TRUE)
    side <- c(bottom = 1L, top = 3L, left = 2L, right = 4L)[[position]]
    # With the legend box spacing, at least the 5 mm label margin plus 0.5 mm.
    # ggplot2 3.4 leaves it unset in this theme; the package then counts 0.
    spacing <- ggplot2::calc_element("legend.box.spacing", theme(q))
    spacing <- if (is.null(spacing)) 0 else grid::convertHeight(spacing, "mm", valueOnly = TRUE)
    expect_gte(m[side] + spacing, 5.5 - 1e-9)
  }
  # Headers already keep the label room: the title above them is unchanged.
  ranked <- metro_dag(metrodag_examples("chain"), estimand = "Total effect",
    rank_labels = paste("W", 0:3), legend = FALSE)
  expect_lt(margin_mm(ranked, "plot.title", 3L), 5)
})

test_that("size errors name the dimension that helps and estimate the width", {
  skip_on_cran()
  skip_if_not_installed("dagitty")
  p <- metro_dag(dagitty::getExample("Thoemmes"), bidirected = "latent")
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  error <- tryCatch(save_metro_dag(file, p, width = 85), error = function(e) conditionMessage(e))
  expect_match(error, "Export at least about [0-9]+ mm wide")
  expect_false(grepl("height", error, fixed = TRUE))
  report <- diagnose_metro_dag(p, width = 85)
  expect_false(report$ok)
  expect_named(report$min_size, "width")
  expect_true(all(grepl("export width", report$issues$suggestion[report$issues$severity == "error"])))
  # The estimate is enough: the figure fits at that width.
  expect_true(diagnose_metro_dag(p, width = report$min_size[["width"]])$ok)
  # A figure limited by an explicit height says so.
  tall <- diagnose_metro_dag(p, width = 400, height = 40)
  if (!tall$ok) expect_named(tall$min_size, "height")
  expect_null(diagnose_metro_dag(p, width = 240)$min_size)
})

test_that("the reflow narrows one label when narrowing all of them together does not help", {
  skip_on_cran()
  # At label_size 2.7, the cheapest slot for "Smoking at baseline" on two
  # lines in the Adjusted panel of gallery 01's comparison at 120 mm covers
  # D, and the labels of X and M cross arrows or read as other stations'.
  # Narrowing the three labels together makes things worse, so the reflow
  # used to leave all three as they were. D's label on three lines alone
  # lies beside D. Those of X and M, still at other stations, and an arrow
  # that touches a station are the only errors. Drawn on base pdf(), for the
  # reason given in the comparison test above.
  testthat::local_mocked_bindings(.metro_cairo_available = function() FALSE, .package = "metrodag")
  example <- .metro_gallery_examples[[1L]]
  roles <- example[intersect(names(example), c("exposure", "outcome", "adjusted", "unobserved"))]
  p <- compare_metro_dags(example$edges, list(Adjusted = roles,
    Crude = list(exposure = example$exposure, outcome = example$outcome)), labels = example$labels,
    label_size = 2.7)
  report <- diagnose_metro_dag(p, width = 120, device = "pdf")
  expect_identical(nrow(report$panels), 2L)
  issues <- report$issues
  expect_identical(setdiff(issues$type[issues$severity == "error"], "edge_touch"), "label_association")
  expect_identical(issues$message[grepl("^label_", issues$type) & issues$node %in% "D"], character())
})

test_that("label placement judges a slot's nearness to other stations as the report does", {
  skip_on_cran()
  # The placement measured gaps to the outer edge of a station's outline, and
  # the report to the middle of the outline, which is farther by up to 1.4
  # times half its width at the corner of a square station. In gallery 02,
  # "Household income" took a slot beside its square that passed the
  # placement and that the report read as nearer the station of N or X: at
  # 85 mm the gaps were 1.13 mm to I and 0.65 mm to N for the placement, and
  # 1.39 mm and 0.83 mm for the report. That happened at 80, 85, 95 and
  # 100 mm on its own and at 160 to 180 mm in the comparison; now no label
  # reads as another station's at any of those widths, and the only errors are
  # arrows that touch a station. Drawn on base pdf(), for the reason given in
  # the comparison test above.
  testthat::local_mocked_bindings(.metro_cairo_available = function() FALSE, .package = "metrodag")
  example <- .metro_gallery_examples[[2L]]
  roles <- example[intersect(names(example), c("exposure", "outcome", "adjusted", "unobserved"))]
  single <- do.call(metro_dag, c(list(example$edges, labels = example$labels), roles))
  comparison <- compare_metro_dags(example$edges, list(Adjusted = roles,
    Crude = list(exposure = example$exposure, outcome = example$outcome)), labels = example$labels)
  for (case in list(list(single, 85), list(single, 100), list(comparison, 170), list(comparison, 180))) {
    issues <- diagnose_metro_dag(case[[1L]], width = case[[2L]], device = "pdf")$issues
    expect_identical(issues$message[issues$severity == "error" & issues$type != "edge_touch"], character())
    expect_identical(issues$message[issues$type == "label_association"], character(),
      label = paste("label_association issues at", case[[2L]], "mm"))
  }
})
