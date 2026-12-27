# Text on arrows (`edge_labels`), such as path coefficients. It is given by the
# caller and placed when the plot is drawn, after the arrows, the stations and
# the labels of the stations, none of which it moves. A text stands on the line
# of its arrow, which stops on both sides of it, or beside the line where the
# line has no room. It keeps clear of everything else in the drawing, so that
# it can only be read as the text of its own arrow; one that has no such place
# is reported as `edge_label_room` (.metro_grob_content()).

# `edge_labels` as a data frame with the columns `from`, `to` and `label`, one
# row for each arrow that has a text, or NULL. `edges` holds the arrows of the
# graph. A missing or blank text leaves its arrow without one.
.metro_edge_label_table <- function(edge_labels, edges) {
  if (is.null(edge_labels)) return(NULL)
  if (is.data.frame(edge_labels)) {
    if (!all(c("from", "to", "label") %in% names(edge_labels)))
      stop("An `edge_labels` data frame needs `from`, `to` and `label` columns.", call. = FALSE)
    text <- .metro_edge_label_text(edge_labels$label)
    table <- data.frame(from = .metro_node_names(edge_labels$from), to = .metro_node_names(edge_labels$to),
      label = text, stringsAsFactors = FALSE)
  } else {
    text <- .metro_edge_label_text(edge_labels)
    if (!length(text)) return(NULL)
    keys <- names(edge_labels)
    if (is.null(keys))
      stop("`edge_labels` must be named by arrow, for example c(\"X->Y\" = \"0.42\").", call. = FALSE)
    if (anyNA(keys) || any(!nzchar(keys)))
      stop("Every text in `edge_labels` needs a name that gives its arrow, such as \"X->Y\".", call. = FALSE)
    ends <- vapply(keys, .metro_arrow_ends, character(2), edges = edges, argument = "edge_labels")
    table <- data.frame(from = ends[1L, ], to = ends[2L, ], label = text, stringsAsFactors = FALSE)
  }
  .metro_check_repeated_arrows(table, "edge_labels")
  .metro_match_arrows(edges, table, "edge_labels")
  table <- table[!is.na(table$label) & grepl("[^[:space:]]", table$label), , drop = FALSE]
  rownames(table) <- NULL
  if (nrow(table)) table
}

# The texts in `x`, a vector or the `label` column of a data frame, without
# names. Numbers are refused, as only the caller knows how many of their digits
# to show, and as.character() would write -0.10 as "-0.1".
.metro_edge_label_text <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  if (is.numeric(x) && !all(is.na(x)))
    stop(paste("`edge_labels` must be text. Write numbers with the digits to show, for example with",
      "formatC(x, format = \"f\", digits = 2), which keeps the names of a vector."), call. = FALSE)
  if (!is.character(x) && !(is.atomic(x) && all(is.na(x))))
    stop(sprintf(paste("`edge_labels` must be a character vector named \"from->to\", or a data frame with",
      "`from`, `to` and `label` columns, not %s."), .metro_kind_of(x)), call. = FALSE)
  text <- as.character(x)
  invalid <- !is.na(text) & (!validEnc(text) | Encoding(text) == "bytes")
  if (any(invalid)) stop(sprintf(paste("`edge_labels` has text that is not valid in its encoding (%s);",
    "convert it with iconv()."), .metro_quote_list(encodeString(iconv(text[invalid], sub = "byte")),
      quote = "\"")), call. = FALSE)
  text
}

# The size (mm) of the text on arrows, which is a little smaller than the
# labels of the stations, of the size `label_size`, but not below 2.5 mm, about
# 7 points, unless the labels are.
.metro_edge_label_size <- function(label_size) max(0.8 * label_size, min(label_size, 2.5))

# Whether a text is only a sign, such as "+" or "-". On the line of its arrow,
# a minus would look like a piece of the line.
.metro_is_sign <- function(text) vapply(text, function(x)
  all(utf8ToInt(enc2utf8(x)) %in% c(utf8ToInt("+-/ "), 0xb1L, 0x2010L:0x2015L, 0x2212L, 0x2213L)),
  logical(1), USE.NAMES = FALSE)

# The room (mm) that a text on an arrow keeps: between it and the ends of its
# own line, on either side and above and below (`gap`); from that gap to other
# arrows (`stroke`), stations (`station`) and their labels (`label`); and how
# much of its own line stays in view at the start (`start`) and before the
# head (`head`). Beside the line, the text is `aside` from it, and other
# arrows are at least `other` away, so that its own is clearly the nearest.
# `text` is the room between two texts, across and up and down, and `apart`
# how far from any other text one beside its line is best kept.
.metro_edge_label_room <- list(gap = c(0.7, 0.4), stroke = 0.5, station = 0.5, label = 0.2,
  start = 1, head = 0.8, aside = 0.6, other = 1.6, text = c(1.2, 0.6), apart = c(5, 1.5))

# How far (mm) the line of an arrow, `width` mm wide, stops from its text, to
# either side and above and below. The line has round ends, which reach half
# its width into the gap. Beside a dashed line the gap is wider than the spaces
# between its dashes, so that the last dash belongs to the line and does not
# read as a minus sign before a number.
.metro_edge_label_gap <- function(width, linetype) {
  room <- .metro_edge_label_room$gap
  c(max(room[1L], min(2, .metro_dash_space(linetype, width) + 0.4)), room[2L]) + width / 2
}

# The longest space (mm) between the dashes of a line that is `width` mm wide
# and has round ends, 0 for a solid one. R gives the lengths of the dashes and
# the spaces in turn as hexadecimal digits, which count widths of the line, or
# of a line of 1/96 inch if it is thinner.
.metro_dash_space <- function(linetype, width) {
  if (linetype == "solid") return(0)
  pattern <- switch(linetype, dashed = "44", dotted = "13", dotdash = "1343", longdash = "73",
    twodash = "2262", linetype)
  spaces <- strtoi(strsplit(pattern, "")[[1L]], 16L)[c(FALSE, TRUE)]
  max(0, max(spaces) * max(width, 25.4 / 96) - width)
}

# The ends of the line `xy` and the points at which it turns.
.metro_corners <- function(xy) {
  xy <- xy[c(TRUE, rowSums(abs(diff(xy))) > 1e-6), , drop = FALSE]
  step <- diff(xy)
  step <- step / sqrt(rowSums(step^2))
  turns <- rowSums(abs(step[-1L, , drop = FALSE] - step[-nrow(step), , drop = FALSE])) > 1e-3
  xy[c(TRUE, turns, TRUE), , drop = FALSE]
}

# What a text has to keep clear of, as a matrix with a row for each straight
# line: its ends, `x`, `y` and `xend`, `yend`, and how far a text has to stay
# from it across (`rx`) and up and down (`ry`). For a box, both ends are its
# middle. .metro_obstacle_lines() gives the pieces of the line `xy`,
# .metro_obstacle_boxes() boxes (xmin, xmax, ymin, ymax), and
# .metro_obstacle_stations() the stations `nodes`, each circle as boxes whose
# corners lie on it.
.metro_obstacle_lines <- function(xy, room) {
  from <- xy[-nrow(xy), , drop = FALSE]; to <- xy[-1L, , drop = FALSE]
  cbind(x = from[, 1L], y = from[, 2L], xend = to[, 1L], yend = to[, 2L], rx = room, ry = room)
}

.metro_obstacle_boxes <- function(boxes, across, along = across) {
  x <- (boxes[, 1L] + boxes[, 2L]) / 2; y <- (boxes[, 3L] + boxes[, 4L]) / 2
  cbind(x = x, y = y, xend = x, yend = y, rx = (boxes[, 2L] - boxes[, 1L]) / 2 + across,
    ry = (boxes[, 4L] - boxes[, 3L]) / 2 + along)
}

.metro_obstacle_stations <- function(nodes, radius, room) {
  square <- nodes$shape == 22L
  boxes <- function(which, across, along) cbind(nodes$x - radius * across, nodes$x + radius * across,
    nodes$y - radius * along, nodes$y + radius * along)[which, , drop = FALSE]
  turn <- pi * (0:4) / 8
  .metro_obstacle_boxes(do.call(rbind, c(list(boxes(square, 1, 1)),
    lapply(turn, function(at) boxes(!square, cos(at), sin(at))))), room)
}

# How crowded texts are that stand at the points `at` and reach `half` mm to
# either side, `up` mm up and `down` mm down: how many times as far away the
# nearest obstacle would have to be, so a text has room where this is 1 or
# less, and a drawing that is that many times as large gives it room. A text
# stays within `bounds` (xmin, xmax, ymin, ymax) as well. Obstacles that are
# half as far away again as they have to be do not count.
.metro_crowding <- function(at, half, up, down, obstacles, bounds) {
  x <- at[, 1L]; y <- at[, 2L]
  crowding <- pmax(half / pmax(x - bounds[1L], 1e-6), half / pmax(bounds[2L] - x, 1e-6),
    down / pmax(y - bounds[3L], 1e-6), up / pmax(bounds[4L] - y, 1e-6))
  o <- function(column) unname(obstacles[, column])
  across <- half + o("rx"); above <- up + o("ry"); below <- down + o("ry")
  # The box around each line, and the places and lines for which the distance
  # to it, in the room that a text needs in that direction, is small. The
  # distance to the line itself is no smaller.
  left <- pmin(o("x"), o("xend")); right <- pmax(o("x"), o("xend"))
  bottom <- pmin(o("y"), o("yend")); top <- pmax(o("y"), o("yend"))
  i <- which(left - max(x) < 1.5 * across & min(x) - right < 1.5 * across &
    bottom - max(y) < 1.5 * above & min(y) - top < 1.5 * below)
  i <- rep(i, length(x))
  place <- rep(seq_along(x), each = length(i) / length(x))
  near <- which(left[i] - x[place] < 1.5 * across[i] & x[place] - right[i] < 1.5 * across[i] &
    bottom[i] - y[place] < 1.5 * above[i] & y[place] - top[i] < 1.5 * below[i])
  if (!length(near)) return(crowding)
  i <- i[near]; place <- place[near]
  # The same distance at the share `t` of a line is the largest of four linear
  # functions of `t`, so it is smallest at an end or where two of them meet.
  across <- across[i]; above <- above[i]; below <- below[i]
  dx <- o("x")[i] - x[place]; dy <- o("y")[i] - y[place]
  run <- (o("xend") - o("x"))[i]; rise <- (o("yend") - o("y"))[i]
  start <- list(dx / across, -dx / across, dy / above, -dy / below)
  slope <- list(run / across, -run / across, rise / above, -rise / below)
  distance <- function(t) do.call(pmax, Map(function(a, b) a + t * b, start, slope))
  nearest <- pmin(distance(0), distance(1))
  bent <- which(run != 0 | rise != 0)
  if (length(bent)) {
    start <- lapply(start, `[`, bent); slope <- lapply(slope, `[`, bent)
    for (j in 1:3) for (k in (j + 1L):4) {
      t <- (start[[k]] - start[[j]]) / (slope[[j]] - slope[[k]])
      t[!is.finite(t)] <- 0
      nearest[bent] <- pmin(nearest[bent], distance(pmin(1, pmax(0, t))))
    }
  }
  first <- order(place, nearest)
  first <- first[!duplicated(place[first])]
  crowding[place[first]] <- pmax(crowding[place[first]], 1 / pmax(nearest[first], 1e-6))
  crowding
}

# How far (mm) each of the points `at` is from the nearest of the straight
# lines `lines`, given as obstacles, or Inf if there are none.
.metro_line_distance <- function(at, lines) {
  if (!nrow(lines)) return(rep(Inf, nrow(at)))
  i <- rep(seq_len(nrow(lines)), nrow(at)); place <- rep(seq_len(nrow(at)), each = nrow(lines))
  distance <- .point_segment_distance(at[place, 1L], at[place, 2L], lines[i, "x"], lines[i, "y"],
    lines[i, "xend"], lines[i, "yend"])
  apply(matrix(distance, nrow(lines)), 2L, min)
}

# The places where the text of the arrow `arrow` can stand, on its line or
# `beside` it, every half millimetre, as a data frame: the point `x`, `y` at
# which the text is centred, how crowded that is (.metro_crowding()) and its
# `cost`, which is lower the better the text reads there. The best place is
# the middle of a long level piece of line without a bend, with room to spare.
.metro_edge_label_places <- function(text, arrow, fixed, others, bounds, beside) {
  room <- .metro_edge_label_room
  xy <- arrow$xy
  step <- diff(xy)
  size <- sqrt(rowSums(step^2))
  step <- step / size
  at <- c(0, cumsum(size))
  total <- at[length(at)]
  along <- total / 2 + 0.5 * seq.int(-floor(total), floor(total))
  i <- findInterval(along, at, all.inside = TRUE)
  toward <- step[i, , drop = FALSE]
  point <- xy[i, , drop = FALSE] + toward * (along - at[i])
  # The ends of the straight piece of line that each place is on.
  turns <- c(TRUE, abs(step[-1L, 1L] * step[-nrow(step), 2L] - step[-1L, 2L] * step[-nrow(step), 1L]) > 0.05)
  piece <- cumsum(turns)[i]
  from <- at[which(turns)][piece]
  to <- at[c(which(turns)[-1L], nrow(xy))][piece]
  cost <- 1.5 * abs(along - (from + to) / 2) / (to - from) + 1 - (to - from) / total
  widen <- function(lines, by) {
    lines[, "rx"] <- lines[, "rx"] + by[1L]; lines[, "ry"] <- lines[, "ry"] + by[length(by)]
    lines
  }
  head <- if (!is.null(arrow$head)) rbind(.metro_obstacle_lines(arrow$head[c(1:3, 1L), ], 0),
    .metro_obstacle_lines(rbind(arrow$head[1L, ], colMeans(arrow$head[2:3, ])), 0))
  spot <- function(point) .metro_obstacle_lines(rbind(point, point), room$start)
  unbounded <- c(-Inf, Inf, -Inf, Inf)
  if (beside) {
    # Above the line or to the right of it, and on the other side.
    normal <- cbind(-toward[, 2L], toward[, 1L])
    normal <- normal * ifelse(abs(normal[, 2L]) > 1e-6, sign(normal[, 2L]), sign(normal[, 1L]))
    normal <- rbind(normal, -normal)
    point <- rbind(point, point) + normal * (arrow$width / 2 + room$aside + abs(normal[, 1L]) * text$half +
      pmax(0, normal[, 2L]) * text$down + pmax(0, -normal[, 2L]) * text$up)
    cost <- c(cost, cost + 0.2) + 0.4 * abs(normal[, 1L])
    # Across a diagonal line the same distance is less, measured along the axes.
    crowding <- .metro_crowding(point, text$half, text$up, text$down, rbind(widen(fixed, room$gap),
      .metro_obstacle_lines(xy, 0.7 * (arrow$width / 2 + room$aside)),
      if (!is.null(head)) widen(head, room$aside), widen(others, room$other)), bounds)
    # A wide text beside a short piece of line can stand past its end, next to
    # another arrow. Its own line has to be the nearest to its middle, and has
    # to be beside it.
    own <- .metro_obstacle_lines(xy, arrow$width / 2 + room$aside + 0.2)
    crowding <- pmax(crowding, .metro_line_distance(point, own) / pmax(.metro_line_distance(point, others), 1e-6))
    crowding[.metro_crowding(point, text$half, text$up, text$down, own, unbounded) < 1] <- Inf
  } else {
    half <- text$half + text$gap_x; up <- text$up + text$gap_y; down <- text$down + text$gap_y
    # A bend in the gap, or just beside it, would hide where the line runs.
    reach <- pmin(half / pmax(abs(toward[, 1L]), 1e-6), pmax(up, down) / pmax(abs(toward[, 2L]), 1e-6))
    cost <- cost + pmax(0, 1 - pmin(along - from, to - along) / (reach + 1.5)) + 0.8 * abs(toward[, 2L])
    # The two ends of the line. In a larger drawing they are as far from their
    # stations as before, `beyond` mm, and only the line between them is longer.
    end <- function(obstacles, beyond, room) {
      crowding <- .metro_crowding(point, half, up, down, obstacles, unbounded)
      beyond <- beyond / (reach + room)
      ifelse(crowding > 1, (1 + beyond) / (1 / crowding + beyond), crowding)
    }
    crowding <- pmax(.metro_crowding(point, half, up, down, rbind(fixed, widen(others, room$stroke)), bounds),
      end(spot(xy[1L, ]), arrow$beyond[1L], room$start),
      if (is.null(head)) end(spot(xy[nrow(xy), ]), arrow$beyond[2L], room$start) else
        end(widen(head, room$head), arrow$beyond[2L], room$head))
  }
  data.frame(x = point[, 1L], y = point[, 2L], beside = beside, crowding = crowding,
    cost = cost + (if (beside) 0.2 else 0.5) * pmin(1, pmax(0, crowding - 0.7) / 0.3))
}

# The texts of the arrows `lettered`, drawn with the graphical parameters `gp`,
# in their places, as a data frame with a row for each, or NULL. `lettered` has
# the `id`, `from`, `to` and `label` of each arrow, which of the `arrows` it is
# (`path`), and the graphical parameters of its line (`gp$shaft`); for the other
# arguments and the columns see .metro_measure_edge_labels() and
# .metro_place_edge_labels().
.metro_lay_edge_labels <- function(lettered, gp, arrows, nodes, radius, boxes, bounds) {
  if (!length(lettered)) return(NULL)
  field <- function(name) unlist(lapply(lettered, `[[`, name), use.names = FALSE)
  texts <- data.frame(id = field("id"), from = field("from"), to = field("to"), arrow = field("path"),
    .metro_measure_edge_labels(field("label"), gp), stringsAsFactors = FALSE)
  gap <- vapply(lettered, function(arrow)
    .metro_edge_label_gap(arrows[[arrow$path]]$width, arrow$gp$shaft$lty), numeric(2))
  texts$gap_x <- gap[1L, ]; texts$gap_y <- gap[2L, ]
  cbind(texts, .metro_place_edge_labels(texts, arrows, nodes, radius, boxes, bounds))
}

# Places for the texts in `texts`, a data frame with the number of the arrow
# that each belongs to (`arrow`), how far it reaches from its centre (`half`,
# `up` and `down`), the gap in its line (`gap_x`, `gap_y`) and whether it is a
# `sign`, which stands beside the line. `arrows` holds every arrow drawn: its
# line `xy` with its `width`, and its `head` with the width of the head's
# outline (`outline`). `radius` includes the outlines of the stations, and
# `boxes` are those of their labels. The result has a row for each text with
# the columns of .metro_edge_label_places(). Where `crowding` is above 1 the
# text has no room: it stands where it has the most, on the line unless it is
# a sign.
.metro_place_edge_labels <- function(texts, arrows, nodes, radius, boxes, bounds) {
  room <- .metro_edge_label_room
  # Routes have a point at every step of their grid. Only the turns count. How
  # far the shaft starts from its station, and the head from the other one.
  from_station <- function(point) sqrt(min((nodes$x - point[1L])^2 + (nodes$y - point[2L])^2))
  arrows <- lapply(arrows, function(arrow) {
    arrow$xy <- .metro_corners(arrow$xy)
    arrow$beyond <- c(from_station(arrow$xy[1L, ]),
      from_station(if (is.null(arrow$head)) arrow$xy[nrow(arrow$xy), ] else colMeans(arrow$head[2:3, ])))
    arrow
  })
  strokes <- lapply(arrows, function(arrow) rbind(.metro_obstacle_lines(arrow$xy, arrow$width / 2),
    if (!is.null(arrow$head)) .metro_obstacle_lines(arrow$head[c(1:3, 1L), ], arrow$outline / 2)))
  owner <- rep(seq_along(strokes), vapply(strokes, nrow, integer(1)))
  strokes <- do.call(rbind, strokes)
  fixed <- rbind(.metro_obstacle_stations(nodes, radius, room$station),
    .metro_obstacle_boxes(boxes, room$label))
  places <- function(i, beside) .metro_edge_label_places(texts[i, ], arrows[[texts$arrow[i]]], fixed,
    strokes[owner != texts$arrow[i], , drop = FALSE], bounds, beside)
  placed <- vector("list", nrow(texts))
  # How crowded the places `p` of text `i` are by the texts that have theirs
  # and by the boxes `also`, if each needs the room `room`.
  taken <- function(i, p, room, also = NULL) {
    others <- which(!vapply(placed, is.null, logical(1)))
    if (length(others)) also <- rbind(also, .metro_edge_label_boxes(
      cbind(texts[others, ], do.call(rbind, placed[others])[c("x", "y")])))
    if (is.null(also)) return(rep(0, nrow(p)))
    .metro_crowding(as.matrix(p[c("x", "y")]), texts$half[i], texts$up[i], texts$down[i],
      .metro_obstacle_boxes(also, room[1L], room[2L]), c(-Inf, Inf, -Inf, Inf))
  }
  choose <- function(i, p) {
    open <- which(p$crowding <= 1 & taken(i, p, room$text) <= 1)
    if (!length(open)) return(NULL)
    p <- p[open, ]
    if (p$beside[1L]) p$cost <- p$cost + 0.5 * pmin(1, taken(i, p, room$apart, boxes))
    # Costs that differ only by rounding errors count as equal, so that every
    # platform chooses the same place.
    p[which.min(round(p$cost, 6L)), ]
  }
  first <- lapply(seq_along(placed), function(i) places(i, texts$sign[i]))
  # The texts with the fewest free places choose first.
  for (i in order(vapply(first, function(p) sum(p$crowding <= 1), integer(1)))) {
    at <- choose(i, first[[i]])
    if (is.null(at) && !texts$sign[i]) at <- choose(i, places(i, TRUE))
    if (!is.null(at)) placed[[i]] <- at
  }
  for (i in which(vapply(placed, is.null, logical(1)))) {
    p <- first[[i]]
    p$crowding <- pmax(p$crowding, taken(i, p, room$text))
    placed[[i]] <- p[order(round(p$crowding, 6L), round(p$cost, 6L))[1L], ]
  }
  result <- do.call(rbind, placed)
  rownames(result) <- NULL
  result
}

# The pieces of the line `xy` that lie outside the box `box`, as a list of
# lines. The first runs from the box back to the start, so that a dashed line
# begins with a whole dash on both sides of the box. A piece shorter than
# `least` mm, which would show as a dot, is left out.
.metro_cut_path <- function(xy, box, least = 0.2) {
  from <- xy[-nrow(xy), , drop = FALSE]
  step <- xy[-1L, , drop = FALSE] - from
  enter <- rep(0, nrow(step)); leave <- rep(1, nrow(step))
  for (axis in 1:2) {
    lower <- box[2L * axis - 1L] - from[, axis]; upper <- box[2L * axis] - from[, axis]
    level <- abs(step[, axis]) < 1e-10
    leave[level & (lower >= 0 | upper <= 0)] <- -Inf
    first <- lower / step[, axis]; last <- upper / step[, axis]
    enter[!level] <- pmax(enter, pmin(first, last))[!level]
    leave[!level] <- pmin(leave, pmax(first, last))[!level]
  }
  pieces <- list()
  piece <- xy[1L, , drop = FALSE]
  for (i in seq_len(nrow(step))) {
    if (enter[i] >= leave[i]) { piece <- rbind(piece, xy[i + 1L, ]); next }
    if (enter[i] > 0) piece <- rbind(piece, from[i, ] + enter[i] * step[i, ])
    pieces <- c(pieces, list(piece))
    piece <- if (leave[i] < 1) rbind(from[i, ] + leave[i] * step[i, ], xy[i + 1L, ])
  }
  if (length(pieces)) pieces[[1L]] <- pieces[[1L]][rev(seq_len(nrow(pieces[[1L]]))), , drop = FALSE]
  Filter(function(piece) !is.null(piece) && nrow(piece) > 1L && sum(sqrt(rowSums(diff(piece)^2))) >= least,
    c(pieces, list(piece)))
}

# The texts `labels`, drawn with the graphical parameters `gp`, measured on the
# current device, in mm: how far each reaches from its centre to either side
# (`half`), `up` and `down`, whether it is only a `sign`, and how far above its
# centre grid has to draw it (`shift`). The centre is the middle of the height
# of the letters, without what hangs below the line of writing, so that it is
# level with the line of the arrow: grid takes that of a capital "M" also for
# an "a". Devices that pad the heights they report are corrected
# (.metro_text_padding()).
.metro_measure_edge_labels <- function(labels, gp) {
  pad <- .metro_text_padding(gp)
  sizes <- vapply(labels, function(label) {
    grob <- grid::textGrob(label, gp = gp)
    c(grid::convertWidth(grid::grobWidth(grob), "mm", valueOnly = TRUE),
      grid::convertHeight(grid::grobHeight(grob), "mm", valueOnly = TRUE),
      grid::convertHeight(grid::grobAscent(grob), "mm", valueOnly = TRUE) - pad,
      max(0, grid::convertHeight(grid::grobDescent(grob), "mm", valueOnly = TRUE) - pad))
  }, numeric(4), USE.NAMES = FALSE)
  sign <- .metro_is_sign(labels)
  # A sign stands at the middle of the height of the digits.
  height <- ifelse(sign, sizes[2L, ] - pad, sizes[3L, ])
  data.frame(label = labels, half = sizes[1L, ] / 2, up = height / 2, down = height / 2 + sizes[4L, ],
    sign = sign, shift = (sizes[2L, ] - height) / 2, stringsAsFactors = FALSE)
}

# The boxes (xmin, xmax, ymin, ymax) of `texts`, placed at `x` and `y`, with
# the `gap` in the lines of their arrows or without it. No texts, NULL, have
# no boxes.
.metro_edge_label_boxes <- function(texts, gap = FALSE) {
  if (is.null(texts)) return(matrix(0, 0L, 4L))
  across <- texts$half + if (gap) texts$gap_x else 0
  along <- if (gap) texts$gap_y else 0
  cbind(texts$x - across, texts$x + across, texts$y - texts$down - along, texts$y + texts$up + along)
}

# The text of each row of `edges`, from the table `labels` of
# .metro_edge_label_table(), or "" for an arrow without one.
.metro_edge_texts <- function(edges, labels) {
  text <- labels$label[.metro_match_arrows(edges, labels, "edge_labels")]
  text[is.na(text)] <- ""
  text
}

# What gives the text of arrows room besides a larger figure, as the end of a
# sentence that begins with that advice.
.metro_edge_label_advice <- function(cfg) paste0(", ", .metro_label_advice(cfg), "or shorten the text.")
