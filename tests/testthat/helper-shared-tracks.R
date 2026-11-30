# layout_metrics() found overlap_segments and shared_track_length with this
# loop over every pair of merged runs before the measure was vectorised. The
# vectorised measure must give identical() results, with the lengths added
# in the same order, so tests compare it with this copy of the loop and its
# pairs, in the loop's order, with the pairs that the loop counted.

.reference_segment_overlap <- function(a, b) {
  if (a$edge_id == b$edge_id) return(FALSE)
  da <- c(a$xend - a$x, a$yend - a$y); db <- c(b$xend - b$x, b$yend - b$y)
  cross <- da[1L] * db[2L] - da[2L] * db[1L]
  collinear <- cross == 0 && (b$x - a$x) * da[2L] == (b$y - a$y) * da[1L]
  if (!collinear) return(FALSE)
  ax <- sort(c(a$x, a$xend)); bx <- sort(c(b$x, b$xend))
  ay <- sort(c(a$y, a$yend)); by <- sort(c(b$y, b$yend))
  min(ax[2L], bx[2L]) > max(ax[1L], bx[1L]) || min(ay[2L], by[2L]) > max(ay[1L], by[1L])
}

.reference_shared_tracks <- function(layout) {
  e <- layout$edges
  e <- .collapse_routes(e[e$x != e$xend | e$y != e$yend, , drop = FALSE])
  lengths <- if (nrow(e)) sqrt((e$xend - e$x)^2 + (e$yend - e$y)^2) else numeric()
  overlaps <- 0L
  shared_length <- 0
  if (nrow(e) > 1L) for (i in seq_len(nrow(e) - 1L)) {
    ids <- seq.int(i + 1L, nrow(e))
    ids <- ids[vapply(ids, function(j) .reference_segment_overlap(e[i, ], e[j, ]), logical(1))]
    overlaps <- overlaps + length(ids)
    if (length(ids)) {
      axis <- if (abs(e$xend[i] - e$x[i]) >= abs(e$yend[i] - e$y[i])) "x" else "y"
      end <- paste0(axis, "end")
      a <- sort(c(e[[axis]][i], e[[end]][i]))
      overlap <- pmin(a[2L], pmax(e[[axis]][ids], e[[end]][ids])) -
        pmax(a[1L], pmin(e[[axis]][ids], e[[end]][ids]))
      shared_length <- shared_length + sum(overlap) * lengths[i] / diff(a)
    }
  }
  data.frame(overlap_segments = overlaps, shared_track_length = shared_length)
}

# The merged runs that layout_metrics() compares.
.test_metric_runs <- function(layout) {
  e <- layout$edges
  .collapse_routes(e[e$x != e$xend | e$y != e$yend, , drop = FALSE])
}

# The pairs of runs that the loop counted, in the loop's order.
.reference_shared_track_pairs <- function(e) {
  i <- integer(); j <- integer()
  if (nrow(e) > 1L) for (a in seq_len(nrow(e) - 1L)) {
    b <- seq.int(a + 1L, nrow(e))
    b <- b[vapply(b, function(k) .reference_segment_overlap(e[a, ], e[k, ]), logical(1))]
    i <- c(i, rep.int(a, length(b))); j <- c(j, b)
  }
  list(i = i, j = j)
}

.expect_shared_tracks_as_loop <- function(layout, ...) {
  expect_identical(layout_metrics(layout)[c("overlap_segments", "shared_track_length")],
    .reference_shared_tracks(layout), ...)
  runs <- .test_metric_runs(layout)
  expect_identical(.shared_track_pairs(runs), .reference_shared_track_pairs(runs), ...)
}
