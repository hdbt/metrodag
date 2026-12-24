# Remove crossings that the finished drawing does not need, without moving a
# station. The earlier passes try routes of a few shapes and compare contacts,
# which count a touch and a crossing alike. Here a route is priced by what a
# reader sees, and the cheapest route of one arrow, given all the others, is
# found exactly: on the grid of half units it is a shortest path.
#
# Routes are read as profiles: the transverse position at each depth, both in
# half units, one column per arrow and NA outside its span. A step leads from
# one depth to the next and moves the arrow by -1, 0 or 1.

# Prices, as whole numbers so that sums and ties are exact on every platform.
# Pairs are for a straight and a diagonal step, or for the two zones.
.uncross_price <- list(
  crossing = 1000,                     # see .meeting_price
  touch = 200,                         # two arrows meet where one of them turns
  shared = c(150, 210),                # a step on the track of another arrow
  unrelated = 1e7,                     # ... with no station in common: never
  tie = 300,                           # two arrows enter their target on one track
  bend = 100,                          # per 45 degrees
  jog = 100,                           # a run of one step before a bend
  approach = c(400, 100, 75, 50, 25),  # a last run of 1 to 5 steps
  hook = 300, hook_zone = 5,           # a second bend that close to the arrowhead
  near = c(50, 25), near_zone = c(2.5, 3.2),  # a step that close to a station
  length = c(5, 7))

# The two other moves that an arrow can turn to, by its move (1 to 3 for -1 to 1).
.other_moves <- cbind(c(2L, 1L, 1L), c(3L, 3L, 2L))

# The price of being where another arrow is at some depth. Rows: the other's
# move away from there (fastest), its move into it, and what the two arrows
# have in common (1 their source, 2 their target, 3 nothing). Columns: our
# move into it (fastest), and whether we go straight on or turn to the first
# or the second of .other_moves. Arrows that come and leave apart cross if
# they change sides. If they do not but both turn there, ">" on "<", the
# picture is the same as if they crossed, so the price is too. An arrow that
# turns where it meets another costs extra, crossing or not, as a reader may
# go on along the wrong one. Arrows from one source may part and arrows to one
# target may join, but not the reverse.
.meeting_price <- local({
  g <- expand.grid(out = -1:1, into = -1:1, common = 1:3, own_into = 1:3, way = 1:3)
  own_into <- g$own_into - 2L
  own_out <- cbind(1:3, .other_moves)[cbind(g$own_into, g$way)] - 2L
  join <- own_into != g$into
  part <- own_out != g$out
  own_turn <- own_into != own_out
  turn <- g$into != g$out
  crosses <- ifelse(join & part,
    sign(own_into - g$into) != sign(g$out - own_out) | (own_turn & turn),
    (join & g$common == 1L) | (part & g$common > 1L))
  touches <- (join & part | crosses) & (own_turn | turn)
  matrix(.uncross_price$touch * touches + .uncross_price$crossing * crosses, 27L)
})

.uncross_routes <- function(nodes, edges, max_work = 400000, clearance = 1.6) {
  rows <- unname(split(seq_len(nrow(edges)), edges$edge_id))
  all <- seq_along(rows)
  if (length(all) < 2L) return(edges)
  top <- 2 * max(nodes$y)
  depth <- top - 2 * min(nodes$y) + 1
  before <- vapply(rows, .route_profile, numeric(depth), edges = edges,
    top = top, depth = depth)
  first <- vapply(rows, `[`, integer(1), 1L)
  map <- .uncross_map(before, edges$from[first], edges$to[first],
    data.frame(node = nodes$node, x = 2 * nodes$x, t = top - 2 * nodes$y + 1), clearance)
  if (!any(.arrows_crossed(before, all, map))) return(edges)
  # The work of a round is the number of grid points within reach of each
  # arrow, summed over the arrows.
  rounds <- min(2, floor(max_work / sum((map$last - map$first) * (map$high - map$low + 1))))
  .metro_note_budget("uncross", attempted = rounds >= 1)
  if (rounds < 1) return(edges)
  # Straight arrows stay. The others are visited by name, so that the input
  # order cannot change the drawing.
  bent <- vapply(all, function(i) any(diff(before[map$first[i]:map$last[i], i],
    differences = 2L) != 0), logical(1))
  visit <- order(map$from, map$to, method = "radix")
  visit <- visit[bent[visit]]
  siblings <- unlist(lapply(list(map$to, map$from), function(station) {
    station <- station[visit]
    sets <- split(visit, factor(station, sort(unique(station), method = "radix")))
    unname(sets[lengths(sets) > 1L])
  }), recursive = FALSE)
  after <- before
  for (round in seq_len(rounds)) {
    previous <- after
    for (set in siblings) after <- .untangle_siblings(after, set, map)
    after <- .reroute_in_turn(after, visit[.arrows_crossed(after, visit, map)], map)
    if (identical(after, previous)) break
  }
  old <- .routes_price(before, all, map)
  new <- .routes_price(after, all, map)
  if (new[["crossings"]] >= old[["crossings"]] || new[["price"]] >= old[["price"]]) return(edges)
  out <- lapply(all, function(i) {
    e <- edges[rows[[i]], , drop = FALSE]
    # Unchanged arrows keep their rows; the others get one per half unit.
    if (identical(after[, i], before[, i])) return(e)
    at <- which(!is.na(after[, i]))
    n <- length(at)
    x <- after[at, i] / 2; y <- (top - at + 1) / 2
    z <- .route_frame(x = x[-n], y = y[-n], xend = x[-1L], yend = y[-1L])
    for (key in c("from", "to", "edge_id", "path_id")) z[[key]] <- e[[key]][1L]
    z$segment <- seq_len(n - 1L)
    z$bend <- c(FALSE, diff(diff(x)) != 0)
    z[, names(e)]
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

# The profile of the route in rows `i` of `edges`, whose steps are a half or a
# whole unit deep, over `depth` rows of which the first lies at y = `top` / 2.
.route_profile <- function(i, edges, top, depth) {
  i <- i[order(edges$segment[i], method = "radix")]
  steps <- 2 * (edges$y[i] - edges$yend[i])
  x <- 2 * edges$x[i[1L]] + c(0, cumsum(rep(2 * (edges$xend[i] - edges$x[i]) / steps, steps)))
  out <- rep(NA_real_, depth)
  out[top - 2 * edges$y[i[1L]] + seq_along(x)] <- x
  out
}

# What stays the same while arrows are rerouted: their first and last depths,
# what every two have in common, the positions each may use (within `margin` of
# its old route and the width of its component), and the steps, counted from
# its source, that pass close to an unrelated station (`stations` at x and t).
.uncross_map <- function(profiles, from, to, stations, clearance, margin = 16) {
  used <- !is.na(profiles)
  first <- max.col(t(used), "first")
  last <- first + colSums(used) - 1L
  component <- igraph::components(igraph::graph_from_data_frame(data.frame(from, to),
    vertices = stations["node"]))$membership
  own <- component[match(from, stations$node)]
  extent <- vapply(split(c(stations$x, profiles[used]), c(component, own[col(profiles)[used]])),
    range, numeric(2))[, own, drop = FALSE]
  route <- apply(profiles, 2L, range, na.rm = TRUE)
  # The steps around a station at x = t = 0, then around every station.
  step <- expand.grid(t = -5:4, x = -5:5, move = 1:3)
  distance <- .point_segment_distance(0, 0, step$x, step$t, step$x + step$move - 2, step$t + 1)
  zone <- findInterval(distance, .uncross_price$near_zone, left.open = TRUE)
  step$price <- ifelse(distance < clearance, Inf, c(.uncross_price$near, 0)[zone + 1L])
  step <- step[step$price > 0, ]
  station <- rep(seq_len(nrow(stations)), each = nrow(step))
  step <- step[rep(seq_len(nrow(step)), nrow(stations)), ]
  step$t <- step$t + stations$t[station]; step$x <- step$x + stations$x[station]
  near <- lapply(seq_along(from), function(i) {
    z <- step[!stations$node[station] %in% c(from[i], to[i]) &
      step$t >= first[i] & step$t < last[i], ]
    z$t <- z$t - first[i] + 1L
    as.list(z)
  })
  list(from = from, to = to, first = first, last = last, near = near,
    common = ifelse(outer(from, from, "=="), 1L, ifelse(outer(to, to, "=="), 2L, 3L)),
    low = pmax(extent[1L, ], route[1L, ] - margin), high = pmin(extent[2L, ], route[2L, ] + margin))
}

# The price of `route` for arrow `i`, with the other arrows in `profiles`, and
# how often it crosses them.
.arrow_price <- function(i, route, profiles, map) {
  p <- .uncross_price
  n <- length(route); steps <- n - 1L
  move <- diff(route)
  slope <- abs(move) + 1
  turn <- abs(diff(move))
  bends <- which(turn > 0)
  runs <- diff(c(0L, bends, steps))
  price <- sum(p$length[slope]) + p$bend * sum(turn)
  if (length(bends)) price <- price + p$jog * sum(runs[-length(runs)] == 1) +
    sum(p$approach[runs[length(runs)]], na.rm = TRUE) +
    p$hook * max(0, sum(steps - bends <= p$hook_zone) - 1)
  near <- map$near[[i]]
  price <- price + sum(near$price[(near$t + n * (near$move + 3 * near$x)) %in%
    (seq_len(steps) + n * (move + 2 + 3 * route[-n]))])
  other <- profiles[map$first[i]:map$last[i], , drop = FALSE]
  other[, i] <- NA
  j <- which(colSums(!is.na(other)) > 1L)
  other <- other[, j, drop = FALSE]; common <- map$common[i, j]
  apart <- other - route
  start <- apart[-n, , drop = FALSE]; end <- apart[-1L, , drop = FALSE]
  crossings <- sum(start * end < 0, na.rm = TRUE)
  along <- which(start == 0 & end == 0) - 1L
  price <- price + p$crossing * crossings + sum(p$shared[slope[along %% steps + 1L]]) +
    p$unrelated * sum(common[along %/% steps + 1L] == 3L) +
    p$tie * sum(common == 2L & start[steps, ] == 0, na.rm = TRUE)
  # Two arrows meet only where both come from somewhere and go on.
  at <- which(apart == 0) - 1L
  t <- at %% n + 1L; q <- at %/% n + 1L
  inside <- t > 1L & t < n
  t <- t[inside]; q <- q[inside]
  into <- other[cbind(t, q)] - other[cbind(t - 1L, q)]
  out <- other[cbind(t + 1L, q)] - other[cbind(t, q)]
  own_into <- move[t - 1L] + 2; own_out <- move[t] + 2
  way <- ifelse(own_out == own_into, 1, ifelse(own_out == .other_moves[own_into, 1L], 2, 3))
  meeting <- .meeting_price[cbind(out + 2 + 3 * (into + 1) + 9 * (common[q] - 1),
    own_into + 3 * (way - 1))]
  c(price = price + sum(meeting, na.rm = TRUE),
    crossings = crossings + sum(meeting >= p$crossing, na.rm = TRUE))
}

# The price of the arrows in `set` and their crossings, counting what two of
# them have in common once.
.routes_price <- function(profiles, set, map) {
  total <- c(price = 0, crossings = 0)
  for (i in set) {
    total <- total + .arrow_price(i, profiles[map$first[i]:map$last[i], i], profiles, map)
    profiles[, i] <- NA
  }
  total
}

.arrows_crossed <- function(profiles, set, map) {
  vapply(set, function(i) .arrow_price(i, profiles[map$first[i]:map$last[i], i],
    profiles, map)[["crossings"]] > 0, logical(1))
}

# The cheapest route of arrow `i`, given the routes of all others, and its
# price as .arrow_price() gives it; NULL if every route is blocked. The price
# of the way from each position to the target is found backwards from there,
# for each move away from the position and each way in which that run can go
# on: a bend follows after this one step (`short`) or later (`long`), or the
# run leads straight into the target (`last`).
.best_route <- function(i, profiles, map) {
  p <- .uncross_price
  rows <- map$first[i]:map$last[i]
  n <- length(rows); steps <- n - 1L
  source <- profiles[rows[1L], i]; target <- profiles[rows[n], i]
  slack <- (steps - abs(target - source)) %/% 2
  low <- max(map$low[i], min(source, target) - slack)
  size <- min(map$high[i], max(source, target) + slack) - low + 1
  # A cell is a position and the move away from it. `step` has the price of
  # each step, and `meet` that of meeting others at a depth, by the move into
  # it, when going straight on and when turning to either of .other_moves.
  cells <- 3 * size
  step <- rep_len(rep(p$length[c(2L, 1L, 2L)], each = size), cells * steps)
  meet <- numeric(3 * cells * n)
  other <- profiles[rows, , drop = FALSE]
  other[, i] <- NA
  j <- which(colSums(!is.na(other)) > 1L)
  if (length(j)) {
    other <- other[, j, drop = FALSE]
    out <- other[-1L, , drop = FALSE] - other[-n, , drop = FALSE]
    at <- which(!is.na(out))
    out <- out[at]
    t <- (at - 1L) %% steps + 1L; q <- (at - 1L) %/% steps + 1L
    x <- other[cbind(t, q)] - low + 1
    common <- map$common[i, j][q]
    # Charge `price` for the others' steps `k`, or for steps from `x` by `move`.
    charge <- function(price, k, x, move) {
      ok <- x >= 1 & x <= size
      price * tabulate((x + size * (move + 1) + cells * (t[k] - 1))[ok], cells * steps)
    }
    along <- function(price, k) charge(price, k, x[k], out[k])
    slanted <- which(out != 0)
    step <- step + along(p$shared[1L], which(out == 0)) + along(p$shared[2L], slanted) +
      along(p$unrelated, which(common == 3L)) + along(p$tie, which(common == 2L & t == steps)) +
      charge(p$crossing, slanted, x[slanted] + out[slanted], -out[slanted])
    # The others' steps that another step leads into.
    k <- which(t[-1L] == t[-length(t)] + 1L & q[-1L] == q[-length(q)]) + 1L
    k <- k[x[k] >= 1 & x[k] <= size]
    price <- .meeting_price[out[k] + 2 + 3 * (out[k - 1L] + 1) + 9 * (common[k] - 1), , drop = FALSE]
    where <- x[k] + 3 * cells * (t[k] - 1) + rep(size * 0:8, each = length(k))
    meet <- p$crossing * tabulate(where[price >= p$crossing], length(meet)) +
      p$touch * tabulate(where[price %% p$crossing > 0], length(meet))
  }
  near <- map$near[[i]]
  k <- which(near$x >= low & near$x < low + size)
  at <- near$x[k] - low + 1 + size * (near$move[k] - 1) + cells * (near$t[k] - 1)
  for (price in p$near) step <- step + price * tabulate(at[near$price[k] == price], length(step))
  step[at[near$price[k] == Inf]] <- Inf
  dim(step) <- c(cells, steps); dim(meet) <- c(cells, 3L, n)

  # The cell that each step leads to if the run goes on, and those to turn to.
  x <- rep(seq_len(size), 3L); move <- rep(1:3, each = size)
  ahead <- x + move - 2
  outside <- which(ahead < 1 | ahead > size)
  ahead <- ahead + size * (move - 1); ahead[outside] <- 1
  one <- .other_moves[move, 1L]; two <- .other_moves[move, 2L]
  turn_one <- p$bend * abs(one - move); turn_two <- p$bend * abs(two - move)
  one <- x + size * (one - 1); two <- x + size * (two - 1)
  # Extra prices of a bend that is so many steps from the target: if it is the
  # last one, and if it is not.
  approach <- c(p$approach, numeric(n))
  hook <- p$hook * (seq_len(n) <= p$hook_zone)
  short <- long <- last <- vector("list", n)
  once <- further <- to_end <- rep(Inf, cells)
  to_end[target - low + 1 + size * 0:2] <- 0
  for (t in n:2) {
    on <- pmin.int(once, further)
    price <- step[, t - 1L]
    if (t < n) {
      left <- n - t
      bend <- pmin.int(pmin.int(once + p$jog, further) + hook[left], to_end + approach[left])
      once <- pmin.int(bend[one] + turn_one + meet[, 2L, t],
        bend[two] + turn_two + meet[, 3L, t])[ahead] + price
      once[outside] <- Inf
      on <- on + meet[, 1L, t]; to_end <- to_end + meet[, 1L, t]
    }
    further <- on[ahead] + price; further[outside] <- Inf
    to_end <- to_end[ahead] + price; to_end[outside] <- Inf
    short[[t - 1L]] <- once; long[[t - 1L]] <- further; last[[t - 1L]] <- to_end
  }

  # Follow the cheapest way from the source.
  x <- source - low + 1; t <- 1L
  at <- x + size * 0:2
  price <- c(short[[1L]][at] + p$jog, long[[1L]][at], last[[1L]][at])
  k <- which.min(price)
  total <- price[k]
  if (total >= p$unrelated) return(NULL)
  move <- (k - 1L) %% 3L + 1L; run <- c("short", "long", "last")[(k - 1L) %/% 3L + 1L]
  moves <- numeric(steps)
  while (run != "last") {
    moves[t] <- move - 2
    x <- x + move - 2; t <- t + 1L
    if (run == "long") {
      at <- x + size * (move - 1)
      if (short[[t]][at] <= long[[t]][at]) run <- "short"
      next
    }
    ways <- .other_moves[move, ]
    at <- x + size * (ways - 1); left <- n - t
    price <- c(short[[t]][at] + p$jog + hook[left], long[[t]][at] + hook[left],
      last[[t]][at] + approach[left]) + p$bend * abs(ways - move) + meet[x + size * (move - 1), 2:3, t]
    k <- which.min(price)
    move <- ways[(k - 1L) %% 2L + 1L]; run <- c("short", "long", "last")[(k - 1L) %/% 2L + 1L]
  }
  moves[t:steps] <- move - 2
  list(route = c(source, source + cumsum(moves)), price = total)
}

# Give each arrow in `set` its cheapest route in turn, until none changes. With
# `guard`, no arrow may cross others more often than before.
.reroute_in_turn <- function(profiles, set, map, guard = TRUE, max_passes = 4L) {
  # When each arrow was last rerouted, and last tried in vain: until another
  # one moves, trying it again would find the same route.
  clock <- 0L
  moved <- tried <- integer(ncol(profiles))
  for (pass in seq_len(max_passes)) {
    start <- clock
    for (i in set) {
      if (tried[i] && !any(moved > tried[i])) next
      clock <- clock + 1L
      tried[i] <- clock
      best <- .best_route(i, profiles, map)
      if (is.null(best)) next
      rows <- map$first[i]:map$last[i]
      now <- .arrow_price(i, profiles[rows, i], profiles, map)
      if (best$price >= now[["price"]]) next
      if (guard && .arrow_price(i, best$route, profiles, map)[["crossings"]] > now[["crossings"]]) next
      profiles[rows, i] <- best$route
      clock <- clock + 1L
      moved[i] <- clock
      tried[i] <- 0L
    }
    if (!any(moved > start)) break
  }
  profiles
}

# Arrows of one station that cross each other are in the way of each other's
# better routes. Take them out, put them back one by one, each on its cheapest
# route, and then reroute them in turn. Of two orders, least freedom first and
# least sideways way first, keep the cheaper drawing, if it beats the old one.
.untangle_siblings <- function(profiles, set, map) {
  alone <- profiles
  alone[, -set] <- NA
  set <- set[.arrows_crossed(alone, set, map)]
  if (!length(set)) return(profiles)
  old <- best <- .routes_price(profiles, set, map)
  out <- profiles
  height <- map$last[set] - map$first[set]
  shift <- abs(profiles[cbind(map$last[set], set)] - profiles[cbind(map$first[set], set)])
  for (sequence in list(order(height - shift, method = "radix"),
    order(shift, -height, method = "radix"))) {
    candidate <- profiles
    candidate[, set] <- NA
    for (i in set[sequence]) {
      candidate[, i] <- profiles[, i]
      route <- .best_route(i, candidate, map)$route
      if (!is.null(route)) candidate[map$first[i]:map$last[i], i] <- route
    }
    candidate <- .reroute_in_turn(candidate, set, map, guard = FALSE)
    price <- .routes_price(candidate, set, map)
    if (price[["price"]] < best[["price"]] && price[["crossings"]] <= old[["crossings"]]) {
      out <- candidate
      best <- price
    }
  }
  out
}
