.assert_scalar_choice <- function(x, choices, name) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !x %in% choices) {
    stop(sprintf("`%s` must be one of: %s.", name, paste(choices, collapse = ", ")), call. = FALSE)
  }
  x
}

# A single finite number of at least `minimum` (above it if `strict`), whole
# if `integer`. The message states that rule: "a positive integer" from 1,
# "a non-negative number" from 0, and so on, and an NA, NaN or infinite value
# is told that the number must be finite ("a finite positive number").
.assert_number <- function(x, name, minimum = 0, integer = FALSE, strict = FALSE) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x < minimum || (strict && x == minimum) || (integer && x != floor(x))) {
    rule <- if (integer) {
      lowest <- if (strict) floor(minimum) + 1 else ceiling(minimum)
      if (lowest == 1) "a positive integer" else if (lowest == 0) "a non-negative integer" else
        sprintf("an integer of at least %s", format(lowest))
    } else if (minimum == 0) {
      if (strict) "a positive number" else "a non-negative number"
    } else sprintf("a number %s %s", if (strict) "greater than" else "of at least", format(minimum))
    if (length(x) == 1L && (is.numeric(x) || is.logical(x)) && !is.finite(x))
      rule <- sub("^an? ", "a finite ", rule)
    stop(sprintf("`%s` must be %s.", name, rule), call. = FALSE)
  }
  invisible(x)
}

.assert_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x))
    stop(sprintf("`%s` must be TRUE or FALSE.", name), call. = FALSE)
}

.rotate_geometry <- function(nodes, edges, direction) {
  transform <- switch(direction,
    down = function(x, y) cbind(x, y),
    up = function(x, y) cbind(x, -y),
    right = function(x, y) cbind(-y, x),
    left = function(x, y) cbind(y, x)
  )
  xy <- transform(nodes$x, nodes$y)
  label_xy <- transform(nodes$label_x, nodes$label_y)
  nodes$x <- xy[, 1L]
  nodes$y <- xy[, 2L]
  nodes$label_x <- label_xy[, 1L]
  nodes$label_y <- label_xy[, 2L]
  if (nrow(edges)) {
    a <- transform(edges$x, edges$y)
    b <- transform(edges$xend, edges$yend)
    edges$x <- a[, 1L]; edges$y <- a[, 2L]
    edges$xend <- b[, 1L]; edges$yend <- b[, 2L]
  }
  list(nodes = nodes, edges = edges)
}


# Shared wording for messages that name the inputs at fault. List at most
# `max` items, each quoted, then say how many more there are.
# `distinct = FALSE` keeps repeated texts, when they stand for different things.
.metro_quote_list <- function(x, max = 5L, quote = "`", distinct = TRUE) {
  x <- as.character(x)
  if (distinct) x <- unique(x)
  shown <- paste0(quote, x[seq_len(min(length(x), max))], quote)
  more <- length(x) - length(shown)
  if (more > 0L) return(paste0(paste(shown, collapse = ", "), " and ", more, " more"))
  if (length(shown) <= 1L) return(paste(shown, collapse = ""))
  paste(paste(shown[-length(shown)], collapse = ", "), "and", shown[length(shown)])
}

# A sentence listing a graph's node names when there are few enough to read,
# so a user can spot a typo or a display label used in place of a name.
.metro_node_hint <- function(nodes, max = 20L) {
  if (!length(nodes) || length(nodes) > max) return("")
  sprintf(" Node names are: %s.", paste(nodes, collapse = ", "))
}

# Arrows as they are written in messages and in the names of `edge_style` and
# `edge_labels`.
.metro_arrow_text <- function(from, to, symbol = "->") paste(from, symbol, to)

# Whether the optional package `package` can be loaded. Tests replace this
# function to reach the messages that ask for a missing package.
.metro_has_namespace <- function(package) requireNamespace(package, quietly = TRUE)
