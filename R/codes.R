# Short codes at the stations, with a key below the drawing that gives the
# label of each. plot_metro_dag() chooses the codes (.metro_codes()). The key
# is laid out on the drawing device for the width of the figure
# (.metro_prepare_key()) and is a row of the figure's own table
# (.metro_add_key()), so that every step that measures the figure counts it.

# The most characters that node names may have for `codes = TRUE` to draw them.
.metro_code_length <- 4L

# The codes of a plot: a data frame of the nodes drawn with a code (`node`),
# their codes (`code`) and the labels that the key gives (`label`), in the
# order of the key, or NULL when no station takes a code. `codes` and `labels`
# are the arguments of plot_metro_dag(), and `shown` holds the display label
# of each vertex. A station whose code is its label needs no entry, and the
# others keep their labels.
.metro_codes <- function(codes, layout, labels, shown) {
  if (is.null(codes) || identical(codes, FALSE)) return(NULL)
  if (identical(labels, FALSE)) stop(paste("`codes` stand in for the labels, which `labels = FALSE` leaves out;",
    "leave out one of the two."), call. = FALSE)
  nm <- igraph::V(layout$graph)$name
  # As in the alt text, a label that is not valid in its encoding gives way to
  # the node's name.
  invalid <- !validEnc(shown) | Encoding(shown) == "bytes"
  shown[invalid] <- nm[invalid]
  shown <- .metro_one_line(shown)
  # Nodes with a blank label take only a code that the caller gives. It stands
  # for the node's name, as the name does in the adjustment subtitle.
  visible <- !nm %in% .metro_hidden_nodes(layout$graph)
  labelled <- nm[visible & nzchar(shown)]
  shown[!nzchar(shown)] <- nm[!nzchar(shown)]
  kind <- if (isTRUE(codes)) "automatic" else if (is.character(codes) && length(codes) == 1L &&
    is.null(names(codes)) && codes %in% c("names", "numbers", "letters")) codes
  codes <- if (is.null(kind)) .metro_given_codes(codes, layout$graph) else
    .metro_make_codes(kind, layout, labelled)
  # A reader must be able to tell a code from every other mark in the figure:
  # the other codes, the numbers of the node groups, and the labels that
  # stations without a code keep.
  if (anyDuplicated(codes)) {
    twice <- codes[duplicated(codes)][[1L]]
    stop(sprintf("`codes` gives %s the same code, \"%s\".", .metro_quote_list(names(codes)[codes == twice]),
      twice), call. = FALSE)
  }
  number <- .metro_is_number(codes)
  if (length(layout$node_groups) && any(number)) stop(sprintf(paste("`codes` gives %s a number, but numbers",
    "mark the `node_groups`; use codes = \"letters\" or codes of your own."),
    .metro_quote_list(names(codes)[number])), call. = FALSE)
  key <- data.frame(node = names(codes), code = unname(codes), stringsAsFactors = FALSE)
  key$label <- shown[match(key$node, nm)]
  key <- key[key$code != key$label, , drop = FALSE]
  if (!nrow(key)) return(NULL)
  kept <- setdiff(labelled, key$node)
  clash <- match(key$code, shown[match(kept, nm)])
  if (any(!is.na(clash))) {
    i <- which(!is.na(clash))[1L]
    stop(sprintf("`codes` gives %s the code \"%s\", which is the label of %s; choose another code.",
      .metro_quote_list(key$node[i]), key$code[i], .metro_quote_list(kept[clash[i]])), call. = FALSE)
  }
  key <- key[.metro_code_order(key$code), , drop = FALSE]
  rownames(key) <- NULL
  key
}

# `text` on one line, without white space at its ends.
.metro_one_line <- function(text) trimws(gsub("[[:space:]]+", " ", text))

.metro_is_number <- function(code) grepl("^[0-9]+$", code)

# The codes of `nodes`, named by node, that `kind` asks for: the nodes'
# "names", "numbers", "letters", or, for "automatic", the names when they are
# at most .metro_code_length characters long and tell the nodes apart, and
# numbers otherwise. Numbers and letters follow the drawing, along the causal
# direction and then across it, so that a reader finds them quickly. Node
# groups are marked with numbers in the drawing and the legend, so letters
# take the place of numbers beside them: small ones, as capitals often have a
# meaning in a causal graph.
.metro_make_codes <- function(kind, layout, nodes) {
  short <- .metro_one_line(nodes)
  numbered <- length(layout$node_groups) > 0L
  if (kind == "automatic") kind <- if (all(nchar(short) <= .metro_code_length) && !anyDuplicated(short) &&
      !(numbered && any(.metro_is_number(short)))) "names" else if (numbered) "letters" else "numbers"
  if (kind == "names") return(stats::setNames(short, nodes))
  at <- layout$nodes[match(nodes, layout$nodes$node), c("x", "y")]
  along <- switch(layout$direction, right = at$x, left = -at$x, up = at$y, -at$y)
  across <- if (layout$direction %in% c("left", "right")) -at$y else at$x
  nodes <- nodes[order(round(along, 6), round(across, 6), nodes, method = "radix")]
  stats::setNames(if (kind == "numbers") as.character(seq_along(nodes)) else .metro_letters(length(nodes)),
    nodes)
}

# The first `n` of a, b, ..., z, aa, ab, ...
.metro_letters <- function(n) {
  block <- result <- letters
  while (length(result) < n) {
    block <- as.vector(outer(letters, block, function(last, first) paste0(first, last)))
    result <- c(result, block)
  }
  result[seq_len(n)]
}

# The order of the codes in a key: alphabetical, with capitals beside the same
# small letters and with the numbers in the codes by size ("L2" before "L10").
# It does not depend on the locale.
.metro_code_order <- function(code) {
  digits <- gregexpr("[0-9]+", code)
  padded <- code
  regmatches(padded, digits) <- lapply(regmatches(code, digits), function(d)
    paste0(strrep("0", pmax(0L, 15L - nchar(d))), d))
  order(chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", padded), padded, method = "radix")
}

# The codes that the caller gives, named by node. Say exactly what is wrong
# with them, as .metro_check_labels() does for labels.
.metro_given_codes <- function(codes, graph) {
  if (is.factor(codes) || is.numeric(codes)) codes <- stats::setNames(.metro_node_names(codes), names(codes))
  keys <- names(codes)
  if (!is.character(codes) || !length(codes) || is.null(keys)) stop(paste0(
    "`codes` must be TRUE, FALSE, \"names\", \"numbers\", \"letters\" or codes named by node, ",
    "for example c(X = \"BMI\").", .metro_node_hint(.metro_visible_nodes(graph))), call. = FALSE)
  if (anyNA(keys) || any(!nzchar(keys)))
    stop(sprintf("`codes` has %s without a node name.",
      .metro_quote_list(codes[is.na(keys) | !nzchar(keys)])), call. = FALSE)
  if (anyDuplicated(keys))
    stop(sprintf("`codes` names %s more than once.", .metro_quote_list(keys[duplicated(keys)])), call. = FALSE)
  unknown <- setdiff(keys, .metro_visible_nodes(graph))
  if (length(unknown)) .metro_unknown_nodes("`codes`", unknown, graph)
  codes[!validEnc(codes)] <- NA
  bad <- is.na(codes) | !nzchar(trimws(codes)) | grepl("[\r\n]", codes)
  if (any(bad))
    stop(sprintf("`codes` needs a code on one line for %s; leave a node out to keep its label.",
      .metro_quote_list(keys[bad])), call. = FALSE)
  stats::setNames(enc2utf8(.metro_one_line(codes)), keys)
}

# Gaps in millimetres: between a code and its label, between the columns of a
# key, and between a legend and the key below it, or the key and a caption.
.metro_key_gaps <- c(code = 1.6, column = 5, row = 2.5)

# Entries of `lines` lines each, in order, in at most `columns` columns that
# are as short as they can be: the column of each entry.
.metro_fill_columns <- function(lines, columns) {
  fill <- function(height) {
    column <- 1L
    used <- 0
    vapply(lines, function(n) {
      if (used > 0 && used + n > height) {
        column <<- column + 1L
        used <<- 0
      }
      used <<- used + n
      column
    }, integer(1))
  }
  height <- max(lines, ceiling(sum(lines) / columns))
  while (max(filled <- fill(height)) > columns) height <- height + 1
  filled
}

# `room` shared among columns that would be `natural` wide: a column that
# needs less than an equal share keeps its width, and the others share the
# rest.
.metro_share_room <- function(natural, room) {
  given <- natural
  open <- seq_along(natural)
  while (length(open)) {
    share <- room / length(open)
    fits <- natural[open] <= share
    if (!any(fits)) {
      given[open] <- share
      break
    }
    room <- room - sum(natural[open][fits])
    open <- open[!fits]
  }
  given
}

# The parts of a label's words `words` that a line of the key cannot break: a
# word, or the parts of an identifier (.metro_identifier_parts()). As at the
# stations, a capital inside a word starts a part only in a label without
# spaces.
.metro_entry_parts <- function(words)
  lapply(words, .metro_identifier_parts, camel = length(words) == 1L)

# A function that gives the widths in mm of strings drawn with the graphical
# parameters `gp`. It measures each string once: the columns of a key are
# tried in many widths, with the same words in each.
.metro_text_measure <- function(gp) {
  known <- new.env(parent = emptyenv())
  function(text) vapply(text, function(s) {
    # A name in an environment may not be empty.
    id <- paste0("=", s)
    if (is.null(known[[id]])) known[[id]] <-
      grid::convertWidth(grid::grobWidth(grid::textGrob(s, gp = gp)), "mm", valueOnly = TRUE)
    known[[id]]
  }, numeric(1), USE.NAMES = FALSE)
}

# `label` in lines at most `width` mm wide, as `measure`
# (.metro_text_measure()) measures them. Lines break at spaces, and a word
# wider than a line between its parts (.metro_entry_parts()). A part still
# wider than a line is broken anywhere.
.metro_wrap_entry <- function(label, width, measure) {
  wrap <- function(text, split_words) strsplit(.metro_wrap_text(text, width, split_words = split_words,
    measure = measure), "\n", fixed = TRUE)[[1L]]
  words <- strsplit(label, " ", fixed = TRUE)[[1L]]
  wide <- which(measure(words) > width)
  filled <- as.list(words)
  filled[wide] <- lapply(.metro_entry_parts(words)[wide], function(parts) {
    lines <- wrap(parts[1L], TRUE)
    for (part in parts[-1L]) {
      last <- length(lines)
      joined <- paste0(lines[last], part)
      if (measure(joined) <= width) lines[last] <- joined else lines <- c(lines, wrap(part, TRUE))
    }
    lines
  })
  # Two lines of a word are too wide for one, so they never meet on a line.
  wrap(paste(unlist(filled), collapse = " "), FALSE)
}

# The entries of `key` (.metro_codes()) in the columns that make the key the
# lowest within `width` mm, and of these the fewest. A column is as wide as
# its widest entry. Where the columns do not all fit, the widest ones share
# the room that the others leave, and their labels are wrapped to it
# (.metro_wrap_entry()); only a single column may break a word anywhere.
# Wrapped labels change how the entries fill the columns, so each number of
# columns is filled again until that settles, at most four times. Returns the
# number of lines, the column of each entry, the lines of its label (`text`),
# and the widths of the columns' codes and labels.
.metro_arrange_key <- function(key, width, code_gp, label_gp) {
  measure <- .metro_text_measure(label_gp)
  widest <- function(value, column) as.numeric(tapply(value, column, max))
  codes <- .metro_text_measure(code_gp)(key$code)
  labels <- measure(key$label)
  # The least width that each label needs.
  least <- vapply(strsplit(key$label, " ", fixed = TRUE), function(words)
    max(measure(unlist(.metro_entry_parts(words)))), numeric(1))
  best <- NULL
  for (columns in seq_len(nrow(key))) {
    lines <- rep(1L, nrow(key))
    column <- NULL
    for (pass in seq_len(4L)) {
      filled <- .metro_fill_columns(lines, columns)
      if (identical(filled, column)) break
      column <- filled
      code_width <- widest(codes, column)
      room <- width - sum(code_width + .metro_key_gaps[["code"]]) -
        (max(column) - 1L) * .metro_key_gaps[["column"]]
      given <- .metro_share_room(widest(labels, column), room)[column]
      if (columns > 1L && any(least > given + 1e-6)) break
      given <- pmax(1, given)
      text <- as.list(key$label)
      for (i in which(labels > given + 1e-6)) text[[i]] <- .metro_wrap_entry(key$label[i], given[i], measure)
      lines <- lengths(text)
      height <- max(tapply(lines, column, sum))
      if (is.null(best) || height < best$lines) best <- list(lines = height, column = column, text = text,
        code_width = code_width)
    }
    # More columns only leave less room.
    if (room <= 0) break
  }
  best$label_width <- widest(vapply(best$text, function(t) max(measure(t)), numeric(1)), best$column)
  best
}

# The key `key` (.metro_codes()) laid out in `width` mm with the complete
# theme `theme`, as a grob that gives its `height` in mm. Its text is that of
# the legend's entries, with the codes in bold. Its lines are evenly spaced,
# so that they agree across columns, and it is centred in its cell, as a
# legend below the drawing is.
.metro_key_grob <- function(key, width, theme) {
  element <- ggplot2::calc_element("legend.text", theme)
  if (!inherits(element, "element_text")) element <- ggplot2::calc_element("text", theme)
  gp <- function(face) grid::gpar(fontsize = element$size, fontfamily = element$family, fontface = face,
    col = element$colour)
  code_gp <- gp("bold")
  label_gp <- gp(element$face)
  arranged <- .metro_arrange_key(key, width, code_gp, label_gp)
  column <- arranged$column
  lines <- lengths(arranged$text)
  # The left edges of the codes and the labels of each column.
  widths <- arranged$code_width + .metro_key_gaps[["code"]] + arranged$label_width
  codes <- cumsum(c(0, widths[-length(widths)] + .metro_key_gaps[["column"]]))
  labels <- codes + arranged$code_width + .metro_key_gaps[["code"]]
  # The lines above each entry in its column, and the entry of each line.
  above <- stats::ave(lines, column, FUN = function(n) cumsum(n) - n)
  entry <- rep(seq_along(lines), lines)
  spacing <- 1.2 * element$size * 25.4 / 72.27
  height <- arranged$lines * spacing
  text <- function(label, x, line, gp, name) grid::textGrob(label, x = grid::unit(x, "mm"),
    y = grid::unit(height - (line + 0.8) * spacing, "mm"), hjust = 0, vjust = 0, gp = gp, name = name)
  grid::gTree(children = grid::gList(
    text(key$code, codes[column], above, code_gp, "codes"),
    text(unlist(arranged$text), labels[column[entry]], above[entry] + sequence(lines) - 1, label_gp, "labels")),
    vp = grid::viewport(width = grid::unit(max(labels + arranged$label_width), "mm"),
      height = grid::unit(height, "mm")), height = height, name = "metrodag-key")
}

# `plot` with the key of its codes, if it has any, laid out for a figure
# `width` mm wide as the attribute `metrodag_key`. `theme` is the plot's
# complete theme. The key takes the width that the plot's margins leave, or,
# beside a legend in the plot's gtable `table`, that of the panel: such a
# legend is centred on the panel and may reach below it.
.metro_prepare_key <- function(plot, width, theme, table = NULL) {
  codes <- attr(plot, "metrodag_codes")
  if (is.null(codes)) return(plot)
  margin <- grid::convertWidth(ggplot2::calc_element("plot.margin", theme), "mm", valueOnly = TRUE)
  taken <- if (!is.null(table) && .metro_legend_beside(table$layout, table$grobs))
    grid::convertWidth(sum(table$widths), "mm", valueOnly = TRUE) else margin[2L] + margin[4L]
  key <- .metro_key_grob(codes, max(1, width - taken - 1), theme)
  # Labels may reach into the margin below the panel, so a key directly below
  # it leaves them that room, as a caption there does.
  key$room <- margin[3L] + 0.5
  attr(plot, "metrodag_key") <- key
  plot
}

# The gtable of `plot`, with its key where .metro_prepare_key() laid one out.
.metro_table <- function(plot) .metro_add_key(ggplot2::ggplotGrob(plot), attr(plot, "metrodag_key"))

# The gtable `table` of a plot with the key `key`, if there is one, in a row
# of its own below the panel and any legend there, and above the caption. Its
# cell spans the figure, or the panel where a legend is beside it.
.metro_add_key <- function(table, key) {
  if (is.null(key)) return(table)
  layout <- table$layout
  panel <- layout[layout$name == "panel", , drop = FALSE]
  legends <- grepl("^guide-box", layout$name) & !vapply(table$grobs, inherits, logical(1), "zeroGrob")
  below <- any(layout$t[legends] > max(0, panel$b))
  span <- if (nrow(panel) == 1L && .metro_legend_beside(layout, table$grobs)) c(panel$l, panel$r) else
    c(1L, length(table$widths))
  above <- layout$t[layout$name == "caption"][1L] - 1L
  table <- gtable::gtable_add_rows(table,
    grid::unit(c(if (below) .metro_key_gaps[["row"]] else key$room, key$height), "mm"), pos = above)
  gtable::gtable_add_grob(table, key, t = above + 2L, l = span[1L], r = span[2L], name = "key", clip = "off")
}
