# DAGitty model code, the "dag { ... }" text that dagitty.net shows under
# "Model code" and that dagitty::dagitty() takes, read without the dagitty
# package.
#
# This is an independent reader; it contains no DAGitty code. It follows the
# syntax as dagitty 0.3-4 accepts it, and lists variables, arrows and roles in
# the order in which that version lists them, so a figure drawn from code is
# the figure drawn from dagitty::dagitty(code); test-dagitty-code.R compares
# the two. It reads only what the code says and derives nothing from the graph.
# It is stricter than dagitty where a slip would change the graph unnoticed,
# as when text after the closing brace would become variables, so the graph that
# it reads is the one in DAGitty. In two cases dagitty gives no such graph: it
# refuses a position that is not a pair of numbers, which is ignored here, and
# the package takes statements without braces that end in 0 or 1, such as
# "Z -> X1", for an adjacency matrix.

.dagitty_code_types <- c("dag", "digraph", "graph", "pdag", "mag", "pag")
.dagitty_code_arrows <- c("@-@", "--@", "@--", "@->", "<-@", "<->", "--", "->", "<-")
# The words and letters that DAGitty reads as a role, and metrodag's name for it.
.dagitty_code_roles <- c(exposure = "exposure", source = "exposure", e = "exposure",
  outcome = "outcome", target = "outcome", o = "outcome", adjusted = "adjusted", a = "adjusted",
  latent = "unobserved", unobserved = "unobserved", l = "unobserved", u = "unobserved",
  selected = "selected", s = "selected")

# Does an input read as DAGitty code: is it text that opens a graph with a
# brace, or that holds an arrow? The elements of a longer vector are lines.
.is_dagitty_code <- function(x) {
  if (!is.character(x) || !is.null(dim(x)) || !length(x) || anyNA(x)) return(FALSE)
  opening <- sprintf("^\\s*(?:%s)(?![0-9A-Za-z_.])[^{]*\\{", paste(.dagitty_code_types, collapse = "|"))
  any(grepl("->|<-", x, useBytes = TRUE)) ||
    grepl(opening, paste(x, collapse = "\n"), ignore.case = TRUE, perl = TRUE, useBytes = TRUE)
}

.from_dagitty_code <- function(x, bidirected = "error", argument = "graph") {
  bidirected <- .assert_scalar_choice(bidirected, c("error", "latent"), "bidirected")
  x <- enc2utf8(as.character(x))
  if (!all(validUTF8(x)))
    stop(sprintf(paste("`%s` holds DAGitty code in an unknown encoding. Give the encoding when you",
      "read the file, as in readLines(file, encoding = \"latin1\")."), argument), call. = FALSE)
  code <- .read_dagitty_code(x, argument)
  for (note in code$ignored) warning(note, call. = FALSE)
  .metro_import_dagitty(code$type, code$nodes, code$edges, code$roles, bidirected)
}

# Split code into words, names in double quotes, arrows and single characters,
# leaving out the white space between them. `kind` is "word", "quoted",
# "arrow", the character itself or, for the end of the code, "end"; `name` is
# the text without its double quotes, and `joined` marks a word like the
# "-cancer" of lung-cancer, which follows another name without a space.
.dagitty_code_tokens <- function(x) {
  # readLines() keeps the byte order mark that some editors put first in a file.
  x[1L] <- sub("^\ufeff", "", x[1L])
  lines <- unlist(strsplit(paste0(x, "\n"), "\n", fixed = TRUE))
  # Longer arrows come first, so that "<->" is not read as "<-". A backslash
  # in a quoted name stands for itself, except before a double quote.
  pattern <- paste0("[ \\t\\r]+|\"(?:[^\"\\\\]++|\\\\\"|\\\\)*+\"|",
    paste(.dagitty_code_arrows, collapse = "|"), "|-?[0-9A-Za-z_.]+|.")
  parts <- regmatches(lines, gregexpr(pattern, lines, perl = TRUE))
  text <- c(unlist(parts), "")
  line <- c(rep(seq_along(lines), lengths(parts)), length(lines))
  column <- c(unlist(lapply(parts, function(p) cumsum(c(1L, nchar(p)))[seq_along(p)])),
    nchar(lines[length(lines)]) + 1L)
  kind <- text
  kind[grepl("^-?[0-9A-Za-z_.]", text, perl = TRUE)] <- "word"
  kind[startsWith(text, "\"") & nchar(text) > 1L] <- "quoted"
  kind[text %in% .dagitty_code_arrows] <- "arrow"
  kind[length(kind)] <- "end"
  name <- text
  quoted <- kind == "quoted"
  name[quoted] <- gsub("\\\"", "\"", substring(text[quoted], 2L, nchar(text[quoted]) - 1L), fixed = TRUE)
  before <- c("end", kind[-length(kind)])
  joined <- kind == "word" & startsWith(text, "-") & before %in% c("word", "quoted") & column > 1L
  data.frame(text, name, kind, joined, line, column)[!grepl("^[ \\t\\r]", text, perl = TRUE), ]
}

# Read the code of one graph. Returns its type, its variables, its arrows as
# dagitty::edges() gives them, the variables in each role, and a sentence for
# each kind of role that DAGitty passes over.
.read_dagitty_code <- function(x, argument = "graph") {
  code <- .dagitty_code_tokens(x)
  text <- code$text; name <- code$name; kind <- code$kind; joined <- code$joined
  plain <- grepl("^-?[0-9A-Za-z_.]+$", name, perl = TRUE)
  control <- grepl("[\\x01-\\x1f\\x7f]", name, perl = TRUE)
  # What the statements give, one element for each: the ends and kind of the
  # arrows, the attributes of a variable, and those after an arrow.
  arrows <- given <- after_arrow <- list()

  # DAGitty reads a semicolon as white space.
  next_at <- function(place) {
    repeat {
      place <- place + 1L
      if (kind[place] != ";") return(place)
    }
  }
  at <- next_at(0L)
  advance <- function() at <<- next_at(at)

  refuse <- function(message, where = at)
    stop(sprintf("`%s` is not valid DAGitty code (line %d, column %d): %s", argument,
      code$line[where], code$column[where], message), call. = FALSE)

  unexpected <- function(expected) {
    if (kind[at] == "end") refuse(sprintf("it ends where %s should follow.", expected))
    found <- text[at]
    shown <- encodeString(found, quote = "\"")
    number <- utf8ToInt(found)[1L]
    advice <- if (kind[at] == "arrow") {
      if (at > 1L && kind[at - 1L] == "]")
        "Write attributes and arrows as statements of their own, as in: X [exposure]; X -> Y."
    } else if (found == ",") {
      "Separate statements with a line break or \";\"; a comma only separates attributes inside [ ]."
    } else if (found %in% c("/", "#")) {
      "DAGitty code has no comments."
    } else if (number %in% c(0x27, 0xab, 0xbb, 0x2018:0x201f)) {
      "Use straight double quotes around names, as in \"Body mass index\"."
    } else if (found == "=") {
      "\"=\" only gives an attribute its value, as in pos=\"0,1\"."
    } else if (number %in% c(0x2d, 0x3c, 0x3e, 0x2013, 0x2014, 0x2190:0x21ff, 0x2212, 0x27f0:0x27ff)) {
      "Write arrows as -> or <-."
    } else if (number %in% c(0x0b, 0x0c, 0x85, 0xa0, 0x1680, 0x2000:0x200b, 0x2028, 0x2029, 0x202f, 0x205f,
        0x3000, 0xfeff)) {
      shown <- sprintf("U+%04X", number)
      "It is a special space, as web pages and word processors use; replace it with an ordinary one."
    } else if (!found %in% c("{", "}", "[", "]", "@")) {
      "Names with spaces, accents or symbols need double quotes, as in \"Body mass index\"."
    }
    refuse(paste(c(sprintf("unexpected %s where %s should stand.", shown, expected), advice), collapse = " "))
  }

  # Pass over the name of a variable or attribute, or a value: a word, or any
  # text in double quotes. Returns its place.
  read_name <- function(expected) {
    if (kind[at] == "\"") refuse("this double quote is not closed on the same line.")
    if (!kind[at] %in% c("word", "quoted")) unexpected(expected)
    if (control[at]) refuse("text in double quotes cannot hold a tab or another control character.")
    first <- at
    advance()
    first
  }

  read_variable <- function() {
    first <- last <- read_name("a variable name")
    if (!nzchar(name[first])) refuse("a variable needs a name.", first)
    while (joined[last + 1L]) last <- last + 1L
    if (last > first) {
      whole <- paste(text[first:last], collapse = "")
      refuse(sprintf("DAGitty reads %s as %d names. A name with a hyphen needs double quotes: \"%s\".",
        whole, last - first + 1L, whole), first)
    }
    if (startsWith(text[first], "-"))
      refuse(sprintf("DAGitty reads %1$s as a name. Write arrows as -> or <-, or use double quotes: \"%1$s\".",
        text[first]), first)
    first
  }

  # [key, key=value, ...], separated by commas or white space.
  read_attributes <- function() {
    opened <- at
    key <- character(); alone <- logical()
    advance()
    while (kind[at] != "]") {
      if (kind[at] == "end") refuse("this \"[\" is never closed with \"]\".", opened)
      first <- read_name("an attribute, such as exposure, or \"]\"")
      if (!plain[first]) refuse("the name of an attribute should be a plain word.", first)
      valued <- kind[at] == "="
      if (valued) {
        advance()
        read_name("a value")
      } else if (name[first] %in% c("pos", "label")) {
        refuse(sprintf("`%s` should have a value, given after \"=\".", name[first]), first)
      }
      key <- c(key, name[first]); alone <- c(alone, !valued)
      if (kind[at] == ",") {
        advance()
        if (kind[at] == ",") unexpected("an attribute or \"]\"")
      }
    }
    advance()
    list(key = key, alone = alone)
  }

  # One side of an arrow: a variable, or a { group } that stands for every
  # variable named inside it.
  read_side <- function() {
    if (kind[at] != "{") {
      first <- read_variable()
      return(list(names = name[first], at = first, group = FALSE))
    }
    opened <- at
    advance()
    list(names = read_statements(opened), at = opened, group = TRUE)
  }

  # DAGitty keeps two words for itself, in double quotes too.
  check_variable <- function(side) {
    if (!side$group && side$names %in% c("graph", "node"))
      refuse(sprintf("DAGitty does not let a variable be named \"%s\".", side$names), side$at)
  }

  # The arrows that start at `side`, as in A -> {B C} <- D. Returns the
  # variables that they join.
  read_arrows <- function(side) {
    check_variable(side)
    named <- side$names
    empty <- !length(side$names)
    while (kind[at] == "arrow") {
      arrow <- text[at]
      advance()
      if (kind[at] %in% c("end", "}", "[")) unexpected(sprintf("a variable name after \"%s\"", arrow))
      following <- read_side()
      check_variable(following)
      arrows[[length(arrows) + 1L]] <<- list(v = rep(side$names, each = length(following$names)),
        e = rep(arrow, length(side$names) * length(following$names)),
        w = rep(following$names, length(side$names)))
      named <- c(named, following$names)
      empty <- empty || !length(following$names)
      side <- following
    }
    # Attributes here belong to the arrow, and metrodag uses none of them.
    if (kind[at] == "[") {
      if (empty) refuse("DAGitty cannot give attributes to an arrow next to an empty { }.")
      after_arrow[[length(after_arrow) + 1L]] <<- list(name = side$names[1L], key = read_attributes()$key)
    }
    named
  }

  # Returns the variables that the statement names.
  read_statement <- function() {
    side <- read_side()
    if (kind[at] == "arrow") return(read_arrows(side))
    if (side$group) return(side$names)
    if (kind[at] == "=") {
      # A setting of the whole graph, such as bb="0,0,1,1".
      advance()
      read_name("a value")
      return(character())
    }
    if (kind[at] == "[") {
      attributes <- read_attributes()
      # `graph [ ... ]` gives attributes to the whole graph.
      if (text[side$at] == "graph") return(character())
      given[[length(given) + 1L]] <<- list(name = rep(side$names, length(attributes$key)),
        key = attributes$key, alone = attributes$alone)
    }
    check_variable(side)
    side$names
  }

  # Statements up to the brace that closes the one at `opened`, or up to the
  # end of code without braces around it. Returns the variables they name.
  read_statements <- function(opened = NULL) {
    named <- list()
    while (kind[at] != "}") {
      if (kind[at] == "end") {
        if (is.null(opened)) return(unique(as.character(unlist(named))))
        refuse("this \"{\" is never closed with \"}\".", opened)
      }
      named[[length(named) + 1L]] <- read_statement()
    }
    if (is.null(opened)) refuse("this \"}\" closes nothing.")
    advance()
    unique(as.character(unlist(named)))
  }

  # A graph opens with `dag {` or `dag name {`, in any letter case. The code
  # may also be statements alone, and these may name a variable `dag`.
  brace_after <- function(place) {
    place <- next_at(place)
    if (grepl("^[0-9A-Za-z_]+$", text[place], perl = TRUE)) next_at(place) else place
  }
  # The word after an arrow is a variable, unless it starts a line.
  after <- c("", kind[-length(kind)]) == "arrow" & code$column > 1L
  types <- which(kind == "word" & tolower(name) %in% .dagitty_code_types & !after)
  # After a heading, or inside another graph, DAGitty refuses a graph or reads
  # `dag` as a variable.
  late <- Filter(function(place) place > at && kind[brace_after(place)] == "{", types)
  if (length(late))
    refuse(sprintf(paste("`%1$s` opens a graph here, but other text comes before it. Give the code of one",
      "graph alone. A variable named `%1$s` needs double quotes."), name[late[1L]]), late[1L])
  type <- "dag"
  first <- at
  opened <- NULL
  if (first %in% types && kind[next_at(first)] != "arrow") {
    opened <- brace_after(first)
    if (kind[opened] != "{")
      refuse(sprintf("after `%s` and an optional name of letters and digits, the graph should open with \"{\".",
        name[first]), opened)
    type <- tolower(name[first])
    at <- next_at(opened)
  }
  nodes <- read_statements(opened)
  if (!is.null(opened)) {
    if (kind[at] != "end") refuse("there is text after the closing \"}\". Give the code of one graph.")
    # A semicolon beside the outer braces makes DAGitty read `dag` as a variable.
    places <- seq_along(kind)
    outside <- which(kind == ";" & (places < opened | places > max(which(kind == "}"))))
    if (length(outside))
      refuse(sprintf("leave out this \";\", which makes DAGitty read `%s` as a variable.", name[first]), outside[1L])
  }

  part <- function(x, key, type = "character") as.vector(unlist(lapply(x, `[[`, key)), type)
  edges <- list(v = part(arrows, "v"), e = part(arrows, "e"), w = part(arrows, "w"))
  given <- list(name = part(given, "name"), key = part(given, "key"), alone = part(given, "alone", "logical"))
  role <- factor(.dagitty_code_roles[given$key], unique(.dagitty_code_roles))
  c(list(type = type, roles = split(given$name, role), ignored = .dagitty_code_ignored(given, after_arrow)),
    .dagitty_code_order(nodes, edges))
}

# Variables and arrows in dagitty's order: variables that are whole numbers
# come first, by value, and the others in byte order as DAGitty writes them, in
# double quotes unless they are plain words. Arrows follow the written names of
# their ends. The order shows in a figure, as in the list of the adjusted
# variables.
.dagitty_code_order <- function(nodes, edges) {
  quoted <- !grepl("^[0-9A-Za-z_.]+$", nodes, perl = TRUE)
  written <- nodes
  written[quoted] <- paste0("\"", gsub("\"", "\\\"", nodes[quoted], fixed = TRUE), "\"")
  sorted <- nodes[order(written, method = "radix")]
  v <- match(edges$v, sorted); w <- match(edges$w, sorted)
  # The code may give an arrow by its head, and a two-headed one either way.
  turn <- edges$e == "<-" | (edges$e == "<->" & v > w)
  from <- ifelse(turn, w, v); to <- ifelse(turn, v, w)
  mark <- replace(edges$e, edges$e == "<-", "->")
  keep <- which(!duplicated(paste(from, to, mark)))
  keep <- keep[order(from[keep], to[keep], mark[keep], method = "radix")]
  whole <- grepl("^(?:0|[1-9][0-9]{0,9})$", sorted, perl = TRUE)
  value <- rep(0, length(sorted))
  value[whole] <- as.numeric(sorted[whole])
  whole <- whole & value < 2^32 - 1
  list(nodes = c(sorted[whole][order(value[whole])], sorted[!whole]),
    edges = data.frame(v = sorted[from[keep]], w = sorted[to[keep]], e = mark[keep]))
}

# DAGitty passes over an attribute that it does not know, such as `Exposure` or
# `outcom`, and over roles given after an arrow. The figure would lack the role
# without a word, so say what was ignored.
.dagitty_code_ignored <- function(given, after_arrow) {
  roles <- names(.dagitty_code_roles)
  notes <- character()
  odd <- unique(sprintf("%s [%s]", given$name, given$key)[given$alone & !given$key %in% roles])
  if (length(odd)) notes <- sprintf(paste("DAGitty does not know the attribute%s %s in the code, so %s ignored.",
    "Its roles are exposure, outcome, adjusted, latent and selected, in lower case."),
    if (length(odd) == 1L) "" else "s", .metro_quote_list(odd), if (length(odd) == 1L) "it is" else "they are")
  late <- Filter(function(x) any(x$key %in% roles), after_arrow)
  if (length(late)) {
    key <- vapply(late, function(x) x$key[x$key %in% roles][1L], character(1))
    notes <- c(notes, sprintf(paste("DAGitty ignores a role given after an arrow, here %s.",
      "Give it to the variable in a statement of its own, such as `%s [%s]`."),
      .metro_quote_list(key), late[[1L]]$name, key[1L]))
  }
  notes
}
