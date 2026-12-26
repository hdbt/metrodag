# DAGitty model code, read without the dagitty package. The file is part of the
# CRAN selection, so keep it fast.

# The graph read from code, or the message that refuses it.
.code_read <- function(code) tryCatch({
  g <- suppressWarnings(code)
  list(nodes = igraph::as_data_frame(g, "vertices"), arrows = igraph::as_data_frame(g, "edges"))
}, error = conditionMessage)

# The arrows of the graph that a graph argument gives.
.code_arrows <- function(graph, ...) {
  ends <- igraph::as_edgelist(.as_metro_input(graph, ...))
  sort(paste(ends[, 1L], ends[, 2L], sep = " -> "), method = "radix")
}

test_that("code pasted from dagitty.net is drawn without the dagitty package", {
  local_mocked_bindings(.metro_has_namespace = function(package) FALSE, .package = "metrodag")
  pasted <- 'dag {
bb="-2.4,-2.6,2.7,2.5"
"Blood pressure" [exposure,pos="-1.2,0.1"]
Age [adjusted,pos="0.1,-1.9"]
Diet [latent,pos="-1.6,-1.8"]
Stroke [outcome,pos="1.5,0.1"]
Age -> "Blood pressure"
Age -> Stroke [pos="0.9,-1.0"]
Diet -> "Blood pressure"
"Blood pressure" -> Stroke
}
'
  p <- expect_silent(metro_dag(pasted))
  layout <- attr(p, "metrodag_layout")
  expect_identical(.code_arrows(layout$graph), c("Age -> Blood pressure", "Age -> Stroke",
    "Blood pressure -> Stroke", "Diet -> Blood pressure"))
  expect_identical(layout$analysis[c("exposure", "outcome", "adjusted", "unobserved", "selected")],
    list(exposure = "Blood pressure", outcome = "Stroke", adjusted = "Age", unobserved = "Diet",
      selected = character()))
  # A role given as an argument replaces the one in the code, as for any graph.
  analysis <- attr(plot_metro_dag(layout, unadjusted = TRUE), "metrodag_layout")$analysis
  expect_identical(analysis$adjusted, character())
  expect_identical(analysis$exposure, "Blood pressure")
})

test_that("code may be statements alone, lines of a file or text of another encoding", {
  expected <- c("C -> X", "C -> Y", "X -> Y")
  bom <- "\ufeff"
  for (code in list("dag { X -> Y; C -> X; C -> Y }", "X -> Y; C -> {X Y}", c("X -> Y", "C -> X", "C -> Y"),
      c("DAG model {", "  Y <- X <- C -> Y", "}"), "dag {\r\n  X -> Y\r\n  C -> X\r\n  C -> Y\r\n}\r\n",
      c(paste0(bom, "dag {"), "X -> Y C -> X C -> Y }"), structure("X->Y;C->X;C->Y", class = c("glue", "character"))))
    expect_identical(.code_arrows(code), expected)
  latin1 <- "dag { \"\xc9ducation\" -> Y }"
  Encoding(latin1) <- "latin1"
  expect_identical(.code_arrows(latin1), "\u00c9ducation -> Y")
  # Bytes that are no UTF-8, whatever the locale.
  Encoding(latin1) <- "UTF-8"
  expect_error(metro_dag(latin1), "unknown encoding. Give the encoding when you read the file")
  # The dagitty package reads this one as an adjacency matrix.
  expect_identical(.code_arrows("Z -> X1"), "Z -> X1")
})

test_that("every function that takes a graph takes code", {
  code <- "dag { X [e]; Y [o]; C -> X; C -> Y; X -> Y }"
  expect_identical(.code_arrows(layout_metro_dag(code, direction = "down")$graph), c("C -> X", "C -> Y", "X -> Y"))
  expect_s3_class(compare_metro_dags(code, list(Crude = list(unadjusted = TRUE), Adjusted = list(adjusted = "C"))),
    "metrodag_comparison")
  arcs <- "dag { X -> Y; X <-> Y }"
  expect_error(metro_dag(arcs), "Use `bidirected = \"latent\"`", fixed = TRUE)
  expect_identical(.code_arrows(arcs, bidirected = "latent"), c(".latent_X_Y -> X", ".latent_X_Y -> Y", "X -> Y"))
  expect_error(metro_dag(arcs, bidirected = "maybe"), "`bidirected`", fixed = TRUE)
  skip_if_not_installed("dagitty")
  expect_true(check_metro_adjustment(code, adjusted = "C")$valid)
  expect_false(check_metro_adjustment(code, unadjusted = TRUE)$valid)
})

test_that("refused code says where the slip is and how to put it right", {
  refused <- function(code, where, message)
    expect_error(layout_metro_dag(code), sprintf("`graph` is not valid DAGitty code (%s): %s", where, message),
      fixed = TRUE)
  refused("dag {\n  A -> B,\n  B -> C\n}", "line 2, column 9",
    "unexpected \",\" where a variable name should stand. Separate statements with a line break or \";\"")
  refused(c("dag {", "  A -> B,", "}"), "line 2, column 9", "unexpected \",\"")
  refused("dag { X [exposure] -> Y }", "line 1, column 20",
    "unexpected \"->\" where a variable name should stand. Write attributes and arrows as statements of their own")
  refused("dag { A --> B }", "line 1, column 11",
    "unexpected \">\" where a variable name should stand. Write arrows as -> or <-.")
  refused("dag { A \u2192 B }", "line 1, column 9", "unexpected")
  refused("dag { A -> }", "line 1, column 12", "unexpected \"}\" where a variable name after \"->\" should stand.")
  refused("A ->", "line 1, column 5", "it ends where a variable name after \"->\" should follow.")
  refused("dag { A -> B # why\n}", "line 1, column 14",
    "unexpected \"#\" where a variable name should stand. DAGitty code has no comments.")
  refused("dag { Body -> \u00c9t\u00e9 }", "line 1, column 15", "unexpected")
  expect_error(metro_dag("dag { Body -> \u00c9t\u00e9 }"), "Names with spaces, accents or symbols need double quotes",
    fixed = TRUE)
  refused("dag { 'A' -> B }", "line 1, column 7",
    "unexpected \"'\" where a variable name should stand. Use straight double quotes around names")
  refused("dag { \u201cBody mass\u201d -> B }", "line 1, column 7", "unexpected")
  expect_error(metro_dag("dag { \u201cBody mass\u201d -> B }"), "Use straight double quotes", fixed = TRUE)
  refused("dag { A < B }", "line 1, column 9", "unexpected \"<\" where a variable name should stand. Write arrows as")
  refused("dag { A\u00a0-> B }", "line 1, column 8",
    "unexpected U+00A0 where a variable name should stand. It is a special space")
  refused("dag {\n\"A -> B\n}", "line 2, column 1", "this double quote is not closed on the same line.")
  refused("dag { \"A\tB\" -> C }", "line 1, column 7", "text in double quotes cannot hold a tab")
  refused("dag { \"\" -> B }", "line 1, column 7", "a variable needs a name.")
  refused("dag {\nA -> B", "line 1, column 5", "this \"{\" is never closed with \"}\".")
  refused("A -> B }", "line 1, column 8", "this \"}\" closes nothing.")
  refused("dag { A [exposure", "line 1, column 9", "this \"[\" is never closed with \"]\".")
  refused("dag { A [pos] }", "line 1, column 10", "`pos` should have a value, given after \"=\".")
  refused("dag { node -> B }", "line 1, column 7", "DAGitty does not let a variable be named \"node\".")
  refused("dag my.model { A -> B }", "line 1, column 5", "after `dag` and an optional name")
  # DAGitty would draw these, with a graph that nobody meant.
  refused("dag { tar-in-lungs -> cancer }", "line 1, column 7",
    "DAGitty reads tar-in-lungs as 3 names. A name with a hyphen needs double quotes: \"tar-in-lungs\".")
  refused("dag { A -B }", "line 1, column 9", "DAGitty reads -B as a name. Write arrows as -> or <-")
  refused("dag { A -> B } trailing", "line 1, column 16", "there is text after the closing \"}\".")
  refused("Model 1 (draft):\ndag { A -> B }", "line 2, column 1",
    "`dag` opens a graph here, but other text comes before it. Give the code of one graph alone.")
  refused("dag { DAG m { A -> B } }", "line 1, column 7", "`DAG` opens a graph here")
  refused("dag { A -> B };", "line 1, column 15", "leave out this \";\", which makes DAGitty read `dag` as a variable.")
  # What metrodag refuses in a dagitty object, it refuses in code.
  expect_error(metro_dag("dag { A -- B }"), "directed edges only")
  expect_error(metro_dag("digraph { A -> B }"), "graphs of type `dag`, and this one is a `digraph`", fixed = TRUE)
  expect_error(metro_dag("dag { A [exposure,adjusted] A -> B }"), "Node `A` cannot be both exposure and adjusted",
    fixed = TRUE)
  expect_error(metro_dag("dag { A -> B -> A }"), "`graph` contains the directed cycle A -> B -> A", fixed = TRUE)
  expect_error(metro_dag("dag { }"), "`graph` must contain at least one node.", fixed = TRUE)
})

test_that("a role that DAGitty passes over is reported once", {
  warned <- function(code) {
    messages <- character()
    layout <- withCallingHandlers(metro_dag(code), warning = function(w) {
      messages <<- c(messages, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    expect_length(unlist(attr(layout, "metrodag_layout")$analysis[c("exposure", "outcome")]), 0L)
    messages
  }
  expect_identical(warned("dag { X [Exposure]; X -> Y }"), paste("DAGitty does not know the attribute `X [Exposure]`",
    "in the code, so it is ignored. Its roles are exposure, outcome, adjusted, latent and selected, in lower case."))
  expect_match(warned("dag { X [Exposure, foo]; Y [outcom]; X -> Y }"),
    "attributes `X [Exposure]`, `X [foo]` and `Y [outcom]` in the code, so they are ignored.", fixed = TRUE)
  expect_identical(warned("dag { X -> Y [outcome] }"), paste("DAGitty ignores a role given after an arrow, here `outcome`.",
    "Give it to the variable in a statement of its own, such as `Y [outcome]`."))
  # Attributes with a value, and those of arrows, say nothing about roles.
  expect_silent(.as_metro_input('dag { bb="0,0,1,1" X [pos="0,1",note="q"] X -> Y [beta=0.5] }'))
})

test_that("text that is no code gets the message that lists the inputs", {
  for (text in list("X", "", c("X", "Y"), "Y ~ X + C", "A -- B", "dag", NA_character_, character()))
    expect_error(metro_dag(text), "Supply an igraph or tidygraph graph, a dagitty or ggdag object, DAGitty code such as",
      fixed = TRUE)
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file))
  writeLines("dag { X -> Y }", file)
  expect_error(metro_dag(file), "To read DAGitty code from that file, pass readLines(", fixed = TRUE)
  expect_identical(.code_arrows(readLines(file)), "X -> Y")
})

# Every form of DAGitty's syntax, with slips.
.dagitty_code_inputs <- c(
  'dag { A -> B }', 'dag{A->B;B->C}', 'dag { A -> B -> C }', 'dag { A <- B -> C }', 'dag { A->B->C<-D }',
  'dag { A -> B <- C -> D }', 'dag { {A B} -> C }', 'dag { A -> {B C} }', 'dag { {A B} -> {C D} }',
  'dag { {A, B} -> C }', 'dag { {A; B} -> C }', 'dag { {A -> B} -> C }', 'dag { A -> { B -> C } }',
  'dag { {A B} <- C }', 'dag { {A B} <-> C }', 'dag { A -> {} }', 'dag { {} }', 'dag { {A B} }',
  'dag { {A B} [exposure] }', 'dag { {A [exposure] B} -> C }', 'dag { { {A B} C } -> D }',
  'My model\ndag { A -> B }', 'my dag { A -> B }', 'dag { dag { A -> B } }', 'dag { "dag" {A B} -> dag }',
  'mag ->\nDAG { A }', 'Ca -> Mag\n{A B} -> C', 'dag { Ca -> Mag\n{A B} -> C }',
  'dag { {A B} -> {C D} -> E }', 'dag { A -> {B C} -> D }', 'dag { {bb="0,0,1,1" A} -> B }',
  'dag { A -> B; A -> B }', 'dag { A -> B  B -> A }', 'dag { A -> A }', 'dag { "A" -> A }', 'dag { a b c }',
  'dag { a b -> c }', 'dag { A->B;C }', 'dag { A\tB\n\nC -> A }',
  'dag { A [exposure] B [outcome] C [adjusted] U [latent] S [selected] A -> B }',
  'dag { A [source] B [target] U [unobserved] A -> B }',
  'dag { A [exposure,pos="0.1,0.2"] B [outcome, pos="1,2"] A -> B [pos="0.5,0.5"] }',
  'dag { A [pos="1,2",exposure] B [outcome,pos="3,4"] A -> B }', 'dag { A [exposure] A [outcome] A -> B}',
  'dag { A [exposure, outcome] B }', 'dag { A [latent, exposure] }', 'dag { A [exposure outcome] }',
  'dag { A [exposure;outcome] B }', 'dag { A [exposure,] B }', 'dag { A [,exposure] B }',
  'dag { A [exposure,,outcome] }', 'dag { A [exposure;] }', 'dag { A [ exposure , outcome ] }',
  'dag { A [] B }', 'dag { A [exposure=1] B [outcome="yes"] A -> B }',
  'dag { A [EXPOSURE] B [Outcome] A -> B }', 'dag { A [exposure=] }', 'dag { A [=1] }',
  'dag { A [pos = "1,2"] }', 'dag { A [pos="1,2" exposure] B }', 'dag { A [adjusted] [exposure] }',
  'dag { A [adjusted] A -> B; B [adjusted] }', 'dag { A->B\nA [exposure]\n}', 'dag { A -> B [exposure] }',
  'dag { A -> B [latent] C }', 'dag { A -> B [beta=0.5] }', 'dag { A [pos="1,2"] -> B }',
  'dag { x [label="Foo"] x -> y }', 'dag { A -> B [pos="0.5,0.5"] C -> D }',
  'dag { A [exposure] ; B [outcome] ; A -> B ; }', 'dag{bb="0,0,1,1";A [exposure];B [outcome];A -> B}',
  'dag { bb="0,0,1,1" A -> B }', 'dag { E=mc -> B }', 'dag { "Long name" -> "Another (one)" }',
  'dag { "quote \\" inside" -> B }', 'dag { A.1 -> B_2 }', 'dag { a-b -> c }', 'dag { -a -> b- }',
  'dag { a--b }', 'dag { a<--b }', 'dag { A->-1 }', 'dag { A - B }', 'dag { a.b.c -> d }', 'dag { .5 -> x }',
  'dag { _x -> y_ }', 'dag { 1 -> 2 }', 'dag { \u00c9t\u00e9 -> B }', 'dag { "\u00c9t\u00e9 \u03b2" -> B }',
  'dag { \'A\' -> B }', 'dag { "" -> B }', 'dag { "a\\\\b" -> c }', 'dag { "a\\b" -> c }',
  'dag { "tab\there" -> c }', 'dag { "line\nbreak" -> c }', 'dag { A:B -> C }', 'dag { A + B -> C }',
  'dag { A->"B C"->D [pos="1,1"] }', 'dag { A\u00a0-> B }', 'dag { A \u2192 B }', 'dag { node -> edge }',
  'dag { dag -> graph }', 'dag { node }', 'dag { A -> node }', 'dag { A -> edge }', 'dag { A -> graph }',
  'dag { "node" -> B }', 'dag { "graph" -> "edge" }', 'dag { graph [bb="0,0,1,1"] A -> B }',
  'dag { node [exposure] A -> B }', 'dag { Node -> B }', 'dag { GRAPH -> B }', 'dag { subgraph -> B }',
  'dag { digraph -> B }', 'dag { dag }', 'dag { strict -> B }', 'dag { subgraph x { A B } -> C }',
  'digraph { A -> B }', 'graph { A -- B }', 'pdag { A -- B }', 'pdag { A -> B }', 'mag { A <-> B }',
  'pag { A @-> B }', 'dag { A <-> B }', 'dag { A -- B }', 'dag { A @-> B }', 'dag { A <-@ B }',
  'dag { A @-@ B }', 'dag { A --@ B }', 'dag { A @-- B }', 'dag { A <-> B -> C }', 'dag { A -> B -- C <-> D }',
  'dag G { A -> B }', 'dag "my graph" { A -> B }', 'dag my.graph { A -> B }', 'dag x y { A -> B }',
  'DAG { A -> B }', 'Dag { A -> B }', 'DiGraph { A -> B }', 'digraph G { A -> B; }', 'dagx { A -> B }',
  'dag\n{\nA -> B\n}', 'dag {\r\nA -> B\r\n}', '  \n dag  \n { A -> B } \n ', 'dag{}', 'dag { }', 'dag { A }',
  'dag', 'dag {', '{ A -> B }', 'A -> B', 'A <- B', 'A <-> B', 'A -- B', 'A -> B; B -> C',
  'A [exposure]\nB [outcome]\nA -> B', 'A B', 'x', '', '   ', 'dag { A -> B } trailing',
  'dag { a -> b } dag { c -> d }', 'dag { A -> B } }', 'dag { A -> B }}', 'dag {{ A -> B }', 'dag{A->B}dag',
  'dag A -> B }', 'dag { A -> B', 'dag { A -> B // comment \n B -> C }', 'dag { A -> B /* c */ B -> C }',
  'dag { A -> B # c \n B -> C }', 'dag { A->B } // end', 'dag { A -> B, B -> C }', 'dag { A -> B -> }',
  'dag { -> B }', 'dag { A [exposure }', 'dag { "A -> B }', 'dag { A-> B ;; }', 'dag { A->B; }',
  'dag { A ; -> B }', 'dag { A -> ; B }',
  'dag {\nbb="-3,-3,3,3"\nA [pos="-2.200,-1.520"]\nB [outcome,pos="1.400,-1.460"]\nA -> B\n}',
  'dag {\nbb="-4.6,-3.8,3.7,3.7"\n"Coronary events" [outcome,pos="1.4,0.5"]\n"Usual alcohol use" [exposure,pos="-2.2,0.5"]\nU [latent,pos="-0.4,-2.1"]\nZ [adjusted,pos="-0.4,2.3"]\n"Usual alcohol use" -> "Coronary events"\nU -> "Coronary events"\nU -> "Usual alcohol use"\nZ -> "Coronary events" [pos="0.9,2.1"]\nZ -> "Usual alcohol use"\n}',
  'X E @0.1,0.2\nY O\n\nX Y', 'dag { b.x a "-c" B "d e" _f 1 "\u00e9" zz Z "a b" "A-1" "x\\"y" }',
  'dag { zz -> a; zz -> "d e"; a -> b.x; "d e" -> b.x; B -> zz; "a b" -> zz; a -> "a b" ; 1 -> a; 10 -> a; 2 -> a; a -> A }',
  'dag { z [adjusted] "b c" [adjusted] a [adjusted] B [adjusted] b.x [adjusted] z -> a }',
  'dag { 10 [adjusted] 2 [adjusted] 1 [adjusted] b [adjusted] "a c" [adjusted] 007 [adjusted] 1.5 [adjusted] "-3" [adjusted] 10 -> x }',
  'dag { 10 [exposure] 2 [exposure] b [exposure] "a c" [exposure] 10 [latent] z [latent] 3 [latent] "y y" [latent] }',
  'dag {\n  "Usual alcohol use" [exposure]\n  "Coronary events" [outcome]\n  "Household income" [adjusted]\n  "Baseline health" [adjusted]\n  "Smoking at baseline" [adjusted]\n  "Household income" -> "Usual alcohol use"\n  "Household income" -> "Coronary events"\n  "Baseline health" -> "Usual alcohol use"\n  "Baseline health" -> "Coronary events"\n  "Smoking at baseline" -> "Usual alcohol use"\n  "Smoking at baseline" -> "Blood triglycerides"\n  "Usual alcohol use" -> "Systolic BP rise"\n  "Systolic BP rise" -> "Coronary events"\n  "Usual alcohol use" -> "Blood triglycerides"\n  "Blood triglycerides" -> "Coronary events"\n  "Usual alcohol use" -> "Coronary events"\n}',
  'dag { x [e] y [o] c [a] u [l] v [u] s [s] c -> x; x -> y; u -> y; v -> y; y -> s }',
  'dag { x [E] y [O] x -> y }', 'dag { x ["e"] x -> y }', 'dag { x [e=1,o] }', 'dag { x -> y [o] }',
  'dag { Z <-> A; "b c" <-> A; "b c" <-> .x; 10 <-> 9; 10 <-> 2; b <-> B; A -> Z; Z <-> "b c" }',
  'dag { A -> B; A <-> B; B <-> C; A <-> C }', 'dag { B <-> A; A <-> B; B -> C }',
  'dag { x [label=""] y x -> y }', 'dag { x [note="a [selected] b"] y [selected,note="q"] x -> y }',
  'dag { "s [e]" [s] x -> "s [e]" }', 'dag { x [label="A \\"b\\" c",e] x -> y }',
  'dag { "back\\slash" [selected] x -> "back\\slash" }',
  'dag { 4294967294 -> a; 4294967295 -> a; 4294967296 -> a; 12 -> a; 0 -> a; 00 -> a }',
  'digraph { A [e] A -> B }', 'dag { A -> B -> {} }', 'dag { {} -> A -> B }', 'dag { A -> {B C} [beta=1] }',
  'dag { A -> {B; C -> D} -> E }', 'dag { "a -> b" [exposure] "a -> b" -> "{" }', 'X [e]; Y [o]\nX -> Y')

# A new version of dagitty should not fail the tests on CRAN, so the two
# comparisons with it are skipped there.
test_that("code is read as the dagitty package reads it", {
  skip_on_cran()
  skip_if_not_installed("dagitty")
  # dagitty reads these as something else than they seem to say.
  stricter <- c('dag { a-b -> c }', 'dag { "" -> B }', 'dag "my graph" { A -> B }', 'dag my.graph { A -> B }',
    'dag x y { A -> B }', 'dag {', 'dag { A -> B } trailing', 'dag{A->B}dag', 'my dag { A -> B }',
    'dag { dag { A -> B } }', 'dag { a<--b }', 'dag { A->-1 }')
  # These have no arrow that metrodag draws and open no graph.
  no_code <- c("dag", "A -- B", "A B", "x", "", "   ", "X E @0.1,0.2\nY O\n\nX Y")
  expect_identical(Filter(function(code) !.is_dagitty_code(code), .dagitty_code_inputs), no_code)
  examples <- lapply(c("confounding", "mediator", "M-bias", "Acid", "Polzer", "Schipf", "Sebastiani", "Shrier",
    "Thoemmes"), function(name) as.character(dagitty::getExample(name)))
  read <- 0L
  different <- character()
  for (code in c(setdiff(.dagitty_code_inputs, no_code), examples)) {
    model <- tryCatch(dagitty::dagitty(code), error = function(e) NULL)
    for (bidirected in c("error", "latent")) {
      mine <- .code_read(.from_dagitty_code(code, bidirected))
      same <- if (is.null(model) || code %in% stricter)
        is.character(mine) && grepl("`graph` is not valid DAGitty code (line ", mine, fixed = TRUE) else
        identical(mine, .code_read(.from_dagitty(model, bidirected)))
      read <- read + is.list(mine)
      if (!same) different <- c(different, code)
    }
  }
  expect_identical(different, character())
  expect_gt(read, 200L)
})

test_that("a figure from code is the figure from the dagitty object", {
  skip_on_cran()
  skip_if_not_installed("dagitty")
  code <- 'dag { Income [adjusted]; "Body mass" [a]; 10 [a]; Diet [exposure]; CHD [outcome]
    {Income "Body mass"} -> CHD; Diet <- 10; Diet -> CHD; Diet <-> Income }'
  mine <- metro_dag(code, bidirected = "latent")
  theirs <- metro_dag(dagitty::dagitty(code), bidirected = "latent")
  expect_identical(mine$labels, theirs$labels)
  for (part in c("nodes", "edges", "analysis"))
    expect_identical(attr(mine, "metrodag_layout")[[part]], attr(theirs, "metrodag_layout")[[part]])
  # A backslash in a name once cost a dagitty object the selected role.
  selected <- dagitty::dagitty('dag { "a\\b" [selected]; X -> "a\\b" }')
  expect_identical(attr(metro_dag(selected), "metrodag_layout")$analysis$selected, "a\\b")
})
