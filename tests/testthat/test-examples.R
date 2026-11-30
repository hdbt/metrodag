test_that("random examples are reproducible DAGs", {
  a <- metrodag_examples("random", n = 50, seed = 42)
  b <- metrodag_examples("random", n = 50, seed = 42)
  expect_true(igraph::is_dag(a))
  expect_identical(igraph::as_edgelist(a), igraph::as_edgelist(b))
})

test_that("random examples preserve the caller's RNG, including an absent seed", {
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) previous <- get(".Random.seed", envir = .GlobalEnv)
  on.exit({
    if (had_seed) assign(".Random.seed", previous, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  set.seed(813)
  expected <- stats::runif(4)
  set.seed(813)
  before <- .Random.seed
  a <- metrodag_examples("random", seed = 3)
  expect_identical(.Random.seed, before)
  expect_identical(stats::runif(4), expected)
  b <- metrodag_examples("random", seed = 3)
  expect_identical(igraph::as_edgelist(a), igraph::as_edgelist(b))
  rm(".Random.seed", envir = .GlobalEnv)
  metrodag_examples("random", seed = 3)
  expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
  metrodag_examples("random", seed = NULL)
  expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
})

test_that("a seed gives the same random example whatever generator the caller uses", {
  # set.seed(seed) used the caller's generator, so seed = 2 drew another graph
  # after RNGkind("L'Ecuyer-CMRG") or RNGkind("Knuth-TAOCP-2002").
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) previous <- get(".Random.seed", envir = .GlobalEnv)
  kinds <- RNGkind()
  on.exit({
    RNGkind(kinds[1L], kinds[2L], kinds[3L])
    if (had_seed) assign(".Random.seed", previous, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  RNGkind("default", "default", "default")
  expected <- igraph::as_edgelist(metrodag_examples("random", seed = 2))
  # A call that fails after setting its seed.
  interrupted <- function() with_mocked_bindings(
    expect_error(metrodag_examples("random", seed = 2), "interrupted"),
    .metro_random_edges = function(...) stop("interrupted"), .package = "metrodag")
  for (kind in c("L'Ecuyer-CMRG", "Knuth-TAOCP-2002")) {
    RNGkind(kind)
    # All the caller's kinds: RNGkind() gives three, and four in R-devel.
    chosen <- RNGkind()
    expect_identical(chosen[1L], kind)
    set.seed(17)
    before <- .Random.seed
    expect_identical(igraph::as_edgelist(metrodag_examples("random", seed = 2)), expected)
    # The caller keeps their generator and stream, also after an error.
    expect_identical(.Random.seed, before)
    interrupted()
    expect_identical(.Random.seed, before)
    expect_identical(RNGkind(), chosen)
    # A caller without a seed keeps their generator, and no seed.
    rm(".Random.seed", envir = .GlobalEnv)
    expect_identical(igraph::as_edgelist(metrodag_examples("random", seed = 2)), expected)
    expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
    interrupted()
    expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
    expect_identical(RNGkind(), chosen)
  }
})

test_that("random graph arguments are validated before changing RNG state", {
  for (n in list(0, -1, 3.5, NA, Inf, "4", TRUE, numeric(), c(2, 3)))
    expect_error(metrodag_examples("random", n = n), "`n`")
  for (p in list(-0.2, 1.5, NA, NaN, Inf, "x", TRUE, numeric(), c(0.1, 0.2)))
    expect_error(metrodag_examples("random", probability = p), "`probability`")
  for (seed in list(1.5, NA, Inf, "x", TRUE, numeric(), c(1, 2), 2^31))
    expect_error(metrodag_examples("random", seed = seed), "`seed`")
  expect_equal(igraph::ecount(metrodag_examples("random", n = 4, probability = 0)), 0L)
  expect_equal(igraph::ecount(metrodag_examples("random", n = 4, probability = 1)), 6L)
  expect_equal(igraph::vcount(metrodag_examples("random", n = 1, seed = -1)), 1L)
  before <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) .Random.seed else NULL
  expect_error(metrodag_examples("random", probability = -0.2), "`probability`")
  after <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) .Random.seed else NULL
  expect_identical(after, before)
})
