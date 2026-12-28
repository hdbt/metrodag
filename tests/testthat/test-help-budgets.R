# The section "Search budgets" of ?layout_metro_dag is the one place that
# documents the refinement stages and their limits; the algorithm guide refers
# to it. These tests keep it in step with the code.

# The rows of the table in that section, as character vectors of cells.
.budget_table <- function() {
  rd <- tryCatch(tools::Rd_db("metrodag")[["layout_metro_dag.Rd"]], error = function(e) NULL)
  source <- test_path("..", "..", "man", "layout_metro_dag.Rd")
  if (is.null(rd) && file.exists(source)) rd <- tools::parse_Rd(source)
  skip_if(is.null(rd), "the help pages of metrodag are not installed")
  text <- paste(as.character(rd), collapse = "")
  start <- regexpr("\\section{Search budgets}", text, fixed = TRUE)
  expect_gt(start, 0L)
  # One space between words, as the text reads, wherever its lines break.
  section <- gsub("[[:space:]]+", " ", substring(text, start))
  table <- regmatches(section, regexpr("\\\\tabular\\{[lcr]+\\}\\{.*?\\\\cr\\s*\\}", section, perl = TRUE))
  expect_length(table, 1L)
  rows <- strsplit(sub("^\\\\tabular\\{[lcr]+\\}\\{", "", table), "\\cr", fixed = TRUE)[[1L]]
  rows <- trimws(rows[nzchar(trimws(rows)) & trimws(rows) != "}"])
  cells <- lapply(rows, function(row) trimws(strsplit(row, "\\tab", fixed = TRUE)[[1L]]))
  list(cells = cells[-1L], section = section)
}

test_that("the budget table lists every stage once, with its work budget", {
  table <- .budget_table()
  stages <- sub("^\\\\code\\{([a-z_]+)\\}$", "\\1", vapply(table$cells, `[`, "", 1L))
  # In the order in which the stages run, which parameters$stages does not
  # keep: relaxation comes before the other layerings.
  expect_setequal(stages, .metro_layout_stages)
  expect_false(anyDuplicated(stages) > 0L)
  budgets <- .metro_control_defaults()$budgets
  documented <- vapply(table$cells, function(row) if (length(row) < 3L) "" else row[[3L]], "")
  documented <- stats::setNames(suppressWarnings(as.numeric(gsub(",", "", documented))), stages)
  expect_identical(names(documented)[!is.na(documented)], intersect(stages, names(budgets)))
  expect_identical(unname(documented[!is.na(documented)]),
    unname(budgets[names(documented)[!is.na(documented)]]))
  # The budget of the half-grid pass inside intermediate relaxation, and the
  # smaller limit of the straight-track attempt, are given below the table.
  number <- function(x) format(x, big.mark = ",", scientific = FALSE)
  expect_match(table$section, sprintf("twice its work is at most %s",
    number(budgets[["intermediate_half_grid"]])), fixed = TRUE)
  expect_match(table$section, sprintf("only where that work is at most %s",
    number(formals(.refine_route_resolution)$spine_work)), fixed = TRUE)
})

test_that("the budget table gives the candidate limits that the code uses", {
  table <- .budget_table()
  cells <- stats::setNames(lapply(table$cells, `[[`, 2L),
    sub("^\\\\code\\{([a-z_]+)\\}$", "\\1", vapply(table$cells, `[`, "", 1L)))
  first <- function(stage) as.integer(sub("^([0-9]+).*$", "\\1", cells[[stage]]))
  control <- .metro_control_defaults()
  expect_identical(first("crossing_pairs"), control$crossing_pairs)
  expect_match(cells[["crossing_pairs"]], sprintf("%d with", control$crossing_pairs_aligned), fixed = TRUE)
  limits <- list(fan_straighten = formals(.straighten_fans)$max_candidates,
    section_cleanup = formals(.simplify_route_sections)$max_routes,
    gap_compaction = formals(.compact_route_gaps)$max_candidates,
    approach_lengthening = formals(.lengthen_route_approaches)$max_candidates,
    arrangement = formals(.compact_node_arrangement)$max_candidates,
    rank_refinement = formals(.refine_rank_assignment)$max_candidates,
    restart_variants = formals(.refine_layout_variants)$max_candidates,
    source_relaxation = formals(.relax_source_positions)$max_candidates,
    intermediate_relaxation = formals(.relax_intermediate_positions)$max_candidates,
    layering_variants = formals(.refine_layering_variants)$max_layerings)
  for (stage in names(limits)) expect_identical(first(stage), limits[[stage]], label = stage)
  expect_match(table$section, sprintf("at most %d sections and %d",
    formals(.simplify_route_sections)$max_windows, formals(.simplify_route_sections)$max_candidates),
    fixed = TRUE)
  expect_match(table$section, sprintf("at most %d shortlisted routes for each arrow",
    formals(.reroute_crossing_pairs)$max_candidates), fixed = TRUE)
})

test_that("the help page gives the crossings that another starting order must save", {
  section <- .budget_table()$section
  saving <- c("one", "two", "three", "four", "five")[.metro_control_defaults()$start_saving]
  expect_match(section, sprintf("If at least %s crossings are left, it starts again", saving),
    fixed = TRUE)
  expect_match(section, sprintf("is used if it saves at least %s.", saving), fixed = TRUE)
})
