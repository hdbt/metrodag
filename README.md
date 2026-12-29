# metrodag: Publication-Ready Causal Diagrams in a Metro-Map Style <img src="man/figures/logo.png" align="right" width="150" alt="metrodag logo" />

<!-- badges: start -->
[![CRAN status](https://www.r-pkg.org/badges/version/metrodag)](https://CRAN.R-project.org/package=metrodag)
[![R-CMD-check](https://github.com/hdbt/metrodag/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/hdbt/metrodag/actions/workflows/R-CMD-check.yaml)
[![R](https://img.shields.io/badge/R-%3E%3D4.1.0-blue)](https://www.r-project.org/)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

## Overview

The metrodag package draws causal directed acyclic graphs (DAGs) for
epidemiology and causal inference as publication-ready figures, without
hand-placing every node. A deterministic layered layout, in the tradition of
Sugiyama, Tagawa and Toda (1981), is combined with the regular lines of a metro
map: long arrows route around intermediate variables along vertical and
diagonal tracks, arrowheads stop at station rims, and labels are measured on
the output device so exported figures stay legible at manuscript sizes.

Analysis roles (exposure, outcome, adjusted, unobserved, selected) are explicit
annotations supplied by the analyst; nothing is inferred from the graph. They
annotate one fixed geometry, so several analyses of the same causal model can
be shown side by side.

To try it without installing R, [draw a DAG in your browser](https://hdbt.github.io/metrodag-web/): paste
DAGitty model code or list variables and arrows, and download the figure at a
journal column width. The page runs the CRAN release of metrodag.

<img src="https://raw.githubusercontent.com/hdbt/metrodag/main/pkgdown/assets/views/alcohol-views.svg" width="100%" alt="One DAG of alcohol use and coronary events drawn on one fixed layout, cycling through three analyses: unadjusted with three open backdoor paths, adjusted for income, baseline health and smoking, and with baseline health unobserved" />

## Key Features

- **One-call Workflow**: `metro_dag()` lays out, annotates and draws a DAG from
  an igraph, tidygraph, dagitty or ggdag object, an edge matrix, a `from`/`to`
  data frame or DAGitty model code (development version)
- **Deterministic Layout**: `layout_metro_dag()` gives the same drawing for the
  same graph on every platform, with octilinear routes, bounded refinement
  passes and optional constraints: `rank` for temporal order, and `align` for a
  straight main effect or repeated measures on one row
- **Publication Export**: `save_metro_dag()` writes PDF, SVG, EPS, PNG and TIFF
  at journal column widths (`"single"`, `"1.5"`, `"double"`), with automatic
  height and text measured on the export device
- **Narrow Columns**: `fit_metro_dag()` finds settings with which a figure
  fits a column width, without changing its layout (development version)
- **Fixed Geometry, Several Analyses**: reuse one layout across exposures,
  outcomes and adjustment sets; `compare_metro_dags()` aligns the views in
  panels of equal physical size with a single legend, and draws DAGs with
  different assumptions on one shared layout (development version)
- **Readability Diagnostics**: `diagnose_metro_dag()` reports station, arrow
  and label conflicts at the printed size and format; `layout_metrics()` and
  `count_crossings()` quantify the drawing
- **Causal Checks**: with the optional dagitty package,
  `check_metro_adjustment()` tests a total-effect adjustment set and, if it
  fails, says why (development version), and `highlight_paths()` emphasises the
  paths it leaves open
- **Styles**: restrained publication, monochrome and colourful metro presets,
  customised with `metro_style()` and per-arrow `edge_style`
- **Text on Arrows**: `edge_labels` writes path coefficients, or any other text,
  on the arrows and keeps it clear of the rest of the drawing (development
  version)
- **Composition**: `as_metro_grob()` combines figures with other plots, for
  example in patchwork layouts

## Installation

Install the released version from CRAN:

```r
install.packages("metrodag")
```

or the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("hdbt/metrodag")
```

This page describes the development version, which also drew the figures.
Features marked "development version" are not in 0.3.0, the release on CRAN;
[NEWS](https://github.com/hdbt/metrodag/blob/main/NEWS.md) lists everything that
has changed since.

## Quick Start

```r
library(metrodag)

edges <- data.frame(
  from = c("C", "C", "X", "M", "U", "U", "S", "S"),
  to   = c("X", "Y", "M", "Y", "C", "X", "Y", "X")
)
p <- metro_dag(
  edges,
  exposure = "X", outcome = "Y", unobserved = "U",
  labels = c(
    C = "Socioeconomic background", X = "Cigarette consumption",
    M = "Tar deposit in lung", Y = "Lung cancer risk",
    U = "Unmeasured inheritance", S = "Occupational hazards"
  )
)
p
save_metro_dag("dag.pdf", p, width = "double")   # 180 mm, automatic height
save_metro_dag("dag.svg", p, width = 120)        # 120 mm vector artwork
```

Exposure and outcome use filled markers, adjusted variables are squares,
selected variables are double-outlined squares, and unobserved variables and
their outgoing arrows are dashed.

## How metrodag differs from other DAG tools

- **Layout and drawing are separate.** `layout_metro_dag()` computes the
  geometry; `metro_dag()` and `plot_metro_dag()` draw it. To show several
  analyses of one graph, reuse `attr(p, "metrodag_layout")` instead of
  recomputing the layout.
- **Roles are annotations you supply.** `exposure`, `outcome`, `adjusted`,
  `unobserved` and `selected` are never inferred from the graph, and they never
  move nodes or arrows.
- **`estimand` is a label, not a check.** Call `check_metro_adjustment()`
  (requires dagitty) to test an adjustment set; plotting never runs it.
- **metrodag is not built on ggdag.** dagitty and ggdag objects are accepted as
  input, but metrodag draws its own layers: restyle with `metro_style()` and
  `edge_style` rather than ggdag geoms. Ordinary ggplot2 additions such as
  `ggplot2::labs()` still work.
- **Text is measured on the output device.** `ggplot2::ggsave()` works, but
  `save_metro_dag()` adds journal column widths and automatic height, and
  refuses to write a figure that cannot fit every arrow and station. The
  development version also refuses one whose text runs off the page, or that
  has a label or an arrow at the wrong station, characters that the font lacks
  or a legend over the drawing. Check the figure with `diagnose_metro_dag()` at
  its final width and format.

## Main Functions

### `metro_dag()`
Draws a DAG with publication defaults in one call. It accepts an igraph
(including tidygraph), a dagitty or ggdag DAG, a two-column edge matrix, a data
frame with `from` and `to` columns, or a previously computed layout. The
development version also takes DAGitty model code as text and reads it without
the dagitty package. Roles, display labels, estimand titles, node groups and
arrow styles are annotations on top of the layout; the graph and its geometry
are never modified by them.

### `metro_graph()` and `metro_graph_from_adjacency()`
Build a graph from explicit node and edge tables (keeping isolated variables
and `label`/`role` columns) or from a named binary adjacency matrix.

### `metrodag_examples()`
Returns small teaching graphs (`"chain"`, `"fork"`, `"collider"`, `"diamond"`,
`"long_edge"`, `"causal"`, `"dense"`) and seeded random DAGs as igraph objects,
for trying the package and writing reproducible examples.

### `layout_metro_dag()` and `plot_metro_dag()`
Compute the layout and draw it as separate steps. Long edges are expanded into
private waypoints before crossing reduction, routes use vertical and 45-degree
segments that avoid unrelated nodes, and final passes remove bends and, in the
development version, crossings that the arrows do not need. `rank` fixes
temporal order, `align` draws the main effect as one straight line or keeps
repeated measures on one row, and `direction` rotates the drawing. After you
edit a graph, `like` keeps the new drawing the same way up as the earlier one
(development version).

### `compare_metro_dags()`
Computes one layout and shows several analysis views of the same causal graph
in aligned panels with equal physical sizes and a single role legend. Given a
list of DAGs, it draws each in a panel on a layout that they share, so that only
the variables and arrows in which they differ change (development version).

### `save_metro_dag()`
Exports a figure at publication dimensions. PDF, SVG and EPS are vector
formats; PNG and TIFF default to 600 dpi. If the requested size cannot fit
every arrow and station, export stops with an informative error rather than
silently dropping edges.

### `diagnose_metro_dag()`
Renders privately on the export device and lists station, edge and label
conflicts, including geometry outside the visible figure. Diagnose on the
device you export to: text is measured on that device.

### `fit_metro_dag()`
Finds settings with which a figure fits a column width (development version). It
draws the rows further apart, then sets the labels in 7 pt type, then replaces
them with codes and a key, and stops at the first version that exports without
a problem. If none does because the arrows lack room, the error names a width
at which the figure fits. The layout stays the same.

### `check_metro_adjustment()` and `highlight_paths()`
With the optional dagitty package, check whether the chosen set meets the
adjustment criterion for a total effect under the assumed graph, and emphasise
the paths between exposure and outcome that remain open. If the set fails, the
development version names the variables that should not be in it and the paths
that it leaves open. Plotting never runs these checks implicitly.

### `metro_style()`
Defines colours, arrowheads, station sizing and legend text. Start from the
`"publication"`, `"monochrome"` or `"metro"` preset and override only what the
figure needs.

### `as_metro_grob()`
Converts a figure to a grid grob that places its labels at the size it is
given, for composition with other plots.

### `layout_metrics()` and `count_crossings()`
Quantify a drawing: crossings, bends, shared track, area and node-edge
collisions.

## One graph, several analyses

Compute the layout once and reuse it, so node positions and routes stay fixed
while the exposure, outcome and adjustment set change:

```r
fixed <- attr(p, "metrodag_layout")
crude <- metro_dag(fixed, exposure = "X", outcome = "Y", unadjusted = TRUE,
  estimand = "Unadjusted X-Y association")
total <- metro_dag(fixed, exposure = "X", outcome = "Y", adjusted = c("C", "S"),
  estimand = "Total effect of X on Y")

comparison <- compare_metro_dags(fixed, list(
  Unadjusted = list(exposure = "X", outcome = "Y", unadjusted = TRUE),
  Adjusted = list(exposure = "X", outcome = "Y", adjusted = c("C", "S"))
))
save_metro_dag("analyses.pdf", comparison, width = 190)
```

The views keep the display labels of `p`. With these labels, two panels side
by side need 190 mm; `ncol = 1` stacks them within 180 mm.

![One fixed DAG with unadjusted and adjusted views](https://raw.githubusercontent.com/hdbt/metrodag/main/inst/benchmarks/figures/adjustment_views.png)

`estimand` is a descriptive label, not an identification check, and the
"Adjusted for:" subtitle restates the set you chose. With the optional
dagitty package, `check_metro_adjustment()` tests whether that set meets the
adjustment criterion for a total effect under the assumed graph:

```r
check_metro_adjustment(total)
#> <metrodag_adjustment_check> total effect: X -> Y
#> Adjustment set: {C, S}
#> Meets DAGitty's adjustment criterion: TRUE
```

If a set fails, the development version says why. Adjusting for the tar deposit
`M` in place of `S` blocks the causal path and leaves the backdoor path through
`S` open:

```r
check_metro_adjustment(total, adjusted = c("C", "M"))
#> <metrodag_adjustment_check> total effect: X -> Y
#> Adjustment set: {C, M}
#> Meets DAGitty's adjustment criterion: FALSE
#> Should not be adjusted for:
#>   M lies on the causal path X -> M -> Y
#> Open biasing paths:
#>   X <- S -> Y
```

## Several DAGs, one layout

If the assumptions are in doubt, compare DAGs instead (development version).
Given a list of them, `compare_metro_dags()` draws each in a panel on a layout
that they share. Suppose it is not known whether the hazards `S` affect smoking.
The two DAGs differ in one arrow, and each panel shows the adjustment set that
its DAG needs:

```r
assumptions <- compare_metro_dags(
  list(
    "S affects only Y" = edges[-8, ],   # without S -> X
    "S also affects X" = edges
  ),
  views = list(list(adjusted = "C"), list(adjusted = c("C", "S"))),
  exposure = "X", outcome = "Y", unobserved = "U"
)
assumptions
```

Adjusting for `C` alone is enough only under the first assumption:

```r
vapply(assumptions$plots, function(p) check_metro_adjustment(p, adjusted = "C")$valid, NA)
#> S affects only Y S also affects X
#>             TRUE            FALSE
```

## Long labels in a narrow figure

In a single journal column, long labels can run into arrows. In the development
version, `codes = TRUE` draws a short code at each station instead and lists the
labels in a key below the drawing. The layout stays the same:

<img src="https://raw.githubusercontent.com/hdbt/metrodag/main/pkgdown/assets/views/labels-and-codes.svg" width="100%" alt="One DAG of alcohol use and coronary events drawn twice at 85 mm. Left, with labels at the stations: the label Systolic BP rise meets an arrow. Right, with codes = TRUE: one letter stands at each station, no text meets an arrow, and a key below the legend gives the label of each letter." />

```r
narrow <- metro_dag(fixed, exposure = "X", outcome = "Y", adjusted = c("C", "S"),
  row_spacing = 1.5, codes = TRUE)
save_metro_dag("column.pdf", narrow, width = "single")   # 85 mm
```

The codes are the node names if these are short, and numbers otherwise; give
your own with `codes = c(X = "PA")`. The help page `?metro_dag` describes
`codes` and `row_spacing`.

`fit_metro_dag()` finds such settings for you (development version). It draws
the figure with one setting after another, codes last, returns the first version
that fits, and says which settings it used:

```r
fitted <- fit_metro_dag(total, width = "single")
save_metro_dag("fitted.pdf", fitted, width = "single")
```

## Common Adjustments

| Need | Argument / function |
|:---|:---|
| Different orientation | `direction = "down"`, `"up"`, or `"left"` |
| Mirror the drawing top to bottom, keeping its padding | `p + ggplot2::scale_y_reverse(expand = ggplot2::layer_scales(p)$y$expand)` |
| Keep the drawing the same way up after editing the graph (development version) | `metro_dag(edited_graph, like = p)` |
| Shorter display names | `labels = c(node_name = "Display name")` |
| Preserve manual line breaks | `label_wrap = NULL` |
| Black and white | `style = "monochrome"` |
| Colourful metro lines | `style = "metro"` |
| Your own colours, arrowheads or legend text | `style = metro_style(exposure_fill = "#1B9E77", legend_labels = c(exposure = "Treatment"))` |
| Dashed or emphasised arrows | `edge_style = list("U->X" = list(linetype = "dotted"), "X->M" = list(width = 0.8))` |
| Explain an arrow convention in the legend | `edge_legend = c(dotted = "Assumed, uncertain")` |
| Write path coefficients or other text on the arrows (development version) | `edge_labels = c("X->M" = "0.42", "M->Y" = "0.31")` |
| Mark selection (e.g. hospital admission) | `selected = "P"` |
| Draw model code from dagitty.net (development version) | `metro_dag('dag { X [exposure]; X -> Y }')`, or `metro_dag(readLines("model.txt"))` for a file |
| Draw DAGitty `A <-> B` arcs | `metro_dag(dag, bidirected = "latent")` |
| Emphasise paths left open by the adjustment set | `highlight_paths(p, paths = "biasing")` |
| Outcome distinct from exposure without colour | `metro_style(outcome_marker = "ring")` (default in monochrome) |
| Match the manuscript font | `family = "serif"` or an installed font family |
| Nudge one label by 2 mm upwards | `label_nudge = list(C = c(0, 2))` |
| Specify temporal ranks | `rank = c(A = 0, B = 1, C = 2)` |
| Draw the main effect as one straight line | `align = list(c("X", "Y"))`, or `align = c("X", "Y")` in the development version |
| Keep repeated measures on one row | `align = list(c("X1", "X2", "X3"))` |
| Name the ranks, such as survey waves | `rank_labels = c("Baseline", "Wave 1", "Wave 2")` |
| Distinguish display categories | `node_groups = list("Socioeconomic factors" = "C")` |
| Single- or double-column figure | `save_metro_dag("dag.pdf", p, width = "single")` or `"double"` |
| Settings with which a figure fits a column (development version) | `fit_metro_dag(p, width = "single")` |
| Room for labels in a narrow figure | `label_size = 2.5` for 7 pt text, and `row_spacing = 1.5` (development version) |
| Short codes at the stations, with their labels in a key (development version) | `codes = TRUE`, or your own as `codes = c(X = "PA")` |
| Vector output for a journal | `.pdf`, `.svg`, or `.eps` filename |
| Add a title or caption | `p + ggplot2::labs(title = "...", caption = "...")` |
| Combine with other plots | `patchwork::wrap_elements(full = as_metro_grob(p))` |
| Draft in a small preview without errors | `on_error = "warn"` |
| Check the figure at its printed size and format | `diagnose_metro_dag(p, width = 85, device = "svg")` |

Fonts, markers and line widths are specified in physical units, and labels are
placed when the plot is drawn, so always inspect the exported file at its final
size.

## Gallery

Six annotated DAGs provide a stable evaluation set for the layout algorithm;
their edges, labels and roles stay fixed across releases:

1. [Alcohol and coronary heart disease](https://github.com/hdbt/metrodag/blob/main/inst/benchmarks/figures/annotated_01_alcohol_heart.png)
2. [Air pollution and asthma attacks](https://github.com/hdbt/metrodag/blob/main/inst/benchmarks/figures/annotated_02_air_pollution.png)
3. [Sugary drinks, body fat and HbA1c](https://github.com/hdbt/metrodag/blob/main/inst/benchmarks/figures/annotated_03_sugary_drinks.png)
4. [Statin therapy and vascular events](https://github.com/hdbt/metrodag/blob/main/inst/benchmarks/figures/annotated_04_statin_events.png), shown below
5. [Obesity, hospital admission and heart failure](https://github.com/hdbt/metrodag/blob/main/inst/benchmarks/figures/annotated_05_obesity_admission.png)
6. [Blood pressure and creatinine across three waves](https://github.com/hdbt/metrodag/blob/main/inst/benchmarks/figures/annotated_06_longitudinal.png)

The next release adds a gallery of them to the documentation site. Until then,
the [source of the gallery](https://github.com/hdbt/metrodag/blob/main/vignettes/articles/gallery.Rmd)
has the code that draws each DAG and checks its adjustment set. Regenerate the
images with `Rscript data-raw/annotated_gallery.R`.

[![DAG of statin therapy and vascular events, drawn from left to right: a longer mediation chain with healthy-user confounding. Exposure: Statin therapy given. Outcome: Vascular events. Adjusted: Household income, Comorbidity profile and Age at baseline visit. Unobserved: Health consciousness.](https://raw.githubusercontent.com/hdbt/metrodag/main/inst/benchmarks/figures/annotated_04_statin_events.png)](https://github.com/hdbt/metrodag/blob/main/inst/benchmarks/figures/annotated_04_statin_events.png)

The gallery shows layouts, not recommended analyses. In DAG 4, unmeasured
health consciousness (dashed) affects both statin therapy and arterial plaques,
so no set of measured variables meets the adjustment criterion for the total
effect under this graph, and the set drawn does not either;
`check_metro_adjustment()` reports this for the set drawn.

## Documentation

The rendered guides and function reference are on the
[documentation site](https://hdbt.github.io/metrodag/).

| Guide | What you will learn |
|:--|:--|
| [Getting started](https://hdbt.github.io/metrodag/articles/metrodag.html) | Build a DAG from an edge table, add labels, inspect it, and export it |
| [Variables and analysis views](https://hdbt.github.io/metrodag/articles/analysis-views.html) | Observability, adjustment, custom groups and research targets; compare analyses and run DAGitty checks |
| [Publication figures](https://hdbt.github.io/metrodag/articles/publication.html) | Styles, fonts, labels, temporal ranks, alignment, and output dimensions |
| [Recipes for common causal structures](https://hdbt.github.io/metrodag/articles/recipes.html) | Confounding and mediation, M-bias, instruments, selection bias, measurement error and treatment-confounder feedback, each with explicit roles |
| [Gallery of annotated DAGs](https://github.com/hdbt/metrodag/blob/main/vignettes/articles/gallery.Rmd) (source, until the next release) | Six larger health-research DAGs with the code that draws them, and whether each adjustment set drawn meets the adjustment criterion |
| [Coming from ggdag or dagitty](https://hdbt.github.io/metrodag/articles/coming-from-ggdag.html) | Familiar ggdag and dagitty calls in metrodag, drawing each adjustment set you choose, and reporting a DAG |
| [Frequently asked questions](https://github.com/hdbt/metrodag/blob/main/vignettes/articles/faq.Rmd) (source, until the next release) | Fonts, speed, drafting with `on_error`, and sizing figures in R Markdown and Quarto |
| [Algorithm and constraints](https://hdbt.github.io/metrodag/articles/algorithm.html) | How the layout heuristic works and where it stops |

Locally, install with `build_vignettes = TRUE` and run:

```r
browseVignettes("metrodag")
```

## Dependencies

**Required:**

- R (>= 4.1.0)
- igraph
- ggplot2 (>= 3.4.0)
- gtable, grid, grDevices, stats, tools, utils

**Optional:**

- dagitty - for dagitty objects, adjustment checks and path highlighting (the
  development version reads DAGitty model code without it)
- ggdag (>= 0.2.13) - for ggdag `tidy_dagitty` input
- tidygraph - for tidygraph input
- svglite - for SVG export
- systemfonts - for a warning when a font `family` is not installed
  (development version)
- patchwork - for composing figures with other plots
- knitr, rmarkdown - for building vignettes
- testthat (>= 3.1.7), rlang - for the test suite

## References

- Sugiyama, K., Tagawa, S., & Toda, M. (1981). Methods for visual understanding
  of hierarchical system structures. *IEEE Transactions on Systems, Man, and
  Cybernetics*, 11(2), 109-125. doi:10.1109/TSMC.1981.4308636

- Textor, J., van der Zander, B., Gilthorpe, M. S., Liśkiewicz, M., & Ellison,
  G. T. H. (2016). Robust causal inference using directed acyclic graphs: the R
  package 'dagitty'. *International Journal of Epidemiology*, 45(6),
  1887-1894. doi:10.1093/ije/dyw341

- Greenland, S., Pearl, J., & Robins, J. M. (1999). Causal diagrams for
  epidemiologic research. *Epidemiology*, 10(1), 37-48.
  doi:10.1097/00001648-199901000-00008

## Contributing

Contributions are welcome! Please feel free to open an issue or submit a pull
request; see [CONTRIBUTING.md](https://github.com/hdbt/metrodag/blob/main/CONTRIBUTING.md). Development notes live in
[DEVELOPMENT.md](https://github.com/hdbt/metrodag/blob/main/DEVELOPMENT.md) and open work in [ROADMAP.md](https://github.com/hdbt/metrodag/blob/main/ROADMAP.md).

## License

This project is licensed under the MIT License - see the [LICENSE.md](https://github.com/hdbt/metrodag/blob/main/LICENSE.md)
file for details.

## Citation

If you use this package in your research, please cite the CRAN release, which
has an earlier title:

```text
Bulut H (2026). metrodag: Monotone Schematic Layouts for Directed Acyclic Graphs. doi:10.32614/CRAN.package.metrodag, R package version 0.3.0, https://CRAN.R-project.org/package=metrodag.
```

A BibTeX entry for LaTeX users is:

```bibtex
@Manual{Bulut2026metrodag,
  title  = {metrodag: Monotone Schematic Layouts for Directed Acyclic Graphs},
  author = {Hamid Bulut},
  year   = {2026},
  note   = {R package version 0.3.0},
  doi    = {10.32614/CRAN.package.metrodag},
  url    = {https://CRAN.R-project.org/package=metrodag}
}
```

You can also run `citation("metrodag")` in R, or use [CITATION.cff](https://github.com/hdbt/metrodag/blob/main/CITATION.cff).
