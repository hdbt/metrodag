# Evaluation

Regenerate with `Rscript inst/benchmarks/evaluation.R baselines`, `Rscript inst/benchmarks/evaluation.R ablation` and `Rscript inst/benchmarks/evaluation_report.R` after `R CMD INSTALL .`. Delete `evaluation_ablation.csv` first: the ablation adds only the configurations that this file lacks.
The results are those of metrodag 0.3.1.9000 (commit f82054e) with R 4.5.1, igraph 2.3.4, graphlayouts 1.2.2, dagitty 0.3.4 and Graphviz 14.1.2. Processor: Intel(R) Core(TM) i7-10510U CPU @ 1.80GHz.

## Corpus

The six gallery DAGs were used to tune the refinement passes, so they are excluded. The corpus is:

- the ten example DAGs bundled with dagitty (`dagitty::getExample()`), including published models from Schipf et al. (2011), Sebastiani et al. (2005), Polzer et al. (2012), Shrier and Platt (2008) and van Kampen (2014); bidirected arcs are drawn as latent common causes;
- thirty seeded random DAGs: 10, 20 and 40 nodes, forward-edge probability 1.5/n and 3/n, seeds 2001 to 2005.

Only the random DAGs are held out. Since version 0.3.0 the DAGitty examples have been among the graphs on which choices in the layout rest, such as the prices of the uncrossing stage. So have most of the random DAGs of the evaluation of 0.3.0, which had seeds 1 to 5; they were replaced for that reason.

## Methods and metrics

Every method is scored with the same functions: crossings with `count_crossings()` on the drawn polylines, counting the places where one arrow passes to the other side of another (two arrows that fork from or merge into one station are not a crossing); bends as direction changes along each polyline; total arrow length and bounding-box area, both scaled by the smallest distance between two stations so that methods with different units are comparable.
Graphviz `dot` draws splines; they are approximated by their control polylines for crossings and length, and bends are not reported for it. Stress majorisation (graphlayouts) and Fruchterman-Reingold use straight lines. DAGitty author coordinates are the layouts stored with the dagitty examples. Seconds are processor time, for `dot` the time that it reports for its own phases, without the start of the program.
They are single runs and depend on the machine and its other work, so treat them as indicative. For scale, the six-node causal example, laid out again after each graph, took a median of 1.76 s in this run and 0.55 s on the machine of [SPEED.md](SPEED.md). At the speed of that machine, metrodag's median for the DAGitty examples would be about 2.7 s, and its time for Polzer about 21 s.

## Results

Median (interquartile range) per method.

### Random DAGs (held out)

| Method | Graphs | Crossings | Bends | Length | Area | Seconds |
|:--|:--|:--|:--|:--|:--|:--|
| metrodag | 30 | 3.5 (0.0-17.2) | 19.0 (5.5-47.5) | 55.0 (16.9-209.0) | 53.6 (20.9-200.6) | 5.85 (2.61-9.31) |
| igraph Sugiyama | 30 | 11.0 (2.2-60.5) | 6.5 (2.2-16.0) | 52.8 (19.5-148.5) | 44.0 (19.9-93.8) | 0.00 (0.00-0.02) |
| Graphviz dot | 30 | 2.5 (0.0-16.0) | n/a | 46.7 (22.1-106.3) | 52.4 (22.3-108.8) | 0.00 (0.00-0.08) |
| stress (graphlayouts) | 30 | 0.5 (0.0-8.2) | 0.0 (0.0-0.0) | 28.0 (12.9-70.5) | 68.3 (19.1-222.9) | 0.01 (0.00-0.02) |
| Fruchterman-Reingold | 30 | 1.0 (0.0-8.8) | 0.0 (0.0-0.0) | 32.4 (14.6-74.9) | 70.0 (35.9-139.7) | 0.00 (0.00-0.02) |

### DAGitty examples

| Method | Graphs | Crossings | Bends | Length | Area | Seconds |
|:--|:--|:--|:--|:--|:--|:--|
| metrodag | 10 | 0.5 (0.0-3.8) | 10.0 (6.2-30.5) | 43.1 (18.5-104.6) | 18.9 (6.5-70.5) | 8.65 (1.71-13.58) |
| igraph Sugiyama | 10 | 5.0 (0.2-7.8) | 8.0 (3.5-15.5) | 49.3 (20.1-73.4) | 35.5 (12.0-51.4) | 0.00 (0.00-0.01) |
| Graphviz dot | 10 | 0.0 (0.0-3.8) | n/a | 43.3 (21.1-50.8) | 22.3 (8.2-42.5) | 0.00 (0.00-0.00) |
| stress (graphlayouts) | 10 | 0.5 (0.0-6.5) | 0.0 (0.0-0.0) | 22.6 (10.2-43.6) | 20.3 (4.5-32.7) | 0.00 (0.00-0.00) |
| Fruchterman-Reingold | 10 | 0.5 (0.0-5.8) | 0.0 (0.0-0.0) | 22.7 (10.7-52.0) | 27.9 (4.2-36.6) | 0.00 (0.00-0.00) |
| DAGitty author coordinates |  9 | 1.0 (0.0-1.0) | 0.0 (0.0-0.0) | 35.8 (27.1-58.6) | 26.9 (9.3-35.2) | 0.00 (0.00-0.00) |

### Crossings: metrodag against each baseline

Number of graphs on which metrodag has fewer, equal or more crossings than the baseline.

Random DAGs (held out):

| Baseline | Graphs | Fewer | Equal | More |
|:--|:--|:--|:--|:--|
| igraph Sugiyama | 30 | 25 | 5 |  0 |
| Graphviz dot | 30 |  3 | 9 | 18 |
| stress (graphlayouts) | 30 |  0 | 9 | 21 |
| Fruchterman-Reingold | 30 |  2 | 9 | 19 |

DAGitty examples:

| Baseline | Graphs | Fewer | Equal | More |
|:--|:--|:--|:--|:--|
| igraph Sugiyama | 10 | 6 | 3 | 1 |
| Graphviz dot | 10 | 1 | 7 | 2 |
| stress (graphlayouts) | 10 | 3 | 4 | 3 |
| Fruchterman-Reingold | 10 | 3 | 4 | 3 |
| DAGitty author coordinates |  9 | 3 | 4 | 2 |

### Crossings per DAGitty example

| Example | Nodes | Arrows | metrodag | igraph Sugiyama | Graphviz dot | stress (graphlayouts) | Fruchterman-Reingold | DAGitty author coordinates |
|:--|:--|:--|:--|:--|:--|:--|:--|:--|
| M-bias |  5 |  5 |   0 |   1 |   0 |   0 |   0 | - |
| confounding |  5 |  7 |   0 |   0 |   0 |   0 |   0 | 0 |
| mediator |  4 |  5 |   0 |   0 |   0 |   0 |   0 | 0 |
| paths | 17 | 19 |   0 |   0 |   0 |   0 |   0 | 0 |
| Sebastiani | 36 | 60 |  27 |  89 |  40 |  16 |  15 | 1 |
| Polzer | 14 | 69 | 357 | 294 | 229 | 285 | 284 | 383 |
| Schipf |  7 | 14 |   4 |   8 |   4 |   5 |   5 | 1 |
| Shrier | 13 | 19 |   0 |   6 |   0 |   1 |   1 | 1 |
| Thoemmes | 13 | 14 |   1 |   4 |   0 |   0 |   0 | 1 |
| Kampen | 12 | 24 |   3 |   7 |   3 |   7 |   6 | 10 |

### Where the crossings arise

Layer ordering counts the crossings between the layers of the proper graph (with a dummy node wherever an arrow spans several ranks) after the default longest-path layering and barycentre ordering, before any arrow is routed. Routing adds crossings where octilinear tracks cannot follow the ordering, and the later stages and other layerings remove some. Totals of crossings, and the number of graphs on which the final metrodag drawing has more or fewer crossings than its layer ordering:

| Graphs | Count | Layer ordering | metrodag | Graphviz dot | metrodag above ordering | metrodag below ordering |
|:--|:--|:--|:--|:--|:--|:--|
| Random DAGs | 30 | 660 |  737 | 493 | 10 | 7 |
| DAGitty examples | 10 | 271 |  392 | 276 |  2 | 1 |
| All | 40 | 931 | 1129 | 769 | 12 | 8 |

Over all 40 graphs, the layer ordering already has 162 crossings more than Graphviz `dot`'s drawings; routing and refinement add another 198. Polzer alone has 237 crossings after layer ordering, 357 in the final drawing and 229 with `dot`.

### Refinement stages that ran

`layout_metro_dag()` records in `parameters$stages` whether each refinement stage ran or was skipped because its work budget allowed no attempt. A stage is partly skipped when a graph has several components and only some got an attempt. Counts over the 40 graphs, and over the graphs of the ablation below:

| Stage | Ran | Partly skipped | Skipped by budget | Not applicable | Ran on ablation graphs |
|:--|:--|:--|:--|:--|:--|
| straighten | 40 | 0 |  0 |  0 | 21 of 21 |
| balance | 40 | 0 |  0 |  0 | 21 of 21 |
| crossing_pairs | 40 | 0 |  0 |  0 | 21 of 21 |
| fan_straighten | 40 | 0 |  0 |  0 | 21 of 21 |
| section_cleanup | 40 | 0 |  0 |  0 | 21 of 21 |
| gap_compaction | 40 | 0 |  0 |  0 | 21 of 21 |
| approach_lengthening | 40 | 0 |  0 |  0 | 21 of 21 |
| arrangement | 30 | 1 |  9 |  0 | 19 of 21 |
| singleton_slide | 40 | 0 |  0 |  0 | 21 of 21 |
| rank_refinement | 25 | 5 | 10 |  0 | 18 of 21 |
| restart_variants | 21 | 5 | 14 |  0 | 16 of 21 |
| layering_variants | 24 | 5 | 11 |  0 | 17 of 21 |
| source_relaxation | 33 | 0 |  7 |  0 | 20 of 21 |
| intermediate_relaxation | 33 | 0 |  7 |  0 | 20 of 21 |
| half_grid | 35 | 0 |  5 |  0 | 21 of 21 |
| uncross | 20 | 0 |  6 | 14 | 10 of 21 |

## Ablation

The ablation reruns metrodag on 21 graphs (the DAGitty examples except Polzer, and twelve random DAGs with 10 or 20 nodes) with one refinement stage switched off at a time. With every stage on, these graphs total 77 crossings and 369 bends. Each row gives the change in totals when one stage is off; positive numbers mean the drawings got worse without it. A graph is worse if it has more crossings, or equal crossings and more bends.

| Stage switched off | Crossings | Bends | Length | Area | Graphs worse | Graphs better | Time |
|:--|:--|:--|:--|:--|:--|:--|:--|
| straighten | -1 | +1 | -1.9% | -1.5% | 3 | 3 | +1.7% |
| balance | +5 | +19 | +0.6% | -0.0% | 6 | 1 | +9.0% |
| crossing_pairs | -1 | +9 | -0.3% | -0.0% | 2 | 1 | -2.2% |
| fan_straighten | -1 | +22 | +0.5% | +1.3% | 6 | 1 | -1.1% |
| section_cleanup | +2 | +2 | -1.2% | -0.4% | 2 | 0 | -4.7% |
| gap_compaction | +0 | -10 | +2.8% | +4.4% | 2 | 3 | +5.6% |
| approach_lengthening | +0 | +0 | +0.0% | +0.0% | 0 | 0 | +0.4% |
| arrangement | -1 | +5 | +1.0% | +4.1% | 4 | 3 | -16.5% |
| singleton_slide | +0 | +5 | +0.1% | +0.3% | 3 | 1 | -0.1% |
| rank_refinement | +0 | +0 | +0.0% | +0.0% | 0 | 0 | -15.8% |
| restart_variants | +0 | +1 | +0.0% | +0.3% | 1 | 0 | -17.6% |
| layering_variants | +1 | +9 | +0.6% | +1.1% | 3 | 0 | -11.0% |
| source_relaxation | +1 | +9 | +0.9% | +0.5% | 6 | 0 | -9.5% |
| intermediate_relaxation | +0 | +0 | +0.2% | +0.8% | 0 | 0 | -5.9% |
| half_grid | +3 | +6 | -0.5% | +0.3% | 4 | 2 | -4.5% |
| uncross | +56 | -30 | -0.1% | +0.0% | 8 | 0 | -6.5% |

Most stages help a few graphs each: 11 of 16 make more graphs better than worse, and 1 the reverse. For source relaxation and uncrossing, at least five graphs are worse without the stage and none better. Crossings and bends stay the same in every graph without approach lengthening, rank refinement or intermediate relaxation. Without uncrossing the drawings have 56 more crossings and 30 fewer bends, the largest crossing saving of any stage. Without fan straightening they have 22 more bends, the largest bend saving. The largest area savings come from gap compaction, arrangement compaction and fan straightening (4.4%, 4.1% and 1.3% without them). The layering starts make 3 graphs better and none worse; without them the drawings have 1 more crossing and 9 more bends. Whole-edge straightening is mixed: without it the drawings have 1 fewer crossing, but 1 more bend and 1.5% less area. The restart variants, tuned on the gallery DAGs, hardly matter here: without them the drawings have as many crossings and 1 more bend. Time changes are single runs, and switching a stage off can lengthen later stages, so treat the time column as indicative only.

## Limitations

- These are geometric measures. They do not show that metrodag drawings are easier to read; that needs a perceptual study, which has not been done.
- On crossings metrodag is behind Graphviz dot (more crossings on 20 of 40 graphs, fewer on 4), stress (graphlayouts) (more crossings on 24 of 40 graphs, fewer on 3) and Fruchterman-Reingold (more crossings on 22 of 40 graphs, fewer on 5). It is ahead of igraph Sugiyama (fewer crossings on 31 of 40 graphs, more on 1) and DAGitty author coordinates (fewer crossings on 3 of 9 graphs, more on 2). Straight-line and polyline baselines also need fewer bends, because metrodag restricts arrows to octilinear tracks.
- Large graphs take much room: with 36 or 40 nodes, metrodag's drawings have a median of 3.5 times the area of Graphviz `dot`'s, with fewer nodes 0.9 times.
- Bidirected arcs in the DAGitty examples (for example M-bias) are expanded into latent nodes for every method, so node and arrow counts can exceed the original graph's.
- metrodag is much slower than every baseline. Dense graphs are hard: the 14-node, 69-arrow Polzer example takes longest and has many crossings with every method.
- The random DAGs are sparse and small; the corpus does not cover very large graphs.
